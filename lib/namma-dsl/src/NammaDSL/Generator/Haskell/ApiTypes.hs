module NammaDSL.Generator.Haskell.ApiTypes (generateApiTypes, apiTypesUnits, generateHaskellTypes, ApiTypesCode (..)) where

import Control.Lens ((^.))
import Control.Monad (when)
import Control.Monad.Extra (whenJust)
import Control.Monad.Reader (ask)
import Control.Monad.Writer (tell)
import Data.Bool (bool)
import Data.Foldable
import Data.Functor ((<&>))
import Data.List (isInfixOf, nub)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import NammaDSL.Config (ApiKind (..), DefaultImports (..), GenerationType (API_TYPES))
import NammaDSL.DSL.Parser.HideSecrets (ArmPayload (..), AuditDecl (..), CopyLift (..), SecretMapping, Wrap (..), auditDecl, auditName, auditPayload, auditedRequestRoots, hideSecretsExtensions, keptCopies, reachable)
import NammaDSL.DSL.Syntax.API
import NammaDSL.DSL.Syntax.Common
import NammaDSL.Generator.Haskell.Common as Common
import NammaDSL.GeneratorCore
import NammaDSL.Lib hiding (Q, Writer)
import qualified NammaDSL.Lib.TH as TH
import qualified NammaDSL.Lib.Types as TH
import NammaDSL.Utils
import Prelude

type Writer w = TH.Writer Apis w

-- type Q w = TH.Q Apis w

-- Optional fields available only for dashbaord for now
data ApiTypesCode = ApiTypesCode
  { reexportApiTypesCode :: Maybe Code,
    apiTypesDefaultCode :: Code,
    apiTypesExtraCode :: Maybe Code,
    apiCommonTypesExtraCode :: Maybe Code
  }

generateApiTypes :: DefaultImports -> ApiRead -> Apis -> ApiTypesCode
generateApiTypes (DefaultImports qualifiedImp simpleImp _packageImports _) apiRead input =
  ApiTypesCode {reexportApiTypesCode, apiTypesDefaultCode, apiTypesExtraCode, apiCommonTypesExtraCode}
  where
    generationType = API_TYPES
    isDashboardGenerator = apiReadKind apiRead == DASHBOARD
    isReexportCode = isDashboardGenerator
    isExtraCode = isDashboardGenerator && (EXTRA_API_TYPES_FILE `elem` (input ^. extraOperations))
    isExtraCommonCode = isDashboardGenerator && (EXTRA_API_COMMON_TYPES_FILE `elem` (input ^. extraOperations))
    reexportApiTypesCode = bool Nothing (Just $ generateCode reexportGeneratorInput) isReexportCode
    apiTypesDefaultCode = generateCode generatorInput
    apiTypesExtraCode = bool Nothing (Just $ generateCode extraFileGeneratorInput) isExtraCode
    apiCommonTypesExtraCode = bool Nothing (Just $ generateCode extraCommonFileGeneratorInput) isExtraCommonCode
    apiTypesModulePrefix = apiTypesImportPrefix apiRead ++ "."
    extraApiTypesModulePrefix = extraApiTypesImportPrefix apiRead ++ "."
    extraApiCommonTypesModulePrefix = extraApiCommonTypesImportPrefix apiRead ++ "."
    packageOverride :: [String] -> [String]
    packageOverride = checkForPackageOverrides generationType (apiPackageMapping apiRead) (input ^. importPackageOverrides)

    reexportModuleNm = apiTypesModulePrefix <> T.unpack (_moduleName input)
    apiTypesModuleNm = apiTypesModulePrefix <> (if isDashboardGenerator then "Endpoints." else "") <> T.unpack (_moduleName input)
    extraApiTypesModuleNm = extraApiTypesModulePrefix <> T.unpack (_moduleName input)
    extraApiCommonTypesModuleNm = extraApiCommonTypesModulePrefix <> T.unpack (_moduleName input)

    reexportGeneratorInput :: GeneratorInput
    reexportGeneratorInput =
      GeneratorInput
        { _ghcOptions = ["-Wno-unused-imports"],
          _extensions = [],
          _moduleNm = reexportModuleNm,
          _moduleExports = Just ["module ReExport"],
          _simpleImports = (<> " as ReExport") <$> ([apiTypesModuleNm] <> [extraApiTypesModuleNm | isExtraCode] <> [extraApiCommonTypesModuleNm | isExtraCommonCode]), -- Dashboard.Common sometimes caused conflicts, so removed from src-read-only
          _qualifiedImports = [],
          _packageImports,
          _codeBody = mempty
        }

    generatorInput :: GeneratorInput
    generatorInput =
      GeneratorInput
        { _ghcOptions = ["-Wno-unused-imports"],
          _extensions =
            ["StandaloneKindSignatures" | apiReadKind apiRead == DASHBOARD]
              <> hideSecretsExtensions (input ^. apiTypes . hideSecretsMapping) (auditRoots apiRead input) (input ^. apiTypes . types),
          _moduleNm = apiTypesModuleNm,
          _moduleExports = Nothing,
          _simpleImports = packageOverride allSimpleImports,
          _qualifiedImports = packageOverride $ removeUnusedQualifiedImports codeBody' allQualifiedImports,
          _packageImports,
          _codeBody = codeBody'
        }

    extraFileGeneratorInput :: GeneratorInput
    extraFileGeneratorInput =
      GeneratorInput
        { _ghcOptions = ["-Wno-orphans", "-Wwarn=unused-imports"],
          _extensions = [],
          _moduleNm = extraApiTypesModuleNm,
          _moduleExports = Just ["module ReExport"],
          _simpleImports = [apiTypesModuleNm, "Dashboard.Common as ReExport", "Kernel.Prelude"] <> [extraApiCommonTypesModuleNm | isExtraCommonCode],
          _qualifiedImports = [],
          _packageImports,
          _codeBody = mempty
        }

    extraCommonFileGeneratorInput :: GeneratorInput
    extraCommonFileGeneratorInput =
      GeneratorInput
        { _ghcOptions = ["-Wwarn=unused-imports"],
          _extensions = [],
          _moduleNm = extraApiCommonTypesModuleNm,
          _moduleExports = Just ["module ReExport"],
          _simpleImports = ["Dashboard.Common as ReExport", "Kernel.Prelude"],
          _qualifiedImports = [],
          _packageImports,
          _codeBody = mempty
        }

    codeBody' = generateCodeBody (mkCodeBody apiRead) input
    qualifiedModuleName = T.unpack ((T.pack apiTypesModulePrefix) <> _moduleName input)

    -- Servant.Client is only used by the *APIs record. The module is generated
    -- with -Wno-unused-imports, but the import is still noise once the client
    -- tree is off.
    allSimpleImports :: [String]
    allSimpleImports =
      [ imp
        | imp <- mkDefaultImports <> simpleImp <> hideSecretsOpenImports,
          isApiTreeClientGenerated apiRead || imp /= "Servant.Client"
      ]

    mkDefaultImports :: [String]
    mkDefaultImports =
      ["Kernel.Utils.TH" | isHttpInstanceImportRequired (input ^. apiTypes ^. types)]
        <> ["Data.Aeson" | isHttpInstanceImportRequired (input ^. apiTypes ^. types)]

    allQualifiedImports :: [String]
    allQualifiedImports =
      nub $
        preventSameModuleImports $
          (T.unpack <$> input ^. apiTypes . typeImports)
            <> figureOutImports allHandlersSignatures
            <> qualifiedImp
            <> multipartImports
            <> hideSecretsImports
            <> endpointImports

    allHandlersSignatures :: [String]
    allHandlersSignatures = case apiReadKind apiRead of
      UI -> []
      DASHBOARD ->
        let publicSigs = concatMap handlerSignature (_apis input)
            -- Helper signatures mention types that exist only on the client
            -- tree (the *Helper synonym and the *APIs record).
            helperSigs =
              if isApiTreeClientGenerated apiRead
                then concatMap handlerSignatureHelper (_apis input)
                else []
         in T.unpack <$> (publicSigs <> helperSigs)

    preventSameModuleImports :: [String] -> [String]
    preventSameModuleImports = filter (\x -> not (qualifiedModuleName `isInfixOf` x))

    multipartImports :: [String]
    multipartImports = do
      if apiReadKind apiRead == DASHBOARD && any (isJust . (^. apiMultipartType)) (input ^. apis)
        then ["Kernel.ServantMultipart", "Data.ByteString.Lazy"]
        else []

    endpointImports :: [String]
    endpointImports = do
      (["Data.Aeson" | apiReadKind apiRead == DASHBOARD && length (input ^. apis) == 1])

    hideSecretsImports :: [String]
    hideSecretsImports =
      ["Kernel.Types.HideSecrets" | any emitsHideSecrets (input ^. apiTypes ^. types)]

    -- The associated-type equation cannot use a qualified name. The qualified
    -- import stays for the instance head; this one brings ReqWithoutSecrets
    -- into scope. An identity instance writes no equation, so it does not
    -- need the open import.
    hideSecretsOpenImports :: [String]
    hideSecretsOpenImports =
      ["Kernel.Types.HideSecrets" | any writesReqWithoutSecrets (input ^. apiTypes ^. types)]

    reachedNames :: Set.Set Text
    reachedNames = reachable (input ^. apiTypes . hideSecretsMapping) (input ^. apiTypes . types) (auditRoots apiRead input)

    emitsHideSecrets :: TypeObject -> Bool
    emitsHideSecrets typeObj = typeName typeObj `Set.member` reachedNames

    writesReqWithoutSecrets :: TypeObject -> Bool
    writesReqWithoutSecrets typeObj =
      emitsHideSecrets typeObj
        && case auditDecl (input ^. apiTypes . hideSecretsMapping) (input ^. apiTypes ^. types) typeObj of
          AuditIdentity -> False
          _ -> True

    typeName :: TypeObject -> Text
    typeName (TypeObject _ (name, _) _ _ _) = name

mkCodeBody :: ApiRead -> ApisM ()
mkCodeBody apiRead = do
  input <- ask
  tellM . fromMaybe mempty $ interpreter input (apiTypesUnits apiRead)

apiTypesUnits :: ApiRead -> Writer CodeUnit
apiTypesUnits apiRead = do
  input <- ask
  -- API_TREE_CLIENT is the retired dashboard proxy. Its contract is the helper
  -- aggregate (`type API` of *Helper synonyms) plus the *APIs record that
  -- unpacks it. DashboardAuth serves the public synonyms, so with the client
  -- generator off those three are not emitted. Turning API_TREE_CLIENT back on
  -- restores the old shape.
  let emitClientTree = isApiTreeClientGenerated apiRead
  generateHaskellTypes (input ^. apiTypes . hideSecretsMapping) (reachable (input ^. apiTypes . hideSecretsMapping) (input ^. apiTypes . types) (auditRoots apiRead input)) (input ^. apiTypes . types)
  when (apiReadKind apiRead == DASHBOARD) $ do
    when emitClientTree $
      generateAPITypeHelper API_TYPES apiRead
    generateServantApiType apiRead `mapM_` (input ^. apis)
    when emitClientTree $ do
      generateClientsType
      generateMkClientsType
    generateUserActionType

auditRoots :: ApiRead -> Apis -> [Text]
auditRoots apiRead input
  | apiReadKind apiRead == DASHBOARD = auditedRequestRoots (input ^. apis)
  | otherwise = []

getDerivingStrategy :: Text -> TH.DerivStrategy
getDerivingStrategy derive = do
  let stockDerives = ["Eq", "Ord", "Show", "Read", "Enum", "Bounded", "Ix"]
  let stockDerivesWithExtension = ["Functor", "Foldable", "Traversable", "Generic", "Generic1", "Data", "Lift"] -- TODO generate extension also
  if any (\stockDerive -> stockDerive == derive || ("." <> stockDerive) `T.isSuffixOf` derive) $ stockDerives <> stockDerivesWithExtension
    then TH.StockStrategy
    else TH.AnyclassStrategy

isHttpInstanceDerived :: TypeObject -> Bool
isHttpInstanceDerived (TypeObject _ (_, (_, derive)) _ _ _) = "HttpInstance" `elem` derive

isHttpInstanceImportRequired :: [TypeObject] -> Bool
isHttpInstanceImportRequired = any isHttpInstanceDerived

generateHaskellTypes :: SecretMapping -> Set.Set Text -> [TypeObject] -> Writer CodeUnit
generateHaskellTypes mapping reached typeObjects = traverse_ (processType typeObjects) typeObjects
  where
    processType :: [TypeObject] -> TypeObject -> Writer CodeUnit
    processType allTypes typeObj@(TypeObject _ (_, (fields, _)) _ _ _) = case fields of
      [("enum", values)] -> generateEnum allTypes typeObj values
      _ -> generateDataStructure allTypes typeObj

    generateEnum :: [TypeObject] -> TypeObject -> Text -> Writer CodeUnit
    generateEnum allTypes typeObj@(TypeObject recType (typeName, _) overrideDefaultDerive _ _) values = do
      let enumValues = T.splitOn "," values -- TODO move to parsing
      let thTypeName = vE $ "''" <> T.unpack typeName
      TH.decW . pure $ do
        let enumWithNestedTypes = any ((> 1) . length . T.words) enumValues
        let defaultStockDerives = bool (if enumWithNestedTypes then ["Generic"] else ["Eq", "Show", "Generic"]) [] overrideDefaultDerive
        let stockDerives = mkDerivClause TH.StockStrategy $ defaultStockDerives <> addRestDerivations TH.StockStrategy typeObj
        let defaultAnyclassDerives = bool ["ToJSON", "FromJSON", "ToSchema"] [] overrideDefaultDerive
        let anyclassDerives = mkDerivClause AnyclassStrategy $ defaultAnyclassDerives <> addRestDerivations TH.AnyclassStrategy typeObj
        case recType of
          NewType -> error "Generate haskell domain types: expected Data but got NewType" -- can be newtype here?
          Data -> TH.DataD [] (mkNameT typeName) [] Nothing (enumValues <&> (\enumValue -> TH.NormalC (mkNameT enumValue) [])) $ catMaybes [stockDerives, anyclassDerives]
          Type -> error "Generate haskell domain types: expected Data but got Type"
      generateHideSecretsInstance allTypes typeObj
      when (isHttpInstanceDerived typeObj) $
        TH.spliceW $ vE "mkHttpInstancesForEnum" ~* thTypeName

    mkDerivClause :: TH.DerivStrategy -> [TH.Name] -> Maybe TH.DerivClause
    mkDerivClause _ [] = Nothing
    mkDerivClause strategy names = Just $ TH.DerivClause (Just strategy) (TH.ConT <$> names)

    addRestDerivations :: TH.DerivStrategy -> TypeObject -> [TH.Name]
    addRestDerivations strategy (TypeObject _ (_, (_, derivations)) _ _ _) =
      map (mkNameT . toInstanceName) $
        filter ((== strategy) . getDerivingStrategy) $
          filter (not . T.isPrefixOf "'") derivations

    toInstanceName = \case
      "HttpInstance" -> "Kernel.Prelude.ToParamSchema"
      val -> val

    generateDataStructure :: [TypeObject] -> TypeObject -> Writer CodeUnit
    generateDataStructure allTypes typeObj@(TypeObject recType (typeName, (fields, _)) overrideDefaultDerive _ _) = do
      TH.decW . pure $ do
        let defaultStockDerives = bool ["Generic"] [] overrideDefaultDerive
        let stockDerives = mkDerivClause TH.StockStrategy $ defaultStockDerives <> addRestDerivations TH.StockStrategy typeObj
        let defaultAnyclassDerives = bool ["ToJSON", "FromJSON", "ToSchema"] [] overrideDefaultDerive
        let anyclassDerives = mkDerivClause TH.AnyclassStrategy $ defaultAnyclassDerives <> addRestDerivations TH.AnyclassStrategy typeObj

        let typeName' = mkNameT typeName
        case recType of
          NewType -> do
            let (f, t) = case fields of
                  [field] -> field
                  _ -> error $ "Generate data structure: expected exactly one record for NewType but got: " <> show fields

            TH.NewtypeD [] typeName' [] Nothing (TH.RecC typeName' [(mkNameT f, defaultBang, TH.ConT $ mkNameT t)]) $ catMaybes [stockDerives, anyclassDerives]
          Data -> TH.DataD [] typeName' [] Nothing [TH.RecC typeName' (fields <&> \(f, t) -> (mkNameT f, defaultBang, TH.ConT $ mkNameT t))] $ catMaybes [stockDerives, anyclassDerives]
          Type -> case fields of -- FIXME refactor this in more type safe way
            [("type", t)] -> TH.TySynD (mkNameT typeName) [] (TH.ConT $ mkNameT t)
            _ -> error "Generate data structure: Type synonym definition should contain single \"type\" field"
      generateHideSecretsInstance allTypes typeObj

    -- The request type is unchanged. Only the audit copy drops fields.
    generateHideSecretsInstance :: [TypeObject] -> TypeObject -> Writer CodeUnit
    generateHideSecretsInstance allTypes typeObj@(TypeObject recType (typeName, _) _ _ _) =
      when (recType /= Type && typeName `Set.member` reached) $
        case auditDecl mapping allTypes typeObj of
          AuditIdentity -> identityInstance typeName
          AuditRecord auditType kept -> do
            let copies = keptCopies mapping allTypes typeObj
            auditData auditType [TH.RecC (mkNameT auditType) (copies <&> \(field, fieldType, _) -> (mkNameT field, defaultBang, TH.ConT $ mkNameT fieldType)) | not (null kept)]
            strippingInstance typeName auditType copies
          AuditSum auditType arms -> do
            auditData auditType (auditConstructor <$> arms)
            sumInstance typeName auditType arms
      where
        auditData :: Text -> [TH.Con] -> Writer CodeUnit
        auditData auditType constructors =
          TH.dataOrNewtypeDW (mkNameT auditType) [] (tell cons) $ do
            TH.derivClauseW (Just TH.StockStrategy) [TH.ConT $ TH.mkName "Generic"]
            TH.derivClauseW (Just TH.AnyclassStrategy) [TH.ConT $ TH.mkName "ToJSON"]
          where
            cons =
              if null constructors
                then [TH.NormalC (mkNameT auditType) []]
                else constructors

        auditConstructor :: (Text, ArmPayload) -> TH.Con
        auditConstructor (constructor, ArmNone) =
          TH.NormalC (mkNameT (auditName constructor)) []
        auditConstructor (constructor, payload) =
          let (fieldType, _) = auditPayload mapping allTypes payload
           in TH.NormalC (mkNameT (auditName constructor)) [(defaultBang, TH.ConT $ mkNameT fieldType)]

        identityInstance :: Text -> Writer CodeUnit
        identityInstance name =
          instanceDW emptyContext (cT "Kernel.Types.HideSecrets.HideSecrets" ~~ cT (T.unpack name)) $
            TH.funDW "hideSecrets" $
              TH.clauseW [] $ TH.normalB (vE "Kernel.Prelude.identity")

        strippingInstance :: Text -> Text -> [(Text, Text, CopyLift)] -> Writer CodeUnit
        strippingInstance name auditType copies =
          instanceDW emptyContext (cT "Kernel.Types.HideSecrets.HideSecrets" ~~ cT (T.unpack name)) $ do
            TH.tySynInstDW $
              TH.tySynEqn
                Nothing
                (cT "ReqWithoutSecrets" ~~ cT (T.unpack name))
                (cT (T.unpack auditType))
            TH.funDW "hideSecrets" $
              TH.clauseW [if null copies then TH.wildP else TH.wildRecordsP (T.unpack name)] $
                TH.normalB (auditCopyExp auditType [(field, lift) | (field, _, lift) <- copies])

        sumInstance :: Text -> Text -> [(Text, ArmPayload)] -> Writer CodeUnit
        sumInstance name auditType arms =
          instanceDW emptyContext (cT "Kernel.Types.HideSecrets.HideSecrets" ~~ cT (T.unpack name)) $ do
            TH.tySynInstDW $
              TH.tySynEqn
                Nothing
                (cT "ReqWithoutSecrets" ~~ cT (T.unpack name))
                (cT (T.unpack auditType))
            TH.funDW "hideSecrets" $
              TH.clauseW [TH.vP "req"] $
                TH.normalB (hideSecretsCase mapping allTypes arms)

-- | Right-hand side of a record 'hideSecrets'. Every kept field is written;
-- 'recWildCardsEW' drops a field whose expression is the field itself.
auditCopyExp :: Text -> [(Text, CopyLift)] -> TH.Q Apis TH.Exp
auditCopyExp auditType fields
  | null fields = cE (T.unpack auditType)
  | otherwise =
    TH.recWildCardsEW (mkNameT auditType) $
      for_ fields $ \(field, lift) ->
        TH.fieldExpW (mkNameT field) (copyLiftE lift field)

-- | Body of 'hideSecrets' for a sum. A payload with its own audit type, or a
-- mapped payload, is passed to 'hideSecrets'. A payload that keeps its type is
-- copied unchanged.
hideSecretsCase :: SecretMapping -> [TypeObject] -> [(Text, ArmPayload)] -> TH.Q Apis TH.Exp
hideSecretsCase mapping allTypes arms = do
  matches <- traverse arm arms
  pure $ TH.CaseE (TH.VarE "req") matches
  where
    arm (constructor, payload) =
      case payload of
        ArmNone ->
          TH.matchWOD (cP (T.unpack constructor) []) (TH.normalB (cE rhs))
        _ ->
          TH.matchWOD (cP (T.unpack constructor) [vP "inner"]) $
            TH.normalB $
              if callHide
                then cE rhs ~* parenE (vE "hideSecrets" ~* vE "inner")
                else cE rhs ~* vE "inner"
      where
        rhs = T.unpack (auditName constructor)
        (_, callHide) = auditPayload mapping allTypes payload

copyLiftE :: CopyLift -> Text -> TH.Q Apis TH.Exp
copyLiftE CopyAsIs field = vE (T.unpack field)
copyLiftE (CopyWrapped []) field = vE "hideSecrets" ~* vE (T.unpack field)
copyLiftE (CopyWrapped [WrapMaybe]) field = vE "hideSecrets" ~<$> vE (T.unpack field)
copyLiftE (CopyWrapped [WrapList]) field = vE "map" ~* vE "hideSecrets" ~* vE (T.unpack field)
copyLiftE (CopyWrapped wraps) field = nest wraps ~* vE (T.unpack field)
  where
    nest [] = vE "hideSecrets"
    nest (WrapMaybe : rest) = vE "fmap" ~* parenE (nest rest)
    nest (WrapList : rest) = vE "map" ~* parenE (nest rest)

-- used in dashboard common apis
generateServantApiType :: ApiRead -> ApiTT -> Writer CodeUnit
generateServantApiType apiRead api = do
  tySynDW (TH.mkNameT $ mkApiName api) [] $ do
    apiTTToText apiRead API_TYPES api
  let emitClientTree = isApiTreeClientGenerated apiRead
  when emitClientTree $
    whenJust (api ^. apiHelperApi) $ \_ -> do
      tySynDW (TH.mkNameT $ mkApiNameHelper api) [] $ do
        apiTTToTextHelper apiRead API_TYPES api

generateClientsType :: Writer CodeUnit
generateClientsType = do
  input <- ask
  let name = TH.mkNameT (input ^. moduleName) <> "APIs"
  case input ^. apis of
    [] -> pure ()
    apiTTs -> do
      TH.dataOrNewtypeDW
        name
        []
        do
          recCW name $ do
            forM_ apiTTs $ \apiT -> do
              let allTypes = handlerSignatureClientHelper apiT
                  showType = init allTypes
                  handlerName = TH.mkNameT $ handlerFunctionText apiT
                  handlerType = showType <> [cT "EulerHS.Types.EulerClient" ~~ last allTypes]
              TH.fieldDecW handlerName $ TH.appendArrow $ NE.fromList handlerType
        (pure ())

generateMkClientsType :: Writer CodeUnit
generateMkClientsType = do
  input <- ask
  let modName = input ^. moduleName
  let funcName = TH.mkNameT $ "mk" <> modName <> "APIs"
  let typeName = T.unpack modName <> "APIs"
  let clientFuncName = T.unpack (headToLower modName) <> "Client"
  case input ^. apis of
    [] -> pure ()
    (apiTT : apiTTs) -> do
      TH.decsW $ do
        TH.sigDW funcName $
          cT "Client" ~~ cT "EulerHS.Types.EulerClient" ~~ cT "API" --> cT typeName
        TH.funDW funcName $
          TH.clauseWhereW
            [vP clientFuncName]
            (TH.normalB $ wildRecordsE typeName)
            do
              let handlerPats = vP . T.unpack . handlerFunctionText <$> (apiTT NE.:| apiTTs)
              valDW (appendInfixP ":<|>" handlerPats) (normalB $ vE clientFuncName)

generateUserActionType :: Writer CodeUnit
generateUserActionType = do
  input <- ask
  let mbSingleApiT = case input ^. apis of
        [] -> error "Spec module should contain at least one API"
        [a] -> Just a
        _ -> Nothing

  let modName = input ^. moduleName
  let userActionTypeName = T.unpack modName <> "UserActionType"
  dataDW
    (TH.mkName userActionTypeName)
    []
    do
      forM_ (input ^. apis) $ \apiT -> do
        normalCW (TH.mkName $ Common.mkUserActionTypeName apiT) []
    do
      derivClauseW (Just TH.StockStrategy) $ ConT <$> ["Show", "Read", "Generic", "Eq", "Ord"]
      derivClauseW (Just TH.AnyclassStrategy) $
        ConT <$> if isNothing mbSingleApiT then ["ToJSON", "FromJSON", "ToSchema"] else ["ToSchema"]

  -- Autogenerated instances for types with single value work not as expected
  whenJust mbSingleApiT $ \singleApiT -> do
    let singleUserActionTypeName = Common.mkUserActionTypeName singleApiT
    instanceDW emptyContext (cT "ToJSON" ~~ cT userActionTypeName) $ do
      funDW "toJSON" $
        clauseW [cP singleUserActionTypeName []] $
          TH.normalB (cE "Data.Aeson.String" ~* strE singleUserActionTypeName)
    instanceDW emptyContext (cT "FromJSON" ~~ cT userActionTypeName) $ do
      funDW "parseJSON" $ do
        clauseW [cP "Data.Aeson.String" [strP singleUserActionTypeName]] $
          TH.normalB (vE "pure" ~* cE singleUserActionTypeName)
        clauseW [wildP] $
          TH.normalB (vE "fail" ~* strE (singleUserActionTypeName <> " expected"))

  spliceW (vE "Data.Singletons.TH.genSingletons" ~* listE [vE $ "''" <> userActionTypeName])
