{-# LANGUAGE LambdaCase #-}

module NammaDSL.Generator.Haskell.BeamQueries (generateBeamQueries, generateQueryParams, generateClause, forceEncryptCreateStmt, BeamQueryCode (..), DefaultQueryCode (..), ExtraQueryCode (..)) where

import Control.Lens ((%~), (.~), (^.))
import Control.Monad (forM_, unless, when)
import Control.Monad.Extra (whenJust)
import Control.Monad.Reader (ask)
import Data.Bifunctor (first)
import Data.Bool
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.List (find, intercalate, isInfixOf, isPrefixOf, nub)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (catMaybes, fromJust, fromMaybe, isJust, isNothing)
import qualified Data.Text as T
import qualified Data.Text as Text
--import qualified Debug.Trace as DT
import NammaDSL.Config (DefaultImports (..), GenerationType (BEAM_QUERIES))
import NammaDSL.DSL.Parser.Storage (encryptedQueryParamType, fallbackHelper, isEncryptedHashedYamlType, isFallbackEncryptedType)
import NammaDSL.DSL.Syntax.Storage
import NammaDSL.Generator.Haskell.Common (checkForPackageOverrides)
import NammaDSL.GeneratorCore
import NammaDSL.Lib hiding (Q, Writer)
import qualified NammaDSL.Lib.TH as TH
import qualified NammaDSL.Lib.Types as TH
import NammaDSL.Utils
import Text.Regex
import Prelude

type Writer w = TH.Writer TableDef w

type Q w = TH.Q TableDef w

data BeamQueryCode = DefaultQueryFile DefaultQueryCode | WithExtraQueryFile ExtraQueryCode

data DefaultQueryCode = DefaultQueryCode
  { readOnlyCode :: Code,
    transformerCode :: Maybe Code
  }
  deriving (Show)

data ExtraQueryCode = ExtraQueryCode
  { defaultCode :: DefaultQueryCode,
    instanceCode :: Code,
    extraQueryFile :: Code
  }
  deriving (Show)

generateBeamQueries :: DefaultImports -> StorageRead -> TableDef -> BeamQueryCode
generateBeamQueries (DefaultImports qualifiedImp simpleImp _packageImports _) storageRead tableDef =
  if EXTRA_QUERY_FILE `elem` extraOperations tableDef
    then
      WithExtraQueryFile $
        ExtraQueryCode
          { defaultCode =
              DefaultQueryCode
                { readOnlyCode = do
                    generateCode $
                      commonGeneratorInput
                        & moduleNm .~ readOnlyCodeModuleName ++ " (module " ++ readOnlyCodeModuleName ++ ", module ReExport)"
                        & codeBody .~ generateCodeBody (mkCodeBody storageRead) tableDef
                        & simpleImports %~ (++ ([readOnlyCodeModuleName ++ "Extra as ReExport"] ++ (if transformerCode' == mempty then [] else [extraTransformerModulePrefix ++ (capitalize $ tableNameHaskell tableDef)])))
                        & ghcOptions %~ (++ ["-Wno-dodgy-exports"])
                        & \cgi -> cgi & qualifiedImports %~ makeProperQualifiedImports (cgi ^. codeBody),
                  transformerCode =
                    if transformerCode' == mempty
                      then Nothing
                      else
                        Just $
                          generateCode $
                            commonGeneratorInput
                              & moduleNm .~ extraTransformerModulePrefix ++ (capitalize $ tableNameHaskell tableDef)
                              & codeBody .~ transformerCode'
                              & \cgi -> cgi & qualifiedImports %~ makeProperQualifiedImports (cgi ^. codeBody)
                },
            instanceCode = do
              generateCode $
                commonGeneratorInput
                  & moduleNm .~ orphanInstancesModulePrefix ++ (capitalize $ tableNameHaskell tableDef)
                  & codeBody .~ generateCodeBody (mkTTypeInstance storageRead) tableDef
                  & simpleImports %~ (++ (if transformerCode' == mempty then [] else [extraTransformerModulePrefix ++ (capitalize $ tableNameHaskell tableDef)]))
                  & \cgi -> cgi & qualifiedImports %~ makeProperQualifiedImports (cgi ^. codeBody),
            extraQueryFile =
              generateCode $
                commonGeneratorInput
                  & moduleNm .~ readOnlyCodeModuleName ++ "Extra"
                  & codeBody .~ generateCodeBody extraFileCodeBody tableDef
                  & simpleImports %~ (++ [orphanInstancesModulePrefix ++ (capitalize $ tableNameHaskell tableDef)])
                  & \cgi -> cgi & qualifiedImports %~ makeProperQualifiedImports (cgi ^. codeBody)
          }
    else
      DefaultQueryFile $
        DefaultQueryCode
          { readOnlyCode = do
              generateCode $
                commonGeneratorInput
                  & moduleNm .~ readOnlyCodeModuleName
                  & codeBody .~ generateCodeBody (mkCodeBody storageRead) tableDef
                  & simpleImports %~ (++ (if transformerCode' == mempty then [] else ["Storage.Queries.Transformers." ++ (capitalize $ tableNameHaskell tableDef)]))
                  & ghcOptions %~ (++ ["-Wno-dodgy-exports"])
                  & \cgi -> cgi & qualifiedImports %~ makeProperQualifiedImports (cgi ^. codeBody),
            transformerCode =
              if transformerCode' == mempty
                then Nothing
                else
                  Just $
                    generateCode $
                      commonGeneratorInput
                        & moduleNm .~ extraTransformerModulePrefix ++ (capitalize $ tableNameHaskell tableDef)
                        & codeBody .~ transformerCode'
                        & \cgi -> cgi & qualifiedImports %~ makeProperQualifiedImports (cgi ^. codeBody)
          }
  where
    generationType = BEAM_QUERIES
    beamTypeModulePrefix = storageRead.beamTypeModulePrefix ++ "."
    domainTypeModulePrefix = storageRead.domainTypeModulePrefix ++ "."
    queryModulePrefix = storageRead.queryModulePrefix ++ "."
    orphanInstancesModulePrefix = queryModulePrefix ++ "OrphanInstances."
    extraTransformerModulePrefix = queryModulePrefix ++ "Transformers."

    transformerCode' :: Code
    transformerCode' = generateCodeBody mkTransformerCodeBody tableDef

    readOnlyCodeModuleName = queryModulePrefix ++ (capitalize $ tableNameHaskell tableDef)

    packageOverride :: [String] -> [String]
    packageOverride = checkForPackageOverrides generationType (storagePackageMapping storageRead) (importPackageOverrides tableDef)

    commonGeneratorInput :: GeneratorInput
    commonGeneratorInput =
      GeneratorInput
        { _ghcOptions = ["-Wno-orphans", "-Wno-unused-imports"],
          _extensions = [],
          _moduleNm = mempty,
          _moduleExports = Nothing,
          _simpleImports = packageOverride simpleImp,
          _qualifiedImports = allQualifiedImports,
          _packageImports,
          _codeBody = mempty
        }

    makeProperQualifiedImports :: Code -> [String] -> [String]
    makeProperQualifiedImports cd = packageOverride . (removeUnusedQualifiedImports cd)

    allQualifiedImports :: [String]
    allQualifiedImports =
      [ domainTypeModulePrefix ++ tableNameHaskell tableDef,
        beamTypeModulePrefix ++ capitalize (tableNameHaskell tableDef) ++ " as Beam"
      ]
        <> imports tableDef
        <> getAllFunctionImports
        <> getAllTypeConstraintImports
        <> getAllCIMConstantImports
        <> concatMap getStorageRelationImports tableDef.fields
        <> qualifiedImp

    getAllCIMConstantImports :: [String]
    getAllCIMConstantImports =
      tableDef.queries
        & concatMap (.params)
        & fmap qpExtParam
        & catMaybes
        & concatMap
          ( \case
              Constant st tp -> case tp of
                PImportedData -> [st]
                _ -> []
              Variable _ _ -> []
          )
        & figureOutImports

    getAllTypeConstraintImports :: [String]
    getAllTypeConstraintImports =
      ( ( tableDef.queries
            & map (.typeConstraint)
        )
          ++ [tableDef.defaultQueryTypeConstraint]
      )
        & catMaybes
        & figureOutImports

    getAllFunctionImports :: [String]
    getAllFunctionImports = fromTTypeFuncImports ++ toTTypeFuncImports
      where
        fromTTypeFuncImports :: [String]
        fromTTypeFuncImports =
          ( tableDef.fields
              & map (fmap tfName . fromTType)
              & getAllJust
              & figureOutImports
          )
            <> ( tableDef.intermediateTransformers.getFromTTypes
                   & map (\(ITransformer _ fnc) -> tfName fnc)
                   & figureOutImports
               )

        toTTypeFuncImports :: [String]
        toTTypeFuncImports =
          ( (concatMap beamFields (tableDef.fields))
              & map (fmap tfName . bToTType)
              & getAllJust
              & figureOutImports
          )
            <> ( tableDef.intermediateTransformers.getToTTypes
                   & map (\(ITransformer _ fnc) -> tfName fnc)
                   & figureOutImports
               )

    getStorageRelationImports :: FieldDef -> [String]
    getStorageRelationImports fieldDef =
      case rel of
        Just (WithId _ isCached, query) -> [getModule isCached ++ query]
        Just (WithIdStrict _ isCached, query) -> [getModule isCached ++ query]
        Just (_, query) -> [queryModulePrefix ++ query]
        Nothing -> []
      where
        getModule isFromCached = bool queryModulePrefix "Storage.CachedQueries." isFromCached -- What about cached query ?? -- TODO
        rel =
          if isJust (relation fieldDef) && isWithIdRelation (fromJust (relation fieldDef))
            then (\(_, b) -> (fromJust (relation fieldDef), b)) <$> getFieldRelationAndHaskellType (fieldDef.haskellType <> "|WithId")
            else getFieldRelationAndHaskellType fieldDef.haskellType

extraFileCodeBody :: StorageM ()
extraFileCodeBody = do
  onNewLine $ tellM "-- Extra code goes here -- "

-- FIXME add StorageRead to env
mkCodeBody :: StorageRead -> StorageM ()
mkCodeBody storageRead = do
  tableDef <- ask
  let excludedQueries = excludedDefaultQueries tableDef
  let isDefault = EXTRA_QUERY_FILE `notElem` extraOperations tableDef
  tellM . fromMaybe mempty $
    interpreter tableDef $ do
      when ("create" `notElem` excludedQueries) $ generateDefaultCreateQuery storageRead
      when ("createMany" `notElem` excludedQueries) $ generateDefaultCreateManyQuery storageRead
      beamQueries storageRead
  when isDefault $ mkTTypeInstance storageRead

mkTTypeInstance :: StorageRead -> StorageM ()
mkTTypeInstance storageRead = do
  tableDef <- ask
  tellM . fromMaybe mempty $
    interpreter tableDef $ do
      fromTTypeInstance storageRead
      toTTypeInstance storageRead

mkTransformerCodeBody :: StorageM ()
mkTransformerCodeBody = do
  tableDef <- ask
  tellM . fromMaybe mempty $
    interpreter tableDef $ do
      generateToTTypeFuncs
      generateFromTypeFuncs

generateDefaultCreateQuery :: StorageRead -> Writer CodeUnit
generateDefaultCreateQuery storageRead = do
  tableDef <- ask
  let isHasSchemaNameRequired' = isHasSchemaNameRequired tableDef
  let name = tableNameHaskell tableDef
  let withIdFields = getAllFieldsWithIdRelation (fields tableDef)
  let dName = domainTypeModulePrefix ++ name ++ "." ++ name
  let _CacheFlow = mkCacheFlow storageRead.cacheFlowType
  let fallbackFields = filter (isFallbackEncryptedType . haskellType) (fields tableDef)
      baseSign = maybe ([_EsqDBFlow, _MonadFlow, _CacheFlow] <> [_HasSchemaName name | isHasSchemaNameRequired']) (pure . vT) tableDef.defaultQueryTypeConstraint
      fungSign = [_EncFlow | not (null fallbackFields)] <> baseSign
  TH.decsW $ do
    TH.sigDW "create" $ do
      TH.forallT [] fungSign $
        cT dName --> vT "m" ~~ _UnitType
    if null withIdFields && null fallbackFields
      then do
        TH.funDW "create" $ do
          TH.clauseW [] $
            TH.normalB $
              TH.vE "createWithKV"
      else do
        TH.funDW "create" $ do
          TH.clauseW [vP "tbl"] $
            TH.normalB $
              TH.doEW do
                forM_ fallbackFields forceEncryptCreateStmt
                forM_ withIdFields makeCreateWithIdFunctionLine
                TH.noBindSW $
                  if null fallbackFields
                    then vE "createWithKV" ~* vE "tbl"
                    else createWithFallbackE dName name fallbackFields
  where
    domainTypeModulePrefix = storageRead.domainTypeModulePrefix <> "."
    queriesModulePrefix = storageRead.queryModulePrefix <> "."
    createWithFallbackE :: String -> String -> [FieldDef] -> Q TH.Exp
    createWithFallbackE dName tableName fallbackFields =
      vE "createWithKV"
        ~* parenE
          ( sigE
              ( pure $
                  TH.RecUpdE
                    (TH.VarE "tbl")
                    [ ( TH.mkName (domainTypeModulePrefix <> tableName <> "." <> fieldName field),
                        TH.VarE (TH.mkName (fieldName field))
                      )
                      | field <- fallbackFields
                    ]
              )
              (cT dName)
          )
    makeCreateWithIdFunctionLine :: FieldDef -> Writer TH.Stmt
    makeCreateWithIdFunctionLine field = do
      let fieldExpr = vE ("tbl" #. fieldName field)
      let createFunc cache = getModule cache ++ snd (fromJust (getFieldRelationAndHaskellType (haskellType field <> "|WithId"))) ++ ".create"
      case fromJust (relation field) of
        WithId True cache -> do
          noBindSW $ vE "Kernel.Prelude.whenJust" ~* fieldExpr ~* vE (createFunc cache)
        WithIdStrict True cache -> do
          noBindSW $ vE (createFunc cache) ~* fieldExpr
        _ -> pure ()
      where
        getModule isFromCached = bool queriesModulePrefix "Storage.CachedQueries." isFromCached -- Cached queries ?? -- TODO
    getAllFieldsWithIdRelation :: [FieldDef] -> [FieldDef]
    getAllFieldsWithIdRelation = filter (\f -> isJust (relation f) && isWithIdRelation (fromJust (relation f)))

_EncFlow :: Q TH.Type
_EncFlow = cT "EncFlow" ~~ vT "m" ~~ vT "r"

_EsqDBFlow :: Q TH.Type
_EsqDBFlow = cT "EsqDBFlow" ~~ vT "m" ~~ vT "r"

_MonadFlow :: Q TH.Type
_MonadFlow = cT "MonadFlow" ~~ vT "m"

mkCacheFlow :: String -> Q TH.Type
mkCacheFlow cacheFlowType = cT cacheFlowType ~~ vT "m" ~~ vT "r"

_HasSchemaName :: String -> Q TH.Type
_HasSchemaName tableName = cT "HasSchemaName" ~~ cT ("Beam." <> tableName <> "T")

_UnitType :: Q TH.Type
_UnitType = pure $ TH.TupleT 0

generateDefaultCreateManyQuery :: StorageRead -> Writer CodeUnit
generateDefaultCreateManyQuery storageRead = do
  def <- ask
  let name = tableNameHaskell def
  let isHasSchemaNameRequired' = isHasSchemaNameRequired def
  let domainTypeModulePrefix = storageRead.domainTypeModulePrefix <> "."
  let dName = domainTypeModulePrefix ++ name ++ "." ++ name
  let _CacheFlow = mkCacheFlow storageRead.cacheFlowType
  let fallbackFields = filter (isFallbackEncryptedType . haskellType) (fields def)
      baseSign = maybe ([_EsqDBFlow, _MonadFlow, _CacheFlow] <> [_HasSchemaName name | isHasSchemaNameRequired']) (pure . vT) (defaultQueryTypeConstraint def)
      fungSign = [_EncFlow | not (null fallbackFields)] <> baseSign
  TH.decsW $ do
    TH.sigDW "createMany" $ do
      TH.forallT [] fungSign $
        TH.listT ~~ cT dName
          --> vT "m" ~~ _UnitType
    TH.funDW "createMany" $ do
      TH.clauseW [] $
        TH.normalB $
          vE "traverse_" ~* vE "create"

fromTTypeInstance :: StorageRead -> Writer CodeUnit
fromTTypeInstance storageRead = do
  let domainTypeModulePrefix = storageRead.domainTypeModulePrefix <> "."
  tableDef <- ask
  let beamType = "Beam." <> tableNameHaskell tableDef
  let beamTypeT = "Beam." ++ tableNameHaskell tableDef ++ "T"
  let domainType = domainTypeModulePrefix ++ tableNameHaskell tableDef ++ "." ++ tableNameHaskell tableDef
  TH.instanceDW (pure []) (TH.cT "FromTType'" ~~ cT beamType ~~ cT domainType) $ do
    TH.funDW "fromTType'" $ do
      TH.clauseW [wildRecordsP beamTypeT] $
        TH.normalB $
          TH.doEW $ do
            intermediateTransformerCode (tableDef.intermediateTransformers.getFromTTypes)
            monadicFromTTypeTransformerCode
            forM_ (fields tableDef) \field -> do
              fromTTypeMConversionFunction storageRead (tableNameHaskell tableDef) (haskellType field) (fieldName field) (relation field)

            TH.noBindSW $ TH.vE "pure" ~$ TH.vE "Just" ~* TH.recConEW (TH.mkName domainType) (forM_ (fields tableDef) fromField)
  where
    getFromTTypeParams :: FieldDef -> String
    getFromTTypeParams hfield = unwords $ map bFieldName (beamFields hfield)

    fromField field =
      -- if isEncrypted field
      --   then do
      --     TH.fieldExpW (TH.mkName $ fieldName field) do
      --       let mapOperator = if isMaybeType (haskellType field) then (~<$>) else (~)
      --       let applicativeOperator = if isMaybeType (haskellType field) then (~<*>) else (~)
      --       cE "EncryptedHashed"
      --         `mapOperator` (cE "Encrypted" `mapOperator` vE (fieldName field <> "Encrypted"))
      --         `applicativeOperator` vE (fieldName field ++ "Hash")
      --   else do
      TH.fieldExpW (TH.mkName $ fieldName field) do
        fromTTypeConversionFunction (fromTType field) (haskellType field) (getFromTTypeParams field) (relation field) (fieldName field)

monadicFromTTypeTransformerCode :: Writer TH.Stmt
monadicFromTTypeTransformerCode = do
  tableDef <- ask
  forM_ (fields tableDef) \hfield -> do
    whenJust (fromTType hfield) \tf ->
      case tfType tf of
        MonadicT -> do
          let transformerExp =
                if tfIsEmbeddedArgs tf
                  then vE (tfName tf)
                  else TH.appendE $ vE (tfName tf) NE.:| map (vE . bFieldName) (beamFields hfield)
          vP (fieldName hfield <> "'") <-- transformerExp
        PureT -> pure ()

intermediateTransformerCode :: [ITransformer] -> Writer TH.Stmt
intermediateTransformerCode itfs = do
  forM_
    itfs
    ( \(ITransformer outputVarName tf) ->
        case tfType tf of
          MonadicT -> do
            let transformerExp = vE (tfName tf)
            vP (outputVarName) <-- transformerExp
          PureT -> do
            let transformerExp = TH.vE (tfName tf)
            letStmt (mkNameT $ T.pack outputVarName) transformerExp
    )

-- Is it correct? toTType' is not monadic function
-- (String,Maybe String) = (Fieldname, )
monadicToTTypeTransformerCode :: Maybe [(String, Maybe String)] -> Writer TH.Stmt
monadicToTTypeTransformerCode specificFields = do
  tableDef <- ask
  -- (fieldDef, Maybe String)
  let fieldsToTransform =
        if isJust specificFields
          then
            concatMap
              ( \f ->
                  map (\(_, optName) -> (f, optName)) $ filter (\(nm, _) -> fieldName f == nm) (fromJust specificFields)
              )
              (fields tableDef)
          else map (\x -> (x, Nothing)) (fields tableDef)
  forM_ fieldsToTransform \(hfield, optName) -> do
    forM_ (beamFields hfield) \field -> do
      whenJust (bToTType field) \tf -> do
        case tfType tf of
          MonadicT -> do
            let transformerExp =
                  if tfIsEmbeddedArgs tf
                    then vE $ replaceVarsForEmbeddedTFs optName (fieldName hfield) (tfName tf)
                    else vE (tfName tf) ~* toTTypeExtractorTH (makeExtractorFunctionTH $ bfieldExtractor field) (fromMaybe (fieldName hfield) optName)
            vP (maybe (bFieldName field <> "'") (\opt -> opt <> "_" <> bFieldName field <> "'") optName) <-- transformerExp
          PureT -> pure ()
  where
    replaceVarsForEmbeddedTFs :: Maybe String -> String -> String -> String
    replaceVarsForEmbeddedTFs optionalName mainName inpStr =
      case optionalName of
        Just opt -> subRegex (mkRegex ("[[:<:]]" ++ mainName ++ "[[:>:]]" :: String)) inpStr opt
        Nothing -> inpStr

toTTypeInstance :: StorageRead -> Writer CodeUnit
toTTypeInstance storageRead = do
  let domainTypeModulePrefix = storageRead.domainTypeModulePrefix <> "."
  tableDef <- ask
  let beamType = "Beam." <> tableNameHaskell tableDef
  let beamTypeT = "Beam." <> tableNameHaskell tableDef <> "T"
  let domainType = domainTypeModulePrefix <> tableNameHaskell tableDef <> "." <> tableNameHaskell tableDef
  TH.instanceDW (pure []) (cT "ToTType'" ~~ cT beamType ~~ cT domainType) $ do
    TH.funDW "toTType'" $ do
      TH.clauseW [wildRecordsP domainType] $
        TH.normalB $
          TH.doEW $ do
            intermediateTransformerCode (tableDef.intermediateTransformers.getToTTypes)
            monadicToTTypeTransformerCode Nothing
            let fs = filter (removeBeamFieldsWRTRelation . relation) (fields tableDef)
            forM_ fs $ \hfield ->
              when (isFallbackEncryptedType (haskellType hfield)) $
                fallbackTupleLet (fieldName hfield) (haskellType hfield) (fieldName hfield)
            TH.noBindSW $
              TH.recConEW (TH.mkName beamTypeT) $
                forM_ fs $ \hfield -> do
                  forM_ (beamFields hfield) $ \field -> do
                    -- if bIsEncrypted field
                    --   then do
                    --     let mapOperator = if isMaybeType (bFieldType field) then (~<&>) else (~&)
                    --     if bFieldName field == fieldName hfield <> "Encrypted" then
                    --       TH.fieldExpW (TH.mkName $ "Beam." <> bFieldName field) $
                    --         vE (fieldName hfield) `mapOperator` (vE "unEncrypted" ~. vE "encrypted")
                    --     else
                    --       TH.fieldExpW (TH.mkName $ "Beam." <> bFieldName field) $
                    --         vE (fieldName hfield) `mapOperator` vE "hash"
                    --     pure ()
                    --   else do
                    TH.fieldExpW (TH.mkName $ "Beam." <> bFieldName field) $
                      if isFallbackEncryptedType (haskellType hfield)
                        then vE (fallbackBeamVar (fieldName hfield) (bFieldName field))
                        else toTTypeConversionFunction (bToTType field) (haskellType hfield) (toTTypeExtractor (makeExtractorFunction $ bfieldExtractor field) (fieldName hfield)) (bFieldName field)

beamQueries :: StorageRead -> Writer CodeUnit
beamQueries storageRead = do
  tableDef <- ask
  let excludedQueries = excludedDefaultQueries tableDef
  forM_ (queries tableDef ++ defaultQueryDefs tableDef) $
    \queryDef -> when (queryName queryDef `notElem` excludedQueries) $ generateBeamQuery storageRead tableDef.fields tableDef.tableNameHaskell queryDef

_Id :: Q TH.Exp
_Id = cE "Kernel.Types.Id.Id"

_ShortId :: Q TH.Exp
_ShortId = cE "Kernel.Types.Id.ShortId"

_getId :: Q TH.Exp
_getId = vE "Kernel.Types.Id.getId"

_getShortId :: Q TH.Exp
_getShortId = vE "Kernel.Types.Id.getShortId"

toTTypeConversionFunction :: Maybe TransformerFunction -> String -> String -> String -> Q TH.Exp
toTTypeConversionFunction transformer haskellType fieldName beamFieldName
  | isJust transformer =
    if tfType (fromJust transformer) == MonadicT
      then vE $ beamFieldName <> "'"
      else
        if tfIsEmbeddedArgs (fromJust transformer)
          then vE (tfName $ fromJust transformer)
          else vE (tfName $ fromJust transformer) ~* vE fieldName
  | "Kernel.Types.Id.Id " `Text.isPrefixOf` Text.pack haskellType = _getId ~* vE fieldName
  | "Kernel.Types.Id.Id " `Text.isInfixOf` Text.pack haskellType = _getId ~<$> vE fieldName
  | "Kernel.Types.Id.ShortId " `Text.isPrefixOf` Text.pack haskellType = _getShortId ~* vE fieldName
  | "Kernel.Types.Id.ShortId " `Text.isInfixOf` Text.pack haskellType = _getShortId ~<$> vE fieldName
  | otherwise = vE fieldName

fromTTypeConversionFunction :: Maybe TransformerFunction -> String -> String -> Maybe FieldRelation -> String -> Q TH.Exp
fromTTypeConversionFunction fromTTypeFunc haskellType fieldName relation dFieldName
  | isJust fromTTypeFunc =
    if tfType (fromJust fromTTypeFunc) == MonadicT
      then vE $ dFieldName ++ "'"
      else
        if tfIsEmbeddedArgs (fromJust fromTTypeFunc)
          then vE (tfName $ fromJust fromTTypeFunc)
          else vE (tfName $ fromJust fromTTypeFunc) ~* vE fieldName
  | isJust relation = if isWithIdRelation (fromJust relation) then vE $ dFieldName ++ "'" else vE $ fieldName ++ "'"
  | "Kernel.Types.Id.Id " `Text.isPrefixOf` Text.pack haskellType = _Id ~* vE fieldName
  | "Kernel.Types.Id.Id " `Text.isInfixOf` Text.pack haskellType = _Id ~<$> vE fieldName
  | "Kernel.Types.Id.ShortId " `Text.isPrefixOf` Text.pack haskellType = _ShortId ~* vE fieldName
  | "Kernel.Types.Id.ShortId " `Text.isInfixOf` Text.pack haskellType = _ShortId ~<$> vE fieldName
  | otherwise = vE fieldName

_fromMaybeM :: Q TH.Exp -> Q TH.Exp
_fromMaybeM = (vE "fromMaybeM" ~*)

_InternalError :: String -> Q TH.Exp
_InternalError str = cE "InternalError" ~* strE str

fromTTypeMConversionFunction :: StorageRead -> String -> String -> String -> Maybe FieldRelation -> Writer TH.Stmt
fromTTypeMConversionFunction storageRead tableNameHaskell haskellType fieldName = \case
  Just relation -> do
    let fieldP = vP (fieldName <> "'")
    case relation of
      OneToOne -> do
        let moduleName = queriesModulePrefix <> snd (fromJust $ getFieldRelationAndHaskellType haskellType)
            funcExp = vE $ moduleName <> ".findBy" <> tableNameHaskell <> "Id"
        fieldP <-- (funcExp ~* (_Id ~* vE "id") ~>>= _fromMaybeM (_InternalError $ "Failed to get " <> fieldName <> "."))
      MaybeOneToOne -> do
        let moduleName = queriesModulePrefix <> snd (fromJust $ getFieldRelationAndHaskellType haskellType)
            funcExp = vE $ moduleName <> ".findBy" <> tableNameHaskell <> "Id"
        fieldP <-- (funcExp ~* (_Id ~* vE "id"))
      OneToMany -> do
        let moduleName = queriesModulePrefix <> snd (fromJust $ getFieldRelationAndHaskellType haskellType)
            funcExp = vE $ moduleName <> ".findAllBy" <> tableNameHaskell <> "Id"
        fieldP <-- (funcExp ~* (_Id ~* vE "id"))
      WithIdStrict _ isCached -> do
        let moduleName = getModule isCached <> snd (fromJust $ getFieldRelationAndHaskellType (haskellType <> "|WithId"))
            funcExp = vE $ moduleName <> ".findById"
        fieldP <-- (funcExp ~* (_Id ~* vE (fieldName <> "Id")))
      WithId _ isCached -> do
        let moduleName = getModule isCached <> snd (fromJust $ getFieldRelationAndHaskellType (haskellType <> "|WithId"))
            funcExp = vE $ moduleName <> ".findById"
        fieldP <-- (vE "maybe" ~* (vE "pure" ~* cE "Nothing") ~* (funcExp ~. _Id) ~* vE (fieldName <> "Id"))
  Nothing -> pure ()
  where
    queriesModulePrefix = storageRead.queryModulePrefix ++ "."
    getModule isFromCached = bool queriesModulePrefix "Storage.CachedQueries." isFromCached -- Chached query ?? --TODO

toTTypeExtractor :: Maybe String -> String -> String
toTTypeExtractor extractor field = maybe field (\x -> x ++ " " ++ field) extractor

toTTypeExtractorTH :: Maybe (Q TH.Exp) -> String -> Q TH.Exp
toTTypeExtractorTH extractor field = maybe (vE field) (\x -> x ~* vE field) extractor

generateBeamQuery :: StorageRead -> [FieldDef] -> String -> QueryDef -> Writer CodeUnit
generateBeamQuery storageRead allHaskellFields tableNameHaskell query = do
  let paramFieldNames = nub $ concatMap getNormalFields $ (params query) <> getNormalFieldsFromWhereClause (whereClause query)
  withFunctionSignature storageRead query tableNameHaskell $ do
    forceEncryptFallbackParams allHaskellFields query
    hashSearchParams allHaskellFields query
    monadicToTTypeTransformerCode (Just paramFieldNames)
    let queryParams = generateQueryParams allHaskellFields (query.params)
        isUpdatedAtPresent = any (("updatedAt" ==) . fst) paramFieldNames
        bindsNow = ("update" `isPrefixOf` query.kvFunction && isUpdatedAtPresent) || whereClauseUsesNow query.whereClause
    generateBeamFunctionCall query.kvFunction bindsNow $ queryParams <> [TH.listE genWhereClause] <> orderAndLimit query
  where
    getNormalFields :: QueryParam -> [(String, Maybe String)]
    getNormalFields (QueryParam qpName _ ext isBeam) =
      [ ( qpName,
          ( \case
              Variable n _ -> n
              Constant n tp -> if tp == PString then "\"" ++ n ++ "\"" else n
          )
            <$> ext
        )
        | not isBeam
      ]

    getNormalFieldsFromWhereClause :: WhereClause -> [QueryParam]
    getNormalFieldsFromWhereClause EmptyWhere = []
    getNormalFieldsFromWhereClause (Leaf (qp, _)) = [qp]
    getNormalFieldsFromWhereClause (Query (_, clauses)) = concatMap getNormalFieldsFromWhereClause clauses

    genWhereClause = generateClause allHaskellFields query.takeFullObjectAsInput query.whereClause

orderAndLimit :: QueryDef -> [Q TH.Exp]
orderAndLimit query = do
  if query.kvFunction `elem` kvFunctionsWithOptions
    then do
      let order = cE ("Se." <> show (maybe (snd defaultOrderBy) snd query.orderBy)) ~* vE ("Beam." <> (maybe (fst defaultOrderBy) fst query.orderBy))
      [order, vE "limit", vE "offset"]
    else
      if query.kvFunction `elem` ["findAllWithKVAndConditionalDB"]
        then do
          let order = maybe (vE "Nothing") (\qob -> vE "Just" ~* parenE (cE ("Se." <> show (snd qob)) ~* vE ("Beam." <> (fst qob)))) query.orderBy
          [order]
        else []

withFunctionSignature :: StorageRead -> QueryDef -> String -> Writer TH.Stmt -> Writer CodeUnit
withFunctionSignature storageRead query tableNameHaskell stmts = do
  def <- ask
  let isHasSchemaNameRequired' = isHasSchemaNameRequired def
      qParams =
        filter ((/= "updatedAt") . fst) $
          nub $
            ( addLimitParams query
                ++ concatMap
                  getFnParamNameAndType
                  ((params query) ++ getWhereClauseQueryParam (whereClause query))
            )
  let domainTypeModulePrefix = storageRead.domainTypeModulePrefix <> "."
  let _CacheFlow = mkCacheFlow storageRead.cacheFlowType
  let defaultFuncSign = maybe ([_EsqDBFlow, _MonadFlow, _CacheFlow] <> [(_HasSchemaName tableNameHaskell) | isHasSchemaNameRequired']) (pure . vT) (def.defaultQueryTypeConstraint)
      baseSign = maybe defaultFuncSign (pure . vT) (typeConstraint query)
      funcSign = [_EncFlow | queryWritesFallback def query || querySearchesHashed def query] <> baseSign
      -- A search by an encrypted field takes plaintext Text in the signature.
      -- makeWhereQueryParam already does this for YAML queries; findByPrimaryKey
      -- skips it. A name also used in params keeps its type for the write.
      updateParamNames = fst <$> concatMap getFnParamNameAndType (params query)
      hashedSearchNames =
        fst
          <$> concatMap
            getFnParamNameAndType
            ( filter
                (\qp -> isHashedSearchParam def.fields qp)
                (getWhereClauseQueryParam (whereClause query))
            )
      qParams' =
        map
          ( \(name, tp) ->
              if name `elem` hashedSearchNames && name `notElem` updateParamNames
                then (name, "Kernel.Prelude.Text")
                else (name, tp)
          )
          qParams
  TH.decsW $ do
    TH.sigDW (TH.mkName query.queryName) $ do
      TH.forallT [] funcSign $ do
        let returnType = vT "m" ~~ generateQueryReturnType storageRead query.kvFunction tableNameHaskell
        let typeParams =
              if query.takeFullObjectAsInput
                then [cT (domainTypeModulePrefix <> tableNameHaskell <> "." <> tableNameHaskell)]
                else cT . encryptedQueryParamType . snd <$> qParams'
        TH.appendInfixT "->" $ NE.fromList (typeParams <> [returnType])
    TH.funDW (TH.mkName query.queryName) $ do
      let patParams =
            if query.takeFullObjectAsInput
              then [wildRecordsP $ domainTypeModulePrefix <> tableNameHaskell <> "." <> tableNameHaskell]
              else vP . fst <$> qParams
      TH.clauseW patParams $
        TH.normalB $
          TH.doEW stmts

addLimitParams :: QueryDef -> [(String, String)]
addLimitParams query =
  if query.kvFunction `elem` kvFunctionsWithOptions
    then [("limit", "Maybe Int"), ("offset", "Maybe Int")]
    else []

generateQueryReturnType :: StorageRead -> String -> String -> Q TH.Type
generateQueryReturnType storageRead kvFunction tableNameHaskell = do
  let domainTypeModulePrefix = storageRead.domainTypeModulePrefix <> "."
  let dType = cT $ domainTypeModulePrefix ++ tableNameHaskell ++ "." ++ tableNameHaskell
  if kvFunction `elem` ["findOneWithKV", "findOneWithKVScheduler", "findOneWithDb"]
    then cT "Maybe" ~~ dType
    else
      if kvFunction `elem` (["findAllWithKV", "findAllWithKVScheduler", "findAllWithDb", "findAllWithKVAndConditionalDB"] <> kvFunctionsWithOptions)
        then TH.listT ~~ dType
        else
          if kvFunction == "atLeastOneExist"
            then cT "Bool"
            else _UnitType

-- getWhereClauseFieldNamesAndTypes :: WhereClause -> [(String, String)]
-- getWhereClauseFieldNamesAndTypes EmptyWhere = []
-- getWhereClauseFieldNamesAndTypes (Leaf (field, _type, op)) = if op == Just In then [(field, "[" <> _type <> "]")] else [(field, _type)]
-- getWhereClauseFieldNamesAndTypes (Query (_, clauses)) = concatMap getWhereClauseFieldNamesAndTypes clauses

getWhereClauseQueryParam :: WhereClause -> [QueryParam]
getWhereClauseQueryParam EmptyWhere = []
getWhereClauseQueryParam (Leaf (qp, tp)) = [whereClauseQueryParamModifier qp tp]
getWhereClauseQueryParam (Query (_, clauses)) = concatMap getWhereClauseQueryParam clauses

whereClauseQueryParamModifier :: QueryParam -> Maybe Operator -> QueryParam
whereClauseQueryParamModifier qp tp = if tp == Just In || tp == Just (Not In) then qp {qpType = "[" <> qp.qpType <> "]", qpExtParam = qp.qpExtParam <&> makePrmArray} else qp

makePrmArray :: Param -> Param
makePrmArray (Variable n t) = Variable n ("[" <> t <> "]")
makePrmArray c@(Constant _ _) = c

getFnParamNameAndType :: QueryParam -> [(String, String)]
getFnParamNameAndType (QueryParam name tp Nothing _) = [(name, tp)]
getFnParamNameAndType (QueryParam _ _ (Just (Variable n t)) _) = [(n, t)]
getFnParamNameAndType (QueryParam _ _ (Just (Constant _ _)) _) = []

whereClauseUsesNow :: WhereClause -> Bool
whereClauseUsesNow = \case
  EmptyWhere -> False
  Leaf (qp, _) -> case qp.qpExtParam of
    Just (Constant val PImportedData) -> "_now" `elem` words (map (\c -> if c `elem` ("()[]," :: String) then ' ' else c) val)
    _ -> False
  Query (_, clauses) -> any whereClauseUsesNow clauses

generateBeamFunctionCall :: String -> Bool -> [Q TH.Exp] -> Writer TH.Stmt
generateBeamFunctionCall kvFunction bindsNow params = do
  when bindsNow $ do
    vP "_now" <-- vE "getCurrentTime"
  noBindSW $ TH.appendE $ vE kvFunction NE.:| params

generateQueryParams :: [FieldDef] -> [QueryParam] -> [Q TH.Exp]
generateQueryParams _ [] = []
generateQueryParams allFields params = pure @[] . TH.listEW $ forM_ params \(QueryParam field tp ext _isBeam) -> do
  case ext of
    Nothing -> do
      let fieldDef = fromMaybe (error "Param not found in data type") $ find (\f -> fieldName f == field) allFields
      if isFallbackEncryptedType (haskellType fieldDef)
        then writeFallbackSets field
        else forM_ (fieldDef.beamFields) \bField -> do
          if isJust fieldDef.relation
            then case fromJust fieldDef.relation of
              WithIdStrict _ _ -> TH.itemW $ cE "Se.Set" ~* vE ("Beam." <> bFieldName bField) ~* correctSetField Nothing field tp bField
              WithId _ _ -> TH.itemW $ cE "Se.Set" ~* vE ("Beam." <> bFieldName bField) ~* correctSetField Nothing field tp bField
              _ -> pure ()
            else TH.itemW $ cE "Se.Set" ~* vE ("Beam." <> bFieldName bField) ~* (if field == "updatedAt" then (if "Kernel.Prelude.Maybe " `isPrefixOf` (bFieldType bField) then vE "Just" ~* vE "_now" else vE "_now") else correctSetField Nothing field tp bField)
    Just prm -> do
      if _isBeam
        then TH.itemW $ cE "Se.Set" ~* vE ("Beam." <> field) ~* directPassParamToExpr prm
        else do
          let fieldDef = fromMaybe (error "Param not found in data type") $ find (\f -> fieldName f == field) allFields
          if isFallbackEncryptedType (haskellType fieldDef)
            then writeFallbackSets field
            else
              let getParamVal = case prm of
                    Variable n _ -> n
                    Constant n t -> if t == PString then "\"" <> n <> "\"" else n
               in forM_ (fieldDef.beamFields) \bField -> do
                    TH.itemW $ cE "Se.Set" ~* vE ("Beam." <> bFieldName bField) ~* (if field == "updatedAt" then (if "Kernel.Prelude.Maybe " `isPrefixOf` (bFieldType bField) then vE "Just" ~* vE "_now" else vE "_now") else correctSetField (Just getParamVal) field tp bField)

writeFallbackSets :: String -> Writer TH.Exp
writeFallbackSets field = do
  TH.itemW $ cE "Se.Set" ~* vE ("Beam." <> field <> "Encrypted") ~* vE (field <> "Encrypted")
  TH.itemW $ cE "Se.Set" ~* vE ("Beam." <> field <> "Hash") ~* vE (field <> "Hash")
  TH.itemW $ cE "Se.Set" ~* vE ("Beam." <> field) ~* vE (field <> "Plain")

queryWritesFallback :: TableDef -> QueryDef -> Bool
queryWritesFallback tableDef query =
  "update" `isPrefixOf` query.kvFunction
    && ( (query.takeFullObjectAsInput && not (null tableDef.encryptExisting))
           || any (\param -> param.qpName `elem` tableDef.encryptExisting) query.params
       )

-- | Find by an encrypted domain field hashes the plaintext.
-- EncryptedHashedField matches the hash column. encryptExisting also matches leftover.
querySearchesHashed :: TableDef -> QueryDef -> Bool
querySearchesHashed tableDef query =
  any (isHashedSearchLeaf tableDef.fields) (whereLeaves query.whereClause)

whereLeaves :: WhereClause -> [(QueryParam, Maybe Operator)]
whereLeaves EmptyWhere = []
whereLeaves (Leaf leaf) = [leaf]
whereLeaves (Query (_, clauses)) = concatMap whereLeaves clauses

isHashedSearchLeaf :: [FieldDef] -> (QueryParam, Maybe Operator) -> Bool
isHashedSearchLeaf allFields (qp, op) =
  fromMaybe Eq op == Eq && isHashedSearchParam allFields qp

isHashedSearchParam :: [FieldDef] -> QueryParam -> Bool
isHashedSearchParam allFields qp =
  not qp.qpIsBeam
    && maybe False (isHashedSearchType . haskellType) (find (\field -> fieldName field == qp.qpName) allFields)

isHashedSearchType :: String -> Bool
isHashedSearchType haskellType =
  isFallbackEncryptedType haskellType || isEncryptedHashedYamlType haskellType

hashSearchParams :: [FieldDef] -> QueryDef -> Writer TH.Stmt
hashSearchParams allFields query =
  forM_ (nub $ map fst $ filter (isHashedSearchLeaf allFields) (whereLeaves query.whereClause)) $ \qp -> do
    let src = case qp.qpExtParam of
          Just (Variable n _) -> n
          _ -> qp.qpName
    vP (src <> "Hash") <-- (vE "getDbHash" ~* vE src)

fallbackDualSearchExp :: String -> String -> Q TH.Exp
fallbackDualSearchExp field searchName =
  cE "Se.Or"
    ~* TH.listE
      [ cE "Se.Is" ~* vE ("Beam." <> field <> "Hash") ~$ operator Eq ~* (vE "Kernel.Prelude.Just" ~* vE (searchName <> "Hash")),
        cE "Se.Is" ~* vE ("Beam." <> field) ~$ operator Eq ~* (vE "Kernel.Prelude.Just" ~* vE searchName)
      ]

-- | A migrated field stores hash as 'DbHash', or 'Maybe DbHash' when the domain field is 'Maybe'.
encryptedHashSearchExp :: FieldDef -> String -> Q TH.Exp
encryptedHashSearchExp fieldDef searchName =
  let hashed = vE (searchName <> "Hash")
      eqVal =
        if isMaybeType (haskellType fieldDef)
          then vE "Kernel.Prelude.Just" ~* hashed
          else hashed
   in cE "Se.Is" ~* vE ("Beam." <> fieldName fieldDef <> "Hash") ~$ operator Eq ~* eqVal

forceEncryptFallbackParams :: [FieldDef] -> QueryDef -> Writer TH.Stmt
forceEncryptFallbackParams allFields query =
  when ("update" `isPrefixOf` query.kvFunction) $
    forM_ query.params $ \qp ->
      unless qp.qpIsBeam $
        whenJust (find (\field -> fieldName field == qp.qpName && isFallbackEncryptedType (haskellType field)) allFields) $ \field -> do
          let src = case qp.qpExtParam of
                Just (Variable n _) -> n
                _ -> qp.qpName
          -- Update queries must call forceEncryptToTType / forceEncryptToTTypeMb.
          TH.tupP
            [ vP (qp.qpName <> "Encrypted"),
              vP (qp.qpName <> "Hash"),
              vP (qp.qpName <> "Plain")
            ]
            <-- (vE (forceEncryptToTTypeFn field) ~* vE src)

fallbackTupleLet :: String -> String -> String -> Writer TH.Stmt
fallbackTupleLet field haskellType valueName =
  letTupStmt
    [field <> "Encrypted", field <> "Hash", field <> "Plain"]
    (vE (toTTypeFn haskellType) ~* vE valueName)

fallbackBeamVar :: String -> String -> String
fallbackBeamVar field beamName
  | beamName == field <> "Encrypted" = field <> "Encrypted"
  | beamName == field <> "Hash" = field <> "Hash"
  | otherwise = field <> "Plain"

-- Create queries must call forceEncrypt. A Maybe field uses mapM.
forceEncryptCreateStmt :: FieldDef -> Writer TH.Stmt
forceEncryptCreateStmt field =
  vP (fieldName field) <-- (forceEncryptCreateExp field ~* vE ("tbl" #. fieldName field))

forceEncryptCreateExp :: FieldDef -> Q TH.Exp
forceEncryptCreateExp field =
  if isMaybeType (haskellType field)
    then vE "mapM" ~* vE (fallbackHelper (haskellType field) "forceEncrypt")
    else vE (fallbackHelper (haskellType field) "forceEncrypt")

forceEncryptToTTypeFn :: FieldDef -> String
forceEncryptToTTypeFn field =
  fallbackHelper (haskellType field) $
    if isMaybeType (haskellType field)
      then "forceEncryptToTTypeMb"
      else "forceEncryptToTType"

toTTypeFn :: String -> String
toTTypeFn haskellType =
  fallbackHelper haskellType $
    if isMaybeType haskellType
      then "toTTypeMbEncryptedHashedWithFallback"
      else "toTTypeEncryptedHashedWithFallback"

withIdToTTypeTransformerArg :: TransformerFunction -> BeamField -> String -> Q TH.Exp
withIdToTTypeTransformerArg tf beamField field
  | null (bfieldExtractor beamField) = vE (tfName tf) ~* vE field
  | otherwise =
    vE (tfName tf) ~* toTTypeExtractorTH (makeExtractorFunctionTH $ bfieldExtractor beamField) field

correctSetField :: Maybe String -> String -> String -> BeamField -> Q TH.Exp
correctSetField optionalFieldName field' tp beamField
  | isJust (bToTType beamField) =
    let tf = fromJust (bToTType beamField)
     in TH.ParensE
          <$> if tfType tf == MonadicT
            then vE $ maybe (bFieldName beamField <> "'") (\optName -> optName <> "_" <> bFieldName beamField <> "'") optionalFieldName
            else
              if (tfIsEmbeddedArgs tf)
                then vE (tfName tf)
                else withIdToTTypeTransformerArg tf beamField field
  | "Kernel.Types.Id.Id " `isInfixOf` tp && not ("Kernel.Types.Id.Id " `isPrefixOf` tp) = _getId ~<$> vE field
  | "Kernel.Types.Id.ShortId " `isInfixOf` tp && not ("Kernel.Types.Id.ShortId " `isPrefixOf` tp) = _getShortId ~<$> vE field
  | "Kernel.Types.Id.Id " `isPrefixOf` tp = _getId ~* vE field
  | "Kernel.Types.Id.ShortId " `isPrefixOf` tp = _getShortId ~* vE field
  | field == "updatedAt" && isNothing (bToTType beamField) = if "Kernel.Prelude.Maybe " `isPrefixOf` tp then vE "Just" ~* vE "_now" else vE "_now"
  | otherwise = toTTypeExtractorTH (makeExtractorFunctionTH $ bfieldExtractor beamField) field
  where
    field = fromMaybe field' optionalFieldName

correctEqField :: Maybe String -> String -> String -> BeamField -> Q TH.Exp
correctEqField optionalFieldName field' tp beamField
  | isJust (bToTType beamField) =
    let tf = fromJust (bToTType beamField)
     in TH.ParensE
          <$> if tfType tf == MonadicT
            then vE $ maybe (bFieldName beamField <> "'") (\optName -> optName <> "_" <> bFieldName beamField <> "'") optionalFieldName
            else
              if tfIsEmbeddedArgs tf
                then vE (tfName tf)
                else withIdToTTypeTransformerArg tf beamField field
  | "Kernel.Types.Id.Id " `isInfixOf` tp && not ("Kernel.Types.Id.Id " `isPrefixOf` tp) = _getId ~<$> vE field
  | "Kernel.Types.Id.ShortId " `isInfixOf` tp && not ("Kernel.Types.Id.ShortId " `isPrefixOf` tp) = _getShortId ~<$> vE field
  | "Kernel.Types.Id.Id " `isPrefixOf` tp = _getId ~* vE field
  | "Kernel.Types.Id.ShortId " `isPrefixOf` tp = _getShortId ~* vE field
  | otherwise = toTTypeExtractorTH (makeExtractorFunctionTH $ bfieldExtractor beamField) field
  where
    field = fromMaybe field' optionalFieldName

-- Function to process each clause
generateClause :: [FieldDef] -> Bool -> WhereClause -> [Q TH.Exp]
generateClause _ _ EmptyWhere = []
generateClause allFields isFullObjInp (Leaf (qp', op)) =
  let qp = whereClauseQueryParamModifier qp' op
      field = qp.qpName
      tp = qp.qpType
      ext = qp.qpExtParam
      isBeam = qp.qpIsBeam
      searchName = case ext of
        Just (Variable n _) -> n
        _ -> field
      mbField = find (\f -> fieldName f == field) allFields
      isEqSearch = not isBeam && fromMaybe Eq op == Eq
      isFallbackSearch =
        isEqSearch && maybe False (isFallbackEncryptedType . haskellType) mbField
      isEncryptedHashSearch =
        isEqSearch && maybe False (isEncryptedHashedYamlType . haskellType) mbField
   in if isFallbackSearch
        then [fallbackDualSearchExp field searchName]
        else
          if isEncryptedHashSearch
            then [encryptedHashSearchExp (fromMaybe (error $ "Param not found in data type " <> field) mbField) searchName]
            else case ext of
              Nothing -> do
                let fieldDef = fromMaybe (error $ "Param not found in data type " <> field) $ find (\f -> fieldName f == field) allFields
                beamFields fieldDef <&> \bfield ->
                  cE "Se.Is"
                    ~* vE ("Beam." <> bFieldName bfield)
                    ~$ operator (fromMaybe Eq op)
                    ~* (if isFullObjInp then correctSetField Nothing field tp bfield else correctEqField Nothing field tp bfield)
              Just prm ->
                if isBeam
                  then
                    [ cE "Se.Is"
                        ~* vE ("Beam." <> field)
                        ~$ operator (fromMaybe Eq op)
                        ~* directPassParamToExpr prm
                    ]
                  else
                    let fieldDef = fromMaybe (error $ "Param not found in data type " <> field) $ find (\f -> fieldName f == field) allFields
                        getParamVal = case prm of
                          Variable n _ -> n
                          Constant n t -> if t == PString then "\"" <> n <> "\"" else n
                     in beamFields fieldDef <&> \bfield ->
                          cE "Se.Is"
                            ~* vE ("Beam." <> bFieldName bfield)
                            ~$ operator (fromMaybe Eq op)
                            ~* (if isFullObjInp then correctSetField (Just getParamVal) field tp bfield else correctEqField (Just getParamVal) field tp bfield)
generateClause allFields isFullObjInp (Query (op, clauses)) = do
  let expList = concat (generateClause allFields isFullObjInp <$> clauses) -- is it correct concat?
  if op `elem` comparisonOperator
    then expList
    else [operator op ~* TH.listE expList]

generateToTTypeFuncs :: Writer CodeUnit
generateToTTypeFuncs = do
  def <- ask
  forM_ (fields def) \field -> do
    forM_ (beamFields field) $ \bfield ->
      whenJust (bToTType bfield) $ \tf ->
        if '.' `elem` tfName tf || tfIsEmbeddedArgs tf
          then pure ()
          else case tfType tf of
            PureT -> do
              TH.decsW $ do
                TH.sigDW (TH.mkName $ tfName tf) $ do
                  TH.forallT [] [] $ cT (hFieldType bfield) --> cT (bFieldType bfield)
                TH.funDW (TH.mkName $ tfName tf) $ do
                  TH.clauseW [] $ TH.normalB $ vE "error" ~* strE "TODO"
            MonadicT -> do
              TH.decsW $ do
                TH.sigDW (TH.mkName $ tfName tf) $ do
                  TH.forallT [] [_MonadFlow] $ cT (hFieldType bfield) --> vT "m" ~~ cT ("(" ++ bFieldType bfield ++ ")")
                TH.funDW (TH.mkName $ tfName tf) $ do
                  TH.clauseW [] $ TH.normalB $ vE "error" ~* strE "TODO"

generateFromTypeFuncs :: Writer CodeUnit
generateFromTypeFuncs = do
  def <- ask
  forM_ (fields def) $ \field -> do
    let (params, types) = first (map ("_" ++)) $ unzip $ map (\bfield -> (bFieldName bfield, bFieldType bfield)) (beamFields field)
        funcType = TH.appendInfixT "->" . NE.fromList $ cT <$> (types <> [haskellType field])
        funcTypeM = TH.forallT [] [_MonadFlow] $ TH.appendInfixT "->" . NE.fromList $ ((cT <$> types) <> [vT "m" ~~ cT ("(" ++ haskellType field ++ ")")])
    whenJust (fromTType field) $ \tf ->
      if '.' `elem` tfName tf || tfIsEmbeddedArgs tf
        then pure ()
        else case tfType tf of
          PureT -> TH.decsW $ do
            TH.sigDW (TH.mkName $ tfName tf) funcType
            TH.funDW (TH.mkName $ tfName tf) $ do
              TH.clauseW (vP <$> params) $ TH.normalB $ vE "error" ~* strE "TODO"
          MonadicT -> TH.decsW $ do
            TH.sigDW (TH.mkName $ tfName tf) funcTypeM
            TH.funDW (TH.mkName $ tfName tf) $ do
              TH.clauseW (vP <$> params) $ TH.normalB $ vE "error" ~* strE "TODO"

operator :: Operator -> Q TH.Exp
operator = \case
  Not (op) -> cE "Se.Not" ~. operator op
  op@_ -> (cE . ("Se." <>) . show) op

defaultQueryDefs :: TableDef -> [QueryDef]
defaultQueryDefs tableDef =
  [ QueryDef "findByPrimaryKey" "findOneWithKV" [] findByPrimaryKeyWhereClause (Just defaultOrderBy) False tableDef.defaultQueryTypeConstraint,
    QueryDef "updateByPrimaryKey" "updateWithKV" (getAllFieldNamesWithTypesExcludingPks (primaryKey tableDef) (fields tableDef)) findByPrimaryKeyWhereClause (Just defaultOrderBy) True tableDef.defaultQueryTypeConstraint
  ]
  where
    getAllFieldNamesWithTypesExcludingPks :: [String] -> [FieldDef] -> [QueryParam]
    getAllFieldNamesWithTypesExcludingPks pks fieldDefs = map (\fieldDef -> (QueryParam (fieldName fieldDef) (encryptedQueryParamType $ haskellType fieldDef) Nothing False)) $ filter (\fieldDef -> fieldName fieldDef `notElem` (pks ++ ["createdAt"])) fieldDefs

    getAllPrimaryKeyWithTypes :: [String] -> [FieldDef] -> [(QueryParam, Maybe Operator)]
    getAllPrimaryKeyWithTypes pks fieldDefs = map (\fieldDef -> (QueryParam {qpName = fieldName fieldDef, qpType = encryptedQueryParamType $ haskellType fieldDef, qpExtParam = Nothing, qpIsBeam = False}, Nothing)) $ filter (\fieldDef -> fieldName fieldDef `elem` pks) fieldDefs

    primaryKeysAndTypes :: [(QueryParam, Maybe Operator)]
    primaryKeysAndTypes = getAllPrimaryKeyWithTypes (primaryKey tableDef) (fields tableDef)

    findByPrimaryKeyWhereClause :: WhereClause
    findByPrimaryKeyWhereClause = Query (And, Leaf <$> primaryKeysAndTypes)

makeExtractorFunctionTH :: [String] -> Maybe (Q TH.Exp)
makeExtractorFunctionTH funcs = case vE <$> funcs of
  [] -> Nothing
  v : vs -> Just $ TH.appendInfixE (vE ".") $ v NE.:| vs

makeExtractorFunction :: [String] -> Maybe String
makeExtractorFunction funcs =
  if null funcs then Nothing else Just $ if length funcs > 1 then "( " ++ extractor ++ " )" else extractor
  where
    extractor = intercalate " . " funcs

isWithIdRelation :: FieldRelation -> Bool
isWithIdRelation = \case
  WithId _ _ -> True
  WithIdStrict _ _ -> True
  _ -> False

isHasSchemaNameRequired :: TableDef -> Bool
isHasSchemaNameRequired _def =
  any
    ( \case
        MakeTableInstancesGenericSchema -> True
        Custom nm _ _ -> "mkTableInstancesGenericSchema" `isInfixOf` nm
        _ -> False
    )
    (beamTableInstance _def)

directPassParamToExpr :: Param -> Q TH.Exp
directPassParamToExpr = \case
  Constant vl tp
    | tp == PString -> strE vl
    | tp == PInt -> vE vl
    | tp == PBool -> vE vl
    | tp == PDouble -> vE vl
    | tp == PImportedData -> vE vl
    | otherwise -> vE vl
  Variable vl _ -> vE vl
