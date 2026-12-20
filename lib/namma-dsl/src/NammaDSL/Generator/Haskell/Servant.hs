module NammaDSL.Generator.Haskell.Servant (handlerFunctionText, generateServantAPI, handlerSignature, apiTTToText, appServerCustomHandlerModulePrefix) where

import Control.Lens ((^.))
import Control.Monad (forM_, unless, when)
import Control.Monad.Reader (ask)
import Data.List (find, intercalate, nub, stripPrefix)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromMaybe, isJust, maybeToList)
import Data.String.Builder (literal)
import Data.Text (Text)
import qualified Data.Text as T
import NammaDSL.Config (ApiKind (..), DefaultImports (..), GenerationType (SERVANT_API))
import NammaDSL.DSL.Syntax.API
import NammaDSL.Generator.Haskell.Common hiding (generateParamsExp)
import NammaDSL.GeneratorCore
import NammaDSL.Lib hiding (Q, Writer)
import qualified NammaDSL.Lib.TH as TH
import qualified NammaDSL.Lib.Types as TH
import NammaDSL.Utils
import Prelude

type Writer w = TH.Writer Apis w

type Q w = TH.Q Apis w

generateServantAPI :: DefaultImports -> ApiRead -> Apis -> Code
generateServantAPI (DefaultImports qualifiedImp simpleImp _packageImports _) apiRead input =
  generateCode generatorInput
  where
    generationType = SERVANT_API
    codeBody' = generateCodeBody (mkCodeBody apiRead) input <> cloudIdentifierRulesCode

    cloudIdentifierApis :: [(ApiTT, CloudIdentifier)]
    cloudIdentifierApis = [(apiT, ci) | apiT <- _apis input, Just ci <- [apiT ^. apiCloudIdentifier]]

    -- The routes of this module's webhooks that name the cloud they belong to, relative to
    -- where the module's API is mounted; the app lists them with its own routing table.
    cloudIdentifierRulesCode :: Code
    cloudIdentifierRulesCode
      | null cloudIdentifierApis = mempty
      | otherwise =
        Code . literal . unlines $
          [ "",
            "webhookCloudRules :: [Utils.Common.CrossCloudProxy.WebhookCloudRule]",
            "webhookCloudRules ="
          ]
            <> zipWith renderRule ("  [ " : repeat "    , ") (map (uncurry mkRule) cloudIdentifierApis)
            <> ["  ]"]

    renderRule :: String -> String -> String
    renderRule lead rule = lead <> rule

    mkRule :: ApiTT -> CloudIdentifier -> String
    mkRule apiT ci =
      "Utils.Common.CrossCloudProxy.WebhookCloudRule {webhookPath = "
        <> show [pathPiece u | u <- apiT ^. urlParts, isPathPart u]
        <> ", webhookIdSource = "
        <> idSource (T.unpack (_cloudIdFrom ci)) (T.unpack (_cloudIdField ci))
        <> ", webhookResolve = "
        <> resolveOf (T.unpack (_cloudIdResolve ci))
        <> "}"

    isPathPart :: UrlParts -> Bool
    isPathPart = \case
      QueryParam {} -> False
      _ -> True

    pathPiece :: UrlParts -> Maybe String
    pathPiece = \case
      UnitPath t -> Just (T.unpack t)
      _ -> Nothing

    idSource :: String -> String -> String
    idSource from' field' = case from' of
      "body" -> "Utils.Common.CrossCloudProxy.FromBodyField " <> show (splitOn '.' field')
      "query" -> "Utils.Common.CrossCloudProxy.FromQueryParam " <> show field'
      "header" -> "Utils.Common.CrossCloudProxy.FromHeader " <> show field'
      _ -> "Utils.Common.CrossCloudProxy.FromPathSegment " <> field'

    resolveOf :: String -> String
    resolveOf resolve' = case stripPrefix "lookup:" resolve' of
      Just name -> "Utils.Common.CrossCloudProxy.LookupEntity " <> show name
      Nothing
        | resolve' == "taggedShortId" -> "Utils.Common.CrossCloudProxy.TaggedShortId"
        | otherwise -> "Utils.Common.CrossCloudProxy.TaggedId"

    splitOn :: Char -> String -> [String]
    splitOn sep str = case break (== sep) str of
      (piece, []) -> [piece]
      (piece, _ : rest) -> piece : splitOn sep rest
    servantApiModulePrefix = apiServantImportPrefix apiRead ++ "."
    domainHandlerModulePrefix = apiDomainHandlerImportPrefix apiRead ++ "."
    packageOverride :: [String] -> [String]
    packageOverride = checkForPackageOverrides generationType (apiPackageMapping apiRead) (input ^. importPackageOverrides)

    generatorInput :: GeneratorInput
    generatorInput =
      GeneratorInput
        { _ghcOptions = ["-Wno-orphans", "-Wno-unused-imports"],
          _extensions = [],
          _moduleNm = servantApiModulePrefix <> T.unpack (_moduleName input),
          _moduleExports = allModuleExports,
          _simpleImports = packageOverride allSimpleImports,
          -- For app-server dashboard modules, keep all qualified imports instead of
          -- pruning: the usage scan drops imports that are only referenced from the
          -- handler type signatures (Environment, Domain.Types.Merchant, ...), which
          -- breaks compilation. These modules set -Wno-unused-imports, so keeping a
          -- few extra imports is harmless.
          _qualifiedImports =
            packageOverride $
              if appServerDashboardAuth apiRead
                then allQualifiedImports
                else removeUnusedQualifiedImports codeBody' allQualifiedImports,
          _packageImports,
          _codeBody = codeBody'
        }

    allQualifiedImports :: [String]
    allQualifiedImports =
      [ domainHandlerModulePrefix
          <> T.unpack (_moduleName input)
      ]
        <> customHandlerImport
        <> nub (qualifiedImp <> figureOutImports allHandlersSignatures <> apiTypesImport)
        <> ["Domain.Types.MerchantOperatingCity" | ifProviderPlatform]
        -- app-server dashboard handler signatures always reference these (the
        -- merchant/city captures, the FlowHandler env, optional params), but they
        -- are added at signature-emission time rather than appearing in the raw
        -- handler signature that figureOutImports scans -- so sparse modules (few
        -- endpoints) would otherwise miss them. Force them; -Wno-unused-imports
        -- keeps this harmless for modules that happen not to need one.
        <> (if appServerDashboardAuth apiRead then ["Environment", "Domain.Types.Merchant", "Kernel.Types.Beckn.Context", "Kernel.Prelude", "Kernel.Types.Id"] else [])
        <> multipartImports
        <> actorInfoImports
        <> ownershipCheckImports
        <> ["Utils.Common.CrossCloudProxy" | not (null cloudIdentifierApis)]

    -- Only a module with an @ownershipcheck: false@ endpoint carries the marker in
    -- its API type, so only such a module imports it.
    ownershipCheckImports :: [String]
    ownershipCheckImports = ["Tools.NoOwnershipCheck" | any (not . (^. apiOwnershipCheck)) (_apis input)]

    actorInfoImports :: [String]
    actorInfoImports =
      if any (hasActorInfo (apiReadKind apiRead) (appServerDashboardAuth apiRead)) (_apis input)
        then ["Tools.ActorInfo", "Kernel.Types.Id", "Control.Lens"]
        else []

    allHandlersSignatures :: [String]
    allHandlersSignatures = case apiReadKind apiRead of
      UI -> T.unpack <$> concatMap handlerSignature (_apis input)
      -- Both shapes: an application-server handler may use the public signature
      -- (see appServerUsesPublicApi), whose types the Helper need not mention.
      -- Unused qualified imports are pruned afterwards.
      DASHBOARD -> T.unpack <$> concatMap (\apiT -> handlerSignature apiT <> handlerSignatureHelper apiT) (_apis input)

    customHandlerImport :: [String]
    customHandlerImport =
      [ appServerCustomHandlerModulePrefix apiRead <> "." <> T.unpack (_moduleName input)
        | appServerDashboardAuth apiRead,
          any (^. apiAppServerCustomHandler) (_apis input)
      ]

    allSimpleImports :: [String]
    allSimpleImports =
      ["Storage.Beam.SystemConfigs ()" | ifNotDashboard]
        <> ["Tools.Auth.Webhook" | ifSafetyDashboard]
        <> ["Tools.Auth.DashboardUserAuth" | appServerDashboardAuth apiRead]
        -- app-server dashboard handler modules always need these (servant
        -- operators, the Flow handler wrappers, FlowHandler env); force them so a
        -- stale/older-generated module does not lose them on regeneration.
        -- A spec import of the same module, including one with `hiding`, already
        -- counts: forcing the bare name would undo that clause.
        <> ( if appServerDashboardAuth apiRead
               then filter (not . moduleAlreadyImported simpleImp) ["Servant", "EulerHS.Prelude", "Kernel.Utils.Common", "Tools.Auth"]
               else []
           )
        <> simpleImp

    -- The module name is the first word, so "EulerHS.Prelude hiding (sortBy)"
    -- is the same module as "EulerHS.Prelude".
    moduleAlreadyImported :: [String] -> String -> Bool
    moduleAlreadyImported present forced = importModule forced `elem` map importModule present

    importModule :: String -> String
    importModule = takeWhile (/= ' ')

    apiTypesImport :: [String]
    apiTypesImport = [apiTypesImportPrefix apiRead #. T.unpack (_moduleName input) | apiReadKind apiRead == DASHBOARD] -- we need API type for reexport
    ifNotDashboard :: Bool
    ifNotDashboard =
      any
        ( \authType' -> do
            case authType' of
              Just (DashboardAuth _) -> False
              Just (SafetyWebhookAuth _) -> False
              Just (ApiAuth {}) -> False
              Just (ApiAuthV2 {}) -> False
              Just (ApiAuthV3 {}) -> False
              Just NoAuth | apiReadKind apiRead == DASHBOARD -> False
              _ -> True
        )
        (map _authType $ _apis input)

    ifSafetyDashboard :: Bool
    ifSafetyDashboard =
      any
        ( \authType' -> do
            case authType' of
              Just (SafetyWebhookAuth _) -> True
              _ -> False
        )
        (map _authType $ _apis input)

    ifProviderPlatform :: Bool
    ifProviderPlatform =
      any
        ( \authType' -> do
            case authType' of
              Just (TokenAuth PROVIDER_TYPE) -> True
              _ -> False
        )
        (map _authType $ _apis input)

    allModuleExports = do
      let moduleName' = _moduleName input
      let apiTypeName
            | apiReadKind apiRead == UI || appServerDashboardAuth apiRead = "API"
            | otherwise = apiTypesImportPrefix apiRead #. T.unpack moduleName' #. "API"
      Just ([apiTypeName, "handler"] <> ["webhookCloudRules" | not (null cloudIdentifierApis)])

    multipartImports :: [String]
    multipartImports = do
      if apiReadKind apiRead == UI && any (isJust . (^. apiMultipartType)) (input ^. apis)
        then ["Kernel.ServantMultipart"]
        else []

mkCodeBody :: ApiRead -> ApisM ()
mkCodeBody apiRead = do
  input <- ask
  tellM . fromMaybe mempty $
    interpreter input $ do
      when (apiReadKind apiRead == UI) $
        generateAPIType SERVANT_API apiRead
      when (appServerDashboardAuth apiRead) $
        generateAPITypeAppServer (appServerUsesPublicApi apiRead) SERVANT_API apiRead
      when (appServerDashboardAuth apiRead) $
        forM_ (_apis input) $ generateAppServerApiType apiRead
      generateAPIHandler apiRead

-- | Does this spec folder have the application server authorize its dashboard
-- routes? Only meaningful for DASHBOARD-kind APIs.
appServerDashboardAuth :: ApiRead -> Bool
appServerDashboardAuth = apiAppServerDashboardAuth

appServerUsesPublicApi :: ApiRead -> ApiTT -> Bool
appServerUsesPublicApi apiRead apiT
  | not (appServerDashboardAuth apiRead) = False
  | apiT ^. apiAppServerCustomHandler = True
  | Nothing <- apiT ^. apiHelperApi = False
  | null unsafeUnits = True
  | otherwise =
    error $
      "Cannot generate a safe application server handler for "
        <> T.unpack (handlerFunctionText apiT)
        <> ": its helperApi differs from the public API in "
        <> intercalate ", " unsafeUnits
        <> ", which the generated handler cannot fill from the verified operator's session."
        <> " Serving the helperApi would let the client set these values."
        <> " Add `appServerHandler: custom` and a hand-written handler under "
        <> appServerCustomHandlerModulePrefix apiRead
        <> "."
  where
    publicUnits = mkApiSignatureUnits apiT
    helperUnits = mkApiSignatureUnitsHelper apiT
    describe u = unitName u <> " :: " <> T.unpack (signatureTypeText u)
    unsafeUnits =
      [ describe u
        | u <- helperUnits,
          case find ((== unitName u) . unitName) publicUnits of
            Just pu -> signatureTypeText pu /= signatureTypeText u
            Nothing -> not (apiHasOperatorArg apiT && isJust (sessionDerivedParam u))
      ]
        <> [ describe pu <> " (public only)"
             | pu <- publicUnits,
               unitName pu `notElem` (unitName <$> helperUnits)
           ]

-- | Module prefix of the hand-written functions behind @appServerHandler: custom@
-- endpoints: the DashboardAuth servant prefix with @API.Action.@ replaced by
-- @Domain.Action.@ (API.Action.DashboardAuth.Fleet -> Domain.Action.DashboardAuth.Fleet).
appServerCustomHandlerModulePrefix :: ApiRead -> String
appServerCustomHandlerModulePrefix apiRead =
  maybe
    (error $ "Unexpected DashboardAuth servant module prefix: " <> prefix)
    ("Domain.Action." <>)
    (stripPrefix "API.Action." prefix)
  where
    prefix = apiServantImportPrefix apiRead

generateAppServerApiType :: ApiRead -> ApiTT -> Writer CodeUnit
generateAppServerApiType apiRead apiTT = do
  input <- ask
  let moduleName' = input ^. moduleName
      appServerApiName = (if appServerUsesPublicApi apiRead apiTT then mkApiName else mkApiNameHelper) apiTT
  tySynDW (TH.mkNameT appServerApiName) [] $ do
    TH.appendInfixT ":>" . NE.fromList $
      maybeToList (addAuthToApi apiRead SERVANT_API apiTT)
        <> [cT (apiTypesImportPrefix apiRead <> "." <> T.unpack moduleName' <> "." <> T.unpack appServerApiName)]

-- Argument names the generator adds around the spec parameters.
authArgName, merchantShortIdArgName, opCityArgName, dashboardUserArgName, reqArgName :: String
authArgName = "auth"
merchantShortIdArgName = "merchantShortId"
opCityArgName = "opCity"
dashboardUserArgName = "dashboardUser"
reqArgName = "req"

-- `handler` itself takes the merchant and city shared by every dashboard route.
handlerMerchantName, handlerCityName :: String
handlerMerchantName = "merchantId"
handlerCityName = "city"

-- Names bound by one generated endpoint, left to right.
data HandlerNames = HandlerNames
  { -- Whole handler pattern: the fixed prefix, then the spec parameters.
    boundArgNames :: [String],
    -- Spec parameters only. The prefix and the response are not here.
    specArgNames :: [String],
    -- Binding the actorInfo wrapper reads. Two values: "auth" or "dashboardUser".
    actorArgName :: String
  }

mkHandlerNames :: ApiKind -> Bool -> Bool -> Bool -> ApiTT -> HandlerNames
mkHandlerNames kind isAuth hasOperator usePublic apiT =
  HandlerNames
    { boundArgNames = fixedArgNames ++ specArgNames,
      specArgNames,
      actorArgName
    }
  where
    units = case kind of
      UI -> mkApiSignatureUnits apiT
      DASHBOARD -> if usePublic then mkApiSignatureUnits apiT else mkApiSignatureUnitsHelper apiT
    specArgNames = unitName <$> init units
    fixedArgNames = case kind of
      UI -> [authArgName | isAuth]
      DASHBOARD -> merchantShortIdArgName : opCityArgName : [dashboardUserArgName | hasOperator]
    actorArgName = case kind of
      UI -> authArgName
      DASHBOARD -> dashboardUserArgName

generateAPIHandler :: ApiRead -> Writer CodeUnit
generateAPIHandler apiRead = do
  input <- ask
  let allApis = _apis input
      moduleName' = _moduleName input

  TH.decsW $ do
    sigDW "handler" $ mkSign moduleName'
    funDW "handler" $
      TH.clauseW mkPat $
        TH.normalB $
          appendInfixE (vE ":<|>") (NE.fromList $ mkExp <$> allApis)
  forM_ allApis $ handlerFunctionDef moduleName'
  where
    domainHandlerModulePrefix = apiDomainHandlerImportPrefix apiRead ++ "."

    mkSign moduleName' = do
      let apiTypeName
            | apiReadKind apiRead == UI || appServerDashboardAuth apiRead = "API"
            | otherwise = apiTypesImportPrefix apiRead #. T.unpack moduleName' #. "API"
      let defSignature = cT "Environment.FlowServer" ~~ cT apiTypeName
      case apiReadKind apiRead of
        UI -> defSignature
        DASHBOARD -> _ShortId ~~ _Merchant --> cT "Kernel.Types.Beckn.Context.City" --> defSignature
    mkPat = case apiReadKind apiRead of
      UI -> []
      DASHBOARD -> [vP handlerMerchantName, vP handlerCityName]
    mkExp api = do
      let defExp = vE (T.unpack $ handlerFunctionText api)
      case apiReadKind apiRead of
        UI -> defExp
        DASHBOARD -> defExp ~* vE handlerMerchantName ~* vE handlerCityName

    isAuthPresent :: ApiTT -> Bool
    isAuthPresent apiT = case _authType apiT of
      Just NoAuth -> False
      _ -> True

    isDashboardAuth :: ApiTT -> Bool
    isDashboardAuth apiT = case _authType apiT of
      Just (DashboardAuth _) -> True
      Just (SafetyWebhookAuth _) -> True
      _ -> False

    isApiTokenAuth :: ApiTT -> Bool
    isApiTokenAuth apiT = case _authType apiT of
      Just ApiTokenAuth -> True
      _ -> False

    handlerFunctionDef :: Text -> ApiTT -> Writer CodeUnit
    handlerFunctionDef moduleName' apiT = do
      let functionName = handlerFunctionText apiT
          usePublic = appServerUsesPublicApi apiRead apiT
          -- Only Helper parameters missing from the public shape come from the
          -- session; with none, both shapes take the same arguments.
          useSessionArgs = usePublic && not (null (helperExtraUnits apiT))
          allTypes = signatureTypesTH $ case apiReadKind apiRead of
            UI -> mkApiSignatureUnits apiT
            -- Public shape when the Helper's extra captures come from the session.
            DASHBOARD -> if usePublic then mkApiSignatureUnits apiT else mkApiSignatureUnitsHelper apiT
          showType = init allTypes
          handlerTypes = apiAuthTypeMapperServant (apiAppServerDashboardAuth apiRead) SERVANT_API apiT <> showType <> [cT "Environment.FlowHandler" ~~ last allTypes]
      TH.decsW $ do
        TH.sigDW (TH.mkNameT functionName) $ do
          TH.forallT [] [] $
            TH.appendArrow $ NE.fromList handlerTypes
        TH.funDW (TH.mkNameT functionName) $ do
          -- The verified operator is an extra servant argument but is NOT passed
          -- on: the domain handlers are shared with the proxied tree and take
          -- merchant and city only. So the pattern binds it and the call skips it.
          let hasOperatorArg = appServerDashboardAuth apiRead && apiHasOperatorArg apiT
              isCustom = appServerDashboardAuth apiRead && apiT ^. apiAppServerCustomHandler
              -- Reads are not audited: provider-dashboard recorded mutations only.
              emitAudit = hasOperatorArg && _apiType apiT /= GET
          let paramsNumber = case apiReadKind apiRead of
                DASHBOARD -> length allTypes + (if hasOperatorArg then 2 else 1)
                UI | isAuthPresent apiT -> length allTypes
                UI -> length allTypes - 1
          let names = mkHandlerNames (apiReadKind apiRead) (isAuthPresent apiT) hasOperatorArg usePublic apiT
              argNames = boundArgNames names
              operatorArg = vE dashboardUserArgName
              merchantArg = vE merchantShortIdArgName
              cityArg = vE opCityArgName
          unless (length argNames == paramsNumber) $
            error $
              "Argument name count "
                <> show (length argNames)
                <> " does not match handler arity "
                <> show paramsNumber
                <> " for "
                <> T.unpack functionName
          let pats = vP <$> argNames
          let publicUnits = init (mkApiSignatureUnits apiT)
              publicArgFor u = vE (unitName u)
              -- A parameter the Helper adds that identifies the caller, taken
              -- from the verified operator. Optional query params are Maybe.
              sessionArgFor u =
                let fn = fromMaybe (error $ "No session value for " <> unitName u <> " in " <> T.unpack functionName) (sessionDerivedParam u)
                    value = vE fn ~* operatorArg
                 in case apiSignatureUnit u of
                      QueryParamUnit _ -> cE "Kernel.Prelude.Just" ~* value
                      _ -> value
              helperArgsExp =
                [ if unitName u `elem` (unitName <$> publicUnits)
                    then publicArgFor u
                    else sessionArgFor u
                  | u <- init (mkApiSignatureUnitsHelper apiT)
                ]
          let dashboardParamsExp
                | useSessionArgs = [merchantArg, cityArg] <> helperArgsExp
                | otherwise =
                  [ vE name
                    | name <- argNames,
                      not (hasOperatorArg && name == dashboardUserArgName)
                  ]
              wrapAuthTuple arg =
                vE "Control.Lens.over" ~* vE "Control.Lens._1" ~* cE "Kernel.Prelude.Just" ~* arg
              uiCallArgs
                | isAuthPresent apiT && not (isApiTokenAuth apiT) && not (isDashboardAuth apiT) =
                  wrapAuthTuple (vE authArgName) : (vE <$> specArgNames names)
                | otherwise = vE <$> argNames
          let domainCallExp =
                applyActorInfoWrapper (apiReadKind apiRead) (appServerDashboardAuth apiRead) apiT (actorArgName names) $
                  TH.appendE $
                    vE (domainHandlerModulePrefix <> T.unpack moduleName' #. T.unpack functionName)
                      NE.:| ( if apiReadKind apiRead == DASHBOARD
                                then dashboardParamsExp
                                else uiCallArgs
                            )
              -- The hand-written handler takes exactly this handler's arguments,
              -- the verified operator included, and does the rest itself.
              customCallExp =
                applyActorInfoWrapper (apiReadKind apiRead) (appServerDashboardAuth apiRead) apiT (actorArgName names) $
                  TH.appendE $
                    vE (appServerCustomHandlerModulePrefix apiRead <> "." <> T.unpack moduleName' #. T.unpack functionName)
                      NE.:| (vE <$> argNames)
              -- The body is decoded by now, so the audit row can carry it.
              endpointId = either error (\(f, m, e) -> intercalate "/" [f, m, e]) (mkFullUserActionType apiRead apiT)
              serverNameCtor = "Tools.Auth.DashboardUserAuth." <> fromMaybe (error "serverName should be provided for dashboard api") (apiServerName apiRead)
              requestArgExp
                | apiT ^. apiAuditRequestBody && (isJust (apiT ^. apiReqType) || isJust (apiT ^. apiMultipartType)) =
                  cE "Kernel.Prelude.Just" ~* vE reqArgName
                | otherwise = TH.sigE (cE "Kernel.Prelude.Nothing") (cT "Kernel.Prelude.Maybe" ~~ cT "()")
              auditExp =
                vE "Tools.Auth.DashboardUserAuth.auditDashboardAction"
                  ~* cE serverNameCtor
                  ~* strE endpointId
                  ~* operatorArg
                  ~* requestArgExp
              callExp = if isCustom then customCallExp else domainCallExp
              -- Handler-entry merchant/city authorization: asserts the operator's access to the
              -- URL's merchant/city (the token no longer carries them), for GET and POST alike.
              enforceExp =
                vE "Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser"
                  ~* operatorArg
                  ~* merchantArg
                  ~* cityArg
              emitEnforce = hasOperatorArg
              bodyStmts = [enforceExp | emitEnforce] <> [auditExp | emitAudit] <> [callExp]
              bodyExp
                | emitEnforce || emitAudit = TH.doEW $ mapM_ TH.noBindSW bodyStmts
                | otherwise = callExp
          TH.clauseW pats $
            TH.normalB $
              generateWithFlowHandlerAPI (apiReadKind apiRead) (isDashboardAuth apiT) bodyExp

generateWithFlowHandlerAPI :: ApiKind -> Bool -> (Q TH.Exp -> Q TH.Exp)
generateWithFlowHandlerAPI UI True = (vE "withFlowHandlerAPI'" ~$)
generateWithFlowHandlerAPI UI False = (vE "withFlowHandlerAPI" ~$)
generateWithFlowHandlerAPI DASHBOARD _ = (vE "withDashboardFlowHandlerAPI" ~$)
