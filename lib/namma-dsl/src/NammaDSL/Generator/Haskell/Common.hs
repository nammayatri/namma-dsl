{-# OPTIONS_GHC -Wwarn=x-partial #-}

module NammaDSL.Generator.Haskell.Common where

import Control.Applicative ((<|>))
import Control.Lens ((^.))
import Control.Monad.Reader (ask)
import qualified Data.Char as Char
import Data.Functor ((<&>))
import Data.List.Extra (find, intercalate, nub, snoc, stripPrefix)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as M
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe, maybeToList)
import Data.String (IsString)
import Data.Text (Text)
import qualified Data.Text as T
import NammaDSL.Config (ApiKind (..), GenerationType (..))
import NammaDSL.DSL.Syntax.API
import NammaDSL.DSL.Syntax.Common
import NammaDSL.Lib
import qualified NammaDSL.Lib.TH as TH
import qualified NammaDSL.Lib.Types as TH
import NammaDSL.Utils
import Text.Casing (camel, quietSnake)
import Prelude

_Maybe :: TH.Q r TH.Type
_Maybe = cT "Kernel.Prelude.Maybe"

_Id :: TH.Q r TH.Type
_Id = cT "Kernel.Types.Id.Id"

_ShortId :: TH.Q r TH.Type
_ShortId = cT "Kernel.Types.Id.ShortId"

_Person :: TH.Q r TH.Type
_Person = cT "Domain.Types.Person.Person"

_Merchant :: TH.Q r TH.Type
_Merchant = cT "Domain.Types.Merchant.Merchant"

-- TODO: These should n't be hardcoded ..
_MerchantOperatingCity :: TH.Q r TH.Type
_MerchantOperatingCity = cT "Domain.Types.MerchantOperatingCity.MerchantOperatingCity"

apiAuthTypeMapperDomainHandler :: ApiTT -> [TH.Q r TH.Type]
apiAuthTypeMapperDomainHandler apiT = case _authType apiT of
  Just (DashboardAuth _) -> pure $ cT "TokenInfo"
  Just ApiTokenAuth -> pure $ cT "Verified"
  Just ApiAuth {} -> error "ApiAuth is deprecated, use ApiAuthV2"
  Just ApiAuthV2 {} -> [_ShortId ~~ _Merchant, cT "Kernel.Types.Beckn.Context.City"]
  Just ApiAuthV3 {} -> [_ShortId ~~ _Merchant, cT "Kernel.Types.Beckn.Context.City"]
  Just NoAuth -> case apiT ^. apiTypeKind of
    DASHBOARD -> [_ShortId ~~ _Merchant, cT "Kernel.Types.Beckn.Context.City"]
    UI -> []
  Just (SafetyWebhookAuth _) -> pure $ cT "AuthToken"
  Just (TokenAuth tp) -> case tp of
    RIDER_TYPE -> pure $ tupleT 2 ~~ (_Maybe ~~ (_Id ~~ _Person)) ~~ (_Id ~~ _Merchant)
    PROVIDER_TYPE -> pure $ tupleT 3 ~~ (_Maybe ~~ (_Id ~~ _Person)) ~~ (_Id ~~ _Merchant) ~~ (_Id ~~ _MerchantOperatingCity)
  _ -> pure $ tupleT 2 ~~ (_Maybe ~~ (_Id ~~ _Person)) ~~ (_Id ~~ _Merchant)

apiAuthTypeMapperServant :: Bool -> GenerationType -> ApiTT -> [TH.Q r TH.Type]
apiAuthTypeMapperServant appServerAuth generationType apiT = case _authType apiT of
  Just (DashboardAuth _) -> pure $ cT "TokenInfo"
  Just ApiTokenAuth -> pure $ cT "Verified"
  Just ApiAuth {} -> error "ApiAuth is deprecated, use ApiAuthV2"
  Just ApiAuthV2 {} -> dashboardAuthServantArgs appServerAuth generationType apiT
  Just ApiAuthV3 {} -> dashboardAuthServantArgs appServerAuth generationType apiT
  Just (SafetyWebhookAuth _) -> pure $ cT "AuthToken"
  Just NoAuth -> case apiT ^. apiTypeKind of
    DASHBOARD -> [_ShortId ~~ _Merchant, cT "Kernel.Types.Beckn.Context.City"]
    UI -> []
  Just (TokenAuth tp) -> case tp of
    RIDER_TYPE -> pure $ tupleT 2 ~~ (_Id ~~ _Person) ~~ (_Id ~~ _Merchant)
    PROVIDER_TYPE -> pure $ tupleT 3 ~~ (_Id ~~ _Person) ~~ (_Id ~~ _Merchant) ~~ (_Id ~~ _MerchantOperatingCity)
  _ -> pure $ tupleT 2 ~~ (_Id ~~ _Person) ~~ (_Id ~~ _Merchant)

getRecordType :: RecordType -> String
getRecordType = \case
  NewType -> "newtype"
  Data -> "data"
  Type -> "type"

checkForPackageOverrides :: forall a. (Importable a, Eq a, Ord a, Semigroup a, IsString a) => GenerationType -> [(GenerationType, a)] -> M.Map a a -> [a] -> [a]
-- An overridden import whose target package is one of THIS app's own packages
-- (i.e. it appears anywhere in packageMapping, not only under the exact
-- generatorType) is a home-package import and must be qualified "this" -- GHC
-- cannot load a home module under its real package name while that package is
-- being compiled. Only genuinely external packages keep their explicit name.
checkForPackageOverrides generatorType packageMapping packageOverrides = map (\x -> maybe x (\a -> "\"" <> (if lookup generatorType packageMapping == Just a || a `elem` map snd packageMapping then "this" else a) <> "\" " <> x) (M.lookup (getImportSignature x) packageOverrides))

generatePackageImport :: forall a. (Importable a, Eq a, Ord a, Semigroup a, IsString a) => GenerationType -> GenerationType -> [(GenerationType, a)] -> a
generatePackageImport currentGenerator importGenerator packageMapping = do
  let mbCurrentPackage = lookup currentGenerator packageMapping
  let mbImportPackage = lookup importGenerator packageMapping
  case mbImportPackage of
    Just importPackage | mbCurrentPackage /= mbImportPackage -> "\"" <> importPackage <> "\" "
    Just _ -> "\"this\" "
    Nothing -> ""

mkApiNameHelper :: ApiTT -> Text
mkApiNameHelper apiT = case apiT ^. apiHelperApi of
  Just helperApi -> mkApiName (helperApi ^. getHelperAPI) <> "Helper"
  Nothing -> mkApiName apiT

mkApiName :: ApiTT -> Text
mkApiName = headToUpper . handlerFunctionText

handlerFunctionText :: ApiTT -> Text
handlerFunctionText apiTT = flip fromMaybe (headToLower <$> apiTT ^. apiName) $ do
  let moduleName' = apiTT ^. apiModuleName
      apiKind' = apiTT ^. apiTypeKind
  let apiTypeText = T.toLower $ apiTypeToText (_apiType apiTT)
      urlPartsText = map urlPartToName (_urlParts apiTT)
      urlPartsConcat = T.intercalate "" (filter (/= T.empty) urlPartsText)
  case apiKind' of
    UI -> apiTypeText <> urlPartsConcat
    DASHBOARD -> apiTypeText <> moduleName' <> urlPartsConcat
  where
    urlPartToName :: UrlParts -> Text
    urlPartToName (UnitPath name) = (T.toUpper . T.singleton . T.head) name <> T.tail name
    urlPartToName _ = ""

-- | Handler arguments contributed by dashboard auth.
--
-- The dashboard's own servant layer receives an ApiTokenInfo parameterised by
-- the action union of the package that owns the endpoint. An application
-- server serving the same route receives a DashboardUser -- the operator
-- resolved by its own combinator -- so its handlers can name the caller for
-- authorization-sensitive logic and for the audit trail.
dashboardAuthServantArgs :: Bool -> GenerationType -> ApiTT -> [TH.Q r TH.Type]
dashboardAuthServantArgs appServerAuth generationType apiT = case generationType of
  -- Unqualified: each dashboard spec config imports its owning package's
  -- Domain.Types.AccessMatrix, which re-exports ApiTokenInfo as well.
  SERVANT_API_DASHBOARD -> withMerchantCity [cT "ApiTokenInfo" ~~ cT "UserActionType"]
  DOMAIN_HANDLER_DASHBOARD -> withMerchantCity [cT "ApiTokenInfo" ~~ cT "UserActionType"]
  SERVANT_API | appServerAuth -> case apiT ^. apiTypeKind of
    DASHBOARD -> withMerchantCity [cT "DashboardUser"]
    UI -> withMerchantCity []
  _ -> withMerchantCity []
  where
    withMerchantCity extra = [_ShortId ~~ _Merchant, cT "Kernel.Types.Beckn.Context.City"] <> extra

addAuthToApi :: ApiRead -> GenerationType -> ApiTT -> Maybe (Q r TH.Type)
addAuthToApi apiRead generationType apiTT = case _authType apiTT of
  Just AdminTokenAuth -> Just $ cT "AdminTokenAuth"
  Just ApiTokenAuth -> Just $ cT "ApiTokenAuth"
  Just (TokenAuth _) -> Just $ cT "TokenAuth"
  Just (SafetyWebhookAuth dashboardAuthType) -> Just $ cT "SafetyWebhookAuth" ~~ cT' (show dashboardAuthType)
  Just (DashboardAuth dashboardAuthType) -> Just $ cT "DashboardAuth" ~~ cT' (show dashboardAuthType)
  Just (ApiAuth _ _ _) -> error "ApiAuth is deprecated, use ApiAuthV2"
  Just ApiAuthV2 -> buildApiAuth apiRead generationType apiTT True
  Just ApiAuthV3 -> buildApiAuth apiRead generationType apiTT False
  Just NoAuth -> Nothing
  Nothing -> Just $ cT "TokenAuth"
  where
    buildApiAuth :: ApiRead -> GenerationType -> ApiTT -> Bool -> Maybe (Q r TH.Type)
    buildApiAuth apiRead' generationType' apiTT' includeDSL = case generationType' of
      SERVANT_API_DASHBOARD -> do
        let sn = fromMaybe (error "serverName should be provided for dashboard api") $ apiServerName apiRead'
        let baseAuth = cT "ApiAuth" ~~ cT' sn
        if includeDSL
          then do
            -- ApiAuthV2: Use nested path structure
            -- TODO use short synonyms
            let apiTreeModule = apiTypesImportPrefix apiRead'
            let apiTypesModule = apiTypesImportPrefix apiRead' #. T.unpack (apiTT' ^. apiModuleName)
            let (folderUserActionType, moduleUserActionType, endpointUserActionType) = either error id $ mkFullUserActionType apiRead' apiTT'
            let uat =
                  appendInfixT (TH.mkName "/") $
                    cT' (folderUserActionType)
                      NE.:| [cT' (apiTreeModule #. moduleUserActionType), cT' $ apiTypesModule #. endpointUserActionType]
            Just $ baseAuth ~~ cT' "DSL" ~~ uat
          else do
            -- ApiAuthV3: Use simple enum value
            let fullEnumName = mkFullUserActionTypeEnum apiRead' apiTT'
            Just $ baseAuth ~~ cT' fullEnumName
      SERVANT_API | apiAppServerDashboardAuth apiRead' -> case apiTT' ^. apiTypeKind of
        -- Dashboard routes served by the application server itself. Same
        -- endpoint identity as the dashboard emission above, but carried as a
        -- type-level string: the promoted UserActionType constructors live in
        -- packages an application server cannot depend on, whereas the string
        -- is exactly the value stored in capability_endpoint.endpoint_id.
        DASHBOARD -> do
          let sn = fromMaybe (error "serverName should be provided for dashboard api") $ apiServerName apiRead'
          let (folderUserActionType, moduleUserActionType, endpointUserActionType) = either error id $ mkFullUserActionType apiRead' apiTT'
          let endpointId = intercalate "/" [folderUserActionType, moduleUserActionType, endpointUserActionType]
          -- s2sAccessible endpoints opt in to the server-to-server auth combinator
          -- (accepts a static x-api-key); everything else keeps DashboardUserAuth.
          let combinator = if apiTT' ^. s2sAccessible then "DashboardUserAuthS2S" else "DashboardUserAuth"
          Just $ cT combinator ~~ cT' sn ~~ strT endpointId
        UI -> Nothing
      _ -> Nothing -- auth already added in common folder

type IsHelperApi = Bool

apiTTToTextHelper :: ApiRead -> GenerationType -> ApiTT -> Q r TH.Type
apiTTToTextHelper apiRead generationType = withHelperApi (apiTTToText apiRead generationType)

textToType :: Text -> Q r TH.Type
textToType ty = TH.appendT $ NE.fromList $ cT <$> words (T.unpack ty)

apiTTToText :: ApiRead -> GenerationType -> ApiTT -> Q r TH.Type
apiTTToText apiRead generationType apiTT = do
  let urlPartsText = map urlPartToText (_urlParts apiTT)
      apiTypeText = apiTypeToText (_apiType apiTT)
      apiMultipartText = apiMultipartToText <$> _apiMultipartType apiTT
      apiReqText = apiReqToText <$> apiTT ^. apiReqType
      apiResText = apiResToText apiTypeText (apiTT ^. apiResType) (_responseHeader apiTT)
      headerText = map headerToText (_header apiTT)

  TH.appendInfixT ":>" . NE.fromList $
    maybeToList (addAuthToApi apiRead generationType apiTT)
      <> [cT "Tools.NoOwnershipCheck.NoOwnershipCheck" | not (apiTT ^. apiOwnershipCheck)]
      <> maybeToList (cloudIdentifierToType <$> apiTT ^. apiCloudIdentifier)
      <> urlPartsText
      <> headerText
      <> maybeToList apiMultipartText
      <> maybeToList apiReqText
      <> [apiResText]
  where
    cloudIdentifierToType :: CloudIdentifier -> Q r TH.Type
    cloudIdentifierToType ci =
      cT "Utils.Common.CrossCloudProxy.CloudIdentifier"
        ~~ idFromType (T.unpack (_cloudIdFrom ci)) (T.unpack (_cloudIdField ci))
        ~~ idResolveType (T.unpack (_cloudIdResolve ci))

    cloudRoute :: String -> String
    cloudRoute = ("Utils.Common.CrossCloudProxy." <>)

    idFromType :: String -> String -> Q r TH.Type
    idFromType from' field' = case from' of
      "body" -> cT' (cloudRoute "IdInBody") ~~ cT ("'[" <> intercalate ", " (map show (splitDots field')) <> "]")
      "query" -> cT' (cloudRoute "IdInQuery") ~~ strT field'
      "header" -> cT' (cloudRoute "IdInHeader") ~~ strT field'
      _ -> cT' (cloudRoute "IdNone")

    idResolveType :: String -> Q r TH.Type
    idResolveType resolve' = case (stripPrefix "lookup:" resolve', stripPrefix "cloud:" resolve') of
      (Just name, _) -> cT' (cloudRoute "ResolveLookup") ~~ strT name
      (_, Just cloud) -> cT' (cloudRoute "ResolveFixedCloud") ~~ strT cloud
      _
        | resolve' == "taggedShortId" -> cT' (cloudRoute "ResolveTaggedShortId")
        | resolve' == "taggedId" -> cT' (cloudRoute "ResolveTaggedId")
        | otherwise -> cT' (cloudRoute "ResolveTagged")

    splitDots :: String -> [String]
    splitDots str = case break (== '.') str of
      (piece, []) -> [piece]
      (piece, _ : rest) -> piece : splitDots rest

    urlPartToText :: UrlParts -> Q r TH.Type
    urlPartToText (UnitPath path) = strT (T.unpack path)
    urlPartToText (Capture path ty) = cT "Capture" ~~ strT (T.unpack path) ~~ textToType ty
    urlPartToText (QueryParam path ty isMandatory) =
      if isMandatory
        then cT "MandatoryQueryParam" ~~ strT (T.unpack path) ~~ textToType ty
        else cT "QueryParam" ~~ strT (T.unpack path) ~~ textToType ty

    apiMultipartToText :: ApiMultipart -> Q r TH.Type
    apiMultipartToText (ApiMultipart ty) = cT "Kernel.ServantMultipart.MultipartForm" ~~ cT "Kernel.ServantMultipart.Tmp" ~~ textToType ty

    apiReqToText :: ApiReq -> Q r TH.Type
    apiReqToText (ApiReq ty frmt) = cT "ReqBody" ~~ promotedList1T (T.unpack frmt) ~~ textToType ty

    apiResToText :: Text -> ApiRes -> [HeaderType] -> Q r TH.Type
    apiResToText apiTypeText apiRes [] =
      cT (T.unpack apiTypeText) ~~ promotedList1T (T.unpack $ _apiResApiType apiRes) ~~ textToType (_apiResTypeName apiRes)
    apiResToText apiTypeText apiRes responseHeaders =
      cT (T.unpack apiTypeText)
        ~~ promotedList1T (T.unpack $ _apiResApiType apiRes)
        ~~ cT ("(" <> responseHeadersTypeStr responseHeaders (_apiResTypeName apiRes) <> ")")

    headerToText :: HeaderType -> Q r TH.Type
    headerToText (Header name ty) = cT "Header" ~~ strT (T.unpack name) ~~ textToType ty

-- | Builds "Headers '[Header \"Name\" Type, ...] ResponseType" (no outer parens).
-- Callers wrap in parens as appropriate:
--   Servant type  → TH.parensT (cT (responseHeadersTypeStr ...))
--   Handler sig   → cT ("(" <> responseHeadersTypeStr ... <> ")")
responseHeadersTypeStr :: [HeaderType] -> Text -> String
responseHeadersTypeStr responseHeaders resTypeName =
  "Headers '[" <> T.unpack (T.intercalate ", " (map (\(Header name ty) -> "Header \"" <> name <> "\" " <> ty) responseHeaders)) <> "] " <> T.unpack resTypeName

generateAPIType :: GenerationType -> ApiRead -> Writer Apis CodeUnit
generateAPIType = generateAPIType' False

generateAPITypeHelper :: GenerationType -> ApiRead -> Writer Apis CodeUnit
generateAPITypeHelper = generateAPIType' True

-- | The DashboardAuth tree, where the choice of variant is per endpoint.
generateAPITypeAppServer :: (ApiTT -> Bool) -> GenerationType -> ApiRead -> Writer Apis CodeUnit
generateAPITypeAppServer usePublicApi _generationType apiRead = do
  input <- ask
  let allApis = input ^. apis
  tySynDW "API" [] $ do
    case apiReadKind apiRead of
      UI -> error "generateAPITypeAppServer is only for DASHBOARD-kind APIs"
      DASHBOARD -> do
        let apiTTToText_ apiT = cT . T.unpack $ (if usePublicApi apiT then mkApiName else mkApiNameHelper) apiT
        let apiPrefix' = T.unpack $ fromMaybe (headToLower $ input ^. moduleName) (input ^. apiPrefix)
        let apiTree = TH.parensT . appendInfixT ":<|>" . NE.fromList $ apiTTToText_ <$> allApis
        if null apiPrefix' then apiTree else uInfixT (strT apiPrefix') ":>" apiTree

-- | A Helper parameter that identifies the CALLER, and the function -- applied
-- to the verified operator -- that supplies it from the session instead of the
-- request. Matched by name, whether it is a capture or a query parameter.
--
-- Only the operator's own id and name are derivable this way. Anything that
-- needs a lookup (a fleet owner, a topic, ...) is left to an
-- @appServerHandler: custom@ endpoint.
sessionDerivedParam :: ApiSignatureUnit -> Maybe String
sessionDerivedParam unit = case apiSignatureUnit unit of
  -- A fleetOwnerId capture on these routes is the calling fleet owner, as
  -- provider-dashboard filled it; the query-param form needs a lookup instead.
  CaptureUnit "fleetOwnerId" -> Just "Tools.Auth.DashboardUserAuth.dashboardRequestorId"
  -- The cash-collection routes take the acting operator's id in a "token" capture.
  CaptureUnit "token" -> Just "Tools.Auth.DashboardUserAuth.dashboardRequestorId"
  CaptureUnit name -> byName (T.unpack name)
  QueryParamUnit name -> byName (T.unpack name)
  MandatoryQueryParamUnit name -> byName (T.unpack name)
  _ -> Nothing
  where
    byName name
      | name `elem` ["requestorId", "volunteerId", "agentId"] = Just "Tools.Auth.DashboardUserAuth.dashboardRequestorId"
      | name `elem` ["requestorName", "dashboardUserName"] = Just "Tools.Auth.DashboardUserAuth.dashboardRequestorName"
      | otherwise = Nothing

-- | Signature units the Helper has that the public shape does not.
helperExtraUnits :: ApiTT -> [ApiSignatureUnit]
helperExtraUnits apiT =
  let publicNames = unitName <$> mkApiSignatureUnits apiT
   in filter ((`notElem` publicNames) . unitName) (mkApiSignatureUnitsHelper apiT)

unitName :: ApiSignatureUnit -> String
unitName = apiUnitToText . apiSignatureUnit

generateAPIType' :: IsHelperApi -> GenerationType -> ApiRead -> Writer Apis CodeUnit
generateAPIType' isHelperApi generationType apiRead = do
  input <- ask
  let allApis = input ^. apis
  tySynDW "API" [] $ do
    case apiReadKind apiRead of
      UI -> do
        let apiTTToText_ = apiTTToText apiRead generationType
        appendInfixT ":<|>" . NE.fromList $ apiTTToText_ <$> allApis
      DASHBOARD -> do
        let apiTTToText_ = cT . T.unpack . (if isHelperApi then mkApiNameHelper else mkApiName)
        let apiPrefix' =
              T.unpack $
                fromMaybe (headToLower $ input ^. moduleName) $
                  if isHelperApi
                    then input ^. helperApiPrefix <|> input ^. apiPrefix
                    else input ^. apiPrefix
        let apiTree = TH.parensT . appendInfixT ":<|>" . NE.fromList $ apiTTToText_ <$> allApis
        if null apiPrefix' then apiTree else uInfixT (strT apiPrefix') ":>" apiTree

data ApiSignatureUnit = ApiSignatureUnit
  { apiSignatureUnit :: ApiUnit,
    -- Type from the spec. Maybe is not stored here: QueryParamUnit and
    -- HeaderUnit add it in signatureTypeText and signatureTypeTH.
    apiSignatureType :: Text
  }

-- Optional query and every header are Maybe. The other units use the stored type as it is.
wrapsMaybe :: ApiUnit -> Bool
wrapsMaybe (QueryParamUnit _) = True
wrapsMaybe (HeaderUnit _) = True
wrapsMaybe _ = False

-- Text form for import discovery and error messages. The parentheses keep the
-- inner type a separate token for figureOutImports. Printed signatures use signatureTypeTH.
signatureTypeText :: ApiSignatureUnit -> Text
signatureTypeText (ApiSignatureUnit unit ty) =
  if wrapsMaybe unit then "Kernel.Prelude.Maybe (" <> ty <> ")" else ty

-- TH form of a handler argument. Maybe is a real application, so an atomic
-- argument is printed bare and a compound one keeps its parentheses.
signatureTypeTH :: ApiSignatureUnit -> Q r TH.Type
signatureTypeTH (ApiSignatureUnit unit ty)
  | wrapsMaybe unit = _Maybe ~~ textToType ty
  | otherwise = cT $ T.unpack ty

-- Parameter types, then the result. Empty parameter types are dropped.
signatureTypesTH :: [ApiSignatureUnit] -> [Q r TH.Type]
signatureTypesTH units =
  (signatureTypeTH <$> filter (not . T.null . apiSignatureType) (init units))
    ++ [signatureTypeTH (last units)]

data ApiUnit
  = HeaderUnit Text
  | CaptureUnit Text
  | QueryParamUnit Text
  | MandatoryQueryParamUnit Text
  | MultipartUnit
  | RequestUnit
  | ResponseUnit
  deriving (Eq)

--TODO add checks for identical params
apiUnitToText :: ApiUnit -> String
apiUnitToText apiUnit = camel $ T.unpack case apiUnit of
  HeaderUnit name -> name
  CaptureUnit name -> name
  QueryParamUnit name -> name
  MandatoryQueryParamUnit name -> name
  MultipartUnit -> "req" -- shouldn't be both MultipartUnit and RequestUnit in the same api
  RequestUnit -> "req"
  ResponseUnit -> "resp"

withHelperApi :: (ApiTT -> a) -> (ApiTT -> a)
withHelperApi func apiTT = func $ maybe apiTT (^. getHelperAPI) (apiTT ^. apiHelperApi)

mkApiSignatureUnitsHelper :: ApiTT -> [ApiSignatureUnit]
mkApiSignatureUnitsHelper = withHelperApi mkApiSignatureUnits

mkApiSignatureUnits :: ApiTT -> [ApiSignatureUnit]
mkApiSignatureUnits input = do
  let urlTypeText = map urlToText (_urlParts input)
      headerTypeText = map (\(Header name ty) -> ApiSignatureUnit (HeaderUnit name) ty) (_header input)
      reqTypeText = reqTypeToText <$> input ^. apiReqType
      resTypeText = respTypeToText (input ^. apiResType) (_responseHeader input)
      multipartTypeText = multipartTypeToText <$> _apiMultipartType input

  let signatureUnits = snoc (catMaybes urlTypeText <> headerTypeText <> maybeToList multipartTypeText <> maybeToList reqTypeText) resTypeText
  let apiUnits = apiUnitToText . apiSignatureUnit <$> signatureUnits
  if length (nub apiUnits) /= length apiUnits
    then error $ "Please remove duplicating unit names from api definition " <> T.unpack (handlerFunctionText input) <> ": " <> show apiUnits
    else signatureUnits
  where
    urlToText :: UrlParts -> Maybe ApiSignatureUnit
    urlToText (Capture name ty) = Just $ ApiSignatureUnit (CaptureUnit name) ty
    urlToText (QueryParam name ty isMandatory) =
      Just $
        ApiSignatureUnit
          (if isMandatory then MandatoryQueryParamUnit name else QueryParamUnit name)
          ty
    urlToText _ = Nothing

    multipartTypeToText :: ApiMultipart -> ApiSignatureUnit
    multipartTypeToText (ApiMultipart ty) = ApiSignatureUnit MultipartUnit ty

    reqTypeToText :: ApiReq -> ApiSignatureUnit
    reqTypeToText (ApiReq ty _) = ApiSignatureUnit RequestUnit ty

    respTypeToText :: ApiRes -> [HeaderType] -> ApiSignatureUnit
    respTypeToText apiRes [] = ApiSignatureUnit ResponseUnit $ _apiResTypeName apiRes
    respTypeToText apiRes responseHeaders =
      ApiSignatureUnit ResponseUnit $
        T.pack $ "(" <> responseHeadersTypeStr responseHeaders (_apiResTypeName apiRes) <> ")"

handlerSignatureHelper :: ApiTT -> [Text]
handlerSignatureHelper = withHelperApi handlerSignature

handlerSignature :: ApiTT -> [Text]
handlerSignature = fmap signatureTypeText . mkApiSignatureUnits

handlerSignatureClientHelper :: ApiTT -> [Q r TH.Type]
handlerSignatureClientHelper = fmap apiSignatureTypeClient . mkApiSignatureUnitsHelper
  where
    apiSignatureTypeClient (ApiSignatureUnit MultipartUnit ty) = tupleT 2 ~~ cT "Data.ByteString.Lazy.ByteString" ~~ cT (T.unpack ty)
    apiSignatureTypeClient unit = signatureTypeTH unit

-- Last one is response, so no need to generate param
generateParamsPat :: [ApiUnit] -> [Q r TH.Pat]
generateParamsPat apiUnits = init $ vP . apiUnitToText <$> apiUnits

-- Last one is response, so no need to generate param
generateParamsExp :: [ApiUnit] -> [Q r TH.Exp]
generateParamsExp apiUnits = init $ vE . apiUnitToText <$> apiUnits

findParamText :: [ApiUnit] -> String -> Maybe String
findParamText units param = do
  let paramString = T.pack param
  findParam units (CaptureUnit paramString)
    <|> findParam units (QueryParamUnit paramString)
    <|> findParam units (MandatoryQueryParamUnit paramString)

findRequest :: [ApiUnit] -> Maybe String
findRequest units = findParam units RequestUnit <|> findParam units MultipartUnit

findParam :: [ApiUnit] -> ApiUnit -> Maybe String
findParam units unit = apiUnitToText <$> find (== unit) units

class Importable a where
  getImportSignature :: a -> a

instance Importable Text where
  getImportSignature = head . T.words

instance Importable String where
  getImportSignature = head . words

mkEndpointName :: ApiTT -> String
mkEndpointName apiT = do
  T.unpack (mkApiName apiT) <> "Endpoint"

mkUserActionTypeName :: ApiTT -> String
mkUserActionTypeName = screamingSnake . T.unpack . mkApiName

screamingSnake :: String -> String
screamingSnake = map Char.toUpper . quietSnake

mkFullUserActionType :: ApiRead -> ApiTT -> Either String (String, String, String)
mkFullUserActionType apiRead apiTT = do
  endpointPrefix <- maybe (Left "Endpoint prefix required for dashboard api generation") pure $ apiEndpointPrefix apiRead
  folderName <- maybe (Left "Folder name required for dashboard api generation") pure $ apiFolderName apiRead
  let folderUserActionType = screamingSnake endpointPrefix <> "_" <> screamingSnake folderName
  let moduleUserActionType = screamingSnake $ T.unpack (apiTT ^. apiModuleName)
  let endpointUserActionType = mkUserActionTypeName apiTT
  pure (folderUserActionType, moduleUserActionType, endpointUserActionType)

-- | Constructs the full UserActionType enum name for ApiAuthV3
-- Uses the last part (endpointUserActionType) from ApiAuthV2 and inserts the folder name
-- Example: POST_ADMIN_PERSON_CREATE from endpointUserActionType="POST_PERSON_CREATE" and folderName="Admin"
mkFullUserActionTypeEnum :: ApiRead -> ApiTT -> String
mkFullUserActionTypeEnum apiRead apiTT = do
  let folderName = fromMaybe (error "Folder name required for dashboard api generation") $ apiFolderName apiRead
  let folderPart = screamingSnake folderName -- e.g., "ADMIN"
  let endpointUserActionType = mkUserActionTypeName apiTT -- e.g., "POST_PERSON_CREATE" (last part of ApiAuthV2)
  -- Insert folder name after HTTP method: POST_PERSON_CREATE -> POST_ADMIN_PERSON_CREATE
  let endpointParts = T.splitOn "_" (T.pack endpointUserActionType)
  case endpointParts of
    (httpMethod : rest) -> T.unpack $ T.intercalate "_" (httpMethod : T.pack folderPart : rest)
    _ -> endpointUserActionType -- Fallback if structure is unexpected

---------- ActorInfo ----------

hasActorInfo :: ApiKind -> Bool -> ApiTT -> Bool
hasActorInfo UI _isDashboardAuth _apiT = True
hasActorInfo DASHBOARD True _apiT = True
hasActorInfo DASHBOARD False apiT = case apiT ^. apiHelperApi of
  Just helperTT -> isJust (helperTT ^. getHelperAPI . actorInfo)
  Nothing -> False

-- | Resolve actorInfo YAML field into a Servant wrapper: wrap $ action.
-- Guards:
--   * UI — only @actorInfo: auth@ (TokenAuth)
--   * Dashboard — only a param on helperApi / helperApiExtra (name may vary)
-- The last argument is the binding the wrapper reads. UI passes the auth
-- tuple (`auth`). Dashboard passes the verified operator (`dashboardUser`).
-- A helper `actorInfo` param is read by its spec name.
resolveActorInfoWrapper :: ApiKind -> Bool -> ApiTT -> String -> Maybe (Q r TH.Exp -> Q r TH.Exp)
resolveActorInfoWrapper UI _isDashboardAuth apiT varName =
  case apiT ^. actorInfo of
    Nothing -> Just $ mkAuthActorInfoWrapper apiT varName -- unification: use actorInfo in each UI api
    Just _other -> error $ "actorInfo for UI API is derived from auth token: " <> T.unpack (handlerFunctionText apiT)
resolveActorInfoWrapper DASHBOARD False apiT _varName =
  case apiT ^. actorInfo of
    Just _ ->
      error $
        "actorInfo for dashboard API "
          <> T.unpack (handlerFunctionText apiT)
          <> " must be set inside helperApi or helperApiExtra, not on the outer API"
    Nothing -> case apiT ^. apiHelperApi of
      Nothing -> Nothing
      Just helperTT ->
        let helperApi' = helperTT ^. getHelperAPI
         in (helperApi' ^. actorInfo) <&> \paramName -> mkParamActorInfoWrapper helperApi' paramName
resolveActorInfoWrapper DASHBOARD True apiT varName =
  Just $ -- unification: use actorInfo in each direct dashboard api
    if apiHasOperatorArg apiT
      then (\action -> vE "Tools.ActorInfo.withDashboardUserActorInfo" ~* vE varName ~$ action)
      else (\action -> vE "Tools.ActorInfo.withRequestIdActorInfo" ~$ action)

applyActorInfoWrapper :: ApiKind -> Bool -> ApiTT -> String -> Q r TH.Exp -> Q r TH.Exp
applyActorInfoWrapper apiKind isDashboardAuth apiT varName action =
  case resolveActorInfoWrapper apiKind isDashboardAuth apiT varName of
    Nothing -> action
    Just wrap -> wrap action

mkAuthActorInfoWrapper :: ApiTT -> String -> Q r TH.Exp -> Q r TH.Exp
mkAuthActorInfoWrapper apiT varName action =
  case apiT ^. authType of
    Just (TokenAuth _) ->
      let personExp = vE "Control.Lens.view" ~* vE "Control.Lens._1" ~* vE varName
       in vE "Tools.ActorInfo.withPersonIdActorInfo" ~* personExp ~$ action
    Just NoAuth -> vE "Tools.ActorInfo.withRequestIdActorInfo" ~$ action
    Nothing ->
      let personExp = vE "Control.Lens.view" ~* vE "Control.Lens._1" ~* vE varName
       in vE "Tools.ActorInfo.withPersonIdActorInfo" ~* personExp ~$ action
    _ -> error $ "Only TokenAuth or NoAuth supported for UI API: " <> T.unpack (handlerFunctionText apiT)

-- | Dashboard helper only: wrap using a capture / query / mandatoryQuery param (any name).
mkParamActorInfoWrapper :: ApiTT -> Text -> Q r TH.Exp -> Q r TH.Exp
mkParamActorInfoWrapper helperApi' paramName action =
  case findActorInfoParamUnit inputUnits paramName of
    Nothing ->
      error $
        "actorInfo param '"
          <> T.unpack paramName
          <> "' not found in helper API "
          <> T.unpack (handlerFunctionText helperApi')
          <> " signature units: "
          <> show (apiUnitToText . apiSignatureUnit <$> inputUnits)
    Just (unit, isOptional) ->
      let varName = unitName unit
          personExp = mkPersonIdExp isOptional varName
          wrapperFun = dashboardActorInfoWrapperFun isOptional
       in vE wrapperFun ~* personExp ~$ action
  where
    inputUnits = init $ mkApiSignatureUnits helperApi'

findActorInfoParamUnit :: [ApiSignatureUnit] -> Text -> Maybe (ApiSignatureUnit, Bool)
findActorInfoParamUnit units paramName =
  listToMaybe $
    flip mapMaybe units $ \unit ->
      case apiSignatureUnit unit of
        CaptureUnit name | name == paramName -> Just (unit, False)
        MandatoryQueryParamUnit name | name == paramName -> Just (unit, False)
        QueryParamUnit name | name == paramName -> Just (unit, True)
        _ -> Nothing

mkPersonIdExp :: Bool -> String -> Q r TH.Exp
mkPersonIdExp True varName = cE "Kernel.Types.Id.Id" ~<$> vE varName
mkPersonIdExp False varName = cE "Kernel.Types.Id.Id" ~* vE varName

dashboardActorInfoWrapperFun :: Bool -> String
dashboardActorInfoWrapperFun False = "Tools.ActorInfo.withDashboardPersonIdActorInfo"
dashboardActorInfoWrapperFun True = "Tools.ActorInfo.withDashboardMbPersonIdActorInfo"

-- | Endpoints authorized per-operator get the verified operator as an extra
-- servant argument; without one there is no session to derive captures from.
apiHasOperatorArg :: ApiTT -> Bool
apiHasOperatorArg apiT = case _authType apiT of
  Just ApiAuthV2 {} -> True
  Just ApiAuthV3 {} -> True
  _ -> False
