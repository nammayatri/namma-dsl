{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}
{-# OPTIONS_GHC -Wwarn=x-partial #-}

module NammaDSL.DSL.Parser.API where

import Control.Lens hiding (noneOf)
import Control.Monad (unless)
import Control.Monad.Trans.RWS.Lazy
import Data.Aeson
import qualified Data.Aeson as A
import Data.Aeson.Key (fromText, toText)
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Lens (_Array, _Bool, _Object, _String, _Value)
import Data.Bifunctor
import Data.Bool
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Default
import Data.List (isPrefixOf)
import Data.List.Extra (dropPrefix)
import Data.List.Split (split, splitWhen, whenElt)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Yaml as Yaml
import NammaDSL.AccessorTH
import NammaDSL.Config (ApiKind (..), ApiMigration (..))
import NammaDSL.DSL.Parser.Enum (readEnum)
import qualified NammaDSL.DSL.Spec as Spec
import qualified NammaDSL.DSL.Spec.Parser as SpecParser
import qualified NammaDSL.DSL.Spec.Utils as SpecUtils
import NammaDSL.DSL.Syntax.API
import NammaDSL.DSL.Syntax.Common
import NammaDSL.Utils (valueToString)
import qualified NammaDSL.Utils as U
import System.Directory (doesFileExist)
import System.IO (readFile')
import Prelude

-- FIXME Parser should not depend from generator type. Making types qualified should be separated from parsing
parseApis' :: ParserGeneratorType -> ApiParserM ()
parseApis' generatorType = do
  parseSpecImports'
  parseModule'
  parseApiPrefix'
  parseTypes' generatorType
  parseAllApis'
  parseExtraOperations'
  makeApiTTPartsQualified' generatorType
  parseImports'

data ParserGeneratorType = API_TYPES_PARSER | OTHER_PARSER

getDefaultImportModule :: ParserGeneratorType -> ApiParserM (Maybe String)
getDefaultImportModule = \case
  OTHER_PARSER -> Just <$> asks apiTypesImportPrefix
  API_TYPES_PARSER -> pure Nothing

parseSpecImports' :: ApiParserM ()
parseSpecImports' = do
  obj <- gets (^. extraParseInfo . yamlObj)
  modify $ \s -> s & apisRes . specImports .~ SpecParser.parseSpecImports obj

parseModule' :: ApiParserM ()
parseModule' = do
  obj <- gets (^. extraParseInfo . yamlObj)
  let parsedModuleName = fromMaybe (error "Required module name") $ obj ^? ix acc_module . _String
  modify $ \s -> s & apisRes . moduleName .~ parsedModuleName

parseApiPrefix' :: ApiParserM ()
parseApiPrefix' = do
  obj <- gets (^. extraParseInfo . yamlObj)
  let parsedApiPrefix = obj ^? ix acc_apiPrefix . _String
  modify $ \s -> s & apisRes . apiPrefix .~ parsedApiPrefix
  let parsedHelperApiPrefix = obj ^? ix acc_helperApiPrefix . _String
  modify $ \s -> s & apisRes . helperApiPrefix .~ parsedHelperApiPrefix

parseExtraOperations' :: ApiParserM ()
parseExtraOperations' = do
  obj <- gets (^. extraParseInfo . yamlObj)
  let parsedExtraOperations = fromMaybe [] $ obj ^? ix acc_extraOperations . _Array . to V.toList . to (map (extraOperation . valueToString))
  modify $ \s -> s & apisRes . extraOperations .~ parsedExtraOperations

parseTypes' :: ParserGeneratorType -> ApiParserM ()
parseTypes' generatorType = do
  obj <- gets (^. extraParseInfo . yamlObj)
  moduleName <- gets (^. apisRes . moduleName)
  defaultImportModule <- getDefaultImportModule generatorType
  defaultTypeImportMap <- asks apiDefaultTypeImportMapper
  specImports <- gets (^. apisRes . specImports)
  let parsedTypeObjects = typesToTypeObject (obj ^? ix acc_types . _Value)
      parsedTypesDataNames' = map (\(TypeObject _ (nm, _) _ _ _) -> T.unpack nm) parsedTypeObjects
      parsedTypeData = makeQualifiedTypesInTypes defaultTypeImportMap moduleName (T.pack <$> defaultImportModule) parsedTypeObjects specImports
      mapping = readHideSecretsMapping (obj ^? ix acc_hideSecretsMapping . _Value)
  modify $ \s ->
    s
      & apisRes . apiTypes . types .~ parsedTypeData
      & apisRes . apiTypes . hideSecretsMapping .~ mapping
      & extraParseInfo . parsedTypesDataNames .~ parsedTypesDataNames'

parseAllApis' :: ApiParserM ()
parseAllApis' = do
  obj <- gets (^. extraParseInfo . yamlObj)
  moduleName <- gets (^. apisRes . moduleName)
  apiKind <- asks apiReadKind
  let mbDefaultHelperApiExtra = obj ^? ix acc_default . _Object . ix acc_helperApiExtra . _Object
      allApis =
        fromMaybe (error "Failed to parse apis or no apis defined") $
          obj ^? ix acc_apis . _Array . to V.toList
            >>= mapM (parseSingleApi False moduleName apiKind mbDefaultHelperApiExtra)
  modify $ \s -> s & apisRes . apis .~ allApis
  where
    parseHelperApiExtraObj :: A.Object -> ([UrlPartsExtra], [UrlPartsExtra], Maybe Text)
    parseHelperApiExtraObj helperApiExtraObj =
      let extraQuery' = fromMaybe [] $ preview (ix acc_query . _Value . to mkListFromSingleton . to (map (\(a, b) -> QueryParamExtra a b False))) helperApiExtraObj
          extraMQuery' = fromMaybe [] $ preview (ix acc_mandatoryQuery . _Value . to mkListFromSingleton . to (map (\(a, b) -> QueryParamExtra a b True))) helperApiExtraObj
          actorInfoExtra = preview (ix acc_actorInfo . _String) helperApiExtraObj
       in (extraQuery', extraMQuery', actorInfoExtra)

    parseSingleApi :: Bool -> Text -> ApiKind -> Maybe A.Object -> Value -> Maybe ApiTT
    parseSingleApi isHelperApi moduleName apiKind mbDefaultHelperApiExtra (Object ob) = do
      let (key, val) = head $ KM.toList ob
          apiTp = getApiType $ toText key
      obj <- preview (_Object) val
      let params = fromMaybe KM.empty $ preview (ix acc_params . _Object) obj
          isWebhookApi = case preview (ix acc_apiType . _String) obj of
            Nothing -> False
            Just "WEBHOOK" -> True
            Just other -> error $ "Unknown apiType: " <> T.unpack other <> " (supported: WEBHOOK)"
          endpoint =
            (if isWebhookApi then (UnitPath "webhook" :) else id) $
              parseEndpoint params $
                fromMaybe (error "Endpoint not found !") $
                  preview (ix acc_endpoint . _String) obj
          auth = getAuthType <$> preview (ix acc_auth . _String) obj

          req = parseRequest obj
          res = parseResponse obj

          query = fromMaybe [] $ preview (ix acc_query . _Value . to mkListFromSingleton . to (map (\(a, b) -> QueryParam a b False))) obj
          mQuery = fromMaybe [] $ preview (ix acc_mandatoryQuery . _Value . to mkListFromSingleton . to (map (\(a, b) -> QueryParam a b True))) obj
          allApiParts = endpoint <> query <> mQuery

          headers = fromMaybe [] (preview (ix acc_headers . _Value . to mkListFromSingleton . to (map (\(a, b) -> Header a b))) obj)

          responseHeaders = fromMaybe [] (preview (ix acc_responseHeaders . _Value . to mkListFromSingleton . to (map (\(a, b) -> Header a b))) obj)

          requestValidation = preview (ix acc_validation . _String) obj

          multipartObj = preview (ix acc_multipart . _Object) obj
          multipartTp = multipartObj >>= preview (ix acc_type . _String)
          multipart = ApiMultipart <$> multipartTp

          apiName = preview (ix acc_name . _String) obj

          appServerCustomHandler = preview (ix acc_appServerHandler . _String) obj == Just "custom"

          auditRequestBody = preview (ix acc_auditRequestBody . _Bool) obj /= Just False

          s2sAccessible = preview (ix acc_s2sAccessible . _Bool) obj == Just True
          ownershipCheck
            | apiKind /= UI && preview (ix acc_ownershipcheck . _Bool) obj == Just False =
              error "ownershipcheck: false is only supported for UI APIs"
            | otherwise = preview (ix acc_ownershipcheck . _Bool) obj /= Just False

          cloudIdentifier = do
            ciObj <- preview (ix acc_cloudIdentifier . _Object) obj
            let textOf key = preview (ix key . _String) ciObj
                resolve' = fromMaybe "tagged" (textOf acc_resolve)
                isFixedCloud = "cloud:" `T.isPrefixOf` resolve'
                from' = if isFixedCloud then fromMaybe "none" (textOf acc_from) else fromMaybe (error "cloudIdentifier: from is required (body | query | header)") (textOf acc_from)
                field' = if isFixedCloud then fromMaybe "" (textOf acc_field) else fromMaybe (error "cloudIdentifier: field is required") (textOf acc_field)
            if apiTp == GET && from' == "body"
              then error "cloudIdentifier: a GET endpoint has no body, use from: query or header"
              else
                if from' `notElem` ["body", "query", "header", "none"]
                  then error $ "cloudIdentifier: unknown from: " <> T.unpack from' <> " (supported: body, query, header)"
                  else
                    if resolve' `notElem` ["tagged", "taggedId", "taggedShortId"] && not ("lookup:" `T.isPrefixOf` resolve') && not (isFixedCloud && T.drop 6 resolve' `elem` ["AWS", "GCP", "NAMMA"])
                      then error $ "cloudIdentifier: unknown resolve: " <> T.unpack resolve' <> " (supported: tagged, taggedId, taggedShortId, lookup:<name>, cloud:AWS | cloud:GCP | cloud:NAMMA)"
                      else pure (CloudIdentifier from' field' resolve')

          helperApi =
            HelperApiTT
              <$> if isHelperApi
                then Nothing -- shouldn't be helperApi inside of helperApi
                else
                  preview (ix acc_helperApi . _Array . to V.toList) obj >>= \case
                    [] -> Nothing
                    [helperApiVal] -> parseSingleApi True moduleName apiKind Nothing helperApiVal
                    _vs -> error "More than one helper api not supported"
          migrationsObj = fromMaybe KM.empty $ preview (ix acc_migrate . _Object) obj
          migrations = flip map (KM.toList migrationsObj) $ \(k, v) -> do
            case v of
              A.String str -> ApiMigration (toText k) (Just str)
              A.Null -> ApiMigration (toText k) Nothing
              _ -> error "String or Null migration params only supported for now"
          -- Full override: own helperApi / helperApiExtra wins; module default only if neither is set.
          (extraQuery, extraMQuery, actorInfoFromExtra) =
            if isHelperApi
              then ([], [], Nothing) -- shouldn't be helperApiExtra inside of helperApi
              else case preview (ix acc_helperApiExtra . _Object) obj of
                Just ownExtra -> parseHelperApiExtraObj ownExtra
                Nothing
                  | isJust helperApi -> ([], [], Nothing)
                  | otherwise -> maybe ([], [], Nothing) parseHelperApiExtraObj mbDefaultHelperApiExtra
          mbActorInfo = preview (ix acc_actorInfo . _String) obj
      let urlPartsExtra = extraQuery <> extraMQuery
          helperApiExtra = HelperApiTTExtra urlPartsExtra
          singleApiRes = ApiTT allApiParts apiTp apiName auth headers multipart req res helperApi helperApiExtra apiKind moduleName requestValidation migrations responseHeaders appServerCustomHandler auditRequestBody s2sAccessible mbActorInfo ownershipCheck cloudIdentifier
      case (isJust helperApi, not $ null urlPartsExtra) of
        (True, True) -> error "Only one of helperApi and helperApiExtra is supported"
        (False, True) -> do
          -- helper api is the same as dashboard api, only extra params added
          let updHelperApi =
                HelperApiTT $
                  singleApiRes
                    & apiHelperApiExtra .~ HelperApiTTExtra []
                    & urlParts .~ (endpoint <> query <> (castUrlParts <$> extraQuery) <> mQuery <> (castUrlParts <$> extraMQuery))
                    & actorInfo .~ actorInfoFromExtra
          Just $ singleApiRes & apiHelperApi .~ Just updHelperApi
        (_, False) -> return singleApiRes
    parseSingleApi _ _ _ _ _ = error "Api specs missing"

    parseRequest :: A.Object -> Maybe ApiReq
    parseRequest obj = do
      let requestObj = preview (ix acc_request . _Object) obj
          requestTp = requestObj >>= preview (ix acc_type . _String)
          requestFmt = Just $ fromMaybe "JSON" $ requestObj >>= preview (ix acc_format . _String)
      ApiReq <$> requestTp <*> requestFmt

    parseResponse :: A.Object -> ApiRes
    parseResponse obj = do
      let responseObj = fromMaybe (error "Response Object is required") $ preview (ix acc_response . _Object) obj
          responseTp = fromMaybe (error "Response type is required") $ preview (ix acc_type . _String) responseObj
          responseFmt = fromMaybe "JSON" $ preview (ix acc_format . _String) responseObj
      ApiRes responseTp responseFmt

    castUrlParts :: UrlPartsExtra -> UrlParts
    castUrlParts (QueryParamExtra a b c) = QueryParam a b c

parseImports' :: ApiParserM ()
parseImports' = do
  parseImportPackageOverrides'
  extractImports'
  extractComplexTypeImports'

parseImportPackageOverrides' :: ApiParserM ()
parseImportPackageOverrides' = do
  obj <- gets (^. extraParseInfo . yamlObj)
  let parsedImportPackageOverrides = fromMaybe M.empty $ obj ^? ix acc_importPackageOverrides . _Value . to U.mkList . to M.fromList
  modify $ \s -> s & apisRes . importPackageOverrides .~ parsedImportPackageOverrides

extractImports' :: ApiParserM ()
extractImports' = do
  apiTTParts <- gets (^. apisRes . apis)
  let importUrlPart = apiTTParts ^.. traverse . urlParts . traverse . to importFromUrlPart . _Just
      importHeader = apiTTParts ^.. traverse . header . traverse . to (\(Header _ t2) -> t2)
      importResponseHeader = apiTTParts ^.. traverse . responseHeader . traverse . to (\(Header _ t2) -> t2)
      importApiRes = apiTTParts ^.. traverse . apiResType . to (\(ApiRes t1 _) -> t1)
      importApiReq = apiTTParts ^.. traverse . apiReqType . _Just . to (\(ApiReq t1 _) -> t1)
      imports' = figureOutImports (importUrlPart ++ importHeader ++ importResponseHeader ++ importApiRes ++ importApiReq)
  modify $ \s -> s & apisRes . imports .~ imports'
  where
    importFromUrlPart :: UrlParts -> Maybe Text
    importFromUrlPart = \case
      (Capture _ t2) -> Just t2
      (QueryParam _ t2 _) -> Just t2
      _ -> Nothing

extractComplexTypeImports' :: ApiParserM ()
extractComplexTypeImports' = do
  api <- gets (^. apisRes)
  let complexTypeImports = figureOutImports (concatMap figureOutImports' (api ^. apiTypes . types))
  modify $ \s -> s & apisRes . apiTypes . typeImports .~ complexTypeImports
  where
    isEnumType :: TypeObject -> Bool
    isEnumType (TypeObject _ (_, (arrOfFields, _)) _ _ _) = any (\(k, _) -> k == "enum") arrOfFields

    figureOutImports' :: TypeObject -> [Text]
    figureOutImports' tobj@(TypeObject _ (_, (tps, _)) _ _ _) =
      let isEnum = isEnumType tobj
       in concatMap
            ( ( \potentialImport ->
                  if isEnum
                    then fmap T.pack $ filter ('.' `elem`) $ splitWhen (`elem` ("() [],'" :: String)) (T.unpack potentialImport)
                    else [potentialImport]
              )
                . snd
            )
            tps

apiParser' :: ApiRead -> FilePath -> IO (Apis, Apis)
apiParser' apiRead filepath = do
  contents <- BS.readFile filepath
  case Yaml.decodeEither' contents of
    Left _ -> error $ "Not a Valid Yaml: " <> filepath
    Right yml -> do
      let extraParseInfo = ExtraParseInfo yml []
          apiState = ApiState def extraParseInfo
      -- Hack for remove qualified name of current module inside of api types
      apiDef <- _apisRes <$> evalParser (parseApis' OTHER_PARSER) apiRead apiState
      apiDefApiTypes <- _apisRes <$> evalParser (parseApis' API_TYPES_PARSER) apiRead apiState
      pure (apiDef, apiDefApiTypes)

makeApiTTPartsQualified' :: ParserGeneratorType -> ApiParserM ()
makeApiTTPartsQualified' generatorType = do
  defaultImportModule <- getDefaultImportModule generatorType
  defaultTypeImportMap <- asks apiDefaultTypeImportMapper
  moduleName <- gets (^. apisRes . moduleName)
  parsedTypeDataNames <- gets (^. extraParseInfo . parsedTypesDataNames)
  specImports <- gets (^. apisRes . specImports)
  let mkQualified = T.pack . qualifyFromSpecImports defaultTypeImportMap (Just $ T.unpack moduleName) (Just parsedTypeDataNames) Nothing defaultImportModule specImports . T.unpack
      mkQApiMultipart (ApiMultipart t1) = ApiMultipart (mkQualified t1)
      mkQApiReq (ApiReq t1 t2) = ApiReq (mkQualified t1) t2
      mkQApiRes (ApiRes t1 t2) = ApiRes (mkQualified t1) t2
      mkQUrlParts (Capture t1 t2) = Capture t1 (mkQualified t2)
      mkQUrlParts (QueryParam t1 t2 b) = QueryParam t1 (mkQualified t2) b
      mkQUrlParts other = other
      mkQHeaders (Header t1 t2) = Header t1 (mkQualified t2)
      mkQUrlApiTT apiTT =
        apiTT
          & apiMultipartType . _Just %~ mkQApiMultipart
          & apiReqType . _Just %~ mkQApiReq
          & apiResType %~ mkQApiRes
          & urlParts . traverse %~ mkQUrlParts
          & header . traverse %~ mkQHeaders
          & responseHeader . traverse %~ mkQHeaders
  modify $ \s -> s & apisRes . apis . traverse %~ mkQUrlApiTT
  modify $ \s -> s & apisRes . apis . traverse . apiHelperApi . _Just . getHelperAPI %~ mkQUrlApiTT

makeQualifiedTypesInTypes :: [(String, String)] -> Text -> Maybe Text -> [TypeObject] -> Spec.SpecImports -> [TypeObject]
makeQualifiedTypesInTypes defaultTypeImportMap moduleName defaultTypeImportModule input specImports =
  map
    ( \(TypeObject rt (x, (y, z)) overrideDerives hide keep) ->
        TypeObject
          rt
          ( x,
            ( map
                ( \(a, b) ->
                    ( a,
                      if a == "enum"
                        then mkEnumTypeQualified dataNames defaultTypeImportModule b
                        else T.pack $ qualifyFromSpecImports defaultTypeImportMap (Just $ T.unpack moduleName) (Just dataNames) Nothing (T.unpack <$> defaultTypeImportModule) specImports (T.unpack (unmarkText b))
                    )
                )
                y,
              z
            )
          )
          overrideDerives
          hide
          keep
    )
    input
  where
    dataNames = map (\(TypeObject _ (nm, _) _ _ _) -> T.unpack nm) input
    mkEnumTypeQualified :: [String] -> Maybe Text -> Text -> Text
    mkEnumTypeQualified excluded defaultTypeImportModule enumTp =
      let individualEnums = T.strip <$> T.splitOn "," enumTp
       in T.intercalate "," $ map (uncurry (<>) . second (T.pack . qualifyFromSpecImports defaultTypeImportMap (Just $ T.unpack moduleName) (Just excluded) Nothing (T.unpack <$> defaultTypeImportModule) specImports . T.unpack) . T.breakOn " ") individualEnums

qualifyFromSpecImports :: [(String, String)] -> Maybe String -> Maybe [String] -> Maybe [String] -> Maybe String -> Spec.SpecImports -> String -> String
qualifyFromSpecImports defaultTypeImport moduleName excludedList dList defaultImportModule specImports =
  U.makeTypeQualifiedLookup defaultTypeImport moduleName excludedList dList defaultImportModule $ \tk ->
    T.unpack <$> SpecUtils.lookupImport specImports (T.pack tk)

extractComplexTypeImports :: Apis -> [Text]
extractComplexTypeImports api = figureOutImports (concatMap figureOutImports' (api ^. apiTypes . types))
  where
    isEnumType :: TypeObject -> Bool
    isEnumType (TypeObject _ (_, (arrOfFields, _)) _ _ _) = any (\(k, _) -> k == "enum") arrOfFields

    figureOutImports' :: TypeObject -> [Text]
    figureOutImports' tobj@(TypeObject _ (_, (tps, _)) _ _ _) =
      let isEnum = isEnumType tobj
       in concatMap
            ( ( \potentialImport ->
                  if isEnum
                    then fmap T.pack $ filter ('.' `elem`) $ splitWhen (`elem` ("() [],'" :: String)) (T.unpack potentialImport)
                    else [potentialImport]
              )
                . snd
            )
            tps

mkList :: Value -> [(Text, Text)]
mkList (Object obj) =
  KM.toList obj >>= \(k, v) -> case v of
    String t -> [((toText k), t)]
    _ -> []
mkList _ = []

mkListFromSingleton :: Value -> [(Text, Text)]
mkListFromSingleton = map (second extractString) . mkRawListFromSingleton

-- | Like 'mkListFromSingleton', with each value as parsed.
mkRawListFromSingleton :: Value -> [(Text, Value)]
mkRawListFromSingleton (Object obj) =
  -- TODO remove case with Object, because it sorts fields alphabetically
  first toText <$> KM.toList obj
mkRawListFromSingleton (Array arr) = do
  V.toList arr <&> \case
    Object obj -> case KM.toList obj of
      [(k, v)] -> (toText k, v)
      _ -> error $ "Only one field in object expected: " <> show obj
    field -> error $ "Object expected: " <> show field

extractString :: Value -> T.Text
extractString (String t) = t
extractString (Array arr) = case V.toList arr of
  [String t] -> "[" <> t <> "]"
  _ -> error $ "Unexpected type in array: " <> show arr
extractString v = error $ "Non-string type found in field definition: " <> show v

getAuthType :: Text -> AuthType
getAuthType = \case
  "AdminTokenAuth" -> AdminTokenAuth
  "ApiTokenAuth" -> ApiTokenAuth
  "TokenAuth" -> TokenAuth RIDER_TYPE
  "NoAuth" -> NoAuth
  "SafetyWebhookAuth MERCHANT_SERVER" -> SafetyWebhookAuth MERCHANT_SERVER
  "TokenAuth RIDER_TYPE" -> TokenAuth RIDER_TYPE
  "TokenAuth PROVIDER_TYPE" -> TokenAuth PROVIDER_TYPE
  "DashboardAuth DASHBOARD_USER" -> DashboardAuth DASHBOARD_USER
  "DashboardAuth DASHBOARD_ADMIN" -> DashboardAuth DASHBOARD_ADMIN
  "DashboardAuth FLEET_OWNER" -> DashboardAuth FLEET_OWNER
  "DashboardAuth DASHBOARD_RELEASE_ADMIN" -> DashboardAuth DASHBOARD_RELEASE_ADMIN
  "DashboardAuth MERCHANT_ADMIN" -> DashboardAuth MERCHANT_ADMIN
  "DashboardAuth MERCHANT_MAKER" -> DashboardAuth MERCHANT_MAKER
  "DashboardAuth MERCHANT_CHECKER" -> DashboardAuth MERCHANT_CHECKER
  "DashboardAuth MERCHANT_SERVER" -> DashboardAuth MERCHANT_SERVER
  "DashboardAuth MERCHANT_USER" -> DashboardAuth MERCHANT_USER
  authType -> do
    case T.words authType of
      ["ApiAuth", sn, ae, uat] -> ApiAuth (ServerName $ T.unpack sn) (ApiEntity $ T.unpack ae) (UserActionType $ T.unpack uat)
      ["ApiAuthV2"] -> ApiAuthV2
      ["ApiAuthV3"] -> ApiAuthV3
      _ -> error $ "Not a valid auth type: " <> T.unpack authType

getApiType :: Text -> ApiType
getApiType = \case
  "GET" -> GET
  "POST" -> POST
  "PUT" -> PUT
  "DELETE" -> DELETE
  _ -> error "Wrong api type"

parseEndpoint :: Object -> Text -> [UrlParts]
parseEndpoint obj txt =
  map
    ( \x ->
        if (isCapture x)
          then
            let capName = extractCapture x
             in Capture capName (fromMaybe (error "Wrong Capture grp") (obj ^? ix (fromText capName) . _String))
          else UnitPath x
    )
    $ filter (not . T.null) (T.splitOn "/" txt)
  where
    isCapture :: Text -> Bool
    isCapture t = T.isPrefixOf "{" t && T.isSuffixOf "}" t

    extractCapture :: Text -> Text
    extractCapture cap =
      case T.stripPrefix "{" (T.dropEnd 1 cap) of
        Just content -> content
        Nothing -> error "Not enclosed in curly braces"

figureOutImports :: [Text] -> [Text]
figureOutImports imps = T.pack <$> U.figureOutImports (T.unpack <$> imps)

typesToTypeObject :: Maybe Value -> [TypeObject]
typesToTypeObject (Just (Object obj)) =
  map processType1 (KM.toList obj)
  where
    extractRecordType :: [(Text, Text)] -> RecordType
    extractRecordType = maybe Data parsePecordType . lookup "recordType"

    parsePecordType :: Text -> RecordType
    parsePecordType = \case
      "NewType" -> NewType
      "Data" -> Data
      "Type" -> Type
      _ -> error "Not a valid"

    splitTypeAndDerivation :: [(Text, Text)] -> ([(Text, Text)], [Text], OverrideDefaultDerive)
    splitTypeAndDerivation fields = (filter (\(k, _) -> not $ k `elem` ["derive", "recordType", "derive'"]) fields, extractDerive fields, overrideDerives)
      where
        overrideDerives = any (\(nm, _) -> nm == "derive'") fields
        extractDerive :: [(Text, Text)] -> [Text]
        extractDerive [] = []
        extractDerive ((k, value) : xs)
          | k == "derive" || k == "derive'" = removeSurroundedSpaces <$> T.split (== ',') value
          | otherwise = extractDerive xs

    processType1 :: (Key, Value) -> TypeObject
    processType1 (typeName, typeDef) = do
      let rawFields = mkRawListFromSingleton typeDef
          hide = nameList "hideSecrets" rawFields
          keep = nameList "forceKeepSecrets" rawFields
          fieldsList =
            [ (key, fieldText key value)
              | (key, value) <- rawFields,
                key `notElem` ["hideSecrets", "forceKeepSecrets"]
            ]
          fieldText key value
            | key == "enum" = readEnum value
            | otherwise = extractString value
      let (fields, derivations, overrideDerives) = splitTypeAndDerivation fieldsList
      TypeObject (extractRecordType fieldsList) (toText typeName, (fields, derivations)) overrideDerives hide keep

    nameList :: Text -> [(Text, Value)] -> [Text]
    nameList key rawFields = case lookup key rawFields of
      Nothing -> []
      Just value -> parseNameList key value

    parseNameList :: Text -> Value -> [Text]
    parseNameList key (Array arr) = map one (V.toList arr)
      where
        one (String text) = T.strip text
        one value = error $ T.unpack key <> " must be a list of field names, got " <> show value
    parseNameList _key (String text) = filter (not . T.null) $ map T.strip (T.split (== ',') text)
    parseNameList key value = error $ T.unpack key <> " must be a list of field names, got " <> show value
typesToTypeObject _ = error "Expecting Object in Types"

-- | Module-level pointer at instances that are already written. Absent is an
-- empty mapping. Each entry is one name and its audit type.
readHideSecretsMapping :: Maybe Value -> [(Text, Text)]
readHideSecretsMapping Nothing = []
readHideSecretsMapping (Just (Array arr)) =
  let pairs = map oneEntry (V.toList arr)
      repeated = [name | name <- map fst pairs, length (filter ((== name) . fst) pairs) > 1]
   in case repeated of
        (name : _) -> error $ "hideSecretsMapping repeats `" <> T.unpack name <> "`."
        [] -> pairs
  where
    oneEntry (Object obj) = case KM.toList obj of
      [(key, String auditType)]
        | not (T.null (T.strip auditType)) -> (toText key, T.strip auditType)
      _ -> error "A hideSecretsMapping entry is one name and its audit type."
    oneEntry value = error $ "A hideSecretsMapping entry is one name and its audit type, got " <> show value
readHideSecretsMapping (Just value) =
  error $ "hideSecretsMapping must be a list of single-entry objects, got " <> show value

-- | Type of translatable text. 'checkTextFieldsDeclared' runs only where the config imports it.
translatedTextType :: String
translatedTextType = "TranslatedText"

-- | Fails unless every Text field of a type a response returns is 'translatedTextType' or carries the data mark,
-- "!Text". A type a request takes may not have 'translatedTextType'. See 'bodyTypes'.
checkTextFieldsDeclared :: FilePath -> IO ()
checkTextFieldsDeclared filepath = do
  contents <- BS.readFile filepath
  case Yaml.decodeEither' contents of
    Left e -> error $ "Not a Valid Yaml: " <> filepath <> "\n" <> Yaml.prettyPrintParseException e <> "\nIf it points at a !Text, quote the field type: \"[!Text]\""
    Right (yml :: Object) -> do
      let fields = typeFieldValues (yml ^? ix acc_types . _Value)
          isNullType tp = tp `elem` [Null, Array (V.singleton Null)]
          nullTyped = [field | (field, tp) <- fields, isNullType tp]
          typeParts = [(field, fieldTypeParts (extractString tp)) | (field, tp) <- fields, not (isNullType tp)]
          wrongMarks = [field | (field, parts) <- typeParts, any (maybe False (not . isTextWord) . T.stripPrefix "!") parts]
          (requestTypes, responseTypes) = bodyTypes yml
          translatedInRequest = [field | (field@(tp, _), parts) <- typeParts, tp `elem` requestTypes, T.pack translatedTextType `elem` parts]
          unmarked = [field | (field@(tp, _), parts) <- typeParts, tp `elem` responseTypes, any isTextWord parts]
          listed = concatMap (\(tp, field) -> "  " <> T.unpack tp <> "." <> T.unpack field <> "\n")
      unless (null nullTyped) $
        error $
          filepath
            <> ": the type of these fields is null:\n"
            <> listed nullTyped
            <> "This usually means a YAML tag like `!Text` was written without quotes — "
            <> "the YAML parser strips the tag and leaves the value as null, dropping the type. "
            <> "Quote it: \"!Text\", \"Maybe !Text\" or \"[!Text]\""
      unless (null wrongMarks) $
        error $
          filepath
            <> ": these fields put ! in front of a type that is not Text:\n"
            <> listed wrongMarks
            <> "Only Text takes the mark (\"!Text\", \"Maybe !Text\"); drop it from any other type."
      unless (null translatedInRequest) $
        error $
          filepath
            <> ": these fields of a type that a request takes are "
            <> translatedTextType
            <> ":\n"
            <> listed translatedInRequest
            <> translatedTextType
            <> " is text the backend returns, so a request cannot take it. Use Text in these fields. "
            <> "If a response returns the same type, give the request its own type."
      unless (null unmarked) $
        error $
          filepath
            <> ": a type that a response returns cannot have plain Text fields:\n"
            <> listed unmarked
            <> "Choose one of the two for each field.\n"
            <> "If it is translatable text (for example a title, message, label or description), use the type "
            <> translatedTextType
            <> " and fill it from a translation key:\n"
            <> "    <field>: "
            <> translatedTextType
            <> "\n"
            <> "If it is data (for example a name, id, phone, plate, code or number), mark its Text with ! and quote the type:\n"
            <> "    <field>: \"!Text\""

-- | The spec's types that a request takes and those a response returns, nested types included.
bodyTypes :: Object -> ([Text], [Text])
bodyTypes yml = (reached ownName (bodyWords acc_request ++ bodyWords acc_multipart), reached lastName (bodyWords acc_response))
  where
    typeDefs = maybe [] (map (first toText) . KM.toList) (yml ^? ix acc_types . _Object)
    typeNames = map fst typeDefs
    -- Type names appear in field types and in enum constructors ("Bus BusRideInfo | Car CarRideInfo").
    -- A list arm is a string, or a one-field object whose key is the constructor and whose value is the payload.
    typeWords tp = concat [fieldTypeParts word | (owner, typeDef) <- typeDefs, owner == tp, (_, value) <- mkRawListFromSingleton typeDef, word <- valueTexts value]
    valueTexts value =
      value ^.. _String
        <> value ^.. _Array . traverse . _String
        <> [toText key | Object obj <- value ^.. _Array . traverse, (key, _) <- KM.toList obj]
        <> [text | Object obj <- value ^.. _Array . traverse, (_, String text) <- KM.toList obj]
    moduleName = fromMaybe "" (yml ^? ix acc_module . _String)
    apis = [api | Object method <- yml ^.. ix acc_apis . _Array . traverse, Object api <- KM.elems method]
    helperApis = [api | obj <- apis, Object method <- obj ^.. ix acc_helperApi . _Array . traverse, Object api <- KM.elems method]
    bodyWords key = concatMap fieldTypeParts [tp | api <- apis ++ helperApis, tp <- api ^.. ix key . _Object . ix acc_type . _String]
    -- Names with a module prefix: a response matches on the type name alone, a request only with this module's prefix.
    lastName = T.takeWhileEnd (/= '.')
    ownName word = if word == lastName word || ("." <> moduleName <> "." <> lastName word) `T.isSuffixOf` ("." <> word) then lastName word else word
    reached name = go [] . localTypes
      where
        localTypes = filter (`elem` typeNames) . map name
        go seen [] = seen
        go seen (tp : rest)
          | tp `elem` seen = go seen rest
          | otherwise = go (tp : seen) (rest ++ localTypes (typeWords tp))

-- | Per non-enum type: each field, as (type, field), and its value as parsed.
typeFieldValues :: Maybe Value -> [((Text, Text), Value)]
typeFieldValues (Just (Object obj)) =
  [ ((toText typeName, field), tp)
    | (typeName, typeDef) <- KM.toList obj,
      let fields = mkRawListFromSingleton typeDef,
      "enum" `notElem` map fst fields,
      (field, tp) <- fields,
      field `notElem` ["derive", "recordType", "derive'"]
  ]
typeFieldValues _ = []

-- | Words of a field type and the delimiters between them.
fieldTypeParts :: Text -> [Text]
fieldTypeParts = map T.pack . split (whenElt (`elem` (U.typeDelimiter ++ ","))) . T.unpack

-- | Whole word Text or a name ending in .Text, without the ! mark.
isTextWord :: Text -> Bool
isTextWord word = not ("!" `T.isPrefixOf` word) && (word == "Text" || ".Text" `T.isSuffixOf` word)

-- | Field type without the ! of each "!Text" (Text that holds data).
unmarkText :: Text -> Text
unmarkText = T.concat . map (\part -> maybe part (\word -> if isTextWord word then word else part) (T.stripPrefix "!" part)) . fieldTypeParts

removeSurroundedSpaces :: Text -> Text
removeSurroundedSpaces = removeSpacesBegin . removeSpacesEnd
  where
    removeSpacesBegin str = case T.uncons str of
      Just (' ', subStr) -> removeSpacesBegin subStr
      _ -> str
    removeSpacesEnd str = case T.unsnoc str of
      Just (subStr, ' ') -> removeSpacesEnd subStr
      _ -> str

getOldApiSqlFile :: FilePath -> IO (Maybe MigrationFile)
getOldApiSqlFile filepath = do
  fileExist <- doesFileExist filepath
  if fileExist
    then do
      lastSqlFile <- readFile' filepath -- lazy function readFile caused error: withFile: resource busy (file is locked)
      print ("loading old sql file: " <> filepath :: String)
      pure $
        Just $
          MigrationFile
            { apiMigrationKeys = (decode . LBS.pack) `mapMaybe` (stripPrefix "--" `mapMaybe` lines lastSqlFile),
              rawLastSqlFile = lastSqlFile
            }
    else pure Nothing

stripPrefix :: String -> String -> Maybe String
stripPrefix prefix str = if prefix `isPrefixOf` str then Just $ dropPrefix prefix str else Nothing
