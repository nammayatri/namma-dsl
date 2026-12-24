{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE TemplateHaskell #-}

module NammaDSL.DSL.Syntax.API where

import Control.Lens hiding (noneOf)
import Data.Aeson (FromJSON, Object, ToJSON)
import Data.Default
import Data.Map (Map)
import Data.Set (Set)
import Data.Text (Text)
import GHC.Generics (Generic)
import NammaDSL.Config (ApiKind (..), ApiMigration, GenerationType)
import qualified NammaDSL.DSL.Spec as Spec
import NammaDSL.DSL.Syntax.Common
import NammaDSL.GeneratorCore
import Text.Read (readEither)
import Prelude

data UrlParts
  = UnitPath Text
  | Capture Text Text
  | QueryParam Text Text Bool
  deriving (Show)

data ApiType = GET | POST | PUT | DELETE deriving (Show, Eq)

data AuthType
  = AdminTokenAuth
  | ApiTokenAuth
  | TokenAuth TokenAuthType
  | NoAuth
  | SafetyWebhookAuth DashboardAuthType
  | DashboardAuth DashboardAuthType
  | ApiAuth ServerName ApiEntity UserActionType
  | ApiAuthV2
  | ApiAuthV3
  deriving (Show)

newtype ServerName = ServerName {getServerName :: String}

instance Show ServerName where
  show = (.getServerName)

newtype ApiEntity = ApiEntity {getApiEntity :: String}

instance Show ApiEntity where
  show = (.getApiEntity)

newtype UserActionType = UserActionType {getUserActionType :: String}

instance Show UserActionType where
  show = (.getUserActionType)

data TokenAuthType = RIDER_TYPE | PROVIDER_TYPE deriving (Show)

data DashboardAuthType = DASHBOARD_USER | DASHBOARD_ADMIN | FLEET_OWNER | DASHBOARD_RELEASE_ADMIN | MERCHANT_ADMIN | MERCHANT_MAKER | MERCHANT_CHECKER | MERCHANT_SERVER | MERCHANT_USER | TICKET_DASHBOARD_USER | TICKET_DASHBOARD_ADMIN | TICKET_DASHBOARD_MERCHANT | TICKET_DASHBOARD_ONBOARDING_VERIFIER
  deriving (Show)

data HeaderType = Header Text Text deriving (Show)

data ApiReq = ApiReq Text Text deriving (Show)

data ApiRes = ApiRes
  { _apiResTypeName :: Text,
    _apiResApiType :: Text -- FIXME String
  }
  deriving (Show)

$(makeLenses ''ApiRes)

data ApiParts = ApiTU ApiType [UrlParts] | HeaderT HeaderType | Auth (Maybe AuthType) | Req Text Text | Res Text Text | ModuleName Text deriving (Show)

-- | @cloudIdentifier@ on an endpoint of any method (@body@ is not available on GET): where the request carries the identifier of the
-- thing it is about (@from@: body, query or header; @field@: the dotted body path or the
-- parameter or header name) and how that names the cloud holding the thing (@resolve@:
-- @tagged@ (any id of ours: the cloud digit is read whatever kind of id it is; also the default),
-- @taggedId@, @taggedShortId@, @lookup:<name>@ for a lookup the app registers, or
-- @cloud:AWS@ / @cloud:GCP@ / @cloud:NAMMA@ to always send the request to that cloud, with no
-- identifier). The route type carries it, and the request is handled on that cloud.
data CloudIdentifier = CloudIdentifier
  { _cloudIdFrom :: Text,
    _cloudIdField :: Text,
    _cloudIdResolve :: Text
  }
  deriving (Show)

data ApiTT = ApiTT
  { _urlParts :: [UrlParts],
    _apiType :: ApiType,
    _apiName :: Maybe Text,
    _authType :: Maybe AuthType,
    _header :: [HeaderType],
    _apiMultipartType :: Maybe ApiMultipart,
    _apiReqType :: Maybe ApiReq,
    _apiResType :: ApiRes,
    _apiHelperApi :: Maybe HelperApiTT,
    _apiHelperApiExtra :: HelperApiTTExtra,
    _apiTypeKind :: ApiKind,
    _apiModuleName :: Text,
    _requestValidation :: Maybe Text,
    _apiMigrate :: [ApiMigration],
    _responseHeader :: [HeaderType],
    -- | @appServerHandler: custom@: the application server's DashboardAuth handler
    -- calls a hand-written function instead of the domain handler, for endpoints
    -- whose request needs more than the operator's identity.
    _apiAppServerCustomHandler :: Bool,
    -- | @auditRequestBody: false@: the application server's audit row for this
    -- endpoint carries no request body -- for request types with no HideSecrets
    -- instance, which the dashboards also logged without a body.
    _apiAuditRequestBody :: Bool,
    -- | @s2sAccessible: true@ emits the DashboardUserAuthS2S combinator (accepts a static
    -- server-to-server api-key) instead of DashboardUserAuth. Defaults to False.
    _s2sAccessible :: Bool,
    _actorInfo :: Maybe Text,
    -- | @ownershipcheck: false@: the generated UI API type carries a
    -- @NoOwnershipCheck@ marker, which switches the automatic ownership check
    -- (IsOwner) off for requests to this route. Default true.
    _apiOwnershipCheck :: Bool,
    _apiCloudIdentifier :: Maybe CloudIdentifier
  }
  deriving (Show)

data MigrationFile = MigrationFile
  { apiMigrationKeys :: [ApiMigrationKey],
    rawLastSqlFile :: String
  }
  deriving (Show)

-- depending on this key in sql file we can define that migration already exists
data ApiMigrationKey = ApiMigrationKey
  { schema :: Text,
    api :: Text,
    migration :: Text,
    param :: Maybe Text
  }
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

newtype HelperApiTT = HelperApiTT {_getHelperAPI :: ApiTT}
  deriving (Show)

newtype HelperApiTTExtra = HelperApiTTExtra
  { _urlPartsExtra :: [UrlPartsExtra]
  }
  deriving (Show)

data UrlPartsExtra = QueryParamExtra Text Text Bool
  deriving (Show)

newtype ApiMultipart = ApiMultipart Text
  deriving (Show)

$(makeLenses ''ApiTT)

$(makeLenses ''HelperApiTT)

$(makeLenses ''HelperApiTTExtra)

$(makeLenses ''ApiMigration)

type OverrideDefaultDerive = Bool

-- The last two lists are hideSecrets and forceKeepSecrets. They are not fields.
data TypeObject = TypeObject RecordType (Text, ([(Text, Text)], [Text])) OverrideDefaultDerive [Text] [Text]
  deriving (Show)

data TypesInfo = TypesInfo
  { _typeImports :: [Text],
    _types :: [TypeObject],
    -- Left is a type whose HideSecrets instance is already written. Right is
    -- the audit type of that instance, and it may be the same name.
    _hideSecretsMapping :: [(Text, Text)]
  }
  deriving (Show)

$(makeLenses ''TypesInfo)

data Apis = Apis
  { _moduleName :: Text,
    _apiPrefix :: Maybe Text,
    _helperApiPrefix :: Maybe Text,
    _apis :: [ApiTT],
    _imports :: [Text],
    _specImports :: Spec.SpecImports,
    _importPackageOverrides :: Map String String,
    _apiTypes :: TypesInfo,
    _extraOperations :: [ExtraOperations]
  }
  deriving (Show)

data ExtraOperations = EXTRA_API_TYPES_FILE | EXTRA_API_COMMON_TYPES_FILE deriving (Show, Eq, Read)

extraOperation :: String -> ExtraOperations
extraOperation str = case readEither str of
  Right operation -> operation
  Left _ -> error "Invalid extra operation"

$(makeLenses ''Apis)

type ApisM = BuilderM Apis

data ApiRead = ApiRead
  { apiTypesImportPrefix :: String,
    extraApiTypesImportPrefix :: String,
    extraApiCommonTypesImportPrefix :: String,
    apiServantImportPrefix :: String,
    apiServantDashboardImportPrefix :: String,
    -- Module prefix for the application-server auth tree, emitted alongside the
    -- proxied tree rather than replacing it. See SERVANT_API_DASHBOARD_AUTH.
    apiServantDashboardAuthImportPrefix :: String,
    apiDomainHandlerImportPrefix :: String,
    apiDomainHandlerDashboardImportPrefix :: String,
    apiClientImportPrefix :: String,
    apiDefaultTypeImportMapper :: [(String, String)],
    apiServerName :: Maybe String,
    apiReadKind :: ApiKind,
    apiEndpointPrefix :: Maybe String,
    apiFolderName :: Maybe String,
    apiMigrationParams :: [ApiMigration],
    apiPackageMapping :: [(GenerationType, String)],
    dashboardApiModulePrefix :: String, -- prefix for API.Dashboard module (default: "API.Dashboard")
    serverNameTypeModulePrefix :: String, -- prefix for ServerName type (default: "Domain.Types.ServerName")
    -- Endpoint ids exempt from the `capability` requirement because they were
    -- mapped in bulk when the capability framework landed. Nothing = the spec
    -- has no baseline configured, so the requirement is not enforced at all.
    apiCapabilityBaseline :: Maybe (Set Text),
    apiAppServerDashboardAuth :: Bool,
    isApiTreeClientGenerated :: Bool
  }

data ExtraParseInfo = ExtraParseInfo
  { _yamlObj :: Object,
    _parsedTypesDataNames :: [String]
  }
  deriving (Show)

$(makeLenses ''ExtraParseInfo)

data ApiState = ApiState
  { _apisRes :: Apis,
    _extraParseInfo :: ExtraParseInfo
  }
  deriving (Show)

$(makeLenses ''ApiState)

instance Default ExtraParseInfo where
  def = ExtraParseInfo mempty []

instance Default ApiState where
  def = ApiState def def

instance Default TypesInfo where
  def = TypesInfo [] [] []

-- instance Default ApiRead where
--   def = ApiRead "" "" "" "" "" "" [] Nothing UI Nothing

instance Default Apis where
  def = Apis "" Nothing Nothing [] [] def mempty def []

type ApiParserM = ParserM ApiRead ApiState

newtype ApiTree = ApiTree
  { specModules :: [String]
  }

type ApiTreeM = BuilderM ApiTree
