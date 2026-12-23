{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module NammaDSL.Config where

import Control.Lens
import qualified Data.Text as T
import Dhall (FromDhall)
import GHC.Generics
import System.FilePath
import Prelude

data GenerationType
  = SERVANT_API
  | SERVANT_API_DASHBOARD
  | SERVANT_API_DASHBOARD_AUTH
  | API_TREE
  | API_TREE_DASHBOARD
  | API_TREE_DASHBOARD_AUTH
  | API_TREE_COMMON
  | API_TREE_CLIENT
  | API_TYPES
  | DOMAIN_HANDLER
  | DOMAIN_HANDLER_DASHBOARD
  | BEAM_QUERIES
  | CACHED_QUERIES
  | BEAM_TABLE
  | DOMAIN_TYPE
  | SQL
  | PURE_SCRIPT_FRONTEND
  | CONFIG_PILOT
  deriving (Generic, Show, Eq, FromDhall)

data InputPath = InputPath
  { _api :: FilePath,
    _storage :: FilePath
  }
  deriving (Generic, Show, FromDhall)

$(makeLenses ''InputPath)

data OutputPath = OutputPath
  { _apiRelatedTypes :: FilePath,
    _extraApiRelatedTypes :: FilePath,
    _extraApiRelatedCommonTypes :: FilePath,
    _beamQueries :: FilePath,
    _extraBeamQueries :: FilePath,
    _cachedQueries :: FilePath,
    _extraCachedQueries :: FilePath,
    _beamTable :: FilePath,
    _domainHandler :: FilePath,
    _domainHandlerDashboard :: FilePath,
    _domainType :: FilePath,
    _servantApi :: FilePath,
    _servantApiDashboard :: FilePath,
    _servantApiDashboardAuth :: FilePath,
    _servantApiClient :: FilePath,
    _sql :: [(FilePath, String)],
    _purescriptFrontend :: FilePath,
    _configPilot :: FilePath
  }
  deriving (Generic, Show, FromDhall)

$(makeLenses ''OutputPath)

data StorageConfig = StorageConfig
  { _sqlTypeMapper :: [(String, String)],
    _extraDefaultFields :: [(String, String)],
    _defaultCachedQueryKeyPrefix :: String,
    _cacheFlowType :: Maybe String,
    -- Names added to the PII floor in 'NammaDSL.DSL.Parser.Pii'. They cannot
    -- replace or remove that floor; an empty list adds nothing.
    _extraPiiFieldNames :: [String]
  }
  deriving (Generic, Show, FromDhall)

$(makeLenses ''StorageConfig)

data DefaultImports = DefaultImports
  { _qualifiedImports :: [String],
    _simpleImports :: [String],
    _packageImports :: [PackageImport],
    _generationType :: GenerationType
  }
  deriving (Generic, Show, FromDhall)

data PackageImport = PackageImport
  { _importType :: ImportType,
    _importPackageName :: String,
    _importModuleName :: String
  }
  deriving (Generic, Show, FromDhall, Eq)

data ImportType = SIMPLE | QUALIFIED
  deriving (Generic, Show, FromDhall, Eq)

data AppConfigs = AppConfigs
  { _output :: OutputPath,
    _defaultTypeImportMapper :: [(String, String)],
    _defaultImports :: [DefaultImports],
    _storageConfig :: StorageConfig,
    _generate :: [GenerationType],
    _apiKind :: ApiKind,
    _serverName :: Maybe String, -- required for dashboard client calls
    _endpointPrefix :: Maybe String,
    _folderName :: Maybe String,
    _migrationParams :: [ApiMigration],
    _packageMapping :: [(GenerationType, String)],
    _apiDashboardPrefix :: Maybe String, -- prefix for API.Dashboard module (default: "API.Dashboard")
    _serverNameTypePrefix :: Maybe String, -- prefix for ServerName type (default: "Domain.Types.ServerName")
    -- Path to the capability baseline: the endpoint ids that already have a
    -- capability_endpoint row and so predate the `capability` migration. When
    -- set, every dashboard endpoint NOT listed there must declare
    -- `migrate: capability:` or codegen fails. None = no enforcement, which is
    -- what every non-dashboard spec wants.
    _capabilityBaseline :: Maybe String,
    -- Emit per-endpoint dashboard auth on the APPLICATION SERVER side, so the
    -- app server authorizes the request itself instead of trusting the
    -- dashboard to have done it.
    --
    -- Opt-in per spec folder, and not free: the app server's API type is also
    -- what the dashboard derives its client from, so turning this on for a
    -- folder changes that contract and the folder must be cut over to direct
    -- traffic at the same time. Nothing/False = today's behaviour.
    _appServerDashboardAuth :: Maybe Bool
  }
  deriving (Generic, Show, FromDhall)

data ApiKind = UI | DASHBOARD
  deriving (Generic, Show, FromDhall, Eq)

data ApiMigration = ApiMigration
  { _migrationName :: T.Text, -- FIXME String
    _migrationParam :: Maybe T.Text -- in general it can be JSON Value, for now String and Null supported
  }
  deriving (Generic, Show, FromDhall)

$(makeLenses ''AppConfigs)
