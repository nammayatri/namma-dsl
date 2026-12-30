module Main where

-- import NammaDSL.App
-- import NammaDSL.DSL.Parser.Storage (SQL_MANIPULATION, sqlCleanedLineParser)
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM_, unless)
import Data.Default (def)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import NammaDSL.Config (ApiKind (..), DefaultImports (..), GenerationType (BEAM_QUERIES))
import NammaDSL.DSL.Parser.API (apiParser')
import NammaDSL.DSL.Parser.Storage (storageParser)
import NammaDSL.DSL.Syntax.API (ApiRead (..))
import NammaDSL.DSL.Syntax.Storage (StorageRead (..))
import NammaDSL.Generator.Haskell.ApiTypes (apiTypesUnits)
import NammaDSL.Generator.Haskell.BeamQueries (BeamQueryCode (..), DefaultQueryCode (..), generateBeamQueries)
import NammaDSL.Generator.Haskell.Common (ApiSignatureUnit (..), ApiUnit (..), signatureTypeTH)
import NammaDSL.Lib.Interpreter (flattenInfixChains, interpreter, interpreterRaw, pprint', separateBracedClauses)
import NammaDSL.Lib.Types (runQ)
import NammaDSL.Utils (dashboardAuthCustomHandlerDirectory)
import System.Directory (removeFile)
import System.IO (IOMode (WriteMode), hClose, hFlush, openFile, stderr)
import Prelude

-- storageYamlFilePath :: FilePath
-- storageYamlFilePath = "./tests/storage.yaml"

-- apiYamlFilePath :: FilePath
-- apiYamlFilePath = "./tests/api.yaml"

-- dashboardApiYamlFilePath :: FilePath
-- dashboardApiYamlFilePath = "./tests/dashboard-api.yaml"

-- generateAllExample :: IO ()
-- generateAllExample = do
--   runStorageGenerator "./tests/dsl-config.dhall" storageYamlFilePath
--   runApiGenerator "./tests/dsl-config.dhall" apiYamlFilePath
--   runApiGenerator "./tests/dsl-config.dhall" dashboardApiYamlFilePath

-- sql :: String -> SQL_MANIPULATION -- Just for quick testing
-- sql = sqlCleanedLineParser

singleEndpointYamlFilePath :: FilePath
singleEndpointYamlFilePath = "./tests/single-endpoint-api.yaml"

-- One endpoint, so the generator emits a hand-written two-clause FromJSON.
-- That is the declaration GHC 9.8's TH printer breaks.
testApiRead :: ApiRead
testApiRead =
  ApiRead
    { apiTypesImportPrefix = "API.Types",
      extraApiTypesImportPrefix = "API.Types.Extra",
      extraApiCommonTypesImportPrefix = "API.Types.Common.Extra",
      apiServantImportPrefix = "API",
      apiServantDashboardImportPrefix = "API.Dashboard",
      apiServantDashboardAuthImportPrefix = "API.Action.Dashboard",
      apiDomainHandlerImportPrefix = "Domain.Action",
      apiDomainHandlerDashboardImportPrefix = "Domain.Action.Dashboard",
      apiClientImportPrefix = "API.Client",
      apiDefaultTypeImportMapper =
        [ ("Text", "Data.Text"),
          ("Int", "Kernel.Prelude"),
          ("Day", "Data.Time"),
          ("UTCTime", "Kernel.Prelude"),
          ("Maybe", "Kernel.Prelude")
        ],
      apiServerName = Nothing,
      apiReadKind = DASHBOARD,
      apiEndpointPrefix = Nothing,
      apiFolderName = Nothing,
      apiMigrationParams = [],
      apiPackageMapping = [],
      dashboardApiModulePrefix = "API.Dashboard",
      serverNameTypeModulePrefix = "Domain.Types.ServerName",
      apiCapabilityBaseline = Nothing :: Maybe (Set.Set T.Text),
      apiAppServerDashboardAuth = False,
      isApiTreeClientGenerated = False
    }

main :: IO ()
main = do
  -- Uncomment for a local generation run, and leave it commented in commits.
  -- The nammayatri flake builds this suite with namma-dsl: `check` is not
  -- disabled, unlike the packages that set `check = false`. An uncommented
  -- call would run the generators while that dependency is built and write
  -- into src-read-only folder.
  -- generateAllExample
  checkInfixChains
  checkMixedFixity
  checkArrowTuple
  checkMaybeSignature
  checkDashboardAuthCustomDir
  checkWhereIsNotAClause
  checkExistenceQueries
  checkInBatchQueries
  checkInBatchValidation
  compareSingleEndpointPrint

inBatchStorageRead :: StorageRead
inBatchStorageRead = def {domainTypeModulePrefix = "Domain.Types", beamTypeModulePrefix = "Storage.Beam", queryModulePrefix = "Storage.Queries", sqlMapper = [("Text", "text"), ("Bool", "boolean")], storageDefaultTypeImportMapper = [("Text", "Kernel.Prelude"), ("Bool", "Kernel.Prelude"), ("Id", "Kernel.Types.Id")]}

checkInBatchQueries :: IO ()
checkInBatchQueries = do
  tableDefs <- storageParser inBatchStorageRead "./tests/in-batch-query.yaml"
  src <- case generateBeamQueries (DefaultImports [] [] [] BEAM_QUERIES) inBatchStorageRead <$> tableDefs of
    [DefaultQueryFile code] -> pure $ unwords $ words $ show $ readOnlyCode code
    _ -> fail "expected one plain query module"
  let section name = T.unpack $ T.take 520 $ snd $ T.breakOn (T.pack (name <> " ::")) $ T.pack src
      plain = section "findAllByDriverIds"
      renamed = section "findAllByRenamedDriverIds"
  putStrLn plain
  putStrLn renamed
  check "takes a list of ids" $ "[Kernel.Types.Id.Id Domain.Types.Vehicle.Vehicle] ->" `isInfixOf` plain
  check "returns a list" $ "m [Domain.Types.Vehicle.Vehicle]" `isInfixOf` plain
  check "calls findAllWithKVInBatch with the clause" $ "findAllWithKVInBatch [Se.Is Beam.driverId $ Se.In (Kernel.Types.Id.getId <$> driverId)] Beam.driverId" `isInfixOf` plain
  check "builds the clause for the missing keys" $ "missedKeys -> [Se.Is Beam.driverId $ Se.In missedKeys]" `isInfixOf` plain
  check "an empty list returns no rows without the call" $ "if null driverId then pure [] else findAllWithKVInBatch" `isInfixOf` plain
  check "uses the renamed argument" $ "Beam.driverId (Kernel.Types.Id.getId <$> driverIds)" `isInfixOf` renamed
  where
    check msg ok = unless ok $ fail ("FAILED: " <> msg)

-- Anything but a plain IN list on a single Text primary key must stop the generator.
checkInBatchValidation :: IO ()
checkInBatchValidation = do
  good <- readFile "./tests/in-batch-query.yaml"
  let header = unlines $ takeWhile (/= "  queries:") $ lines good
      compositeHeader = T.unpack $ T.replace (T.pack "registrationNo: SecondaryKey") (T.pack "registrationNo: PrimaryKey") $ T.pack header
      noKeyHeader = T.unpack $ T.replace (T.pack "    driverId: PrimaryKey\n") T.empty $ T.pack header
      boolKeyHeader = T.unpack $ T.replace (T.pack "driverId: Id Vehicle") (T.pack "driverId: Bool") $ T.pack header
      query rest = unlines $ ["  queries:", "    badQuery:", "      kvFunction: findAllWithKVInBatch"] <> map ("      " <>) rest
      inKey = ["where:", "  in: [driverId]"]
      cases =
        [ ("secondary key", "only `in: driverId`", header <> query ["where:", "  in: [registrationNo]"]),
          ("eq on the primary key", "only `in: driverId`", header <> query ["where: driverId"]),
          ("negated list", "only `in: driverId`", header <> query ["where:", "  not_in: [driverId]"]),
          ("extra filter", "only `in: driverId`", header <> query ["where:", "  and:", "    - in: [driverId]", "    - active"]),
          ("or clause", "only `in: driverId`", header <> query ["where:", "  or:", "    - in: [driverId]", "    - registrationNo"]),
          ("no where clause", "only `in: driverId`", header <> query []),
          ("params", "takes no params", header <> query (["params: [active]"] <> inKey)),
          ("orderBy", "invalid kv function for ordered query", header <> query (inKey <> ["orderBy: registrationNo"])),
          ("full object", "not the full object", header <> query (inKey <> ["fullObjectAsParam: true"])),
          ("composite primary key", "composite primary key", compositeHeader <> query inKey),
          ("no primary key", "no primary key", noKeyHeader <> query inKey),
          ("primary key that is not Text", "plain Text column", boolKeyHeader <> query inKey)
        ]
  forM_ cases $ \(name, expected, yaml) -> do
    let path = "./tests/in-batch-invalid.tmp.yaml"
    writeFile path yaml
    (result, output) <- withStderr $ try (storageParser inBatchStorageRead path >>= \defs -> evaluate (length (show defs)))
    removeFile path
    case result :: Either SomeException Int of
      Right _ -> fail ("FAILED: accepted an invalid query: " <> name)
      Left err -> unless (expected `isInfixOf` (output <> show err)) $ fail ("FAILED: wrong error for " <> name <> ": " <> output <> show err)
  where
    -- The parser prints its error to stderr and exits, so the message has to be read from there.
    withStderr :: IO a -> IO (a, String)
    withStderr action = do
      let logPath = "./tests/in-batch-stderr.tmp"
      hFlush stderr
      saved <- hDuplicate stderr
      logHandle <- openFile logPath WriteMode
      hDuplicateTo logHandle stderr
      hClose logHandle
      res <- action
      hFlush stderr
      hDuplicateTo saved stderr
      hClose saved
      output <- readFile logPath
      _ <- evaluate (length output)
      removeFile logPath
      pure (res, output)

checkExistenceQueries :: IO ()
checkExistenceQueries = do
  let storageRead = def {domainTypeModulePrefix = "Domain.Types", beamTypeModulePrefix = "Storage.Beam", queryModulePrefix = "Storage.Queries", sqlMapper = [("Text", "text"), ("UTCTime", "timestamp with time zone")], storageDefaultTypeImportMapper = [("Text", "Kernel.Prelude"), ("Maybe", "Kernel.Prelude"), ("UTCTime", "Kernel.Prelude")]}
  tableDefs <- storageParser storageRead "./tests/existence-query.yaml"
  src <- case generateBeamQueries (DefaultImports [] [] [] BEAM_QUERIES) storageRead <$> tableDefs of
    [DefaultQueryFile code] -> pure $ unwords $ words $ show $ readOnlyCode code
    _ -> fail "expected one plain query module"
  let section name = T.unpack $ T.take 700 $ snd $ T.breakOn (T.pack (name <> " ::")) $ T.pack src
      byStatus = takeWhile (/= '#') $ section "existsByDriverIdAndStatus"
      active = takeWhile (/= '#') $ section "existsActiveByDriverId"
  putStrLn byStatus
  putStrLn active
  check "existence query returns Bool" $ "m Bool" `isInfixOf` byStatus
  check "existence query calls atLeastOneExist" $ "atLeastOneExist [" `isInfixOf` byStatus
  check "_now is bound when the where clause uses it" $ "_now <- getCurrentTime" `isInfixOf` active
  check "_now is not a parameter" $ "existsActiveByDriverId driverId =" `isInfixOf` active
  where
    check msg ok = unless ok $ fail msg

compareSingleEndpointPrint :: IO ()
compareSingleEndpointPrint = do
  (_, apiDef) <- apiParser' testApiRead singleEndpointYamlFilePath
  -- The API_TYPES body as TH prints it, and as the generator writes it.
  -- A single-endpoint module is the case GHC 9.8 breaks: its FromJSON has two
  -- clauses inside `where { ... }` and the raw print has no semicolon.
  let unit = apiTypesUnits testApiRead
      before = fromMaybe "" (interpreterRaw apiDef unit)
      after = fromMaybe "" (interpreter apiDef unit)
      beforeClauses = parseJsonClauses before
      afterClauses = parseJsonClauses after
  putStrLn "parseJSON before:"
  putStrLn (unlines beforeClauses)
  putStrLn "parseJSON after:"
  putStrLn (unlines afterClauses)
  -- The first FromJSON in the module is the derived instance on the response
  -- record. The broken print is the later hand-written two-clause parseJSON.
  putStrLn ":> before:"
  putStrLn (unlines (filter (":>" `isInfixOf`) (lines before)))
  putStrLn ":> after:"
  putStrLn (unlines (filter (":>" `isInfixOf`) (lines after)))
  check "generated module has no two-clause parseJSON" $
    length beforeClauses >= 2 && any ("parseJSON _" `isInfixOf`) beforeClauses
  check "semicolon was not inserted on the first parseJSON clause" $
    case (beforeClauses, afterClauses) of
      (beforeClause : _, afterClause : _) -> endsWithSemi afterClause && not (endsWithSemi beforeClause)
      _ -> False
  check "parseJSON clauses differ by more than the semicolon" $
    map (filter (/= ';')) afterClauses == map (filter (/= ';')) beforeClauses
  check "raw print has no nested :>" $
    hasNestedOp ":>" before
  check "fixed print still nests :>" $
    not (hasNestedOp ":>" after)
  where
    check msg ok = unless ok $ fail msg
    parseJsonClauses src = takeWhile ("parseJSON" `isInfixOf`) $ dropWhile (not . ("parseJSON" `isInfixOf`)) (lines src)
    endsWithSemi line = not (null line) && last (trimEnd line) == ';'
    trimEnd = reverse . dropWhile isSpace' . reverse
    isSpace' c = c == ' ' || c == '\t' || c == '\n' || c == '\r'
    hasNestedOp op src = go src
      where
        go [] = False
        go rest
          | op `isPrefixOf` rest =
            case dropWhile isSpace' (drop (length op) rest) of
              '(' : _ -> True
              _ -> go (drop 1 rest)
          | otherwise = go (drop 1 rest)

-- The Read instance of a folder UserActionType is one equation whose local
-- where starts the next line and itself contains '='. That where must stay
-- attached to readsPrec. Two parseJSON equations still need a semicolon.
checkWhereIsNotAClause :: IO ()
checkWhereIsNotAClause = do
  let src =
        unlines
          [ "instance Text.Read.Read T",
            "    where {readsPrec d' = Text.Read.readParen (d' > app_prec) expr",
            "                         where {app_prec = 10",
            "                                stripPrefix pref r = expr}}",
            "instance FromJSON T",
            "    where {parseJSON (String s) = pure C",
            "           parseJSON _ = fail \"expected\"}"
          ]
      fixed = separateBracedClauses src
  putStrLn "where before:"
  putStrLn src
  putStrLn "where after:"
  putStrLn fixed
  check "semicolon before inner where" $ not (";\n                         where" `isInfixOf` fixed)
  check "semicolon between where bindings" $ "app_prec = 10;" `isInfixOf` fixed
  check "semicolon between parseJSON clauses" $ "pure C;" `isInfixOf` fixed
  where
    check msg ok = unless ok $ fail msg

checkInfixChains :: IO ()
checkInfixChains = do
  let chain = "\"list\" :> (QueryParam \"a\" T :> (MandatoryQueryParam \"personId\" (Kernel.Types.Id.Id Person) :> Get '[JSON] R))"
      mixed = "\"communication\" :> (Post :<|> (Get :<|> Info))"
      flatChain = "\"list\" :> QueryParam \"a\" T :> MandatoryQueryParam \"personId\" (Kernel.Types.Id.Id Person) :> Get '[JSON] R"
      flatMixed = "\"communication\" :> (Post :<|> Get :<|> Info)"
  check ":> chain" (flattenInfixChains chain) flatChain
  check ":<|> grouped under :>" (flattenInfixChains mixed) flatMixed
  where
    check msg got want =
      unless (got == want) $
        fail (msg <> "\n got:  " <> got <> "\n want: " <> want)

-- `:>` (infixr 4) and `:<|>` (infixr 3) flatten. `->` (infixr 0) is looser than
-- both, so `(a -> b)` under `:<|>` stays, and so does `:<|>` under `:>`.
checkMixedFixity :: IO ()
checkMixedFixity = do
  let src = "(TokenAuth :> \"wmb\" :> Get '[JSON] R) :<|> ((TokenAuth :> \"wmb\" :> Post '[JSON] S) :<|> ((a -> b) :<|> (\"p\" :> (A :<|> B))))"
      want = "TokenAuth :> \"wmb\" :> Get '[JSON] R :<|> TokenAuth :> \"wmb\" :> Post '[JSON] S :<|> (a -> b) :<|> \"p\" :> (A :<|> B)"
  check "mixed :> :<|> ->" (flattenInfixChains src) want
  where
    check msg got want =
      unless (got == want) $
        fail (msg <> "\n got:  " <> got <> "\n want: " <> want)

-- Maybe is an application. An atomic argument needs no parentheses; a
-- compound argument does.
checkMaybeSignature :: IO ()
checkMaybeSignature = do
  check "atomic Maybe has no parens" (printed queryInt) "Kernel.Prelude.Maybe Kernel.Prelude.Int"
  check "compound Maybe keeps parens" (printed headerId) "Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person)"
  check "mandatory query is not Maybe" (printed mandatoryInt) "Kernel.Prelude.Int"
  where
    printed = pprint' . runQ () . signatureTypeTH
    queryInt = ApiSignatureUnit (QueryParamUnit "limit") "Kernel.Prelude.Int"
    headerId = ApiSignatureUnit (HeaderUnit "h") "Kernel.Types.Id.Id Domain.Types.Person.Person"
    mandatoryInt = ApiSignatureUnit (MandatoryQueryParamUnit "limit") "Kernel.Prelude.Int"
    check msg got want =
      unless (got == want) $
        fail (msg <> "\n got:  " <> got <> "\n want: " <> want)

-- src-read-only/API/Action/DashboardAuth/X becomes src/Domain/Action/DashboardAuth/X.
checkDashboardAuthCustomDir :: IO ()
checkDashboardAuthCustomDir =
  check
    "dashboard auth domain dir"
    ( dashboardAuthCustomHandlerDirectory
        "/repo/Backend/app/Main/src-read-only/API/Action/DashboardAuth/Management"
        "API.Action.DashboardAuth.Management"
        "Domain.Action.DashboardAuth.Management"
    )
    "/repo/Backend/app/Main/src/Domain/Action/DashboardAuth/Management"
  where
    check msg got want =
      unless (got == want) $
        fail (msg <> "\n got:  " <> got <> "\n want: " <> want)

-- A tuple is not an operator, so its parentheses stay. The arrow chain on the
-- right is infixr, so the nested pair goes.
checkArrowTuple :: IO ()
checkArrowTuple = do
  let src = "(A, B, C) -> (D -> E)"
      want = "(A, B, C) -> D -> E"
  check "tuple stays, arrow chain flattens" (flattenInfixChains src) want
  where
    check msg got want =
      unless (got == want) $
        fail (msg <> "\n got:  " <> got <> "\n want: " <> want)
