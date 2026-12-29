module Main where

-- import NammaDSL.App
-- import NammaDSL.DSL.Parser.Storage (SQL_MANIPULATION, sqlCleanedLineParser)
import Control.Exception (ErrorCall (..), evaluate, try)
import Control.Lens ((^.))
import Control.Monad (unless)
import Control.Monad.Writer (execWriterT)
import Data.Aeson (Value (..))
import Data.Aeson.Key (fromText)
import qualified Data.Aeson.KeyMap as KM
import Data.Default (def)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Vector as V
import Language.Haskell.Meta.Parse (parseExp)
import qualified Language.Haskell.TH as TH
import NammaDSL.Config (ApiKind (..), DefaultImports (..), GenerationType (BEAM_QUERIES))
import NammaDSL.DSL.Parser.API (apiParser')
import NammaDSL.DSL.Parser.Enum (readEnum)
import NammaDSL.DSL.Parser.HideSecrets (SecretMapping, checkHideSecrets, hideSecretsExtensions, reachable)
import NammaDSL.DSL.Parser.Pii (expandNotEncryptedField, isPiiFieldNameWith, notEncryptedPlaintextWarning, plaintextPiiFields)
import NammaDSL.DSL.Parser.Storage (defaultEncryptedBeamTypes, defaultEncryptedFromTType, defaultEncryptedToTTypes, defaultFallbackFromTType, encryptExistingBeamError, encryptExistingTypeError, fallbackDomainType, fallbackWithoutEncryptExistingError, legacyDecQueryParamError, storageParser)
import NammaDSL.DSL.Syntax.API (ApiRead (..), Apis, TypeObject (..), apiTypes, hideSecretsMapping, types)
import NammaDSL.DSL.Syntax.Common (RecordType (..))
import NammaDSL.DSL.Syntax.Storage (BeamField (..), FieldConstraint (NotNull), FieldDef (..), Operator (Eq), Param (Variable), QueryParam (..), SqlFieldUpdates (DropNotNull), StorageRead (..), TFType (PureT), TableDef, TransformerFunction (..), WhereClause (Leaf))
import NammaDSL.Generator.Haskell.ApiTypes (apiTypesUnits, generateHaskellTypes)
import NammaDSL.Generator.Haskell.BeamQueries (BeamQueryCode (..), DefaultQueryCode (..), forceEncryptCreateStmt, generateBeamQueries, generateClause, generateQueryParams)
import NammaDSL.Generator.Haskell.Common (ApiSignatureUnit (..), ApiUnit (..), signatureTypeTH)
import NammaDSL.Generator.SQL.Table (whichChanges)
import NammaDSL.Lib.Interpreter (flattenInfixChains, interpreter, interpreterRaw, pprint', separateBracedClauses)
import NammaDSL.Lib.TH (fieldExpW, pprintE, recConEW, recWildCardsEW)
import NammaDSL.Lib.Types (runQ)
import NammaDSL.Utils (dashboardAuthCustomHandlerDirectory)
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

failures :: IO (IORef Int)
failures = newIORef 0

check :: (Eq a, Show a) => IORef Int -> String -> a -> a -> IO ()
check failed msg got want =
  unless (got == want) $ do
    modifyIORef' failed (+ 1)
    putStrLn ("FAIL  " <> msg)
    putStrLn (" got:  " <> show got)
    putStrLn (" want: " <> show want)

failCheck :: IORef Int -> String -> IO ()
failCheck failed msg = do
  modifyIORef' failed (+ 1)
  putStrLn ("FAIL  " <> msg)

raises :: IORef Int -> T.Text -> T.Text -> IO ()
raises failed src needle = do
  result <- try (evaluate (T.length (readEnum (String src))))
  case result of
    Left (ErrorCall msg)
      | T.unpack needle `isInfixOf` msg -> pure ()
      | otherwise ->
        failCheck failed (T.unpack src <> "\n got:  " <> msg <> "\n want: " <> T.unpack needle)
    Right _ ->
      failCheck failed (T.unpack src <> "\n expected an error containing " <> T.unpack needle)

main :: IO ()
main = do
  -- Uncomment for a local generation run, and leave it commented in commits.
  -- The nammayatri flake builds this suite with namma-dsl: `check` is not
  -- disabled, unlike the packages that set `check = false`. An uncommented
  -- call would run the generators while that dependency is built and write
  -- into src-read-only folder.
  -- generateAllExample
  failed <- failures
  checkInfixChains failed
  checkMixedFixity failed
  checkArrowTuple failed
  checkMaybeSignature failed
  checkDashboardAuthCustomDir failed
  checkWhereIsNotAClause failed
  checkExistenceQueries failed
  compareSingleEndpointPrint failed
  checkPiiFieldNames failed
  checkNotEncryptedField failed
  checkEncryptedColumnDefaults failed
  checkEncryptedUpdateSets failed
  checkEncryptExisting failed
  checkEncryptExistingUpdateSets failed
  checkEncryptExistingCreate failed
  checkEncryptExistingDropNotNull failed
  checkEncryptExistingFind failed
  checkHideSecretsSpec failed
  checkReadEnum failed
  checkPprintE failed
  checkRecWildCardsEW failed
  failedCount <- readIORef failed
  unless (failedCount == 0) $
    fail (show failedCount <> " checks failed")

checkExistenceQueries :: IORef Int -> IO ()
checkExistenceQueries failed = do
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
  check failed "existence query returns Bool" ("m Bool" `isInfixOf` byStatus) True
  check failed "existence query calls atLeastOneExist" ("atLeastOneExist [" `isInfixOf` byStatus) True
  check failed "_now is bound when the where clause uses it" ("_now <- getCurrentTime" `isInfixOf` active) True
  check failed "_now is not a parameter" ("existsActiveByDriverId driverId =" `isInfixOf` active) True

compareSingleEndpointPrint :: IORef Int -> IO ()
compareSingleEndpointPrint failed = do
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
  check failed "generated module has no two-clause parseJSON" (length beforeClauses >= 2 && any ("parseJSON _" `isInfixOf`) beforeClauses) True
  check
    failed
    "semicolon was not inserted on the first parseJSON clause"
    ( case (beforeClauses, afterClauses) of
        (beforeClause : _, afterClause : _) -> endsWithSemi afterClause && not (endsWithSemi beforeClause)
        _ -> False
    )
    True
  check failed "parseJSON clauses differ by more than the semicolon" (map (filter (/= ';')) afterClauses) (map (filter (/= ';')) beforeClauses)
  check failed "raw print has no nested :>" (hasNestedOp ":>" before) True
  check failed "fixed print still nests :>" (hasNestedOp ":>" after) False
  where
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
checkWhereIsNotAClause :: IORef Int -> IO ()
checkWhereIsNotAClause failed = do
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
  check failed "semicolon before inner where" (not (";\n                         where" `isInfixOf` fixed)) True
  check failed "semicolon between where bindings" ("app_prec = 10;" `isInfixOf` fixed) True
  check failed "semicolon between parseJSON clauses" ("pure C;" `isInfixOf` fixed) True

checkInfixChains :: IORef Int -> IO ()
checkInfixChains failed = do
  let chain = "\"list\" :> (QueryParam \"a\" T :> (MandatoryQueryParam \"personId\" (Kernel.Types.Id.Id Person) :> Get '[JSON] R))"
      mixed = "\"communication\" :> (Post :<|> (Get :<|> Info))"
      flatChain = "\"list\" :> QueryParam \"a\" T :> MandatoryQueryParam \"personId\" (Kernel.Types.Id.Id Person) :> Get '[JSON] R"
      flatMixed = "\"communication\" :> (Post :<|> Get :<|> Info)"
  check failed ":> chain" (flattenInfixChains chain) flatChain
  check failed ":<|> grouped under :>" (flattenInfixChains mixed) flatMixed

-- `:>` (infixr 4) and `:<|>` (infixr 3) flatten. `->` (infixr 0) is looser than
-- both, so `(a -> b)` under `:<|>` stays, and so does `:<|>` under `:>`.
checkMixedFixity :: IORef Int -> IO ()
checkMixedFixity failed = do
  let src = "(TokenAuth :> \"wmb\" :> Get '[JSON] R) :<|> ((TokenAuth :> \"wmb\" :> Post '[JSON] S) :<|> ((a -> b) :<|> (\"p\" :> (A :<|> B))))"
      want = "TokenAuth :> \"wmb\" :> Get '[JSON] R :<|> TokenAuth :> \"wmb\" :> Post '[JSON] S :<|> (a -> b) :<|> \"p\" :> (A :<|> B)"
  check failed "mixed :> :<|> ->" (flattenInfixChains src) want

-- Maybe is an application. An atomic argument needs no parentheses; a
-- compound argument does.
checkMaybeSignature :: IORef Int -> IO ()
checkMaybeSignature failed = do
  check failed "atomic Maybe has no parens" (printed queryInt) "Kernel.Prelude.Maybe Kernel.Prelude.Int"
  check failed "compound Maybe keeps parens" (printed headerId) "Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person)"
  check failed "mandatory query is not Maybe" (printed mandatoryInt) "Kernel.Prelude.Int"
  where
    printed = pprint' . runQ () . signatureTypeTH
    queryInt = ApiSignatureUnit (QueryParamUnit "limit") "Kernel.Prelude.Int"
    headerId = ApiSignatureUnit (HeaderUnit "h") "Kernel.Types.Id.Id Domain.Types.Person.Person"
    mandatoryInt = ApiSignatureUnit (MandatoryQueryParamUnit "limit") "Kernel.Prelude.Int"

-- src-read-only/API/Action/DashboardAuth/X becomes src/Domain/Action/DashboardAuth/X.
checkDashboardAuthCustomDir :: IORef Int -> IO ()
checkDashboardAuthCustomDir failed =
  check
    failed
    "dashboard auth domain dir"
    ( dashboardAuthCustomHandlerDirectory
        "/repo/Backend/app/Main/src-read-only/API/Action/DashboardAuth/Management"
        "API.Action.DashboardAuth.Management"
        "Domain.Action.DashboardAuth.Management"
    )
    "/repo/Backend/app/Main/src/Domain/Action/DashboardAuth/Management"

isPiiFieldName :: T.Text -> Bool
isPiiFieldName = isPiiFieldNameWith []

-- Floor names are a camelCase suffix. Extra names only add to that floor.
-- A field already in the grandfather set is an old column and is left alone.
checkPiiFieldNames :: IORef Int -> IO ()
checkPiiFieldNames failed = do
  check failed "panNumber is a floor name" (isPiiFieldName "panNumber") True
  check failed "customerMobileNumber ends with mobileNumber" (isPiiFieldName "customerMobileNumber") True
  check failed "firstName is a plaintext candidate" (isPiiFieldName "firstName") True
  check failed "payoutVpa is a plaintext candidate" (isPiiFieldName "payoutVpa") True
  check failed "panImageId does not end with panNumber" (isPiiFieldName "panImageId") False
  check failed "mobileCountryCode does not end with mobileNumber" (isPiiFieldName "mobileCountryCode") False
  check failed "panNumberHash is the hash column" (isPiiFieldName "panNumberHash") False
  check failed "fleetName is not a person name" (isPiiFieldName "fleetName") False
  check failed "details is not in the floor" (isPiiFieldName "details") False
  check failed "an extra name is not in the floor" (isPiiFieldName "middleName") False
  check failed "an extra name matches only when listed" (isPiiFieldNameWith ["middleName"] "middleName") True
  check failed "the floor still matches when the extra list is empty" (isPiiFieldNameWith [] "email") True
  check failed "new plain Text is rejected" (bad "panNumber" "Text") True
  check failed "new Maybe Text is rejected" (bad "email" "Maybe Text") True
  check failed "new String is rejected" (bad "email" "String") True
  check failed "new Maybe String is rejected" (bad "email" "Maybe String") True
  check failed "new [Text] is rejected" (bad "email" "[Text]") True
  check failed "new Maybe [Text] is rejected" (bad "email" "Maybe [Text]") True
  check failed "new [String] is rejected" (bad "mobileNumber" "[String]") True
  check failed "new ByteString is rejected" (bad "apiKey" "ByteString") True
  check failed "new Maybe ByteString is rejected" (bad "apiKey" "Maybe ByteString") True
  check failed "new ShortByteString is rejected" (bad "qrToken" "ShortByteString") True
  check failed "new NonEmpty Text is rejected" (bad "email" "NonEmpty Text") True
  check failed "qualified Text is rejected" (bad "email" "Kernel.Prelude.Text") True
  check failed "EncryptedHashedField is not plain Text" (bad "panNumber" "Maybe (EncryptedHashedField e Text)") False
  check failed "EncryptedHashedWithFallbackField is not plain Text" (bad "email" "EncryptedHashedWithFallbackField e Text") False
  check failed "EncryptedField is not plaintext" (bad "email" "Maybe (EncryptedField 'AsEncrypted Text)") False
  check failed "a list of ids is not plaintext" (bad "email" "[Id Person]") False
  check failed "a map of Text is not a plaintext scalar" (bad "email" "Map Text Text") False
  check failed "a field already in HEAD is kept" (grandfathered "email" "Maybe Text") False
  check failed "extra name rejects new Text" (withExtra "middleName" "Text") True
  check failed "extra name does nothing while the list is empty" (bad "middleName" "Text") False
  check failed "NotEncryptedField is an allowed PII type" (bad "panNumber" "NotEncryptedField") False
  check failed "Maybe NotEncryptedField is an allowed PII type" (bad "email" "Maybe NotEncryptedField") False
  where
    bad = violation []
    withExtra field typ = violation ["middleName"] field typ
    grandfathered field typ = not (null (plaintextPiiFields [] (Set.singleton ("Person", field)) [("Person", field, typ)]))
    violation extra field typ = not (null (plaintextPiiFields extra Set.empty [("Person", field, typ)]))

-- NotEncryptedField is a mark. It becomes Text; EncryptedHashedField stays.
checkNotEncryptedField :: IORef Int -> IO ()
checkNotEncryptedField failed = do
  check failed "mark expands to Text" (expand "NotEncryptedField") ("Text", True)
  check failed "Maybe mark expands to Maybe Text" (expand "Maybe NotEncryptedField") ("Maybe Text", True)
  check failed "parenthesised mark expands to Maybe (Text)" (expand "Maybe (NotEncryptedField)") ("Maybe (Text)", True)
  check failed "EncryptedHashedField is unchanged" (expand "Maybe (EncryptedHashedField e Text)") ("Maybe (EncryptedHashedField e Text)", False)
  check failed "plain Text is unchanged" (expand "Text") ("Text", False)
  check failed "warning names the table and the field" ("Person.panNumber" `T.isInfixOf` notEncryptedPlaintextWarning "Person" "panNumber") True
  where
    expand = expandNotEncryptedField

-- One YAML type line. Strict and Maybe each get their own columns and fromTType.
checkEncryptedColumnDefaults :: IORef Int -> IO ()
checkEncryptedColumnDefaults failed = do
  check failed "strict columns are Text and DbHash" (defaultEncryptedBeamTypes "EncryptedHashedField e Text") ("Text", "Kernel.External.Encryption.DbHash")
  check failed "Maybe columns are Maybe Text and Maybe DbHash" (defaultEncryptedBeamTypes "Maybe (EncryptedHashedField e Text)") ("Maybe Text", "Maybe Kernel.External.Encryption.DbHash")
  check failed "strict fromTType uses the constructor" (defaultEncryptedFromTType "EncryptedHashedField e Text" "panNumber") "EncryptedHashed (Encrypted panNumberEncrypted) panNumberHash|E"
  check failed "Maybe fromTType uses the applicative form" (defaultEncryptedFromTType "Maybe (EncryptedHashedField e Text)" "panNumber") "(EncryptedHashed . Encrypted <$> panNumberEncrypted) <*> panNumberHash|E"

-- One update parameter becomes Se.Set on both columns, using that column's toTType.
checkEncryptedUpdateSets :: IORef Int -> IO ()
checkEncryptedUpdateSets failed = do
  check failed "strict update sets use &" (printed "EncryptedHashedField e Text") "[Se.Set Beam.panNumberEncrypted (((panNumber & unEncrypted . encrypted))), Se.Set Beam.panNumberHash ((panNumber & hash))]"
  check failed "Maybe update sets use <&>" (printed "Maybe (EncryptedHashedField e Text)") "[Se.Set Beam.panNumberEncrypted (((panNumber <&> unEncrypted . encrypted))), Se.Set Beam.panNumberHash ((panNumber <&> hash))]"
  where
    printed haskellType =
      case generateQueryParams [encryptedField haskellType] [QueryParam "panNumber" haskellType Nothing False] of
        [expr] -> pprint' (runQ (def :: TableDef) expr)
        _ -> ""
    encryptedField haskellType =
      let (encryptedExpr, hashExpr) = defaultEncryptedToTTypes haskellType "panNumber"
          (encryptedType, hashType) = defaultEncryptedBeamTypes haskellType
          column name typ expr =
            BeamField
              { bFieldName = name,
                hFieldType = haskellType,
                bFieldType = typ,
                bConstraints = [],
                bFieldUpdates = [],
                bSqlType = "",
                bDefaultVal = Nothing,
                bfieldExtractor = [],
                bToTType = Just (TransformerFunction expr PureT True),
                bIsEncrypted = True
              }
       in FieldDef
            { fieldName = "panNumber",
              haskellType = haskellType,
              beamFields =
                [ column "panNumberEncrypted" encryptedType encryptedExpr,
                  column "panNumberHash" hashType hashExpr
                ],
              fromTType = Nothing,
              isEncrypted = True,
              relation = Nothing,
              relationalTableNameHaskell = Nothing
            }

-- encryptExisting keeps one domain field and three columns. Leftover is
-- written back through the toTType inverse, never cleared to Nothing.
checkEncryptExisting :: IORef Int -> IO ()
checkEncryptExisting failed = do
  check
    failed
    "Maybe domain type keeps the spec import"
    (fallbackDomainType "Maybe (Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallbackField e Text)")
    "Maybe (Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallbackField e Text)"
  check
    failed
    "already qualified fallback type stays qualified"
    (fallbackDomainType "Maybe (Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallbackField e Text)")
    "Maybe (Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallbackField e Text)"
  check
    failed
    "Maybe fromTType reads encrypted, hash, and leftover"
    (defaultFallbackFromTType "Maybe (Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallbackField e Text)" "certificateNumber")
    "Kernel.External.Encryption.WithFallback.fromTTypeMbEncryptedHashedWithFallback certificateNumberEncrypted certificateNumberHash certificateNumber|E"
  check
    failed
    "Strict fromTType binds the InternalError helper"
    (defaultFallbackFromTType "Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallbackField e Text" "email")
    "Kernel.External.Encryption.WithFallback.fromTTypeEncryptedHashedWithFallback emailEncrypted emailHash email|ME"
  check failed "beamFields beside encryptExisting is an error" (encryptExistingBeamError "gstNumber" True) (Just "gstNumber: encryptExisting and beamFields both describe this column")
  check failed "encryptExisting without beamFields is accepted" (encryptExistingBeamError "gstNumber" False) Nothing
  check failed "strict Text fallback field is accepted" (encryptExistingTypeError "email" "EncryptedHashedWithFallbackField e Text") Nothing
  check failed "parenthesized Text fallback field is accepted" (encryptExistingTypeError "email" "(EncryptedHashedWithFallbackField e Text)") Nothing
  check failed "Maybe Text fallback field is accepted" (encryptExistingTypeError "certificateNumber" "Maybe (EncryptedHashedWithFallbackField e Text)") Nothing
  check
    failed
    "qualified Text fallback field is accepted"
    (encryptExistingTypeError "email" "Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallbackField e Kernel.Prelude.Text")
    Nothing
  check
    failed
    "qualified Maybe Text fallback field is accepted"
    (encryptExistingTypeError "certificateNumber" "Kernel.Prelude.Maybe (Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallbackField e Kernel.Prelude.Text)")
    Nothing
  check
    failed
    "EncryptedHashedField is rejected for encryptExisting"
    (encryptExistingTypeError "email" "EncryptedHashedField e Text")
    (Just "email: encryptExisting requires EncryptedHashedWithFallbackField e Text or Maybe (EncryptedHashedWithFallbackField e Text), got EncryptedHashedField e Text")
  check
    failed
    "EncryptedHashedWithFallbackField e Int is rejected"
    (encryptExistingTypeError "count" "EncryptedHashedWithFallbackField e Int")
    (Just "count: encryptExisting requires EncryptedHashedWithFallbackField e Text or Maybe (EncryptedHashedWithFallbackField e Text), got EncryptedHashedWithFallbackField e Int")
  check
    failed
    "plain Text is rejected"
    (encryptExistingTypeError "email" "Text")
    (Just "email: encryptExisting requires EncryptedHashedWithFallbackField e Text or Maybe (EncryptedHashedWithFallbackField e Text), got Text")
  check
    failed
    "fallback type without encryptExisting is an error"
    (fallbackWithoutEncryptExistingError [] [fallbackField])
    (Just "certificateNumber: EncryptedHashedWithFallbackField requires encryptExisting")
  check
    failed
    "fallback type listed in encryptExisting is accepted"
    (fallbackWithoutEncryptExistingError ["certificateNumber"] [fallbackField])
    Nothing
  check
    failed
    "Dec param in a YAML update is an error"
    (legacyDecQueryParamError ["certificateNumber"] [encryptedField] [QueryParam "certificateNumberDec" "Maybe Text" Nothing False])
    (Just "certificateNumberDec is a legacy field. Use certificateNumber.")
  check
    failed
    "encrypted param in a YAML update is accepted"
    (legacyDecQueryParamError ["certificateNumber"] [encryptedField] [QueryParam "certificateNumber" maybeType Nothing False])
    Nothing
  where
    maybeType = "Maybe (Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallbackField e Text)"
    fallbackField =
      FieldDef
        { fieldName = "certificateNumber",
          haskellType = fallbackDomainType maybeType,
          beamFields = [],
          fromTType = Nothing,
          isEncrypted = True,
          relation = Nothing,
          relationalTableNameHaskell = Nothing
        }
    encryptedField = fallbackField

-- An encryptExisting update writes encrypted, hash, and leftover from the inverse.
checkEncryptExistingUpdateSets :: IORef Int -> IO ()
checkEncryptExistingUpdateSets failed = do
  check
    failed
    "Maybe encryptExisting update writes leftover from the inverse"
    (printed [maybeFallback] [QueryParam "certificateNumber" fallbackType Nothing False])
    "[Se.Set Beam.certificateNumberEncrypted certificateNumberEncrypted, Se.Set Beam.certificateNumberHash certificateNumberHash, Se.Set Beam.certificateNumber certificateNumberPlain]"
  check
    failed
    "strict encryptExisting update writes leftover from the inverse"
    (printed [strictFallback] [QueryParam "panNumber" strictFallbackType Nothing False])
    "[Se.Set Beam.panNumberEncrypted panNumberEncrypted, Se.Set Beam.panNumberHash panNumberHash, Se.Set Beam.panNumber panNumberPlain]"
  where
    fallbackType = fallbackDomainType "Maybe (Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallbackField e Text)"
    strictFallbackType = fallbackDomainType "Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallbackField e Text"
    printed fields params =
      case generateQueryParams fields params of
        [expr] -> pprint' (runQ (def :: TableDef) expr)
        _ -> ""
    maybeFallback = fallbackField "certificateNumber" fallbackType
    strictFallback = fallbackField "panNumber" strictFallbackType
    fallbackField name haskellType =
      let column col typ encrypted =
            BeamField
              { bFieldName = col,
                hFieldType = haskellType,
                bFieldType = typ,
                bConstraints = [],
                bFieldUpdates = [],
                bSqlType = "",
                bDefaultVal = Nothing,
                bfieldExtractor = [],
                bToTType = Nothing,
                bIsEncrypted = encrypted
              }
       in FieldDef
            { fieldName = name,
              haskellType = haskellType,
              beamFields =
                [ column (name <> "Encrypted") "Maybe Text" True,
                  column (name <> "Hash") "Maybe Kernel.External.Encryption.DbHash" True,
                  column name "Maybe Text" False
                ],
              fromTType = Nothing,
              isEncrypted = True,
              relation = Nothing,
              relationalTableNameHaskell = Nothing
            }

-- Create reads the domain field with a record dot.
checkEncryptExistingCreate :: IORef Int -> IO ()
checkEncryptExistingCreate failed = do
  check
    failed
    "Maybe encryptExisting create maps forceEncrypt over tbl.field"
    (printed maybeFallback)
    "certificateNumber <- mapM Kernel.External.Encryption.WithFallback.forceEncrypt tbl.certificateNumber"
  check
    failed
    "strict encryptExisting create encrypts tbl.field"
    (printed strictFallback)
    "email <- Kernel.External.Encryption.WithFallback.forceEncrypt tbl.email"
  where
    fallbackType = fallbackDomainType "Maybe (Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallbackField e Text)"
    strictFallbackType = fallbackDomainType "Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallbackField e Text"
    maybeFallback = fallbackField "certificateNumber" fallbackType
    strictFallback = fallbackField "email" strictFallbackType
    printed field =
      case runQ (def :: TableDef) (execWriterT (forceEncryptCreateStmt field)) of
        [stmt] -> pprint' stmt
        _ -> ""
    fallbackField name haskellType =
      FieldDef
        { fieldName = name,
          haskellType = haskellType,
          beamFields = [],
          fromTType = Nothing,
          isEncrypted = True,
          relation = Nothing,
          relationalTableNameHaskell = Nothing
        }

-- A strict leftover column was NOT NULL. encryptExisting makes it nullable
-- so a rewritten row can store NULL there. DROP NOT NULL needs no default:
-- existing rows already hold the old value.
checkEncryptExistingDropNotNull :: IORef Int -> IO ()
checkEncryptExistingDropNotNull failed = do
  check
    failed
    "strict leftover DROP NOT NULL needs no default"
    (whichChanges ["email"] (column "email" [NotNull]) (column "email" []))
    (Right [DropNotNull])
  check
    failed
    "strict encrypted column DROP NOT NULL needs no default"
    (whichChanges ["email"] (column "emailEncrypted" [NotNull]) (column "emailEncrypted" []))
    (Right [DropNotNull])
  check
    failed
    "an unrelated DROP NOT NULL without default is still an error"
    (isLeft (whichChanges ["email"] (column "subscribedBy" [NotNull]) (column "subscribedBy" [])))
    True
  where
    column name constraints =
      BeamField
        { bFieldName = name,
          hFieldType = "Text",
          bFieldType = "Text",
          bConstraints = constraints,
          bFieldUpdates = [],
          bSqlType = "text",
          bDefaultVal = Nothing,
          bfieldExtractor = [],
          bToTType = Nothing,
          bIsEncrypted = False
        }
    isLeft = \case
      Left _ -> True
      Right _ -> False

-- A find by an encrypted domain field hashes the plaintext.
-- encryptExisting matches hash or leftover. EncryptedHashedField matches hash.
checkEncryptExistingFind :: IORef Int -> IO ()
checkEncryptExistingFind failed = do
  check
    failed
    "strict encryptExisting find searches hash or leftover"
    (printed emailField "email")
    "Se.Or [Se.Is Beam.emailHash $ Se.Eq (Kernel.Prelude.Just emailHash), Se.Is Beam.email $ Se.Eq (Kernel.Prelude.Just email)]"
  check
    failed
    "Maybe encryptExisting find searches hash or leftover"
    (printed certificateField "certificateNumber")
    "Se.Or [Se.Is Beam.certificateNumberHash $ Se.Eq (Kernel.Prelude.Just certificateNumberHash), Se.Is Beam.certificateNumber $ Se.Eq (Kernel.Prelude.Just certificateNumber)]"
  check
    failed
    "Hash|B still searches only the hash column"
    (printedBeam emailField "emailHash")
    "Se.Is Beam.emailHash $ Se.Eq emailHashBeam"
  check
    failed
    "strict EncryptedHashedField find searches the hash column"
    (printed panField "panCardNumber")
    "Se.Is Beam.panCardNumberHash $ Se.Eq panCardNumberHash"
  check
    failed
    "Maybe EncryptedHashedField find searches the hash column"
    (printed maybePanField "panNumber")
    "Se.Is Beam.panNumberHash $ Se.Eq (Kernel.Prelude.Just panNumberHash)"
  check
    failed
    "EncryptedHashedField Hash|B still searches only the hash column"
    (printedBeam panField "panCardNumberHash")
    "Se.Is Beam.panCardNumberHash $ Se.Eq panCardNumberHashBeam"
  where
    fallbackType = fallbackDomainType "Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallbackField e Text"
    maybeFallbackType = fallbackDomainType "Maybe (Kernel.External.Encryption.WithFallback.EncryptedHashedWithFallbackField e Text)"
    printed field name =
      case generateClause [field] False (Leaf (QueryParam name "Kernel.Prelude.Text" Nothing False, Just Eq)) of
        [expr] -> pprint' (runQ (def :: TableDef) expr)
        other -> show (length other)
    printedBeam field name =
      case generateClause [field] False (Leaf (QueryParam name "Kernel.Prelude.Maybe Kernel.External.Encryption.DbHash" (Just (Variable (name <> "Beam") "Kernel.Prelude.Maybe Kernel.External.Encryption.DbHash")) True, Just Eq)) of
        [expr] -> pprint' (runQ (def :: TableDef) expr)
        other -> show (length other)
    emailField = encryptedField "email" fallbackType
    certificateField = encryptedField "certificateNumber" maybeFallbackType
    panField = encryptedField "panCardNumber" "EncryptedHashedField e Text"
    maybePanField = encryptedField "panNumber" "Maybe (EncryptedHashedField e Text)"
    encryptedField name haskellType =
      FieldDef
        { fieldName = name,
          haskellType = haskellType,
          beamFields = [],
          fromTType = Nothing,
          isEncrypted = True,
          relation = Nothing,
          relationalTableNameHaskell = Nothing
        }

previewHaskellTypes :: [TypeObject] -> String
previewHaskellTypes typeObjects = previewHaskellTypesWith [] (map previewTypeName typeObjects) typeObjects

previewHaskellTypesWith :: SecretMapping -> [T.Text] -> [TypeObject] -> String
previewHaskellTypesWith mapping roots typeObjects =
  fromMaybe "" $ interpreter (def :: Apis) (generateHaskellTypes mapping (reachable mapping typeObjects roots) typeObjects)

previewTypeName :: TypeObject -> T.Text
previewTypeName (TypeObject _ (name, _) _ _ _) = name

-- hideSecrets drops named fields. A floor name in neither list fails generation.
-- A sum stores an in-spec payload as the audit type built for it, and leaves a
-- payload from outside the spec as its own type.
checkHideSecretsSpec :: IORef Int -> IO ()
checkHideSecretsSpec failed = do
  check failed "a floor name in neither list fails" (hasError "matches the PII name list" (checked [card] [])) True
  check failed "hideSecrets accepts the floor name" (null (checked [cardKept] [])) True
  check failed "forceKeepSecrets accepts the floor name" (null (checked [cardKeptAsIs] [])) True
  check failed "an unknown hideSecrets name fails" (hasError "not a field" (checked [cardUnknown] [])) True
  check failed "a name in both lists fails" (hasError "both hideSecrets and forceKeepSecrets" (checked [cardBoth] [])) True
  check failed "a reached type does not need derive" (null (checked [cardNoDerive] [])) True
  check failed "the deprecated derive fails" (hasError "Remove it if there are no PII fields, or use hideSecrets instead" (checked [cardDeprecated] [])) True
  check failed "the deprecated derive fails beside other derives" (hasError "is deprecated" (checked [mkRec "TripReq" [("note", "Text")] ["Show", "'HideSecrets"] [] []] [])) True
  check failed "the deprecated derive fails on an unreached type" (hasError "is deprecated" (checkedFrom [] [cardDeprecated] [])) True
  check failed "other derives pass" (checked [mkEnum "Mode" "Bus, Car" ["HttpInstance"]] []) []
  check failed "a response the request does not reach is not floor-checked" (null (checkedFrom ["TripReq"] [address, tripReq] [])) True
  check failed "a reached nested floor name fails" (hasError "Address.address" (checkedFrom ["TripReq"] [address, tripWithAddress] [])) True
  check failed "a sum does not take hideSecrets" (hasError "is a sum" (checked [sumWithList] [])) True
  check failed "the audit record drops the named field" ("aadhaarNumber" `isInfixOf` tRecord) False
  check failed "the audit record copies the rest" ("consent :: Int" `isInfixOf` tRecord) True
  check failed "a one-field audit record is a newtype" ("newtype AadhaarCardTReq" `isInfixOf` recordPreview && not ("data AadhaarCardTReq" `isInfixOf` recordPreview)) True
  check failed "a one-field request with an identity item stays identity" ("Kernel.Prelude.identity" `isInfixOf` oneFieldPreview && not ("MultipleRideEndTReq" `isInfixOf` oneFieldPreview) && not ("map hideSecrets" `isInfixOf` oneFieldPreview)) True
  check failed "a two-field audit record stays data" ("data TripPlannerTReq" `isInfixOf` listPreview) True
  check failed "an outside payload does not force an audit sum" ("Kernel.Prelude.identity" `isInfixOf` outsidePreview && not ("ReqWithoutSecrets" `isInfixOf` outsidePreview)) True
  check failed "an in-spec payload uses its audit type" ("RCApproveDetailsT" `isInfixOf` approvePreview && "hideSecrets inner" `isInfixOf` approvePreview) True
  check failed "an outside payload stays its own type" ("SSNApproveT Text" `isInfixOf` approveSumDecl && "SSNApprove inner -> SSNApproveT inner" `isInfixOf` approvePreview && not ("ReqWithoutSecrets" `isInfixOf` approveSumDecl)) True
  check failed "an Id payload is not a secret" (null (checked [idOnly] [])) True
  check failed "an Id payload is copied when another branch is wrapped" ("UploadProfile inner -> UploadProfileT inner" `isInfixOf` idMixedPreview && "Note inner -> NoteT (hideSecrets inner)" `isInfixOf` idMixedPreview) True
  check failed "an in-spec identity payload does not force an audit sum" ("Kernel.Prelude.identity" `isInfixOf` identityPreview && not ("MapsServiceConfigUpdateTReq" `isInfixOf` identityPreview) && not ("hideSecrets inner" `isInfixOf` identityPreview)) True
  check failed "an in-spec identity field does not force an audit record" ("Kernel.Prelude.identity" `isInfixOf` identityFieldPreview && not ("PlainParentTReq" `isInfixOf` identityFieldPreview) && not ("inner = hideSecrets inner" `isInfixOf` identityFieldPreview)) True
  check failed "a Maybe identity field does not force an audit record" (not ("PlainMaybeTReq" `isInfixOf` identityMaybePreview) && not ("hideSecrets <$>" `isInfixOf` identityMaybePreview)) True
  check failed "a list identity field does not force an audit record" (not ("PlainListTReq" `isInfixOf` identityListPreview) && not ("map hideSecrets" `isInfixOf` identityListPreview)) True
  check failed "a synonym to an identity type does not force an audit record" (not ("PlainWrapTReq" `isInfixOf` identitySynonymPreview) && not ("hideSecrets location" `isInfixOf` identitySynonymPreview)) True
  check failed "an identity nested sum does not force a parent audit record" (not ("MapsReqTReq" `isInfixOf` identityChainPreview) && not ("MapsServiceConfigUpdateTReq" `isInfixOf` identityChainPreview) && not ("config = hideSecrets config" `isInfixOf` identityChainPreview)) True
  check failed "an identity payload is copied when another branch is wrapped" ("Google inner -> GoogleT inner" `isInfixOf` mixedIdentityPreview && "RC inner -> RCT (hideSecrets inner)" `isInfixOf` mixedIdentityPreview && not ("GoogleT (hideSecrets inner)" `isInfixOf` mixedIdentityPreview)) True
  check failed "an in-spec field uses its audit type" ("metadata :: DocumentRegisterMetadataT" `isInfixOf` nestedPreview && "metadata = hideSecrets metadata" `isInfixOf` nestedPreview) True
  check failed "a list field maps hideSecrets" ("trips :: [TripDetailsT]" `isInfixOf` listPreview && "trips = map hideSecrets trips" `isInfixOf` listPreview) True
  check failed "a Maybe field lifts hideSecrets" ("start :: Maybe AddressT" `isInfixOf` maybePreview && "start = hideSecrets <$> start" `isInfixOf` maybePreview) True
  check failed "RecordWildCards is emitted when a field is copied" (hideSecretsExtensions [] ["AadhaarCardReq"] [cardKept] == ["RecordWildCards"]) True
  check failed "a mapped type is not floor-checked" (null (checkedWith [("MembershipFeeCreateReq", "MembershipFeeCreateReq")] [mappedFee])) True
  check failed "a mapped type does not also take a hideSecrets list" (hasError "hideSecretsMapping" (checkedWith [("MembershipFeeCreateReq", "MembershipFeeCreateReq")] [mappedFeeListed])) True
  check failed "a mapped type gets no generated instance" (not ("HideSecrets MembershipFeeCreateReq" `isInfixOf` mappedPreview)) True
  check failed "a mapped payload is passed to its instance" ("Fee inner -> FeeT (hideSecrets inner)" `isInfixOf` mappedPreview && "FeeT MembershipFeeCreateReq" `isInfixOf` mappedPreview) True
  check failed "a mapped field uses the right-hand type" ("fcmConfig :: Maybe FCMConfigUpdateTReq" `isInfixOf` mappedFieldPreview && "fcmConfig = hideSecrets <$> fcmConfig" `isInfixOf` mappedFieldPreview) True
  check failed "a type synonym is the inner type" ("HideSecrets DriverHomeLocationAPIEntity" `isInfixOf` synonymPreview && "DriverHomeLocationAPIEntityT" `isInfixOf` synonymPreview && not ("UpdateDriverHomeLocationTReq" `isInfixOf` synonymPreview) && not ("HideSecrets UpdateDriverHomeLocationReq" `isInfixOf` synonymPreview)) True
  check failed "a type synonym reaches the inner floor name" (hasError "DriverHomeLocationAPIEntity.address" (checkedFrom ["UpdateDriverHomeLocationReq"] [homeOpen, updateReq] [])) True
  check failed "a field that is a type synonym uses the inner audit type" ("location :: DriverHomeLocationAPIEntityT" `isInfixOf` synonymFieldPreview && "location = hideSecrets location" `isInfixOf` synonymFieldPreview) True
  check failed "a list synonym maps hideSecrets over the inner type" ("locations :: [DriverHomeLocationAPIEntityT]" `isInfixOf` synonymListPreview && "locations = map hideSecrets locations" `isInfixOf` synonymListPreview) True
  check failed "a type synonym does not take hideSecrets" (hasError "type synonym" (checked [updateReqListed] [])) True
  (_, parsed) <- apiParser' testApiRead hideSecretsYamlFilePath
  let parsedHide = [hide | TypeObject _ ("AadhaarCardReq", _) _ hide _ <- parsed ^. apiTypes . types]
  check failed "the spec list is read" parsedHide [["aadhaarNumber"]]
  check failed "the mapping is read" (parsed ^. apiTypes . hideSecretsMapping) [("FCMConfigUpdateReq", "FCMConfigUpdateTReq")]
  check failed "the deprecated derive in a spec fails" (hasError "`AadhaarCardReq`: derive \"'HideSecrets\" is deprecated" (checked (parsed ^. apiTypes . types) [])) True
  where
    hideSecretsYamlFilePath = "./tests/hide-secrets-api.yaml"
    card = mkRec "AadhaarCardReq" [("aadhaarNumber", "Text"), ("consent", "Int")] [] [] []
    cardKept = mkRec "AadhaarCardReq" [("aadhaarNumber", "Text"), ("consent", "Int")] [] ["aadhaarNumber"] []
    cardKeptAsIs = mkRec "AadhaarCardReq" [("aadhaarNumber", "Text"), ("consent", "Int")] [] [] ["aadhaarNumber"]
    cardUnknown = mkRec "AadhaarCardReq" [("consent", "Int")] [] ["aadhaarNumber"] []
    cardBoth = mkRec "AadhaarCardReq" [("aadhaarNumber", "Text")] [] ["aadhaarNumber"] ["aadhaarNumber"]
    cardNoDerive = mkRec "AadhaarCardReq" [("consent", "Int")] [] ["consent"] []
    cardDeprecated = mkRec "AadhaarCardReq" [("consent", "Int")] ["'HideSecrets"] [] []
    address = mkRec "Address" [("address", "Text")] [] [] []
    tripReq = mkRec "TripReq" [("note", "Text")] [] [] []
    tripWithAddress = mkRec "TripReq" [("start", "Address")] [] [] []
    metadata = mkRec "DocumentRegisterMetadata" [("driverLicense", "Text"), ("ok", "Int")] [] ["driverLicense"] []
    registerReq = mkRec "DocumentRegisterReq" [("metadata", "DocumentRegisterMetadata"), ("note", "Text")] [] [] []
    tripDetails = mkRec "TripDetails" [("vehicleNumber", "Text"), ("ok", "Int")] [] ["vehicleNumber"] []
    plannerReq = mkRec "TripPlannerReq" [("trips", "[TripDetails]"), ("note", "Text")] [] [] []
    addressKept = mkRec "Address" [("address", "Text"), ("ok", "Int")] [] ["address"] []
    locatedReq = mkRec "LocatedReq" [("start", "Maybe Address")] [] [] []
    sumWithList = TypeObject Data ("RideInfo", ([("enum", "Bus BusRideInfo")], [])) False ["driverName"] []
    insidePayload = mkRec "GoogleCfgUpdateReq" [("googleMapsUrl", "Text")] [] [] []
    insideSum = mkEnum "MapsServiceConfigUpdateReq" "GoogleConfigUpdateReq GoogleCfgUpdateReq" []
    outsideSum = mkEnum "MapsServiceConfigUpdateReq" "GoogleConfigUpdateReq GoogleCfgUpdateReq" []
    rcApprove = mkRec "RCApproveDetails" [("aadhaarNumber", "Text"), ("ok", "Int")] [] ["aadhaarNumber"] []
    approveSum = mkEnum "ApproveDetails" "RC RCApproveDetails | SSNApprove Text" []
    noteReq = mkRec "NoteReq" [("aadhaarNumber", "Text")] [] ["aadhaarNumber"] []
    recordPreview = previewHaskellTypes [cardKept]
    tRecord = takeUntil "instance" (dropUntil "newtype AadhaarCardTReq" recordPreview)
    oneFieldItem = mkRec "MultipleRideEndItem" [("rideId", "Text"), ("ok", "Int")] [] [] []
    oneFieldReq = TypeObject NewType ("MultipleRideEndReq", ([("rides", "[MultipleRideEndItem]")], [])) False [] []
    oneFieldPreview = previewHaskellTypes [oneFieldItem, oneFieldReq]
    dropUntil prefix src
      | prefix `isPrefixOf` src = drop (length prefix) src
      | otherwise = case src of
        [] -> src
        (_ : rest) -> dropUntil prefix rest
    takeUntil prefix src
      | prefix `isPrefixOf` src = ""
      | otherwise = case src of
        [] -> src
        (c : rest) -> c : takeUntil prefix rest
    outsidePreview = previewHaskellTypes [outsideSum]
    approvePreview = previewHaskellTypes [rcApprove, approveSum]
    approveSumDecl = takeUntil "instance" (dropUntil "data ApproveDetailsT" approvePreview)
    idOnly = mkEnum "Pics" "UploadProfile (Kernel.Types.Id.Id Dashboard.Common.Image)" []
    idMixed = mkEnum "Pics" "UploadProfile (Kernel.Types.Id.Id Dashboard.Common.Image) | Note NoteReq" []
    idMixedPreview = previewHaskellTypes [noteReq, idMixed]
    identityPreview = previewHaskellTypes [insidePayload, insideSum]
    plainInner = mkRec "PlainInner" [("note", "Text")] [] [] []
    plainParent = mkRec "PlainParentReq" [("inner", "PlainInner"), ("ok", "Int")] [] [] []
    identityFieldPreview = previewHaskellTypes [plainInner, plainParent]
    plainMaybe = mkRec "PlainMaybeReq" [("start", "Maybe PlainInner"), ("ok", "Int")] [] [] []
    identityMaybePreview = previewHaskellTypes [plainInner, plainMaybe]
    plainList = mkRec "PlainListReq" [("items", "[PlainInner]"), ("ok", "Int")] [] [] []
    identityListPreview = previewHaskellTypes [plainInner, plainList]
    plainSynonym = mkSynonym "PlainInnerSyn" "PlainInner"
    plainWrap = mkRec "PlainWrapReq" [("location", "PlainInnerSyn"), ("note", "Text")] [] [] []
    identitySynonymPreview = previewHaskellTypesWith [] ["PlainWrapReq"] [plainInner, plainSynonym, plainWrap]
    mapsReq = mkRec "MapsReq" [("config", "MapsServiceConfigUpdateReq"), ("ok", "Int")] [] [] []
    identityChainPreview = previewHaskellTypes [insidePayload, insideSum, mapsReq]
    mixedIdentitySum = mkEnum "ApproveDetails" "RC RCApproveDetails | Google GoogleCfgUpdateReq" []
    mixedIdentityPreview = previewHaskellTypes [rcApprove, insidePayload, mixedIdentitySum]
    nestedPreview = previewHaskellTypes [metadata, registerReq]
    listPreview = previewHaskellTypes [tripDetails, plannerReq]
    maybePreview = previewHaskellTypes [addressKept, locatedReq]
    mappedFee = mkRec "MembershipFeeCreateReq" [("aadhaarNumber", "Text")] [] [] []
    mappedFeeListed = mkRec "MembershipFeeCreateReq" [("aadhaarNumber", "Text")] [] ["aadhaarNumber"] []
    mappedSum = mkEnum "Pay" "Fee MembershipFeeCreateReq" []
    mappedPreview = previewHaskellTypesWith [("MembershipFeeCreateReq", "MembershipFeeCreateReq")] ["Pay"] [mappedFee, mappedSum]
    merchantUpdate = mkRec "MerchantUpdateReq" [("fcmConfig", "Maybe FCMConfigUpdateReq"), ("name", "Text")] [] [] []
    mappedFieldPreview = previewHaskellTypesWith [("FCMConfigUpdateReq", "FCMConfigUpdateTReq")] ["MerchantUpdateReq"] [merchantUpdate]
    home = mkRec "DriverHomeLocationAPIEntity" [("address", "Text"), ("tag", "Text")] [] ["address"] []
    homeOpen = mkRec "DriverHomeLocationAPIEntity" [("address", "Text"), ("tag", "Text")] [] [] []
    updateReq = mkSynonym "UpdateDriverHomeLocationReq" "DriverHomeLocationAPIEntity"
    updateReqListed = mkSynonymListed "UpdateDriverHomeLocationReq" "DriverHomeLocationAPIEntity" ["address"]
    synonymPreview = previewHaskellTypesWith [] ["UpdateDriverHomeLocationReq"] [home, updateReq]
    wrapReq = mkRec "WrapReq" [("location", "UpdateDriverHomeLocationReq"), ("note", "Text")] [] [] []
    synonymFieldPreview = previewHaskellTypesWith [] ["WrapReq"] [home, updateReq, wrapReq]
    locationsRes = mkSynonym "GetHomeLocationsRes" "[DriverHomeLocationAPIEntity]"
    locationsReq = mkRec "LocationsReq" [("locations", "GetHomeLocationsRes")] [] [] []
    synonymListPreview = previewHaskellTypesWith [] ["LocationsReq"] [home, locationsRes, locationsReq]
    mkSynonym name rhs = TypeObject Type (name, ([("type", rhs)], [])) False [] []
    mkSynonymListed name rhs hide = TypeObject Type (name, ([("type", rhs)], [])) False hide []
    checked typeObjects extra = checkHideSecrets extra [] (map typeName typeObjects) typeObjects
    checkedFrom roots typeObjects extra = checkHideSecrets extra [] roots typeObjects
    checkedWith mapping typeObjects = checkHideSecrets [] mapping (map typeName typeObjects) typeObjects
    typeName (TypeObject _ (name, _) _ _ _) = name
    hasError needle messages = any (needle `isInfixOf`) messages
    mkRec name fields derive hide keep = TypeObject Data (name, (fields, derive)) False hide keep
    mkEnum name arms derive = TypeObject Data (name, ([("enum", arms)], derive)) False [] []

checkReadEnum :: IORef Int -> IO ()
checkReadEnum failed = do
  let joined = "SSNApprove, RC RCApproveDetails, UploadProfile (Id Image), SingleLineImage Text Int Int"
      listed =
        Array $
          V.fromList
            [ String "SSNApprove",
              arm "RC" "RCApproveDetails",
              arm "UploadProfile" "(Id Image)",
              arm "SingleLineImage" "Text Int Int"
            ]
  check failed "a list flattens to the comma-separated string" (readEnum listed) joined
  check failed "a string is unchanged" (readEnum (String joined)) joined
  check failed "parentheses around Id pass" (readEnum (String "UploadProfile (Id Image)")) "UploadProfile (Id Image)"
  check failed "parentheses around Maybe pass" (readEnum (String "Foo (Maybe (Id Image))")) "Foo (Maybe (Id Image))"
  check failed "three plain fields pass" (readEnum (String "SingleLineImage Text Int Int")) "SingleLineImage Text Int Int"
  check failed "a pipe-separated enum passes" (readEnum (String "A AType | B (Id Image)")) "A AType | B (Id Image)"
  check failed "a list payload passes" (readEnum (String "MultiSelectedOption [Text]")) "MultiSelectedOption [Text]"
  check failed "parentheses around Maybe of a list pass" (readEnum (String "Foo (Maybe [Image])")) "Foo (Maybe [Image])"
  raises failed "UploadProfile Id Image" "(Id Image)"
  raises failed "Foo Maybe Text" "(Maybe Text)"
  raises failed "Names NonEmpty Text" "(NonEmpty Text)"
  raises failed "Foo Maybe (Id Image)" "(Maybe (Id Image))"
  raises failed "C Kernel.Types.Id.Id Image" "(Kernel.Types.Id.Id Image)"
  raises failed "Foo Maybe [Image]" "(Maybe [Image])"
  raises failed "Foo Maybe[Image]" "(Maybe [Image])"
  where
    arm name payload = Object (KM.singleton (fromText name) (String payload))

-- pprintE is TH pprint, so a fragment can go back through parseExp / rawE.
checkPprintE :: IORef Int -> IO ()
checkPprintE failed = do
  let app = TH.AppE (TH.VarE (TH.mkName "hideSecrets")) (TH.VarE (TH.mkName "inner"))
      printed = pprintE app
  check failed "pprintE prints an application" printed "hideSecrets inner"
  case parseExp printed of
    Left err -> failCheck failed ("pprintE output did not parse: " <> err <> "\n" <> printed)
    Right parsed -> check failed "pprintE roundtrips through parseExp" (pprintE parsed) printed

-- recWildCardsEW takes every field, the same way as recConEW. A field is
-- omitted when the printed name equals the printed expression. With nothing
-- omitted it falls back to recConEW.
checkRecWildCardsEW :: IORef Int -> IO ()
checkRecWildCardsEW failed = do
  let var n = TH.VarE (TH.mkName n)
      mixed =
        runQ () $
          recWildCardsEW (TH.mkName "TReq") $ do
            fieldExpW (TH.mkName "foo") (pure (var "foo"))
            fieldExpW (TH.mkName "bar") (pure (var "bar'"))
            fieldExpW (TH.mkName "baz") (pure (var "baz"))
      noneOmitted =
        runQ () $
          recWildCardsEW (TH.mkName "TReq") $ do
            fieldExpW (TH.mkName "defaultCity") (pure (var "city"))
            fieldExpW (TH.mkName "bar") (pure (var "bar'"))
      allOmitted =
        runQ () $
          recWildCardsEW (TH.mkName "TReq") $ do
            fieldExpW (TH.mkName "foo") (pure (var "foo"))
            fieldExpW (TH.mkName "baz") (pure (var "baz"))
      recConPrinted =
        runQ () $
          recConEW (TH.mkName "TReq") $ do
            fieldExpW (TH.mkName "defaultCity") (pure (var "city"))
            fieldExpW (TH.mkName "bar") (pure (var "bar'"))
  check failed "recWildCardsEW omits exact copies" (pprintE mixed) "(TReq {bar = bar', ..})"
  check failed "recWildCardsEW falls back to recConEW" (pprintE noneOmitted) (pprintE recConPrinted)
  check failed "recWildCardsEW all exact copies" (pprintE allOmitted) "(TReq {..})"

-- A tuple is not an operator, so its parentheses stay. The arrow chain on the
-- right is infixr, so the nested pair goes.
checkArrowTuple :: IORef Int -> IO ()
checkArrowTuple failed = do
  let src = "(A, B, C) -> (D -> E)"
      want = "(A, B, C) -> D -> E"
  check failed "tuple stays, arrow chain flattens" (flattenInfixChains src) want
