module Main where

-- import NammaDSL.App
-- import NammaDSL.DSL.Parser.Storage (SQL_MANIPULATION, sqlCleanedLineParser)
import Control.Exception (ErrorCall (..), evaluate, try)
import Control.Lens ((^.))
import Control.Monad (unless)
import Data.Aeson (Value (..))
import Data.Aeson.Key (fromText)
import qualified Data.Aeson.KeyMap as KM
import Data.Default (def)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Vector as V
import NammaDSL.Config (ApiKind (..), DefaultImports (..), GenerationType (BEAM_QUERIES))
import NammaDSL.DSL.Parser.API (apiParser')
import NammaDSL.DSL.Parser.Enum (readEnum)
import NammaDSL.DSL.Parser.HideSecrets (checkHideSecrets, hideSecretsExtensions)
import NammaDSL.DSL.Parser.Pii (expandNotEncryptedField, isPiiFieldName, isPiiFieldNameWith, notEncryptedPlaintextWarning, plaintextPiiFields)
import NammaDSL.DSL.Parser.Storage (LegacyPlainColumn (..), defaultEncryptedBeamTypes, defaultEncryptedFromTType, defaultEncryptedToTTypes, encryptExistingBeamError, legacyPlainColumn, storageParser)
import NammaDSL.DSL.Syntax.API (ApiRead (..), TypeObject (..), apiTypes, hideSecretsMapping, types)
import NammaDSL.DSL.Syntax.Common (RecordType (..))
import NammaDSL.DSL.Syntax.Storage (BeamField (..), FieldDef (..), QueryParam (..), StorageRead (..), TFType (PureT), TableDef, TransformerFunction (..))
import NammaDSL.Generator.Haskell.ApiTypes (apiTypesUnits, previewHaskellTypes, previewHaskellTypesWith)
import NammaDSL.Generator.Haskell.BeamQueries (BeamQueryCode (..), DefaultQueryCode (..), generateBeamQueries, generateQueryParams)
import NammaDSL.Generator.Haskell.Common (ApiSignatureUnit (..), ApiUnit (..), signatureTypeTH)
import NammaDSL.Lib.Interpreter (flattenInfixChains, interpreter, interpreterRaw, pprint', separateBracedClauses)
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
  compareSingleEndpointPrint
  checkPiiFieldNames
  checkNotEncryptedField
  checkEncryptedColumnDefaults
  checkEncryptedUpdateSets
  checkEncryptExisting
  checkHideSecretsSpec
  checkReadEnum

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

-- Floor names are a camelCase suffix. Extra names only add to that floor.
-- A field already in the grandfather set is an old column and is left alone.
checkPiiFieldNames :: IO ()
checkPiiFieldNames = do
  check "panNumber is a floor name" (isPiiFieldName "panNumber") True
  check "customerMobileNumber ends with mobileNumber" (isPiiFieldName "customerMobileNumber") True
  check "firstName is a plaintext candidate" (isPiiFieldName "firstName") True
  check "payoutVpa is a plaintext candidate" (isPiiFieldName "payoutVpa") True
  check "panImageId does not end with panNumber" (isPiiFieldName "panImageId") False
  check "mobileCountryCode does not end with mobileNumber" (isPiiFieldName "mobileCountryCode") False
  check "panNumberHash is the hash column" (isPiiFieldName "panNumberHash") False
  check "fleetName is not a person name" (isPiiFieldName "fleetName") False
  check "details is not in the floor" (isPiiFieldName "details") False
  check "an extra name is not in the floor" (isPiiFieldName "middleName") False
  check "an extra name matches only when listed" (isPiiFieldNameWith ["middleName"] "middleName") True
  check "the floor still matches when the extra list is empty" (isPiiFieldNameWith [] "email") True
  check "new plain Text is rejected" (bad "panNumber" "Text") True
  check "new Maybe Text is rejected" (bad "email" "Maybe Text") True
  check "EncryptedHashedField is not plain Text" (bad "panNumber" "Maybe (EncryptedHashedField e Text)") False
  check "a field already in HEAD is kept" (grandfathered "email" "Maybe Text") False
  check "extra name rejects new Text" (withExtra "middleName" "Text") True
  check "extra name does nothing while the list is empty" (bad "middleName" "Text") False
  check "NotEncryptedField is an allowed PII type" (bad "panNumber" "NotEncryptedField") False
  check "Maybe NotEncryptedField is an allowed PII type" (bad "email" "Maybe NotEncryptedField") False
  where
    bad = violation []
    withExtra field typ = violation ["middleName"] field typ
    grandfathered field typ = not (null (plaintextPiiFields [] (Set.singleton ("Person", field)) [("Person", field, typ)]))
    violation extra field typ = not (null (plaintextPiiFields extra Set.empty [("Person", field, typ)]))
    check msg got want =
      unless (got == want) $
        fail (msg <> "\n got:  " <> show got <> "\n want: " <> show want)

-- NotEncryptedField is a mark. It becomes Text; EncryptedHashedField stays.
checkNotEncryptedField :: IO ()
checkNotEncryptedField = do
  check "mark expands to Text" (expand "NotEncryptedField") ("Text", True)
  check "Maybe mark expands to Maybe Text" (expand "Maybe NotEncryptedField") ("Maybe Text", True)
  check "parenthesised mark expands to Maybe (Text)" (expand "Maybe (NotEncryptedField)") ("Maybe (Text)", True)
  check "EncryptedHashedField is unchanged" (expand "Maybe (EncryptedHashedField e Text)") ("Maybe (EncryptedHashedField e Text)", False)
  check "plain Text is unchanged" (expand "Text") ("Text", False)
  check "warning names the table and the field" ("Person.panNumber" `T.isInfixOf` notEncryptedPlaintextWarning "Person" "panNumber") True
  where
    expand = expandNotEncryptedField
    check msg got want =
      unless (got == want) $
        fail (msg <> "\n got:  " <> show got <> "\n want: " <> show want)

-- One YAML type line. Strict and Maybe each get their own columns and fromTType.
checkEncryptedColumnDefaults :: IO ()
checkEncryptedColumnDefaults = do
  check "strict columns are Text and DbHash" (defaultEncryptedBeamTypes "EncryptedHashedField e Text") ("Text", "Kernel.External.Encryption.DbHash")
  check "Maybe columns are Maybe Text and Maybe DbHash" (defaultEncryptedBeamTypes "Maybe (EncryptedHashedField e Text)") ("Maybe Text", "Maybe Kernel.External.Encryption.DbHash")
  check "strict fromTType uses the constructor" (defaultEncryptedFromTType "EncryptedHashedField e Text" "panNumber") "EncryptedHashed (Encrypted panNumberEncrypted) panNumberHash|E"
  check "Maybe fromTType uses the applicative form" (defaultEncryptedFromTType "Maybe (EncryptedHashedField e Text)" "panNumber") "EncryptedHashed <$> (Encrypted <$> panNumberEncrypted) <*> panNumberHash|E"
  where
    check msg got want =
      unless (got == want) $
        fail (msg <> "\n got:  " <> show got <> "\n want: " <> show want)

-- One update parameter becomes Se.Set on both columns, using that column's toTType.
checkEncryptedUpdateSets :: IO ()
checkEncryptedUpdateSets = do
  check "strict update sets use &" (printed "EncryptedHashedField e Text") "[Se.Set Beam.panNumberEncrypted (((panNumber & unEncrypted . encrypted))), Se.Set Beam.panNumberHash ((panNumber & hash))]"
  check "Maybe update sets use <&>" (printed "Maybe (EncryptedHashedField e Text)") "[Se.Set Beam.panNumberEncrypted (((panNumber <&> unEncrypted . encrypted))), Se.Set Beam.panNumberHash ((panNumber <&> hash))]"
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
    check msg got want =
      unless (got == want) $
        fail (msg <> "\n got:  " <> got <> "\n want: " <> want)

-- encryptExisting keeps the old column. Maybe clears it; strict Text cannot take Nothing.
checkEncryptExisting :: IO ()
checkEncryptExisting = do
  check
    "Maybe keeps Dec and clears the old column"
    (legacyPlainColumn "Maybe (EncryptedHashedField e Text)" "gstNumber")
    LegacyPlainColumn
      { legacyDecField = "gstNumberDec",
        legacyDecType = "Maybe Text",
        legacyColumn = "gstNumber",
        legacyColumnType = "Maybe Text",
        legacyClear = Just "Nothing"
      }
  check
    "strict keeps Dec and does not write Nothing"
    (legacyPlainColumn "EncryptedHashedField e Text" "panNumber")
    LegacyPlainColumn
      { legacyDecField = "panNumberDec",
        legacyDecType = "Text",
        legacyColumn = "panNumber",
        legacyColumnType = "Text",
        legacyClear = Nothing
      }
  check "beamFields beside encryptExisting is an error" (encryptExistingBeamError "gstNumber" True) (Just "gstNumber: encryptExisting and beamFields both describe this column")
  check "encryptExisting without beamFields is accepted" (encryptExistingBeamError "gstNumber" False) Nothing
  where
    check msg got want =
      unless (got == want) $
        fail (msg <> "\n got:  " <> show got <> "\n want: " <> show want)

-- hideSecrets drops named fields. A floor name in neither list fails generation.
-- A sum stores an in-spec payload as the audit type built for it, and leaves a
-- payload from outside the spec as its own type.
checkHideSecretsSpec :: IO ()
checkHideSecretsSpec = do
  check "a floor name in neither list fails" (hasError "matches the PII name list" (checked [card] [])) True
  check "hideSecrets accepts the floor name" (null (checked [cardKept] [])) True
  check "forceKeepSecrets accepts the floor name" (null (checked [cardKeptAsIs] [])) True
  check "an unknown hideSecrets name fails" (hasError "not a field" (checked [cardUnknown] [])) True
  check "a name in both lists fails" (hasError "both hideSecrets and forceKeepSecrets" (checked [cardBoth] [])) True
  check "a reached type does not need derive" (null (checked [cardNoDerive] [])) True
  check "a response the request does not reach is not floor-checked" (null (checkedFrom ["TripReq"] [address, tripReq] [])) True
  check "a reached nested floor name fails" (hasError "Address.address" (checkedFrom ["TripReq"] [address, tripWithAddress] [])) True
  check "a sum does not take hideSecrets" (hasError "is a sum" (checked [sumWithList] [])) True
  check "the audit record drops the named field" ("aadhaarNumber" `isInfixOf` tRecord) False
  check "the audit record copies the rest" ("consent :: Int" `isInfixOf` tRecord) True
  check "an outside payload does not force an audit sum" ("Kernel.Prelude.identity" `isInfixOf` outsidePreview && not ("ReqWithoutSecrets" `isInfixOf` outsidePreview)) True
  check "an in-spec payload uses its audit type" ("RCApproveDetailsT" `isInfixOf` approvePreview && "hideSecrets inner" `isInfixOf` approvePreview) True
  check "an outside payload stays its own type" ("SSNApproveT Text" `isInfixOf` approveSumDecl && "SSNApprove inner -> SSNApproveT inner" `isInfixOf` approvePreview && not ("ReqWithoutSecrets" `isInfixOf` approveSumDecl)) True
  check "an Id payload is not a secret" (null (checked [idOnly] [])) True
  check "an Id payload is copied when another branch is wrapped" ("UploadProfile inner -> UploadProfileT inner" `isInfixOf` idMixedPreview && "Note inner -> NoteT (hideSecrets inner)" `isInfixOf` idMixedPreview) True
  check "an in-spec payload is passed to hideSecrets" ("hideSecrets inner" `isInfixOf` identityPreview && "Kernel.Prelude.identity" `isInfixOf` identityPreview) True
  check "an in-spec field uses its audit type" ("metadata :: DocumentRegisterMetadataT" `isInfixOf` nestedPreview && "metadata = hideSecrets metadata" `isInfixOf` nestedPreview) True
  check "a list field maps hideSecrets" ("trips :: [TripDetailsT]" `isInfixOf` listPreview && "trips = map hideSecrets trips" `isInfixOf` listPreview) True
  check "a Maybe field lifts hideSecrets" ("start :: Maybe AddressT" `isInfixOf` maybePreview && "start = hideSecrets <$> start" `isInfixOf` maybePreview) True
  check "RecordWildCards is emitted when a field is copied" (hideSecretsExtensions [] ["AadhaarCardReq"] [cardKept] == ["RecordWildCards"]) True
  check "a mapped type is not floor-checked" (null (checkedWith [("MembershipFeeCreateReq", "MembershipFeeCreateReq")] [mappedFee])) True
  check "a mapped type does not also take a hideSecrets list" (hasError "hideSecretsMapping" (checkedWith [("MembershipFeeCreateReq", "MembershipFeeCreateReq")] [mappedFeeListed])) True
  check "a mapped type gets no generated instance" (not ("HideSecrets MembershipFeeCreateReq" `isInfixOf` mappedPreview)) True
  check "a mapped payload is passed to its instance" ("Fee inner -> FeeT (hideSecrets inner)" `isInfixOf` mappedPreview && "FeeT MembershipFeeCreateReq" `isInfixOf` mappedPreview) True
  check "a mapped field uses the right-hand type" ("fcmConfig :: Maybe FCMConfigUpdateTReq" `isInfixOf` mappedFieldPreview && "fcmConfig = hideSecrets <$> fcmConfig" `isInfixOf` mappedFieldPreview) True
  check "a type synonym is the inner type" ("HideSecrets DriverHomeLocationAPIEntity" `isInfixOf` synonymPreview && "DriverHomeLocationAPIEntityT" `isInfixOf` synonymPreview && not ("UpdateDriverHomeLocationTReq" `isInfixOf` synonymPreview) && not ("HideSecrets UpdateDriverHomeLocationReq" `isInfixOf` synonymPreview)) True
  check "a type synonym reaches the inner floor name" (hasError "DriverHomeLocationAPIEntity.address" (checkedFrom ["UpdateDriverHomeLocationReq"] [homeOpen, updateReq] [])) True
  check "a field that is a type synonym uses the inner audit type" ("location :: DriverHomeLocationAPIEntityT" `isInfixOf` synonymFieldPreview && "location = hideSecrets location" `isInfixOf` synonymFieldPreview) True
  check "a list synonym maps hideSecrets over the inner type" ("locations :: [DriverHomeLocationAPIEntityT]" `isInfixOf` synonymListPreview && "locations = map hideSecrets locations" `isInfixOf` synonymListPreview) True
  check "a type synonym does not take hideSecrets" (hasError "type synonym" (checked [updateReqListed] [])) True
  (_, parsed) <- apiParser' testApiRead hideSecretsYamlFilePath
  let parsedHide = [hide | TypeObject _ ("AadhaarCardReq", _) _ hide _ <- parsed ^. apiTypes . types]
  check "the spec list is read" parsedHide [["aadhaarNumber"]]
  check "the mapping is read" (parsed ^. apiTypes . hideSecretsMapping) [("FCMConfigUpdateReq", "FCMConfigUpdateTReq")]
  where
    hideSecretsYamlFilePath = "./tests/hide-secrets-api.yaml"
    card = mkRec "AadhaarCardReq" [("aadhaarNumber", "Text"), ("consent", "Int")] ["'HideSecrets"] [] []
    cardKept = mkRec "AadhaarCardReq" [("aadhaarNumber", "Text"), ("consent", "Int")] ["'HideSecrets"] ["aadhaarNumber"] []
    cardKeptAsIs = mkRec "AadhaarCardReq" [("aadhaarNumber", "Text"), ("consent", "Int")] ["'HideSecrets"] [] ["aadhaarNumber"]
    cardUnknown = mkRec "AadhaarCardReq" [("consent", "Int")] ["'HideSecrets"] ["aadhaarNumber"] []
    cardBoth = mkRec "AadhaarCardReq" [("aadhaarNumber", "Text")] ["'HideSecrets"] ["aadhaarNumber"] ["aadhaarNumber"]
    cardNoDerive = mkRec "AadhaarCardReq" [("consent", "Int")] [] ["consent"] []
    address = mkRec "Address" [("address", "Text")] [] [] []
    tripReq = mkRec "TripReq" [("note", "Text")] [] [] []
    tripWithAddress = mkRec "TripReq" [("start", "Address")] [] [] []
    metadata = mkRec "DocumentRegisterMetadata" [("driverLicense", "Text"), ("ok", "Int")] [] ["driverLicense"] []
    registerReq = mkRec "DocumentRegisterReq" [("metadata", "DocumentRegisterMetadata"), ("note", "Text")] [] [] []
    tripDetails = mkRec "TripDetails" [("vehicleNumber", "Text"), ("ok", "Int")] [] ["vehicleNumber"] []
    plannerReq = mkRec "TripPlannerReq" [("trips", "[TripDetails]"), ("note", "Text")] [] [] []
    addressKept = mkRec "Address" [("address", "Text"), ("ok", "Int")] [] ["address"] []
    locatedReq = mkRec "LocatedReq" [("start", "Maybe Address")] [] [] []
    sumWithList = TypeObject Data ("RideInfo", ([("enum", "Bus BusRideInfo")], ["'HideSecrets"])) False ["driverName"] []
    insidePayload = mkRec "GoogleCfgUpdateReq" [("googleMapsUrl", "Text")] ["'HideSecrets"] [] []
    insideSum = mkEnum "MapsServiceConfigUpdateReq" "GoogleConfigUpdateReq GoogleCfgUpdateReq" ["'HideSecrets"]
    outsideSum = mkEnum "MapsServiceConfigUpdateReq" "GoogleConfigUpdateReq GoogleCfgUpdateReq" ["'HideSecrets"]
    rcApprove = mkRec "RCApproveDetails" [("aadhaarNumber", "Text"), ("ok", "Int")] ["'HideSecrets"] ["aadhaarNumber"] []
    approveSum = mkEnum "ApproveDetails" "RC RCApproveDetails | SSNApprove Text" ["'HideSecrets"]
    noteReq = mkRec "NoteReq" [("aadhaarNumber", "Text")] ["'HideSecrets"] ["aadhaarNumber"] []
    recordPreview = previewHaskellTypes [cardKept]
    tRecord = takeUntil "instance" (dropUntil "data AadhaarCardTReq" recordPreview)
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
    idOnly = mkEnum "Pics" "UploadProfile (Kernel.Types.Id.Id Dashboard.Common.Image)" ["'HideSecrets"]
    idMixed = mkEnum "Pics" "UploadProfile (Kernel.Types.Id.Id Dashboard.Common.Image) | Note NoteReq" ["'HideSecrets"]
    idMixedPreview = previewHaskellTypes [noteReq, idMixed]
    identityPreview = previewHaskellTypes [insidePayload, insideSum]
    nestedPreview = previewHaskellTypes [metadata, registerReq]
    listPreview = previewHaskellTypes [tripDetails, plannerReq]
    maybePreview = previewHaskellTypes [addressKept, locatedReq]
    mappedFee = mkRec "MembershipFeeCreateReq" [("aadhaarNumber", "Text")] ["'HideSecrets"] [] []
    mappedFeeListed = mkRec "MembershipFeeCreateReq" [("aadhaarNumber", "Text")] ["'HideSecrets"] ["aadhaarNumber"] []
    mappedSum = mkEnum "Pay" "Fee MembershipFeeCreateReq" ["'HideSecrets"]
    mappedPreview = previewHaskellTypesWith [("MembershipFeeCreateReq", "MembershipFeeCreateReq")] ["Pay"] [mappedFee, mappedSum]
    merchantUpdate = mkRec "MerchantUpdateReq" [("fcmConfig", "Maybe FCMConfigUpdateReq"), ("name", "Text")] ["'HideSecrets"] [] []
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
    check msg got want =
      unless (got == want) $
        fail (msg <> "\n got:  " <> show got <> "\n want: " <> show want)

checkReadEnum :: IO ()
checkReadEnum = do
  let joined = "SSNApprove, RC RCApproveDetails, UploadProfile (Id Image), SingleLineImage Text Int Int"
      listed =
        Array $
          V.fromList
            [ String "SSNApprove",
              arm "RC" "RCApproveDetails",
              arm "UploadProfile" "(Id Image)",
              arm "SingleLineImage" "Text Int Int"
            ]
  check "a list flattens to the comma-separated string" (readEnum listed) joined
  check "a string is unchanged" (readEnum (String joined)) joined
  check "parentheses around Id pass" (readEnum (String "UploadProfile (Id Image)")) "UploadProfile (Id Image)"
  check "parentheses around Maybe pass" (readEnum (String "Foo (Maybe (Id Image))")) "Foo (Maybe (Id Image))"
  check "three plain fields pass" (readEnum (String "SingleLineImage Text Int Int")) "SingleLineImage Text Int Int"
  check "a pipe-separated enum passes" (readEnum (String "A AType | B (Id Image)")) "A AType | B (Id Image)"
  raises "UploadProfile Id Image" "(Id Image)"
  raises "Foo Maybe Text" "(Maybe Text)"
  raises "Names NonEmpty Text" "(NonEmpty Text)"
  raises "Foo Maybe (Id Image)" "(Maybe (Id Image))"
  raises "C Kernel.Types.Id.Id Image" "(Kernel.Types.Id.Id Image)"
  where
    arm name payload = Object (KM.singleton (fromText name) (String payload))
    raises src needle = do
      result <- try (evaluate (T.length (readEnum (String src))))
      case result of
        Left (ErrorCall msg) ->
          unless (T.unpack needle `isInfixOf` msg) $
            fail (T.unpack src <> "\n got:  " <> msg <> "\n want: " <> T.unpack needle)
        Right _ -> fail (T.unpack src <> "\n expected an error containing " <> T.unpack needle)
    check msg got want =
      unless (got == want) $
        fail (msg <> "\n got:  " <> T.unpack got <> "\n want: " <> T.unpack want)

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
