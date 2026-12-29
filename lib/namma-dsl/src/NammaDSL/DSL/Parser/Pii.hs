{-# LANGUAGE OverloadedStrings #-}

-- | Floor for storage fields that must not be introduced as plaintext.
--
-- 'isPiiFieldName' is the floor. '_extraPiiFieldNames' in the dhall config
-- only adds names; it cannot drop one. A name matches when its camelCase
-- tokens are a suffix of the field: 'panNumber' matches, 'panImageId' and
-- 'mobileCountryCode' do not, and 'customerMobileNumber' matches 'mobileNumber'.
module NammaDSL.DSL.Parser.Pii
  ( isPiiFieldNameWith,
    plaintextPiiFields,
    checkPlaintextPii,
    expandNotEncryptedField,
    notEncryptedPlaintextWarning,
  )
where

import Control.Monad (unless)
import Data.Aeson (Object, Value (..))
import Data.Aeson.Key (Key, toString)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import Data.Char (isUpper)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import qualified Data.Yaml as Yaml
import NammaDSL.DSL.Syntax.Common (FileState (..))
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import Prelude

-- | Names of columns that are already 'EncryptedHashedField', plus plaintext
-- columns that are the same kind of value (a person, a phone, a document, an
-- account). 'details' is encrypted in one table and is not in this list: the
-- word is not a person or a document, and a suffix match on it would reject
-- every new @details@ field.
piiFieldNames :: [T.Text]
piiFieldNames =
  [ "aadhaar",
    "aadhaarNumber",
    "aadharNo",
    "accountNumber",
    "address",
    "agreementLetter",
    "alternateMobileNumber",
    "apiKey",
    "applicationNumber",
    "bankAccountNumber",
    "bankIfsc",
    "businessEmail",
    "businessLicenseNumber",
    "certificateNumber",
    "customerEmail",
    "customerMobileNumber",
    "customerPhone",
    "dlNumber",
    "docCancelledCheque",
    "docPan",
    "documentNumber",
    "driverAlternateNumber",
    "driverLicense",
    "driverName",
    "driverNumber",
    "driverPhoneNumber",
    "email",
    "emailAddress",
    "firstName",
    "fullName",
    "gstNumber",
    "gstin",
    "guardianMobileNumber",
    "ifscCode",
    "imeiNumber",
    "lastName",
    "legalName",
    "licenseNumber",
    "mobile",
    "mobileNo",
    "mobileNumber",
    "nameAtBank",
    "nocNumber",
    "nomineeName",
    "pan",
    "panCardNumber",
    "panNumber",
    "payoutVpa",
    "payoutVpaBankAccount",
    "permitNumber",
    "phone",
    "phoneNumber",
    "policyNumber",
    "pucNumber",
    "qrToken",
    "ssn",
    "stripeIdNumber",
    "tradeName",
    "udyamNumber",
    "vatNumber",
    "vehicleNumber",
    "voterIdNumber"
  ]

-- | 'NotEncryptedField' is a YAML mark, not a Haskell type. It becomes 'Text'
-- before the type is qualified. 'EncryptedHashedField' is left as written.
-- The Bool is True when a mark was replaced.
expandNotEncryptedField :: T.Text -> (T.Text, Bool)
expandNotEncryptedField raw =
  let (ty, rel) = T.breakOn "|" raw
      tokens = tokenize ty
      hit = any isNotEncryptedMark tokens
      ty' = T.concat (map (\token -> if isNotEncryptedMark token then "Text" else token) tokens)
   in (ty' <> rel, hit)

notEncryptedPlaintextWarning :: T.Text -> T.Text -> T.Text
notEncryptedPlaintextWarning table field =
  table <> "." <> field <> ": NotEncryptedField leaves this value as plain text"

isNotEncryptedMark :: T.Text -> Bool
isNotEncryptedMark token =
  token == "NotEncryptedField" || T.isSuffixOf ".NotEncryptedField" token

tokenize :: T.Text -> [T.Text]
tokenize t
  | T.null t = []
  | otherwise =
    let (chunk, rest) =
          if isTypeDelim (T.head t)
            then T.span isTypeDelim t
            else T.span (not . isTypeDelim) t
     in chunk : tokenize rest

isTypeDelim :: Char -> Bool
isTypeDelim c = c `elem` ("()[]', " :: String)

-- | True when 'name' ends with one of 'piiFieldNames' plus extra names from dhall,
-- split on camelCase. Used suffix rule.
isPiiFieldNameWith :: [T.Text] -> T.Text -> Bool
isPiiFieldNameWith extra name =
  let tokens = camelTokens name
   in any (\entry -> tokenSuffix (camelTokens entry) tokens) (piiFieldNames <> extra)

-- | Fields whose name is PII and whose type is plaintext: 'Text', 'String',
-- 'ByteString', a list of those, or 'Maybe' / 'NonEmpty' around them.
-- 'grandfathered' is the @(table, field)@ pairs already present in HEAD.
-- Encrypted types and 'DbHash' are not plaintext.
plaintextPiiFields :: [T.Text] -> Set.Set (T.Text, T.Text) -> [(T.Text, T.Text, T.Text)] -> [(T.Text, T.Text, T.Text)]
plaintextPiiFields extra grandfathered =
  filter
    ( \(table, field, typ) ->
        (table, field) `Set.notMember` grandfathered
          && isPiiFieldNameWith extra field
          && isBareTextType typ
    )

-- | On a new or changed storage spec, fail when a field that was not in HEAD
-- is plaintext under a PII name. 'extra' is '_extraPiiFieldNames' from dhall.
checkPlaintextPii :: FileState -> [String] -> FilePath -> IO ()
checkPlaintextPii fileState extra filepath
  | fileState `notElem` [NEW, CHANGED] = pure ()
  | otherwise = do
    current <- BS.readFile filepath
    grandfathered <-
      if fileState == CHANGED
        then fieldKeysAtHead filepath
        else pure Set.empty
    case plaintextPiiInYaml (map T.pack extra) grandfathered current of
      Left err -> error (filepath <> ": " <> err)
      Right [] -> pure ()
      Right bad -> error (renderPiiError filepath bad)

plaintextPiiInYaml :: [T.Text] -> Set.Set (T.Text, T.Text) -> BS.ByteString -> Either String [(T.Text, T.Text, T.Text)]
plaintextPiiInYaml extra grandfathered contents =
  case Yaml.decodeEither' contents of
    Left err -> Left (Yaml.prettyPrintParseException err)
    Right obj -> Right (plaintextPiiFields extra grandfathered (specFieldTypes obj))

fieldKeysAtHead :: FilePath -> IO (Set.Set (T.Text, T.Text))
fieldKeysAtHead filepath = do
  (listCode, listed, listErr) <- readProcessWithExitCode "git" ["ls-files", "--full-name", "--", filepath] ""
  let rel = takeWhile (/= '\n') listed
  unless (listCode == ExitSuccess && not (null rel)) $
    error $
      filepath <> ": the spec changed, but git has no HEAD path, so a new plaintext PII field cannot be told from an old one. " <> listErr
  (showCode, shown, showErr) <- readProcessWithExitCode "git" ["show", "HEAD:" <> rel] ""
  unless (showCode == ExitSuccess) $
    error $
      filepath <> ": cannot read the HEAD spec, so a new plaintext PII field cannot be told from an old one. " <> showErr
  case Yaml.decodeEither' (TE.encodeUtf8 (T.pack shown)) of
    Left err -> error (filepath <> ": HEAD spec is not valid YAML: " <> Yaml.prettyPrintParseException err)
    Right obj -> pure $ Set.fromList [(table, field) | (table, field, _) <- specFieldTypes obj]

renderPiiError :: FilePath -> [(T.Text, T.Text, T.Text)] -> String
renderPiiError filepath bad =
  unlines $
    (filepath <> ": a new field with a PII name is plaintext.") :
    "Use EncryptedHashedField e Text, or Maybe (EncryptedHashedField e Text)." :
      ["  " <> T.unpack table <> "." <> T.unpack field <> " : " <> T.unpack typ | (table, field, typ) <- bad]

-- | Domain fields of every table: @(table, field, type)@. @imports@ is not a table.
specFieldTypes :: Object -> [(T.Text, T.Text, T.Text)]
specFieldTypes obj =
  [ (T.pack table, T.pack (toString field), typ)
    | (table, tableObj) <- objectPairs obj,
      table /= "imports",
      (field, String typ) <- stringPairs =<< maybe [] pure (KM.lookup "fields" tableObj)
  ]

objectPairs :: Object -> [(String, Object)]
objectPairs obj =
  [ (toString key, child)
    | (key, Object child) <- KM.toList obj
  ]

stringPairs :: Value -> [(Key, Value)]
stringPairs (Object obj) = KM.toList obj
stringPairs (Array arr) = concatMap stringPairs (V.toList arr)
stringPairs _ = []

-- | @panNumber@ is @["pan","number"]@. A trailing capital starts a new token.
camelTokens :: T.Text -> [T.Text]
camelTokens = go . T.unpack
  where
    go [] = []
    go (c : cs) =
      let (word, rest) = break isUpper cs
       in T.toLower (T.pack (c : word)) : go rest

tokenSuffix :: [T.Text] -> [T.Text] -> Bool
tokenSuffix needle haystack =
  not (null needle)
    && length needle <= length haystack
    && drop (length haystack - length needle) haystack == needle

-- | True when the YAML type is a plaintext string, including a list of them.
-- Encrypted wrappers keep 'Text' as an argument and are not plaintext.
isBareTextType :: T.Text -> Bool
isBareTextType raw =
  let typ = T.strip (fst (T.breakOn "|" raw))
      leaves = map leaf (T.words (T.map space typ))
      space c
        | c `elem` ("()[]'\"" :: String) = ' '
        | otherwise = c
      leaf word = T.toLower (T.takeWhileEnd (/= '.') word)
      unmarked = all (`notElem` encryptedOrMarked) leaves
   in unmarked && dropWrappers leaves `elem` map (: []) plaintextLeaves

plaintextLeaves :: [T.Text]
plaintextLeaves = ["text", "string", "bytestring", "shortbytestring"]

encryptedOrMarked :: [T.Text]
encryptedOrMarked =
  [ "encryptedhashedfield",
    "encryptedhashedwithfallbackfield",
    "encryptedfield",
    "notencryptedfield",
    "dbhash"
  ]

dropWrappers :: [T.Text] -> [T.Text]
dropWrappers (w : rest)
  | w `elem` ["maybe", "nonempty"] = dropWrappers rest
dropWrappers leaves = leaves
