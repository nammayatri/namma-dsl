{-# LANGUAGE OverloadedStrings #-}

-- | Audit copy of a dashboard request.
--
-- 'hideSecrets' in the spec is the only list the generator obeys: those fields
-- are absent from the type stored in the transaction table. 'forceKeepSecrets'
-- keeps a floor name in that copy. A floor name on a 'HideSecrets' type that is
-- in neither list fails generation. A sum has no such lists. A payload declared
-- in this spec is stored as the audit type the generator built for it, when
-- that type differs. A payload whose own copy is identity is copied as it is.
-- A payload from outside the spec keeps its own type. A name in the mapping is
-- an instance that is already written: the generator does not emit it, and an
-- audit copy it does build stores the right-hand name and calls 'hideSecrets'.
-- A @recordType: Type@ synonym is the inner type. The generator reads that
-- type and does not build an audit type for the synonym name.
module NammaDSL.DSL.Parser.HideSecrets
  ( ArmPayload (..),
    AuditDecl (..),
    CopyLift (..),
    SecretMapping,
    Wrap (..),
    auditDecl,
    auditName,
    auditPayload,
    auditedRequestRoots,
    checkHideSecrets,
    hideSecretsExtensions,
    isMapped,
    keptCopies,
    parseEnumArms,
    reachable,
  )
where

import Control.Lens ((^.))
import Data.List (find)
import Data.Maybe (isJust, maybeToList)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import NammaDSL.DSL.Parser.Pii (isPiiFieldNameWith)
import NammaDSL.DSL.Syntax.API (ApiMultipart (..), ApiReq (..), ApiTT, ApiType (..), TypeObject (..), apiAuditRequestBody, apiMultipartType, apiReqType, apiType)
import NammaDSL.DSL.Syntax.Common (RecordType (..))
import Prelude

data AuditDecl
  = AuditIdentity
  | AuditRecord Text [(Text, Text)]
  | AuditSum Text [(Text, ArmPayload)]
  deriving (Eq, Show)

-- | What an enum arm carries into the audit copy.
-- 'ArmKeep' is a payload that is not a secret, such as @Id Image@: the value
-- is copied through and is not a reason to build an audit sum.
data ArmPayload = ArmNone | ArmHide Text | ArmKeep Text
  deriving (Eq, Show)

-- | Left is a type with a handwritten 'HideSecrets' instance. Right is that
-- instance's audit type, and the two may be the same name.
type SecretMapping = [(Text, Text)]

-- | How a kept field is written. 'CopyAsIs' stays in the record wildcard.
-- Anything else is an explicit call of the instance named by the mapping,
-- lifted through 'Maybe' and lists.
data CopyLift = CopyAsIs | CopyWrapped [Wrap]
  deriving (Eq, Show)

data Wrap = WrapMaybe | WrapList
  deriving (Eq, Show)

-- | @AadhaarCardReq@ becomes @AadhaarCardTReq@. A name that does not end in
-- @Req@ gets a trailing @T@.
auditName :: Text -> Text
auditName name
  | "Req" `T.isSuffixOf` name = T.dropEnd 3 name <> "TReq"
  | otherwise = name <> "T"

-- | What the generator emits for one reached type. A mapped type is
-- 'AuditIdentity' here because its instance is written by hand. A cycle
-- likewise stops at 'AuditIdentity' so two types that mention each other
-- cannot decide each other's audit name forever.
auditDecl :: SecretMapping -> [TypeObject] -> TypeObject -> AuditDecl
auditDecl mapping allTypes = decide mapping allTypes Set.empty

decide :: SecretMapping -> [TypeObject] -> Set.Set Text -> TypeObject -> AuditDecl
decide mapping allTypes seen typeObj
  | isMapped mapping (typeNameOf typeObj) = AuditIdentity
  | isTypeSynonym typeObj = AuditIdentity
  | typeNameOf typeObj `Set.member` seen = AuditIdentity
  | isEnum typeObj =
    if sumNeedsWrapper mapping allTypes (Set.insert (typeNameOf typeObj) seen) typeObj
      then AuditSum (auditName (typeNameOf typeObj)) (enumArms typeObj)
      else AuditIdentity
  | recordChanges mapping allTypes (Set.insert (typeNameOf typeObj) seen) typeObj =
    AuditRecord (auditName (typeNameOf typeObj)) (keptFieldTypes mapping allTypes (Set.insert (typeNameOf typeObj) seen) typeObj)
  | otherwise = AuditIdentity

-- | @RecordWildCards@ is how a record copy is printed. A sum uses an ordinary case.
hideSecretsExtensions :: SecretMapping -> [Text] -> [TypeObject] -> [String]
hideSecretsExtensions mapping roots types =
  ["RecordWildCards" | any keepsAField types]
  where
    reached = reachable mapping types roots
    keepsAField typeObj =
      typeNameOf typeObj `Set.member` reached
        && case auditDecl mapping types typeObj of
          AuditRecord _ kept -> not (null kept)
          _ -> False

-- | Request bodies that are written into the transaction table: not GET, and
-- not an endpoint whose audit row drops the body. 'Id' payloads are not roots.
auditedRequestRoots :: [ApiTT] -> [Text]
auditedRequestRoots = concatMap root
  where
    root api
      | api ^. apiType == GET = []
      | not (api ^. apiAuditRequestBody) = []
      | otherwise =
        concatMap (\(ApiReq ty _) -> [ty]) (maybeToList (api ^. apiReqType))
          ++ concatMap (\(ApiMultipart ty) -> [ty]) (maybeToList (api ^. apiMultipartType))

-- | Types of this spec reached from the audited request bodies. A mapped type
-- is not entered: its instance is already written. 'Id' is not entered. A
-- type synonym is not entered either: it is the inner type, and that is what
-- is entered.
reachable :: SecretMapping -> [TypeObject] -> [Text] -> Set.Set Text
reachable mapping types roots = go Set.empty Set.empty (map localName roots)
  where
    go reached _ [] = reached
    go reached followed (name : rest)
      | name `Set.member` reached || name `Set.member` followed || isMapped mapping name = go reached followed rest
      | Just typeObj <- findType name types,
        isTypeSynonym typeObj =
        go reached (Set.insert name followed) (maybe rest (: rest) (typeSynonym typeObj >>= typeHead))
      | Just typeObj <- findType name types =
        go (Set.insert name reached) followed (mentions typeObj ++ rest)
      | otherwise = go reached followed rest
    mentions typeObj
      | isEnum typeObj = concatMap mentioned [payload | (_, ArmHide payload) <- enumArms typeObj]
      | otherwise = concatMap (mentioned . snd) (recordFields typeObj)
    mentioned = maybeToList . typeHead

-- | Empty when the spec is consistent. The messages are the generation error.
-- Only types reached from an audited request are checked. A mapped type is
-- not checked, except that a hideSecrets list on it is refused. The deprecated
-- @derive: "'HideSecrets"@ is refused on every type.
checkHideSecrets :: [Text] -> SecretMapping -> [Text] -> [TypeObject] -> [String]
checkHideSecrets extra mapping roots types =
  let reached = reachable mapping types roots
   in concatMap (\typeObj -> deprecatedDeriveErrors typeObj <> typeErrors extra mapping reached typeObj) types

-- | The generator decides on its own which types get a 'HideSecrets' instance.
deprecatedDeriveErrors :: TypeObject -> [String]
deprecatedDeriveErrors (TypeObject _ (name, (_, derivations)) _ _ _) =
  [ "`"
      <> T.unpack name
      <> "`: derive \"'HideSecrets\" is deprecated. Remove it if there are no PII fields, or use hideSecrets instead."
    | any isHideSecretsDerive derivations
  ]
  where
    isHideSecretsDerive derive = maybe False ((== "HideSecrets") . localName) (T.stripPrefix "'" (T.strip derive))

typeErrors :: [Text] -> SecretMapping -> Set.Set Text -> TypeObject -> [String]
typeErrors extra mapping reached typeObj =
  let name = typeNameOf typeObj
      hide = hideOf typeObj
      keep = forceKeepOf typeObj
      listed = not (null hide) || not (null keep)
   in case () of
        _
          | isMapped mapping name ->
            [ "`"
                <> T.unpack name
                <> "` is in hideSecretsMapping, so hideSecrets and forceKeepSecrets are not applied. The instance is written by hand."
              | listed
            ]
        _
          | isTypeSynonym typeObj ->
            [ "`"
                <> T.unpack name
                <> "` is a type synonym. hideSecrets and forceKeepSecrets belong on the inner type."
              | listed
            ]
        _ | not (name `Set.member` reached) -> []
        _ | isEnum typeObj -> ["`" <> T.unpack name <> "` is a sum. hideSecrets and forceKeepSecrets belong on its payload records." | listed]
        _ ->
          concat
            [ [ "`" <> T.unpack name <> "." <> T.unpack field <> "` is in both hideSecrets and forceKeepSecrets."
                | field <- hide,
                  field `elem` keep
              ],
              [ "`" <> T.unpack name <> "` lists `" <> T.unpack field <> "`, which is not a field of this type."
                | field <- hide <> keep,
                  field `notElem` map fst (recordFields typeObj)
              ],
              [ "`"
                  <> T.unpack name
                  <> "."
                  <> T.unpack field
                  <> "` matches the PII name list. Add the field to hideSecrets. Only if you are sure it is not PII, you may add it to forceKeepSecrets as an exception."
                | (field, _) <- recordFields typeObj,
                  isPiiFieldNameWith extra field,
                  field `notElem` hide,
                  field `notElem` keep
              ]
            ]

-- | @Bus BusRideInfo | Car CarRideInfo@, or a comma separated list of nullary
-- constructors. Two words in one arm are a constructor and its payload, including
-- a sum that has only one such arm and therefore no pipe. @(Id Image)@ is one
-- payload even though the type application contains a space, and it is 'ArmKeep'.
parseEnumArms :: Text -> [(Text, ArmPayload)]
parseEnumArms values
  | "|" `T.isInfixOf` values = map parseArm (T.splitOn "|" values)
  | otherwise = map parseArm (T.splitOn "," values)
  where
    parseArm arm = case T.words (T.strip arm) of
      [constructor] -> (constructor, ArmNone)
      [constructor, payload] -> (constructor, ArmHide payload)
      constructor : rest
        | isIdPayload (T.unwords rest) -> (constructor, ArmKeep (T.unwords rest))
      other -> error $ "An enum arm is a constructor, or a constructor and one payload type: " <> show other

-- | A mapped payload, or an in-spec payload whose own audit copy differs, is
-- passed to 'hideSecrets', so the sum needs its own audit type. An in-spec
-- payload that stays identity, a payload from outside the spec, and an 'Id'
-- are copied.
sumNeedsWrapper :: SecretMapping -> [TypeObject] -> Set.Set Text -> TypeObject -> Bool
sumNeedsWrapper mapping allTypes seen typeObj =
  any hides (enumArms typeObj)
  where
    hides (_, ArmHide payload) = payloadChanges payload
    hides _ = False
    payloadChanges payload
      | isMapped mapping payload = True
      | Just target <- plainSynonymTarget allTypes payload = payloadChanges target
      | Just inner <- findType payload allTypes,
        not (isTypeSynonym inner) =
        case decide mapping allTypes seen inner of
          AuditIdentity -> False
          _ -> True
      | otherwise = False

keptFieldTypes :: SecretMapping -> [TypeObject] -> Set.Set Text -> TypeObject -> [(Text, Text)]
keptFieldTypes mapping allTypes seen typeObj = [(field, fieldType) | (field, fieldType, _) <- keptCopiesAt mapping allTypes seen typeObj]

-- | Kept fields of a record audit copy. A mapped field, or a field whose
-- in-spec type has its own audit copy, is the audit name and is passed to
-- 'hideSecrets'.
keptCopies :: SecretMapping -> [TypeObject] -> TypeObject -> [(Text, Text, CopyLift)]
keptCopies mapping allTypes typeObj = keptCopiesAt mapping allTypes (Set.singleton (typeNameOf typeObj)) typeObj

keptCopiesAt :: SecretMapping -> [TypeObject] -> Set.Set Text -> TypeObject -> [(Text, Text, CopyLift)]
keptCopiesAt mapping allTypes seen typeObj =
  [ (field, fieldType, lift)
    | (field, rawType) <- recordFields typeObj,
      field `notElem` hideOf typeObj,
      let (fieldType, lift) = auditField mapping allTypes seen rawType
  ]

-- | A record needs its own audit type when it drops a field or one of the
-- fields it keeps is mapped, or is an in-spec type whose own copy differs.
recordChanges :: SecretMapping -> [TypeObject] -> Set.Set Text -> TypeObject -> Bool
recordChanges mapping allTypes seen typeObj =
  not (null (hideOf typeObj)) || any (\(_, _, lift) -> lift /= CopyAsIs) (keptCopiesAt mapping allTypes seen typeObj)

-- | The name is the left-hand side of the mapping. Qualification is ignored.
isMapped :: SecretMapping -> Text -> Bool
isMapped mapping name = isJust (lookup (localName name) mapping)

enumArms :: TypeObject -> [(Text, ArmPayload)]
enumArms typeObj = case lookup "enum" (recordFields typeObj) of
  Just values -> parseEnumArms values
  Nothing -> []

findType :: Text -> [TypeObject] -> Maybe TypeObject
findType payload = find (\typeObj -> typeNameOf typeObj == localName payload)

localName :: Text -> Text
localName = T.takeWhileEnd (/= '.')

-- | The type a field or a sum payload refers to, under 'Maybe' and a list.
-- 'Id' is not a type to enter.
typeHead :: Text -> Maybe Text
typeHead raw
  | isIdPayload raw = Nothing
  | Just (_, rest) <- splitMaybe (T.strip raw) = typeHead rest
  | Just rest <- splitList (T.strip raw) = typeHead rest
  | otherwise =
    let name = localName (stripWrappingParens (T.strip raw))
     in if T.null name then Nothing else Just name

isEnum :: TypeObject -> Bool
isEnum typeObj = any (\(field, _) -> field == "enum") (recordFields typeObj)

-- | @recordType: Type@. The name is the right-hand side, not a record with a
-- field called @type@.
isTypeSynonym :: TypeObject -> Bool
isTypeSynonym (TypeObject Type _ _ _ _) = True
isTypeSynonym _ = False

typeSynonym :: TypeObject -> Maybe Text
typeSynonym typeObj
  | isTypeSynonym typeObj = lookup "type" (recordFields typeObj)
  | otherwise = Nothing

-- | Follow a chain of synonyms to one named type. A list or 'Maybe' on the
-- right-hand side is not a sum payload, so that chain is left for the field walk.
plainSynonymTarget :: [TypeObject] -> Text -> Maybe Text
plainSynonymTarget allTypes name = go Set.empty name
  where
    go seen current
      | localName current `Set.member` seen = Nothing
      | Just inner <- findType current allTypes,
        isTypeSynonym inner,
        Just rhs <- typeSynonym inner,
        Just next <- plainName rhs =
        if maybe False isTypeSynonym (findType next allTypes)
          then go (Set.insert (localName current) seen) next
          else Just next
      | otherwise = Nothing
    plainName raw
      | isIdPayload raw = Nothing
      | isJust (splitMaybe (T.strip raw)) = Nothing
      | isJust (splitList (T.strip raw)) = Nothing
      | otherwise =
        let next = localName (stripWrappingParens (T.strip raw))
         in if T.null next then Nothing else Just next

typeNameOf :: TypeObject -> Text
typeNameOf (TypeObject _ (name, _) _ _ _) = name

recordFields :: TypeObject -> [(Text, Text)]
recordFields (TypeObject _ (_, (fields, _)) _ _ _) = fields

hideOf :: TypeObject -> [Text]
hideOf (TypeObject _ _ _ hide _) = hide

forceKeepOf :: TypeObject -> [Text]
forceKeepOf (TypeObject _ _ _ _ keep) = keep

-- | @Id Image@, including a qualified @Kernel.Types.Id.Id Dashboard.Common.Image@
-- wrapped in parentheses. The identifier is not the secret it points at.
isIdPayload :: Text -> Bool
isIdPayload payload = case T.words (stripWrappingParens (T.strip payload)) of
  (headType : _) -> localName (T.dropAround (== '(') headType) == "Id"
  [] -> False

stripWrappingParens :: Text -> Text
stripWrappingParens payload
  | "(" `T.isPrefixOf` payload && ")" `T.isSuffixOf` payload && T.length payload >= 2 =
    stripWrappingParens (T.strip (T.dropEnd 1 (T.drop 1 payload)))
  | otherwise = payload

-- | Type stored for a sum payload, and whether the value is passed to 'hideSecrets'.
-- A mapped payload uses the right-hand name and is always passed to 'hideSecrets',
-- including when that name is the payload's own type. A payload in this spec
-- uses the audit type the generator built, when that type differs. An in-spec
-- payload whose copy is identity, a payload from outside the spec, and an
-- 'Id' are copied unchanged.
auditPayload :: SecretMapping -> [TypeObject] -> ArmPayload -> (Text, Bool)
auditPayload _ _ ArmNone = ("", False)
auditPayload _ _ (ArmKeep payload) = (payload, False)
auditPayload mapping allTypes (ArmHide payload) =
  case plainSynonymTarget allTypes payload of
    Just target -> auditPayload mapping allTypes (ArmHide target)
    Nothing -> case lookup (localName payload) mapping of
      Just rhs -> (qualifyLike payload rhs, True)
      Nothing -> case findType payload allTypes of
        Just inner
          | isTypeSynonym inner -> (payload, False)
          | otherwise -> case auditDecl mapping allTypes inner of
            AuditIdentity -> (payload, False)
            AuditRecord name _ -> (name, True)
            AuditSum name _ -> (name, True)
        Nothing -> (payload, False)

-- | Field type of an audit record, and how its value is copied. A mapped name
-- keeps its 'Maybe' or list shape and is passed to 'hideSecrets'. A type
-- declared in this spec is passed to 'hideSecrets' only when its own copy
-- differs. 'Id' is copied.
auditField :: SecretMapping -> [TypeObject] -> Set.Set Text -> Text -> (Text, CopyLift)
auditField mapping allTypes seen original = go [] Set.empty (T.strip original)
  where
    go wraps followed fieldType
      | Just (prefix, rest) <- splitMaybe fieldType =
        go (wraps ++ [(prefix, WrapMaybe)]) followed (T.strip rest)
      | Just rest <- splitList fieldType =
        go (wraps ++ [("", WrapList)]) followed (T.strip rest)
      | isIdPayload fieldType = (original, CopyAsIs)
      | Just rhs <- lookup (localName (stripWrappingParens fieldType)) mapping =
        (rebuild wraps (qualifyLike fieldType rhs), CopyWrapped (map snd wraps))
      | Just inner <- findType fieldType allTypes,
        isTypeSynonym inner =
        case typeSynonym inner of
          Just rhs
            | localName (stripWrappingParens fieldType) `Set.notMember` followed ->
              go wraps (Set.insert (localName (stripWrappingParens fieldType)) followed) (T.strip rhs)
          _ -> (original, CopyAsIs)
      | Just inner <- findType fieldType allTypes =
        case decide mapping allTypes seen inner of
          AuditIdentity -> (original, CopyAsIs)
          AuditRecord name _ -> (rebuild wraps name, CopyWrapped (map snd wraps))
          AuditSum name _ -> (rebuild wraps name, CopyWrapped (map snd wraps))
      | otherwise = (original, CopyAsIs)
    rebuild [] rhs = rhs
    rebuild ((prefix, WrapMaybe) : rest) rhs = prefix <> paren (rebuild rest rhs)
    rebuild ((_, WrapList) : rest) rhs = "[" <> rebuild rest rhs <> "]"
    paren inner
      | T.any (== ' ') inner && not (T.isPrefixOf "[" inner) && not (T.isPrefixOf "(" inner) = "(" <> inner <> ")"
      | otherwise = inner

-- | Keep the module of a qualified payload when the right-hand name has none.
qualifyLike :: Text -> Text -> Text
qualifyLike payload rhs
  | "." `T.isInfixOf` rhs = rhs
  | otherwise =
    let prefix = T.dropWhileEnd (/= '.') (stripWrappingParens (T.strip payload))
     in if T.null prefix then rhs else prefix <> rhs

splitMaybe :: Text -> Maybe (Text, Text)
splitMaybe fieldType = findPrefix ["Kernel.Prelude.Maybe ", "Data.Maybe.Maybe ", "Maybe ", "EulerHS.Prelude.Maybe "] fieldType
  where
    findPrefix [] _ = Nothing
    findPrefix (prefix : rest) text
      | prefix `T.isPrefixOf` text = Just (prefix, T.drop (T.length prefix) text)
      | otherwise = findPrefix rest text

splitList :: Text -> Maybe Text
splitList fieldType
  | "[" `T.isPrefixOf` fieldType && "]" `T.isSuffixOf` fieldType && T.length fieldType > 2 =
    Just (T.strip (T.dropEnd 1 (T.drop 1 fieldType)))
  | otherwise = Nothing
