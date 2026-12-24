-- | Read YAML into Spec leaves.
--
-- This module fills "NammaDSL.DSL.Spec". It does not write the old
-- string fields of TableDef. Storage and, later, API call these
-- parsers and keep the result beside the current AST.
--
-- 'parseSpecImports' is wired. The other parsers stay commented until
-- their leaves are wired.
--
-- When a leaf is wired, this is the only YAML parse of that leaf.
-- Conversion then prints the old field from Spec.
module NammaDSL.DSL.Spec.Parser
  ( parseSpecImports,
  )
where

import Data.Aeson (Object, Value (..))
import Data.Aeson.Key (toText)
import qualified Data.Aeson.KeyMap as KM
import Data.Maybe (mapMaybe)
import NammaDSL.DSL.Spec (SpecImport (..), SpecImports (..))
import Prelude

-- | Read the YAML @imports@ object. A missing key is an empty map.
parseSpecImports :: Object -> SpecImports
parseSpecImports obj =
  case KM.lookup "imports" obj of
    Nothing -> SpecImports []
    Just (Object imports) ->
      SpecImports $
        mapMaybe
          ( \(key, value) -> case value of
              String moduleName -> Just SpecImport {alias = toText key, moduleName}
              _ -> Nothing
          )
          (KM.toList imports)
    Just _ -> error "imports must be a map of type names to modules"

-- | Parse a YAML Haskell type string into SpecType.
-- Maybe, Id, NonEmpty, lists, tuples and applications become the
-- SpecType tree. A bare name stays SpecLocal until Utils qualifies it.
-- not wired
--
-- parseSpecType :: Text -> SpecType

-- | Parse a YAML enum. A list and a legacy comma or pipe string both
-- become [SpecEnumArm]. The checks from Parser.Enum.readEnum live here:
-- Id, Maybe and NonEmpty at the top of a payload must be parenthesized.
-- not wired
--
-- parseSpecEnum :: Value -> [SpecEnumArm]

-- | Parse one declaration from the YAML @types@ section: record, enum
-- or synonym, plus derive.
-- not wired
--
-- parseSpecTypeDecl :: Text -> Object -> SpecTypeDecl

-- | Parse @fromTType@ \/ @toTType@. Split the @|I@ @|M@ @|E@ flags.
-- After this parse @|I@ is gone: Utils qualifies the bare name.
-- A function body is SpecName. An embedded @|E@ body stays Text.
-- not wired
--
-- parseSpecTransformer :: Text -> SpecTransformer

-- | Parse one Storage field, including beam columns, constraints and
-- the relation suffix on the type.
-- not wired
--
-- parseSpecField :: Text -> Value -> SpecField

-- | Parse one Storage query or cached query.
-- not wired
--
-- parseSpecQuery :: Text -> Object -> SpecQuery
-- parseSpecCachedQuery :: Text -> Object -> SpecCachedQuery

-- | Parse a whole Storage YAML object into SpecTable.
-- not wired
--
-- parseSpecTable :: Object -> SpecTable

-- | Parse a whole API YAML object into SpecApi. Same bricks as
-- Storage, plus endpoints, hideSecrets and TranslatedText.
-- not wired
--
-- parseSpecApi :: Object -> SpecApi
