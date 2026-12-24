-- | Operations on an already parsed Spec.
--
-- Qualification, type inspection, and printing Spec leaves to strings
-- live here. YAML parsing is in "NammaDSL.DSL.Spec.Parser". Filling
-- TableDef from Spec is in "NammaDSL.DSL.Spec.Conversion".
--
-- 'lookupImport' and 'fallbackModule' are wired. The other operations
-- stay commented until SpecType and the enum leaves are wired.
module NammaDSL.DSL.Spec.Utils
  ( lookupImport,
    fallbackModule,
  )
where

import Control.Applicative ((<|>))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import NammaDSL.DSL.Spec (SpecImport (..), SpecImports (..))
import Prelude

-- | Module of a type name in the spec imports map.
lookupImport :: SpecImports -> Text -> Maybe Text
lookupImport (SpecImports rows) name =
  moduleName <$> lookup name [(alias row, row) | row <- rows]

-- | Module of EncryptedHashedWithFallbackField from the spec imports map.
-- Tools.Encryption is not assumed: a service may not have that module.
fallbackModule :: SpecImports -> Text
fallbackModule specImports =
  fromMaybe
    (error "EncryptedHashedWithFallbackField must be imported in the spec")
    ( lookupImport specImports "EncryptedHashedWithFallbackField"
        <|> lookupImport specImports "EncryptedHashedWithFallback"
    )

-- | Qualify a SpecType through SpecImports and the config default map.
-- A name that is already qualified stays as it is. This replaces
-- makeTypeQualified once SpecType is wired.
-- not wired
--
-- qualifySpecType :: SpecImports -> SpecType -> SpecType

-- | True when the head of SpecType is Maybe.
-- Replaces Utils.isMaybeType on a type string.
-- not wired
--
-- isMaybeSpecType :: SpecType -> Bool

-- | Head constructor of a SpecType: EncryptedHashedField,
-- EncryptedHashedWithFallbackField, Id, and so on.
-- not wired
--
-- specTypeHead :: SpecType -> Maybe SpecName

-- | Once SpecType is wired, read the module from SpecName instead of
-- the import alias. fallbackModule already takes the module from
-- SpecImports.
-- not wired
--
-- fallbackModuleFromSpec :: SpecType -> Maybe Text

-- | Query-param rewrite for an encrypted field:
-- EncryptedHashedField e a becomes EncryptedHashed a.
-- not wired
--
-- encryptedQueryParamSpecType :: SpecType -> SpecType

-- | Print SpecType as a Haskell type string. Conversion uses this
-- while generators still read FieldDef.haskellType and beam types.
-- not wired
--
-- printSpecType :: SpecType -> Text

-- | Print enum arms as the comma-separated string TypeObject still
-- stores in a field named "enum".
-- not wired
--
-- printSpecEnum :: [SpecEnumArm] -> Text

-- | Print SpecTransformer as the current TransformerFunction.
-- not wired
--
-- printSpecTransformer :: SpecTransformer -> TransformerFunction

-- | Module list for TableDef.imports, taken from SpecImports.
-- not wired
--
-- printSpecImportModules :: SpecImports -> [Text]
