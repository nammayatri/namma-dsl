-- | Convert Spec into the current TableDef \/ Apis.
--
-- Generators still read the old string fields. YAML is parsed only
-- into Spec. This module prints those fields from Spec: qualified
-- type strings, a module list, a comma-separated enum string, the
-- current TransformerFunction.
--
-- The module is empty until SpecType and the enum leaves are wired.
-- Until then Storage keeps SpecImports beside TableDef, and
-- TableDef.imports stays the generator's module list.
--
-- When a generator starts reading a Spec leaf, Conversion for that
-- leaf is no longer needed. When every reader has moved, this module
-- can go.
module NammaDSL.DSL.Spec.Conversion where

-- | Print SpecImports into TableDef.imports as a module list.
-- not wired
--
-- conversionImports :: SpecImports -> [String]

-- | Print one SpecType into the current haskellType \/ beam type
-- string, already qualified.
-- not wired
--
-- conversionType :: SpecType -> String

-- | Print SpecTypeDecl list into the current TypeObject list,
-- including the comma-separated enum field.
-- not wired
--
-- conversionTypes :: [SpecTypeDecl] -> [TypeObject]

-- | Print SpecField into the current FieldDef, including beam
-- columns and fromTType.
-- not wired
--
-- conversionField :: SpecField -> FieldDef

-- | Print SpecQuery \/ SpecCachedQuery into the current QueryDef \/
-- CachedQueryDef.
-- not wired
--
-- conversionQuery :: SpecQuery -> QueryDef
-- conversionCachedQuery :: SpecCachedQuery -> CachedQueryDef

-- | Print a whole SpecTable into the current TableDef.
-- Generators keep reading TableDef until they switch leaf by leaf.
-- not wired
--
-- conversionTable :: SpecTable -> TableDef

-- | Print a whole SpecApi into the current Apis.
-- not wired
--
-- conversionApi :: SpecApi -> Apis
