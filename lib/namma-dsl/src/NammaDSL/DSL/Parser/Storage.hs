{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-unused-local-binds #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}
{-# OPTIONS_GHC -Wwarn=x-partial #-}

module NammaDSL.DSL.Parser.Storage (storageParser, getOldSqlFile, debugParser, runAnyParser, sqlCleanedLineParser, SQL_MANIPULATION, defaultEncryptedBeamTypes, defaultEncryptedFromTType, defaultEncryptedToTTypes, encryptExistingBeamError, encryptExistingTypeError, fallbackWithoutEncryptExistingError, legacyDecQueryParamError, fallbackDomainType, fallbackModule, fallbackHelper, defaultFallbackFromTType, isFallbackEncryptedType, encryptedQueryParamType) where

import Control.Lens.Combinators
import Control.Lens.Operators
import Control.Monad (forM, unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.RWS.Lazy
import Data.Aeson
import Data.Aeson.Key (fromString, toString)
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Lens (_Array, _Object, _Value)
import Data.Bifunctor
import qualified Data.ByteString as BS
import qualified Data.ByteString.UTF8 as BSU
import Data.Char (toUpper)
import Data.Default
import Data.Foldable (foldlM)
import Data.List (find, foldl', nub)
import qualified Data.List as L
import qualified Data.List.Extra as L
import Data.List.Split (split, splitOn, splitWhen, whenElt)
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe (catMaybes, fromMaybe, isJust, maybeToList)
import Data.Set (Set)
import qualified Data.Set as S
import qualified Data.Text as T
import Data.Tuple (swap)
import qualified Data.Tuple.Extra as TE
import qualified Data.Vector as V
import qualified Data.Yaml as Yaml
import qualified Debug.Trace as DT
import FlatParse.Basic
import NammaDSL.AccessorTH
import NammaDSL.DSL.Parser.Enum (readEnum)
import NammaDSL.DSL.Parser.Pii (expandNotEncryptedField, notEncryptedPlaintextWarning)
import qualified NammaDSL.DSL.Spec as Spec
import qualified NammaDSL.DSL.Spec.Parser as SpecParser
import qualified NammaDSL.DSL.Spec.Utils as SpecUtils
import NammaDSL.DSL.Syntax.Common
import NammaDSL.DSL.Syntax.Storage
import NammaDSL.Utils hiding (typeDelimiter)
import Safe (headMay)
import System.Directory (doesFileExist)
import System.IO (hPutStrLn, stderr)
import Text.Casing (quietSnake)
import qualified Text.Parsec as PS
import qualified Text.Parsec.String as PS
import Text.Regex.TDFA ((=~))
import Prelude

parseTableDef :: StorageParserM ()
parseTableDef = do
  parseSpecImports
  parseSqlTableName
  parseExtraTypes
  parseIntermediateTransformers
  parseFields
  parseInstances
  parseDerives
  parseImports
  parseDefaultQueryTypeConstraint
  parseQueries
  parseCachedQueries
  parsePrimaryAndSecondaryKeys
  parseRelationalTableNamesHaskell
  parseExtraOperations
  parseExtraIndexes
  parseConfigPilot

parseExtraIndexes :: StorageParserM ()
parseExtraIndexes = do
  obj <- gets (dataObject . extraParseInfo)
  tableName <- gets (tableNameSql . tableDef)
  isGenerationAllowed <- gets ((GENERATE_INDEXES `elem`) . extraOperations . tableDef)
  isDefaultIndexingStopped <- gets ((NO_DEFAULT_INDEXES `elem`) . extraOperations . tableDef)
  defaultColForIndexing <- gets (map bFieldName . filter (\bf -> SecondaryKey `elem` bConstraints bf || any isCompositeSecondaryKey (bConstraints bf) || any isUnforcedNegatedSecondaryKeyPartial (bConstraints bf)) . concatMap beamFields . fields . tableDef)
  let defaultIndexes = map (\col -> mkIndexDef tableName [col] False Nothing) defaultColForIndexing
  let rawExtraIndexes = fromMaybe [] $ obj ^? ix acc_extraIndexes . _Array . to V.toList
  parsedExtraIndexes <- mapM parseExtraIndex rawExtraIndexes
  let finalIndex =
        nub $
          if isGenerationAllowed && not isDefaultIndexingStopped
            then defaultIndexes <> parsedExtraIndexes
            else
              if isGenerationAllowed && isDefaultIndexingStopped
                then parsedExtraIndexes
                else mempty
  modify $ \s -> s {tableDef = (tableDef s) {indexes = finalIndex}}

mkIndexDef :: String -> [String] -> Bool -> Maybe String -> IndexDef
mkIndexDef tableName cols isUnique name' = IndexDef name (S.fromList cols) isUnique
  where
    name = fromMaybe (L.intercalate "_" ([tableName] <> ["unique" | isUnique] <> ("idx" : map quietSnake (cols & L.sort)))) name'

parseExtraIndex :: Value -> StorageParserM IndexDef
parseExtraIndex obj = do
  fields <- gets (fields . tableDef)
  tableName <- gets (tableNameSql . tableDef)
  let bFields = concatMap beamFields fields
      bFieldNames = map bFieldName bFields
      indexDef = case obj of
        String _ ->
          let cols = [valueToString obj]
           in mkIndexDef tableName cols False Nothing
        Object _ ->
          let cols = fromMaybe [] $ obj ^? ix acc_columns . _Array . to V.toList . to (map valueToString)
              isUnique = fromMaybe False $ obj ^? ix acc_unique . _Bool
              name' = obj ^? ix acc_name . _String
           in mkIndexDef tableName cols isUnique name'
        Array _ ->
          let cols = fromMaybe [] $ obj ^? _Array . to V.toList . to (map valueToString)
           in mkIndexDef tableName cols False Nothing
        _ -> error "Invalid Index Definition"
  unless (all (`elem` bFieldNames) (indexColumns indexDef)) $ throwError (InternalError $ "Invalid Column Name in Index. Please ensure beam side name is used " <> show (indexColumns indexDef))
  pure indexDef

parseDefaultQueryTypeConstraint :: StorageParserM ()
parseDefaultQueryTypeConstraint = do
  obj <- gets (dataObject . extraParseInfo)
  let defaultQueryTypeConstraint' = obj ^? ix acc_defaultQueryTypeConstraint . _String
  modify $ \s -> s {tableDef = (tableDef s) {defaultQueryTypeConstraint = defaultQueryTypeConstraint'}}

parseIntermediateTransformers :: StorageParserM ()
parseIntermediateTransformers = do
  obj <- gets (dataObject . extraParseInfo)
  specImports <- gets (.tableDef.specImports)
  let mkInterTfs (outputVarName, rawTf) = ITransformer outputVarName (makeTF specImports rawTf)
      toTTypeTfs = fromMaybe [] (obj ^? (ix acc_intermediateTransformers . _Object . ix acc_toTType . _Array . to V.toList . to (concatMap mkList) . to (map mkInterTfs)))
      fromTTypeTfs = fromMaybe [] (obj ^? (ix acc_intermediateTransformers . _Object . ix acc_fromTType . _Array . to V.toList . to (concatMap mkList) . to (map mkInterTfs)))
      interTfs = IntermediateTransformers toTTypeTfs fromTTypeTfs
  modify $ \s -> s {tableDef = (tableDef s) {intermediateTransformers = interTfs}}

parseSpecImports :: StorageParserM ()
parseSpecImports = do
  yml <- gets (.extraParseInfo.yamlObject)
  modify $ \s -> s {tableDef = (tableDef s) {specImports = SpecParser.parseSpecImports yml}}

parseSqlTableName :: StorageParserM ()
parseSqlTableName = do
  obj <- gets (dataObject . extraParseInfo)
  defaultName <- gets (tableNameSql . tableDef)
  let sqlTableName = fromMaybe defaultName (obj ^? (ix acc_tableName . _String))
  modify $ \s -> s {tableDef = (tableDef s) {tableNameSql = sqlTableName}}

parseExtraTypes :: StorageParserM ()
parseExtraTypes = do
  dList <- gets (.extraParseInfo.dList)
  specImports <- gets (.tableDef.specImports)
  moduleName <- gets (.extraParseInfo.domainName)
  defaultImportModule <- asks (.domainTypeModulePrefix)
  defaultTypeImportMap <- asks (.storageDefaultTypeImportMapper)
  parseTypes
  _types <- gets (types . tableDef)
  let mkEnumTypeQualified enumTp =
        FieldType $ L.intercalate "," $ map (uncurry (<>) . second (qualifyFromSpecImports defaultTypeImportMap (Just moduleName) (Just allExcludeQualified) (Just dList) (Just defaultImportModule) specImports) . L.breakOn " ") (L.trim <$> L.splitOn "," enumTp.getFieldType)
      mkQualifiedTypeObject = \(TypeObject recType _nm arrOfFields derive overrideDerives) ->
        TypeObject
          recType
          _nm
          ( map
              ( \(_n, _t) ->
                  ( _n,
                    if _n.getFieldName == "enum"
                      then mkEnumTypeQualified _t
                      else FieldType $ qualifyFromSpecImports defaultTypeImportMap (Just moduleName) (Just allExcludeQualified) (Just dList) (Just defaultImportModule) specImports _t.getFieldType
                  )
              )
              arrOfFields
          )
          derive
          overrideDerives
      types' = fromMaybe [] _types
      allExcludeQualified = map (\(TypeObject _ name _ _ _) -> name.getTypeName) types'
      allEnums = map (\(TypeObject _ name _ _ _) -> name.getTypeName) $ filter isEnumType types'
      qualifiedTypeObject = (map mkQualifiedTypeObject) <$> _types
      qualifiedAllEnums = map (\nm -> defaultImportModule ++ "." ++ moduleName ++ "." ++ nm) allEnums ++ allEnums
  modify $ \s -> s {tableDef = (tableDef s) {types = qualifiedTypeObject}, extraParseInfo = (extraParseInfo s) {enumList = qualifiedAllEnums, excludedImportList = allExcludeQualified}}

parseFields :: StorageParserM ()
parseFields = do
  moduleName <- gets (domainName . extraParseInfo)
  excludedList <- Just <$> gets (excludedImportList . extraParseInfo) -- remove just later ...
  dataList <- gets (dList . extraParseInfo)
  specImports <- gets (.tableDef.specImports)
  obj <- gets (dataObject . extraParseInfo)
  defaultImportModule <- asks (.domainTypeModulePrefix)
  extraDefaultFields <- asks (.extraDefaultFields)
  defaultTypeImportMap <- asks (.storageDefaultTypeImportMapper)
  let unfilteredFields = obj ^? ix acc_fields . _Value . to mkList
      excludedDefaultFields = obj ^? ix acc_excludedFields . _Array . to V.toList . to (map valueToString)
      getNotPresentDefaultFields = \flds -> filter (\(k, _) -> (k `notElem` map fst flds && k `notElem` (fromMaybe [] excludedDefaultFields))) extraDefaultFields
      fields = (++) <$> unfilteredFields <*> (getNotPresentDefaultFields <$> unfilteredFields)
      getFieldDef field = do
        let fieldName = fst field
            (haskellTypeRaw, optionalRelation) = break (== '|') $ snd field
            (haskellType, markedPlain) = first T.unpack (expandNotEncryptedField (T.pack haskellTypeRaw))
            fieldKey = fromString fieldName
            parseFromTType = obj ^? ix acc_fromTType . _Object . ix fieldKey . _String . to (makeTF specImports)
        when markedPlain $
          liftIO $
            hPutStrLn stderr $
              T.unpack $
                notEncryptedPlaintextWarning (T.pack moduleName) (T.pack fieldName)
        getbeamFields <- makeBeamFields fieldName haskellType
        let typeQualifiedHaskellType = qualifyFromSpecImports defaultTypeImportMap (Just moduleName) excludedList (Just dataList) (Just defaultImportModule) specImports haskellType
            fieldRelationAndModule =
              if has (ix acc_beamFields . _Object . ix fieldKey . _Object) obj
                then Nothing
                else getFieldRelationAndHaskellType $ typeQualifiedHaskellType <> optionalRelation
            isEncryptedHashedField = isEncryptedHashedYamlType haskellType
            isFallbackField = isFallbackEncryptedType haskellType
            getDefaultFromTTypeForEncryptedField fn = pure $ makeTF specImports (defaultEncryptedFromTType haskellType fn)
            getDefaultFromTTypeForFallbackField fn = pure $ makeTF specImports (defaultFallbackFromTType specImports typeQualifiedHaskellType fn)
        pure $
          FieldDef
            { fieldName = fieldName,
              haskellType = typeQualifiedHaskellType,
              beamFields = getbeamFields,
              fromTType =
                maybe
                  ( if isEncryptedHashedField
                      then getDefaultFromTTypeForEncryptedField fieldName
                      else
                        if isFallbackField
                          then getDefaultFromTTypeForFallbackField fieldName
                          else
                            if length getbeamFields > 1
                              then error ("Complex type (" <> fieldName <> ") should have fromTType function")
                              else Nothing
                  )
                  pure
                  parseFromTType,
              isEncrypted = isEncryptedHashedField || isFallbackField,
              relation = fst <$> fieldRelationAndModule,
              relationalTableNameHaskell = snd <$> fieldRelationAndModule
            }
  case mapM getFieldDef <$> fields of
    Just fM -> do
      f <- fM
      let encryptExistingNames = parseEncryptExisting obj
      f' <- applyEncryptExistingFallback obj encryptExistingNames f
      maybe (pure ()) error (fallbackWithoutEncryptExistingError encryptExistingNames f')
      let containsEncryptedField = any isEncrypted f'
      modify $ \s -> s {tableDef = (tableDef s) {fields = f', containsEncryptedField = containsEncryptedField, encryptExisting = encryptExistingNames}}
    Nothing -> throwError $ InternalError "Error Parsing Fields"
  modifyWithIdRelationalFields

parseEncryptExisting :: Object -> [String]
parseEncryptExisting obj =
  case obj ^? ix acc_encryptExisting of
    Nothing -> []
    Just (Array arr) -> map valueToString (V.toList arr)
    Just _ -> error "encryptExisting must be a list of field names"

-- | For each encryptExisting name, keep one domain field and three beam
-- columns: encrypted, hash, and the old plaintext column. YAML writes
-- EncryptedHashedWithFallbackField; leftover stays inside that value.
-- A beamFields entry for the same name is an error.
applyEncryptExistingFallback :: Object -> [String] -> [FieldDef] -> StorageParserM [FieldDef]
applyEncryptExistingFallback obj names defs = do
  specImports <- gets (.tableDef.specImports)
  foldlM (rewriteField specImports) defs (L.nub names)
  where
    rewriteField specImports acc name = do
      let hasBeam =
            has (ix acc_beamFields . _Object . ix (fromString name)) obj
              || has (ix acc_beamFields . _Object . ix (fromString (name <> "Dec"))) obj
      case encryptExistingBeamError name hasBeam of
        Just msg -> error msg
        Nothing -> pure ()
      source <- case find (\candidate -> fieldName candidate == name) acc of
        Nothing -> error $ "encryptExisting: " <> name <> " is not a field of this table"
        Just candidate ->
          case encryptExistingTypeError name (haskellType candidate) of
            Just msg -> error msg
            Nothing -> pure candidate
      leftoverBeams <- makeBeamFields name "Maybe Text"
      let fallbackType = fallbackDomainType specImports (haskellType source)
          rewriteBeam beam
            | bFieldName beam == name <> "Encrypted" =
              beam
                { hFieldType = fallbackType,
                  bFieldType = nullableBeamType (bFieldType beam),
                  bConstraints = filter (/= NotNull) (bConstraints beam),
                  bToTType = Nothing
                }
            | bFieldName beam == name <> "Hash" =
              beam
                { hFieldType = fallbackType,
                  bFieldType = nullableBeamType (bFieldType beam),
                  bConstraints = filter (/= NotNull) (bConstraints beam),
                  bToTType = Nothing
                }
            | otherwise = beam
      leftover <- case leftoverBeams of
        [one] ->
          -- Beam columns stay nullable while leftover exists, including a
          -- strict domain field whose old column was NOT NULL.
          -- toTType is the tuple let in the query generator, not a per-column function.
          pure $
            one{hFieldType = fallbackType,
                bConstraints = filter (/= NotNull) (bConstraints one),
                bToTType = Nothing,
                bIsEncrypted = False
               }
        _ -> error $ "encryptExisting: " <> name <> " did not become one plaintext column"
      let rewritten =
            source
              { haskellType = fallbackType,
                beamFields = map rewriteBeam (beamFields source) <> [leftover],
                fromTType = Just (makeTF specImports (defaultFallbackFromTType specImports (haskellType source) name)),
                isEncrypted = True
              }
      when (any (\candidate -> fieldName candidate == name <> "Dec") acc) $
        error $
          "encryptExisting: " <> name <> "Dec is already a field"
      pure $ map (\candidate -> if fieldName candidate == name then rewritten else candidate) acc

modifyWithIdRelationalFields :: StorageParserM ()
modifyWithIdRelationalFields = do
  obj <- gets (dataObject . extraParseInfo)
  specImports <- gets (.tableDef.specImports)
  fields <- gets (fields . tableDef)
  let parseToTTypeFor idBeamFieldName =
        obj ^? (ix acc_toTType . _Object) >>= preview (ix (fromString idBeamFieldName) . _String . to (makeTF specImports))
      mkWithIdBeamField fieldDef idBeamFieldName bType constraints defaultExtractor =
        let maybeToTType = parseToTTypeFor idBeamFieldName
            -- yaml toTType replaces the default getId/(.id) extractors, not stacks on top
            extractor = if isJust maybeToTType then [] else defaultExtractor
         in BeamField
              { bFieldName = idBeamFieldName,
                hFieldType = haskellType fieldDef,
                bFieldType = bType,
                bConstraints = constraints,
                bSqlType = "character varying(36)",
                bDefaultVal = Nothing,
                bFieldUpdates = [],
                bfieldExtractor = extractor,
                bToTType = maybeToTType,
                bIsEncrypted = False
              }
      modifiedFields =
        map
          ( \fieldDef ->
              case relation fieldDef of
                Just (WithId _ _) ->
                  let idBeamFieldName = fieldName fieldDef ++ "Id"
                   in fieldDef
                        { beamFields =
                            [ mkWithIdBeamField
                                fieldDef
                                idBeamFieldName
                                "Kernel.Prelude.Maybe Kernel.Prelude.Text"
                                []
                                ["Kernel.Types.Id.getId", "(.id) <$>"]
                            ]
                        }
                Just (WithIdStrict _ _) ->
                  let idBeamFieldName = fieldName fieldDef ++ "Id"
                   in fieldDef
                        { beamFields =
                            [ mkWithIdBeamField
                                fieldDef
                                idBeamFieldName
                                "Kernel.Prelude.Text"
                                [NotNull]
                                ["Kernel.Types.Id.getId", "(.id)"]
                            ]
                        }
                _ -> fieldDef
          )
          fields
  modify $ \s -> s {tableDef = (tableDef s) {fields = modifiedFields}}

parseImports :: StorageParserM ()
parseImports = do
  fields <- gets (fields . tableDef)
  beamInstances <- gets (beamTableInstance . tableDef)
  domainInstances <- gets (domainTableInstance . tableDef)
  typObj <- fromMaybe [] <$> gets (types . tableDef)
  deriveList <- fromMaybe [] <$> gets (derives . tableDef)
  let _imports = figureOutImports (map getInstanceToDerive deriveList <> map haskellType fields <> concatMap figureOutInsideTypeImports typObj <> concatMap (figureOutBeamFieldsImports . beamFields) fields <> figureOutInstancesImports (beamInstances <> domainInstances))
  modify $ \s -> s {tableDef = (tableDef s) {imports = _imports}}
  parseImportPackageOverrides
  where
    figureOutInstancesImports :: [Instance] -> [String]
    figureOutInstancesImports bis =
      filter (not . null) $
        map
          ( \bi -> case bi of
              Custom iname _ _ -> iname
              _ -> mempty
          )
          bis
    figureOutBeamFieldsImports :: [BeamField] -> [String]
    figureOutBeamFieldsImports bms = map bFieldType bms <> map hFieldType bms

    figureOutInsideTypeImports :: TypeObject -> [String]
    figureOutInsideTypeImports tobj@(TypeObject _ _ tps derives _) =
      let isEnum = isEnumType tobj
       in (getInstanceToDerive <$> derives)
            <> concatMap
              ( ( \(FieldType potentialImport) ->
                    if isEnum
                      then filter ('.' `elem`) $ splitWhen (`elem` ("() []," :: String)) potentialImport
                      else [potentialImport]
                )
                  . snd
              )
              tps

parseCachedQueries :: StorageParserM ()
parseCachedQueries = do
  moduleName <- gets (.extraParseInfo.domainName)
  excludedList <- gets (.extraParseInfo.excludedImportList)
  dList <- gets (.extraParseInfo.dList)
  fields <- gets (.tableDef.fields)
  specImports <- gets (.tableDef.specImports)
  obj <- gets (.extraParseInfo.dataObject)
  defaultImportModule <- asks (.domainTypeModulePrefix)
  defaultTypeImportMap <- asks (.storageDefaultTypeImportMapper)
  let makeTypeQualified' = qualifyFromSpecImports defaultTypeImportMap (Just moduleName) (Just excludedList) (Just dList) (Just defaultImportModule) specImports
      rawCachedQueries = obj ^? ix acc_cachedQueries . _Value . to mkListObject
      parseKeyParam paramValue = case paramValue of
        pObj@(Object _) ->
          let (paramKey, paramType) = head $ mkList pObj
           in Variable paramKey (encryptedQueryParamType $ makeTypeQualified' paramType)
        pStr@(String _) ->
          let paramKey = valueToString pStr
           in if "|C" `L.isInfixOf` paramKey
                then parseConstantParam paramKey
                else Variable paramKey (encryptedQueryParamType $ haskellType $ fromMaybe (error "Param Key not found in fields") $ find (\f -> (fieldName f) == paramKey) fields)
        _ -> error "Invalid Param Type"
      parseCachedQuery cquery =
        let cQueryName = fst cquery
            cqueryObj = snd cquery
            withCrossAppRedis = fromMaybe False (cqueryObj ^? ix acc_withCrossAppRedis . _Bool)
            ctypeConstraint = cqueryObj ^? ix acc_typeConstraint . _String
            cacheDataType = fromMaybe (COne) $ cqueryObj ^? (ix acc_cacheDataType . _String `failing` ix acc_returnType . _String) . to parseReturnType
            keyMaker = cqueryObj ^? ix acc_keyMaker . _String
            keyParams = fromMaybe (error "Key Params for cached query is missing") (cqueryObj ^? ix acc_keyParams . _Array . to V.toList . to (map parseKeyParam))
            dbQuery = fromMaybe (fst cquery) (cqueryObj ^? ix acc_dbQuery . _String)
            dbQueryParams = fromMaybe [] (cqueryObj ^? ix acc_dbQueryParams . _Array . to V.toList . to (map parseKeyParam))
            paramsOrder = cqueryObj ^? ix acc_paramsOrder . _Array . to V.toList . to (map valueToString)
            cQueryType = fromMaybe (figureCQueryType cQueryName) $ cqueryObj ^? ix acc_queryType . _String . to parseCQueryType
         in CachedQueryDef {..}
  case rawCachedQueries of
    Just cqueries -> modify $ \s -> s {tableDef = (tableDef s) {cachedQueries = map parseCachedQuery cqueries}}
    Nothing -> pure ()
  where
    figureCQueryType :: String -> CQueryType
    figureCQueryType cQueryName
      | "cache" `L.isPrefixOf` cQueryName = CacheOnly
      | "delete" `L.isPrefixOf` cQueryName = DeleteCache
      | "clear" `L.isPrefixOf` cQueryName = DeleteCache
      | otherwise = FindAndCache

    parseCQueryType :: String -> CQueryType
    parseCQueryType = \case
      "FindAndCache" -> FindAndCache
      "FindOnly" -> FindOnly
      "CacheOnly" -> CacheOnly
      "DeleteCache" -> DeleteCache
      _ -> error "Invalid CQueryType"

    parseReturnType :: String -> CQReturnType
    parseReturnType = \case
      "Array" -> CArray
      "One" -> COne
      _ -> error "Invalid ReturnType"

-- | A find by an encryptExisting domain field takes the plaintext search
-- value. The leftover column and the hash column are matched in generated SQL.
makeWhereQueryParam :: [FieldDef] -> [BeamField] -> Value -> QueryParam
makeWhereQueryParam fds bfs val =
  let qp = makeQueryParam fds bfs val
   in case find (\field -> fieldName field == qp.qpName && isFallbackEncryptedType (haskellType field)) fds of
        Just _
          | not qp.qpIsBeam ->
            qp
              { qpType = "Kernel.Prelude.Text",
                qpExtParam = fmap setPlainSearchType qp.qpExtParam
              }
        _ -> qp
  where
    setPlainSearchType (Variable n _) = Variable n "Kernel.Prelude.Text"
    setPlainSearchType constant = constant

makeQueryParam :: [FieldDef] -> [BeamField] -> Value -> QueryParam
makeQueryParam fds bfs val = case val of
  st@(String _) ->
    let (fd, extInf) = getValAndExt (valueToString st)
     in if extInf == "B" -- Beam Case
          then
            let bf = fromMaybe (error "Beam Field not found") $ find (\b -> bFieldName b == fd) bfs
             in QueryParam {qpName = fd, qpType = bFieldType bf, qpExtParam = Just (Variable (fd ++ "Beam") (bFieldType bf)), qpIsBeam = True}
          else -- Normal Case

            let ((_, fldType), _) = searchForKey fds fd
                queryType = encryptedQueryParamType fldType
             in QueryParam {qpName = fd, qpType = queryType, qpExtParam = Nothing, qpIsBeam = False}
  rawC@(Object _) ->
    let (fd, sval) = fromMaybe (error "Invalid Query Param") $ headMay (mkList rawC)
     in if ("|C" `L.isInfixOf` sval)
          then QueryParam {qpName = fd, qpType = mempty, qpExtParam = Just (parseConstantParam sval), qpIsBeam = True}
          else
            let (fdR, extInf) = getValAndExt sval
             in if extInf == "B" -- Beam Case
                  then
                    let bf = fromMaybe (error "Beam Field not found") $ find (\b -> bFieldName b == fd) bfs
                     in QueryParam {qpName = fd, qpType = bFieldType bf, qpExtParam = Just (Variable fdR (bFieldType bf)), qpIsBeam = True}
                  else -- Normal Case

                    let ((_, fldType), _) = searchForKey fds fd
                        queryType = encryptedQueryParamType fldType
                     in QueryParam {qpName = fd, qpType = queryType, qpExtParam = Just (Variable fdR queryType), qpIsBeam = False}
  _ -> error "Not a proper QueryParam Definition"
  where
    getValAndExt :: String -> (String, String)
    getValAndExt prm =
      case L.splitOn "|" prm of
        [val_] -> (val_, "")
        [val_, ext] -> (val_, ext)
        _ -> error ("Invalid Extension Type Expression " <> show prm)

parseQueries :: StorageParserM ()
parseQueries = do
  moduleName <- gets (.extraParseInfo.domainName)
  excludedList <- gets (.extraParseInfo.excludedImportList)
  dList <- gets (.extraParseInfo.dList)
  fields <- gets (.tableDef.fields)
  encryptExistingNames <- gets (.tableDef.encryptExisting)
  specImports <- gets (.tableDef.specImports)
  obj <- gets (.extraParseInfo.dataObject)
  defaultImportModule <- asks (.domainTypeModulePrefix)
  defaultTypeImportMap <- asks (.storageDefaultTypeImportMapper)
  let bFields = concatMap beamFields fields
      _makeTypeQualified' = qualifyFromSpecImports defaultTypeImportMap (Just moduleName) (Just excludedList) (Just dList) (Just defaultImportModule) specImports
      mbQueries = obj ^? ix acc_queries . _Value . to mkListObject
      excludedQueries = fromMaybe [] $ obj ^? ix acc_excludedDefaultQueries . _Array . to V.toList . to (map valueToString)
      parseQuery query = do
        let queryName = fst query
            queryDataObj = snd query
            kvFunction = fromMaybe (error "kvFunction is neccessary") (queryDataObj ^? ix acc_kvFunction . _String)
            params = addDefaultUpdatedAtToQueryParams kvFunction fields $ fromMaybe [] (queryDataObj ^? ix acc_params . _Array . to V.toList . to (map (makeQueryParam fields bFields)))
            whereClause = fromMaybe EmptyWhere (queryDataObj ^? ix acc_where . to (parseWhereClause (makeWhereQueryParam fields bFields) "eq"))
        maybe (pure ()) error (legacyDecQueryParamError encryptExistingNames fields params)
        orderBy <- forM (queryDataObj ^? ix acc_orderBy) $ parseOrderBy moduleName queryName kvFunction fields
        let takeFullObjectAsParam = fromMaybe False (queryDataObj ^? ix acc_fullObjectAsParam . _Bool)
            typeConstraint = queryDataObj ^? ix acc_typeConstraint . _String
        pure $ QueryDef queryName kvFunction params whereClause orderBy takeFullObjectAsParam typeConstraint
  case mbQueries of
    Just queries -> do
      modQueries <- mapM parseQuery queries
      modify $ \s -> s {tableDef = (tableDef s) {queries = modQueries}}
    Nothing -> pure ()
  modify $ \s -> s {tableDef = (tableDef s) {excludedDefaultQueries = excludedQueries}}
  where
    addDefaultUpdatedAtToQueryParams :: String -> [FieldDef] -> [QueryParam] -> [QueryParam]
    addDefaultUpdatedAtToQueryParams kvFunctionName fields params =
      if "update" `L.isPrefixOf` kvFunctionName
        then
          let searchUpdatedAtType = haskellType <$> find (("updatedAt" ==) . fieldName) fields
           in maybe
                params
                ( \hType ->
                    if any (\(QueryParam k _ _ _) -> k == "updatedAt") params
                      then params
                      else params <> [QueryParam {qpName = "updatedAt", qpType = hType, qpExtParam = Nothing, qpIsBeam = False}]
                )
                searchUpdatedAtType
        else params

    parseOrderBy :: String -> String -> String -> [FieldDef] -> Value -> StorageParserM (String, Order)
    parseOrderBy moduleName queryName kvFunction _ _
      | kvFunction `notElem` kvFunctionsWithOptions =
        throwError (YamlError $ "Module name: " <> moduleName <> "; query name: " <> queryName <> ": invalid kv function for ordered query: " <> kvFunction <> "; recommended function: findAllWithOptionsKV; allowed functions: " <> L.intercalate "," kvFunctionsWithOptions)
    parseOrderBy _ _ _ fields (String st) = do
      let ((key_, _), _) = searchForKey fields (T.unpack st)
      pure (key_, Desc)
    parseOrderBy _ _ _ fields (Object obj) = do
      let obj' = KM.toList obj
      pure $ extractFieldOrder fields obj'
    parseOrderBy moduleName queryName _ _ val = throwError (YamlError $ "Module name: " <> moduleName <> "; query name: " <> queryName <> ": invalid orderBy: Must be a string or an object: " <> show val)

parseImportPackageOverrides :: StorageParserM ()
parseImportPackageOverrides = do
  obj <- gets (dataObject . extraParseInfo)
  let parsedImportPackageOverrides = fromMaybe M.empty $ obj ^? ix acc_importPackageOverrides . _Value . to mkList . to M.fromList
  modify $ \s -> s {tableDef = (tableDef s) {importPackageOverrides = parsedImportPackageOverrides}}

parseExtraOperations :: StorageParserM ()
parseExtraOperations = do
  obj <- gets (dataObject . extraParseInfo)
  let parsedExtraOperations = fromMaybe [] $ obj ^? ix acc_extraOperations . _Array . to V.toList . to (map (extraOperation . valueToString))
  modify $ \s -> s {tableDef = (tableDef s) {extraOperations = parsedExtraOperations}}

parseConfigPilot :: StorageParserM ()
parseConfigPilot = do
  obj <- gets (dataObject . extraParseInfo)
  case obj ^? ix acc_configPilot . _Value of
    Nothing -> pure ()
    Just (Object cpObj) -> do
      let cpConfigType =
            fromMaybe (error "configPilot.configType is required") $
              cpObj ^? ix acc_configType . to valueToString
          cpFetchQuery =
            fromMaybe (error "configPilot.fetchQuery is required") $
              cpObj ^? ix acc_fetchQuery . to valueToString
          cpReturnType = case cpObj ^? ix acc_returnType . to valueToString of
            Just "Maybe" -> CPMaybe
            _ -> CPList
          cpFilterDimensions =
            fromMaybe [] $
              cpObj ^? ix acc_filterDimensions . _Array . to V.toList . to (map valueToString)
          cpConfigDomain = cpObj ^? ix acc_configDomain . to valueToString
          cpQueryModule = cpObj ^? ix acc_queryModule . to valueToString
          cpFetchQueryArgs = cpObj ^? ix acc_fetchQueryArgs . to valueToString
      modify $ \s -> s {tableDef = (tableDef s) {configPilot = Just ConfigPilotDef {..}}}
    Just _ -> error "configPilot must be an object"

parseDerives :: StorageParserM ()
parseDerives = do
  obj <- gets (dataObject . extraParseInfo)
  let parsedDerives = map InstanceToDerive <$> (obj ^? ix acc_derives . _String . to (L.split (== ',')))
  modify $ \s -> s {tableDef = (tableDef s) {derives = parsedDerives}}

parseInstances :: StorageParserM ()
parseInstances = do
  obj <- gets (dataObject . extraParseInfo)
  let parsedBeamInstance = fromMaybe [MakeTableInstances] $ obj ^? ix acc_beamInstance . (_String . to mkInstance . to pure `failing` _Array . to V.toList . to (map (mkInstance . valueToString)))
      parseDomainInstance = fromMaybe [] $ obj ^? ix acc_domainInstance . (_String . to mkInstance . to pure `failing` _Array . to V.toList . to (map (mkInstance . valueToString)))
  modify $ \s -> s {tableDef = (tableDef s) {beamTableInstance = parsedBeamInstance, domainTableInstance = parseDomainInstance}}

parsePrimaryAndSecondaryKeys :: StorageParserM ()
parsePrimaryAndSecondaryKeys = do
  srcStatus <- asks srcFileStatus
  tableName <- gets (tableNameSql . tableDef)
  fields <- gets (fields . tableDef)
  queries <- gets (queries . tableDef)
  allFieldsUsedInQueries <- getAllFieldsUsedInQueries queries
  let (primaryKey, secondaryKey, secondaryKeyPartial) = extractKeys allFieldsUsedInQueries fields
      allowedForTable = fromMaybe [] $ M.lookup tableName tablesAllowedBlacklistSecondaryKeys
      negatedPartialFields = [negatedField | negatedConds@((negatedField, _) : _) <- secondaryKeyPartial, all (isNegatedPartialValue . snd) negatedConds]
      violatingKeys = (L.intersect (concat secondaryKey <> negatedPartialFields) notAllowedSecondaryKeys) L.\\ allowedForTable
  when (not (null violatingKeys) && srcStatus `elem` [NEW, CHANGED]) $ throwError $ InternalError "Secondary Key should not contain merchantId, merchantOperatingCityId, status"
  modify $ \s -> s {tableDef = (tableDef s) {primaryKey = primaryKey, secondaryKey = secondaryKey, secondaryKeyPartial = secondaryKeyPartial}}
  where
    extractKeys :: [String] -> [FieldDef] -> ([String], [[String]], [[(String, String)]])
    extractKeys possKeys fieldDefs = extractKeysFromBeamFields possKeys (concatMap beamFields fieldDefs)

    extractKeysFromBeamFields :: [String] -> [BeamField] -> ([String], [[String]], [[(String, String)]])
    extractKeysFromBeamFields possKeys fieldDefs = (primaryKeyFields, regularGroups <> compositeGroups, secondaryKeyPartials)
      where
        primaryKeyFields = [bFieldName fd | fd <- fieldDefs, PrimaryKey `elem` bConstraints fd]
        regularGroups = map (\bf -> [bFieldName bf]) $ filter regularSecondaryKeyCondition fieldDefs
        compositeGroups = extractCompositeGroups fieldDefs possKeys
        secondaryKeyPartials = extractSecondaryKeyPartials possKeys fieldDefs

        regularSecondaryKeyCondition bf
          | (Forced SecondaryKey) `elem` bConstraints bf = True
          | (SecondaryKey `elem` bConstraints bf) && (bFieldName bf `elem` possKeys) = True
          | (SecondaryKey `elem` bConstraints bf) && (bFieldName bf `notElem` possKeys) =
            error ("SecondaryKey constaint for beam field " ++ bFieldName bf ++ " cannot be applied as it's not used in src-read-only query section.\nIf you want to use this field or are using it in a query file outside of the src-read-only folder, you can force it with !SecondaryKey.\nAlert: If you are adding this constraint, please ensure you are aware of its cardinality and use cases.")
          | otherwise = False

    extractSecondaryKeyPartials :: [String] -> [BeamField] -> [[(String, String)]]
    extractSecondaryKeyPartials possKeys fieldDefs =
      [validateUsage bf conds | bf <- fieldDefs, Just conds <- map partialConds (bConstraints bf)]
      where
        partialConds (Forced (SecondaryKeyPartial conds)) = Just conds
        partialConds (SecondaryKeyPartial conds) = Just conds
        partialConds _ = Nothing

        validateUsage bf conds
          | any isForcedSecondaryKeyPartial (bConstraints bf) = conds
          | bFieldName bf `elem` possKeys = conds
          | otherwise =
            error ("SecondaryKeyPartial constraint for beam field " ++ bFieldName bf ++ " cannot be applied as it's not used in src-read-only query section.\nIf you want to use this field or are using it in a query file outside of the src-read-only folder, you can force it with !SecondaryKeyPartial.\nAlert: If you are adding this constraint, please ensure you are aware of its cardinality and use cases.")

        isForcedSecondaryKeyPartial (Forced (SecondaryKeyPartial _)) = True
        isForcedSecondaryKeyPartial _ = False

    extractCompositeGroups :: [BeamField] -> [String] -> [[String]]
    extractCompositeGroups fieldDefs possKeys =
      let kvPairs = concatMap (getCompositePairs possKeys) fieldDefs
          groupOrder = nub (map fst kvPairs)
          groupMap = foldl' (\m (g, f) -> M.insertWith (flip (++)) g [f] m) M.empty kvPairs
       in map (groupMap M.!) groupOrder

    getCompositePairs :: [String] -> BeamField -> [(String, String)]
    getCompositePairs possKeys bf = concatMap (toGroupPair possKeys bf) (bConstraints bf)

    toGroupPair :: [String] -> BeamField -> FieldConstraint -> [(String, String)]
    toGroupPair possKeys bf (CompositeSecondaryKey g)
      | bFieldName bf `elem` possKeys = [(g, bFieldName bf)]
      | otherwise =
        error ("CompositeSecondaryKey constraint for beam field " ++ bFieldName bf ++ " cannot be applied as it's not used in src-read-only query section.\nIf you want to use this field or are using it in a query file outside of the src-read-only folder, you can force it with !CompositeSecondaryKey.\nAlert: If you are adding this constraint, please ensure you are aware of its cardinality and use cases.")
    toGroupPair _ bf (Forced (CompositeSecondaryKey g)) = [(g, bFieldName bf)]
    toGroupPair _ _ _ = []

notAllowedSecondaryKeys :: [String]
notAllowedSecondaryKeys = ["merchantId", "merchantOperatingCityId", "status"]

tablesAllowedBlacklistSecondaryKeys :: M.Map String [String]
tablesAllowedBlacklistSecondaryKeys =
  M.fromList
    [ ("app_dynamic_logic_element", ["merchantOperatingCityId"]),
      ("app_dynamic_logic_rollout", ["merchantOperatingCityId"])
    ]

isCompositeSecondaryKey :: FieldConstraint -> Bool
isCompositeSecondaryKey (CompositeSecondaryKey _) = True
isCompositeSecondaryKey (Forced (CompositeSecondaryKey _)) = True
isCompositeSecondaryKey _ = False

isUnforcedNegatedSecondaryKeyPartial :: FieldConstraint -> Bool
isUnforcedNegatedSecondaryKeyPartial (SecondaryKeyPartial negatedConds) = not (null negatedConds) && all (isNegatedPartialValue . snd) negatedConds
isUnforcedNegatedSecondaryKeyPartial _ = False

isSecondaryKeyPartial :: FieldConstraint -> Bool
isSecondaryKeyPartial (SecondaryKeyPartial _) = True
isSecondaryKeyPartial (Forced (SecondaryKeyPartial _)) = True
isSecondaryKeyPartial _ = False

parseRelationalTableNamesHaskell :: StorageParserM ()
parseRelationalTableNamesHaskell = do
  fields <- gets (fields . tableDef)
  let relationalTableNamesHaskell = catMaybes $ map (.relationalTableNameHaskell) fields
  modify $ \s -> s {tableDef = (tableDef s) {relationalTableNamesHaskell = relationalTableNamesHaskell}}

storageParser :: StorageRead -> FilePath -> IO [TableDef]
storageParser storageRead filepath = do
  contents <- BS.readFile filepath
  case Yaml.decodeEither' contents of
    Left _ -> error $ "Not a Valid Yaml: " <> filepath
    Right yml -> do
      let modelList = toModelList yml
          dList = fst <$> modelList
          extraParseInfo = def {dList = dList, yamlObject = yml}
          storageState = StorageState {tableDef = def, extraParseInfo = extraParseInfo}
      tableDef <- mapM (\table -> tableDef <$> evalParser parseTableDef storageRead (storageState {tableDef = def {tableNameSql = quietSnake (fst table), tableNameHaskell = fst table}, extraParseInfo = extraParseInfo {domainName = fst table, dataObject = snd table}})) $ filter ((/= "imports") . fst) modelList
      pure $ map (modifyRelationalTableDef tableDef) tableDef

-------------------------------------------------------------------------------------------------------------

debugParser :: String -> Parser e ()
debugParser tag = do
  !_ <- DT.traceShowId . ((<>) tag) <$> lookahead (many anyChar)
  pure ()

snakeCaseToCamelCase :: String -> String
snakeCaseToCamelCase = concat . makeMeCamel . map (T.unpack . T.strip) . T.split (== '_') . T.pack
  where
    makeMeCamel (x : xs) = x : map captialise xs
    makeMeCamel [] = error "empty field name"

    captialise (x : xs) = toUpper x : xs
    captialise [] = error "got two underscores together in field name, feeling sad...."

parseAlterTablePrefix :: String -> Parser e ()
parseAlterTablePrefix dbName = do
  let alterTableStmt = "ALTER TABLE " <> dbName <> "."
  return alterTableStmt *> pure ()

sqlAlterAddPrimaryKeyParser :: String -> Parser e ([String], [String])
sqlAlterAddPrimaryKeyParser dbName = do
  parseAlterTablePrefix dbName
  _tableName <- many $ notFollowedBy anyChar $(string "ADD PRIMARY KEY (")
  $(string " ADD PRIMARY KEY ( ")
  keys <- many $ notFollowedBy anyChar $(string ";")
  $(string ");\n") <|> $(string ");")
  let snakeKeys = map (snakeCaseToCamelCase . removeQuoteWrap . T.unpack . T.strip) (T.split (== ',') . T.pack $ DT.traceShowId $ keys)
  case snakeKeys of
    (x : xs) -> pure ([x], xs)
    [] -> pure ([], [])

parseWithDefault :: Parser e (Maybe String)
parseWithDefault = do
  $(string " default ")
  defaultValStart <- many $ notFollowedBy anyChar $(string ";")
  defaultValEnd <- anyChar
  return . Just $ defaultValStart <> [defaultValEnd]

parseConstraint :: Parser e (Maybe FieldConstraint)
parseConstraint = do
  constarint <-
    $( switch
         [|
           case _ of
             " NOT NULL" -> pure (Just NotNull)
             _ -> pure Nothing
           |]
     )
  return constarint

sqlAlterTableAddColumn :: String -> [(String, String)] -> Bool -> Parser e FieldDef
sqlAlterTableAddColumn dbName sqlTypeWrtType _fromUpdatesSection = do
  parseAlterTablePrefix dbName
  _tableName <- many $ notFollowedBy anyChar ($(string "ADD COLUMN") <|> $(string "ADD PRIMARY KEY"))
  $(string " ADD COLUMN ")
  fieldNameStart <- many $ notFollowedBy anyChar $(string " ")
  fieldNameEnd <- anyChar
  let fieldName = fieldNameStart <> [fieldNameEnd]
      isEncrypted = fieldName =~ ("_hash" :: String)
  $(string " ")
  sqlType <- many $ notFollowedBy anyChar ($(string "NOT NULL") <|> $(string ";") <|> $(string "default")) -- TODO: update it when we add more constraints in generator.
  constraint <- parseConstraint <|> return Nothing
  $(string " ;") <|> pure ()
  defaultVal <- parseWithDefault <|> return Nothing
  $(string ";\n") <|> $(string "\n") <|> $(string ";")
  when isEncrypted $ do
    _ignoreNextLine <- many $ notFollowedBy anyChar $(string "\n")
    $(string ";\n")
  if _fromUpdatesSection then debugParser "" else pure ()
  let fromTType = Nothing
      beamFields = [bf]
      bf =
        BeamField
          { bFieldName = snakeCaseToCamelCase fieldName,
            hFieldType = findMatchingHaskellType sqlTypeWrtType sqlType, -- not required, but anyways did.
            bFieldType = sqlType, -- not required for this case
            bConstraints = [PrimaryKey | fieldName == "id"] <> maybeToList constraint, -- as hardcoded in the generator part
            bSqlType = sqlType, -- not required for this case
            bFieldUpdates = [],
            bDefaultVal = defaultVal,
            bfieldExtractor = [],
            bToTType = Nothing,
            bIsEncrypted = False
          }
  pure $
    FieldDef
      (snakeCaseToCamelCase fieldName)
      (findMatchingHaskellType sqlTypeWrtType sqlType)
      beamFields
      fromTType
      isEncrypted
      Nothing
      Nothing

sqlCreateParser :: String -> Parser e String
sqlCreateParser dd = do
  let createStmt = "CREATE TABLE " <> dd <> "."
  tableName <- many $ notFollowedBy anyChar $(char '(')
  $(string " ();\n")
  createStmt <$ pure tableName

updateStamp :: String
updateStamp = "------- SQL updates -------"

sqlUpdateStampParser :: Parser e ()
sqlUpdateStampParser = $(string "------- SQL updates -------\n")

columnUpdateActionParser :: Parser e SqlFieldUpdates
columnUpdateActionParser = do
  updateAction <-
    ($(string " DROP DEFAULT") *> pure DropDefault)
      <|> ($(string " SET DEFAULT ") *> pure (AddDefault ""))
      <|> ($(string " DROP NOT NULL") *> pure DropNotNull)
      <|> ($(string " SET NOT NULL") *> pure AddNotNull)
  finalAction <-
    case updateAction of
      AddDefault _ -> do
        defStart <- many $ notFollowedBy anyChar ($(string ";\n") <|> $(string ";"))
        defEnd <- anyChar
        pure . AddDefault $ defStart <> [defEnd]
      val -> pure val
  $(string ";\n") <|> $(string ";")
  return finalAction

sqlUpdatesParser :: String -> Parser e SqlUpdates
sqlUpdatesParser dbName = do
  parseAlterTablePrefix dbName
  _tableNameStart <- many (notFollowedBy anyChar $(string " "))
  _tableNameEndChar <- anyChar
  sqlAction :: String <-
    ($(string " ALTER COLUMN ") *> pure "ALTER COLUMN")
      <|> ($(string " DROP CONSTRAINT ") *> pure "DROP CONSTRAINT")
      <|> ($(string " DROP COLUMN ") *> pure "DROP COLUMN")
  case sqlAction of
    "DROP COLUMN" -> do
      fieldNameStart <- many $ notFollowedBy anyChar ($(string ";\n") <|> $(string ";"))
      fieldNameEnd <- anyChar
      $(string ";\n") <|> $(string ";")
      pure $
        SqlUpdates
          (Just (snakeCaseToCamelCase (fieldNameStart <> [fieldNameEnd]), DropColumn))
          []
    "ALTER COLUMN" -> do
      fieldName <- many (notFollowedBy anyChar ($(string "DROP") <|> $(string "SET") <|> $(string "TYPE")))
      update <- columnUpdateActionParser
      pure $
        SqlUpdates
          (Just (snakeCaseToCamelCase fieldName, update))
          []
    "DROP CONSTRAINT" -> do
      _ <- many $ notFollowedBy anyChar $(string "pkey;\n")
      $(string "_pkey;\n") <|> $(string "_pkey;")
      (pk, sk) <- (sqlAlterAddPrimaryKeyParser dbName) <|> return ([], [])
      pure $
        SqlUpdates
          Nothing
          (pk <> sk)
    _ -> pure $ SqlUpdates Nothing []

updateParser :: [(String, String)] -> String -> Parser e [(Maybe SqlUpdates, Maybe FieldDef)]
updateParser sqlTypeWrtType dbName = do
  sqlUpdateStampParser
  res <- many ((asFst (sqlUpdatesParser dbName)) <|> (asSnd (sqlAlterTableAddColumn dbName sqlTypeWrtType True)))
  pure res
  where
    asSnd f = (Nothing,) . Just <$> f
    asFst f = (,Nothing) . Just <$> f

sqlCleanedLineParser :: String -> SQL_MANIPULATION
sqlCleanedLineParser line
  | "CREATE TABLE" `L.isPrefixOf` line = SQL_CREATE
  | "CREATE INDEX CONCURRENTLY" `L.isPrefixOf` line = case PS.parse parseCreateIndexConcurrently "" line of
    Right sqlManipulation -> sqlManipulation
    Left errk -> error $ "Error Parsing SQL line : " <> line <> " Error : " <> show errk
  | "CREATE INDEX" `L.isPrefixOf` line = case PS.parse parseCreateIndex "" line of
    Right sqlManipulation -> sqlManipulation
    Left errk -> error $ "Error Parsing SQL line : " <> line <> " Error : " <> show errk
  | "ALTER TABLE" `L.isPrefixOf` line = case PS.parse parseAlterTable "" line of
    Right sqlManipulation -> sqlManipulation
    Left errk -> error $ "Error Parsing SQL line : " <> line <> " Error : " <> show errk
  | "DROP INDEX" `L.isPrefixOf` line = case PS.parse parseDropIndex "" line of
    Right sqlManipulation -> sqlManipulation
    Left errk -> error $ "Error Parsing SQL line : " <> line <> " Error : " <> show errk
  | otherwise = error "Invalid SQL line. Is any of the sql query line not generated ?"
  where
    parseDropIndex :: PS.Parser SQL_MANIPULATION
    parseDropIndex = do
      PS.string "DROP INDEX" >> PS.spaces
      indexName <- PS.manyTill PS.anyChar (PS.string ";")
      return $ SQL_ALTER (DROP_CONSTRAINT indexName)
    parseCreateIndex :: PS.Parser SQL_MANIPULATION
    parseCreateIndex = do
      PS.string "CREATE INDEX" >> PS.spaces
      indexName <- PS.manyTill PS.anyChar PS.space
      PS.spaces >> PS.string "ON" >> PS.spaces
      _tableName <- PS.manyTill PS.anyChar PS.space
      PS.spaces >> PS.string "USING" >> PS.spaces >> PS.string "btree" >> PS.spaces
      PS.string "(" >> PS.spaces
      rawColNames <- PS.manyTill PS.anyChar (PS.string ");")
      let colNames = map (snakeCaseToCamelCase . removeQuoteWrap . L.trim) $ L.split (== ',') rawColNames
      return $ SQL_ALTER (ADD_CONSTRAINT indexName colNames False)
    parseCreateIndexConcurrently :: PS.Parser SQL_MANIPULATION
    parseCreateIndexConcurrently = do
      PS.string "CREATE INDEX CONCURRENTLY" >> PS.spaces
      indexName <- PS.manyTill PS.anyChar PS.space
      PS.spaces >> PS.string "ON" >> PS.spaces
      _tableName <- PS.manyTill PS.anyChar PS.space
      PS.spaces >> PS.string "USING" >> PS.spaces >> PS.string "btree" >> PS.spaces
      PS.string "(" >> PS.spaces
      rawColNames <- PS.manyTill PS.anyChar (PS.string ");")
      let colNames = map (snakeCaseToCamelCase . removeQuoteWrap . L.trim) $ L.split (== ',') rawColNames
      return $ SQL_ALTER (ADD_CONSTRAINT indexName colNames False)

    parseAlterTable :: PS.Parser SQL_MANIPULATION
    parseAlterTable =
      PS.string "ALTER"
        >> PS.spaces
        >> PS.string "TABLE"
        >> PS.spaces
        >> PS.manyTill PS.anyChar PS.space
        >> PS.spaces
        >> ( PS.try parseAddColumn
               <||> PS.try parseDropColumn
               <||> PS.try parseAlterColumn
               <||> PS.try parseDropConstraint
               <||> PS.try parseAddPrimaryKey
               <||> PS.try parseAddUniqueIndex
           )

    -- ALTER TABLE atlas_app.app_dynamic_logic_element ADD CONSTRAINT unique_idx_domain_version UNIQUE (domain, version);
    parseAddUniqueIndex :: PS.Parser SQL_MANIPULATION
    parseAddUniqueIndex = do
      uniqueIdxName <- PS.string "ADD" >> PS.spaces >> PS.string "CONSTRAINT" >> PS.spaces >> PS.manyTill PS.anyChar PS.space
      rawColNames <- PS.spaces >> PS.string "UNIQUE" >> PS.spaces >> PS.string "(" >> PS.manyTill PS.anyChar (PS.string ");")
      let colNames = map (snakeCaseToCamelCase . removeQuoteWrap . L.trim) $ L.split (== ',') rawColNames
      return $ SQL_ALTER (ADD_CONSTRAINT uniqueIdxName colNames True)

    parseAddColumn :: PS.Parser SQL_MANIPULATION
    parseAddColumn = do
      colName <- PS.string "ADD" >> PS.spaces >> PS.string "COLUMN" >> PS.spaces >> (PS.manyTill PS.anyChar (PS.try PS.space))
      sqlType <- L.trim <$> (PS.manyTill PS.anyChar (PS.lookAhead $ (PS.try (PS.string "NOT NULL")) <||> (PS.try (PS.string "default")) <||> (PS.try (PS.string ";"))))
      constraint <- fromMaybe [] <$> (PS.optionMaybe $ PS.manyTill parseConstraints (PS.try (PS.string ";")))
      return $ SQL_ALTER $ ADD_COLUMN colName sqlType constraint

    parseConstraints :: PS.Parser ALTER_COLUMN_ACTION
    parseConstraints =
      PS.spaces
        >> PS.try (PS.string "NOT NULL" >> return SET_NOT_NULL)
          <||> PS.try
            ( do
                PS.string "default" >> PS.spaces
                defaultVal <- L.trim <$> PS.manyTill PS.anyChar (PS.lookAhead $ PS.try (PS.string ";") <||> PS.try (PS.string "NOT NULL"))
                return $ SET_DEFAULT defaultVal
            )

    parseDropColumn :: PS.Parser SQL_MANIPULATION
    parseDropColumn = do
      colName <- PS.string "DROP" >> PS.spaces >> PS.string "COLUMN" >> PS.spaces >> PS.manyTill PS.anyChar (PS.string ";")
      return $ SQL_ALTER $ DROP_COLUMN colName

    parseAlterColumn :: PS.Parser SQL_MANIPULATION
    parseAlterColumn = do
      colName <- PS.string "ALTER" >> PS.spaces >> PS.string "COLUMN" >> PS.spaces >> PS.manyTill PS.anyChar PS.space
      alterColumnAction <- PS.spaces >> (PS.try parseChangeType <||> PS.try parseDropDefault <||> PS.try parseSetDefault <||> PS.try parseDropNotNull <||> PS.try parseSetNotNull)
      return $ SQL_ALTER $ ALTER_COLUMN colName alterColumnAction

    parseChangeType :: PS.Parser ALTER_COLUMN_ACTION
    parseChangeType = do
      newType <- L.trim <$> PS.string "TYPE" >> PS.spaces >> PS.manyTill PS.anyChar (PS.string ";")
      return $ CHANGE_TYPE newType

    parseDropDefault :: PS.Parser ALTER_COLUMN_ACTION
    parseDropDefault = PS.string "DROP" >> PS.spaces >> PS.string "DEFAULT" >> return DROP_DEFAULT

    parseSetDefault :: PS.Parser ALTER_COLUMN_ACTION
    parseSetDefault = do
      newDefault <- L.trim <$> PS.string "SET" >> PS.spaces >> PS.string "DEFAULT" >> PS.spaces >> PS.manyTill PS.anyChar (PS.string ";")
      return $ SET_DEFAULT newDefault

    parseDropNotNull :: PS.Parser ALTER_COLUMN_ACTION
    parseDropNotNull = PS.string "DROP" >> PS.spaces >> PS.string "NOT" >> PS.spaces >> PS.string "NULL" >> return DROP_NOT_NULL

    parseSetNotNull :: PS.Parser ALTER_COLUMN_ACTION
    parseSetNotNull = PS.string "SET" >> PS.spaces >> PS.string "NOT" >> PS.spaces >> PS.string "NULL" >> return SET_NOT_NULL

    parseDropConstraint :: PS.Parser SQL_MANIPULATION
    parseDropConstraint = do
      constaintName <- PS.string "DROP" >> PS.spaces >> PS.string "CONSTRAINT" >> PS.spaces >> PS.manyTill PS.anyChar (PS.string ";")
      if "pkey" `L.isSuffixOf` constaintName
        then return (SQL_ALTER DROP_CONSTRAINT_PKS)
        else return (SQL_ALTER $ DROP_CONSTRAINT (L.trim constaintName))

    parseAddPrimaryKey :: PS.Parser SQL_MANIPULATION
    parseAddPrimaryKey = do
      rawPks <- PS.string "ADD" >> PS.spaces >> PS.string "PRIMARY" >> PS.spaces >> PS.string "KEY" >> PS.spaces >> PS.string "(" >> PS.manyTill PS.anyChar (PS.string ")")
      let pks = map (removeQuoteWrap . L.trim) $ L.split (== ',') rawPks
      return $ SQL_ALTER $ ADD_PRIMARY_KEYS pks

migrationFileParserLineByLine :: [(String, String)] -> String -> String -> MigrationFile
migrationFileParserLineByLine _sqlTypeWrtType _dbName lastSqlFile = MigrationFile "" [fieldDeff] allPks allSecKeys pastIndexes lastSqlFile
  where
    fieldDeff = def {beamFields = beamFieldsFromSQL}
    allPks = foldl (\acc beamField -> if PrimaryKey `elem` beamField.bConstraints then beamField.bFieldName : acc else acc) [] beamFieldsFromSQL
    beamFieldsFromSQL = M.elems $ foldl (\acc sqlManipulation -> sqlManipulationApply acc sqlManipulation) M.empty allSqlManipulations
    (pastIndexes, allSecKeys) = checkIndexStatus allSqlManipulations
    allSqlManipulations = map sqlCleanedLineParser cleanSQLines
    cleanSQLines = filter (\x -> not $ null x || "---" `L.isPrefixOf` x) $ lines lastSqlFile

checkIndexStatus :: [SQL_MANIPULATION] -> (Set IndexDef, [String])
checkIndexStatus manipulations = (S.fromList allIndexes, allSecKeys)
  where
    allSecKeys = map (head . S.toList . indexColumns) $ filter (\indexDef -> (not $ indexUnique indexDef) && (S.size $ indexColumns indexDef) == 1) allIndexes
    allIndexes =
      M.elems $
        if null manipulations
          then M.empty
          else
            foldl'
              ( \accIndex sqlManipulation -> case sqlManipulation of
                  SQL_ALTER sqlAlter -> case sqlAlter of
                    ADD_CONSTRAINT indexName colNames isUnique ->
                      M.insert indexName (IndexDef indexName (S.fromList colNames) isUnique) accIndex
                    DROP_CONSTRAINT keyName -> M.delete keyName accIndex
                    _ -> accIndex
                  _ -> accIndex
              )
              M.empty
              manipulations

sqlManipulationApply :: Map String BeamField -> SQL_MANIPULATION -> Map String BeamField
sqlManipulationApply mp = \case
  SQL_CREATE -> mp
  SQL_ALTER sqlAlter -> sqlAlterApply mp sqlAlter

sqlAlterApply :: Map String BeamField -> SQL_ALTER -> Map String BeamField
sqlAlterApply mp = \case
  ADD_COLUMN colName sqlType constraints ->
    let newMp = M.insert (snakeCaseToCamelCase $ removeQuoteWrap colName) (def {bFieldName = snakeCaseToCamelCase $ removeQuoteWrap colName, bSqlType = sqlType}) mp
     in foldl (\acc constraint -> alterColumnApply acc colName constraint) newMp constraints
  DROP_COLUMN colName -> M.delete (snakeCaseToCamelCase $ removeQuoteWrap colName) mp
  ALTER_COLUMN colName action -> alterColumnApply mp colName action
  DROP_CONSTRAINT_PKS -> M.map (\bf -> bf {bConstraints = filter (/= PrimaryKey) bf.bConstraints}) mp
  ADD_PRIMARY_KEYS pks -> foldl (\acc pkField -> M.adjust (\bf -> bf {bConstraints = PrimaryKey : bf.bConstraints}) (snakeCaseToCamelCase pkField) acc) mp pks
  _ -> mp

alterColumnApply :: Map String BeamField -> String -> ALTER_COLUMN_ACTION -> Map String BeamField
alterColumnApply mp colName = \case
  SET_NOT_NULL -> M.adjust (\bf -> bf {bConstraints = NotNull : bf.bConstraints}) (snakeCaseToCamelCase $ removeQuoteWrap colName) mp
  DROP_NOT_NULL -> M.adjust (\bf -> bf {bConstraints = filter (/= NotNull) bf.bConstraints}) (snakeCaseToCamelCase $ removeQuoteWrap colName) mp
  SET_DEFAULT val -> M.adjust (\bf -> bf {bDefaultVal = Just val}) (snakeCaseToCamelCase $ removeQuoteWrap colName) mp
  DROP_DEFAULT -> M.adjust (\bf -> bf {bDefaultVal = Nothing}) (snakeCaseToCamelCase $ removeQuoteWrap colName) mp
  CHANGE_TYPE newType -> M.adjust (\bf -> bf {bSqlType = newType}) (snakeCaseToCamelCase $ removeQuoteWrap colName) mp

runAnyParser :: (Show a) => Parser e a -> String -> IO (Maybe a)
runAnyParser parser str = do
  pure $ go (runParser parser $ BSU.fromString str)
  where
    go (OK r _) = Just r
    go _ = Nothing

getOldSqlFile :: [(String, String)] -> String -> FilePath -> IO (Maybe MigrationFile)
getOldSqlFile sqlTypeWrtType dbName filepath = do
  fileExist <- doesFileExist filepath
  if fileExist
    then do
      lastSqlFile <- BS.readFile filepath
      print ("loading old sql file" <> filepath :: String)
      pure $ Just $ migrationFileParserLineByLine sqlTypeWrtType dbName (BSU.toString lastSqlFile)
    else pure Nothing
  where
    cleanedFile = joinCleanWithNewLine . removeInlineComments . removeFullLineComments . clearExtraLines
    joinCleanWithNewLine ls = BS.append (BS.intercalate (BSU.fromString "\n") ls) (BSU.fromString "\n")
    removeFullLineComments = filter (\line -> BS.isInfixOf (BSU.fromString "SQL updates") line || not (BS.isPrefixOf (BSU.fromString "--") line))
    removeInlineComments =
      map
        ( \line -> do
            let splitWithColonRev = reverse $ BS.split 59 line -- 59 = ";"
            case splitWithColonRev of
              [] -> line
              [res] -> if res == BSU.fromString updateStamp then res else error "Line neither a comment nor a correct query.\nPlease remove extra query lines you might have written in any read-only sql migration file.\nExtra sql migrations should be written in migration folder."
              (_revComment : revQuery) -> BS.concat [BS.intercalate (BSU.fromString ";") $ reverse revQuery, BSU.fromString ";"]
        )
    clearExtraLines = filter (not . BS.null) . BS.split 10 -- 10 = "\n"
    go (OK r _) = Just r
    go _ = Nothing

modifyRelationalTableDef :: [TableDef] -> TableDef -> TableDef
modifyRelationalTableDef allTableDefs tableDef@TableDef {..} = do
  let mbForeignTable = find (\tDef -> tableDef.tableNameHaskell `elem` tDef.relationalTableNamesHaskell) allTableDefs
  case mbForeignTable <&> (.tableNameHaskell) of
    Just foreignTableNameHaskell -> do
      let fieldName = lowercaseFirstLetter foreignTableNameHaskell ++ "Id"
          haskellType = "Kernel.Types.Id.Id ()"
          foreignField =
            FieldDef
              { fieldName = fieldName,
                haskellType = haskellType,
                beamFields =
                  [ BeamField
                      { bFieldName = lowercaseFirstLetter foreignTableNameHaskell ++ "Id",
                        hFieldType = haskellType,
                        bFieldType = "Kernel.Prelude.Text",
                        bConstraints = [NotNull],
                        bSqlType = "character varying(36)",
                        bDefaultVal = Nothing,
                        bFieldUpdates = [],
                        bfieldExtractor = [],
                        bToTType = Nothing,
                        bIsEncrypted = False
                      }
                  ],
                fromTType = Nothing,
                isEncrypted = False,
                relation = Nothing,
                relationalTableNameHaskell = Nothing
              }
          query =
            [ QueryDef
                { queryName = "findAllBy" ++ foreignTableNameHaskell ++ "Id",
                  kvFunction = "findAllWithKV",
                  params = [],
                  whereClause =
                    Leaf
                      ( QueryParam {qpName = fieldName, qpType = encryptedQueryParamType haskellType, qpExtParam = Nothing, qpIsBeam = False},
                        Just Eq
                      ),
                  orderBy = Just defaultOrderBy,
                  takeFullObjectAsInput = False,
                  typeConstraint = Nothing
                },
              QueryDef
                { queryName = "findBy" ++ foreignTableNameHaskell ++ "Id",
                  kvFunction = "findOneWithKV",
                  params = [],
                  whereClause =
                    Leaf
                      ( QueryParam {qpName = fieldName, qpType = encryptedQueryParamType haskellType, qpExtParam = Nothing, qpIsBeam = False},
                        Just Eq
                      ),
                  orderBy = Just defaultOrderBy,
                  takeFullObjectAsInput = False,
                  typeConstraint = Nothing
                }
            ]
      TableDef {fields = fields <> [foreignField], queries = queries <> query, ..}
    Nothing -> TableDef {..}

mkInstance :: String -> Instance
mkInstance rw =
  case instanceName of
    "MakeTableInstances" -> MakeTableInstances
    "MakeTableInstancesGenericSchema" -> MakeTableInstancesGenericSchema
    "MakeTableInstancesWithTModifier" -> MakeTableInstancesWithTModifier remArgs'
    "Custom" ->
      let (customName, remArgs) = TE.both L.trim (L.break (== ' ') remArgs')
          (potentialDataName, remExtraParams) = TE.both L.trim $ L.break (== ' ') remArgs
          (dataName, extraParams) = if "<" `L.isPrefixOf` potentialDataName && ">" `L.isSuffixOf` potentialDataName then ((pure . init . tail) potentialDataName, remExtraParams) else (Nothing, remArgs)
       in Custom customName dataName extraParams
    _ -> error $ "Unknow Beam Instance " <> instanceName
  where
    (instanceName, remArgs') = TE.both L.trim (L.break (== ' ') rw)

searchForKey :: [FieldDef] -> String -> ((String, String), Bool)
searchForKey fields inputKey = do
  let errorMsg = error $ "Param " ++ inputKey ++ " not found in fields"
  let filedDef = fromMaybe errorMsg $ find ((== inputKey) . fieldName) fields
  ((inputKey, haskellType filedDef), isEncrypted filedDef)

extractFieldOrder :: [FieldDef] -> [(Key, Value)] -> (String, Order)
extractFieldOrder fields input = do
  let fieldValue = fromMaybe (error "`field` param is missing for orderBy") $ lookupString "field" input
  let orderValue = fromMaybe (error "`order` param is missing for orderBy") $ lookupString "order" input
  if unique "field" input && unique "order" input
    then do
      let ((key_, _), _) = searchForKey fields fieldValue
      (key_, castOrder orderValue)
    else error "`field` and `order` should be unique"
  where
    lookupString _key = fmap valueToString . lookup (fromString _key)
    unique _key xs = length (filter ((== fromString _key) . fst) xs) == 1

    castOrder :: String -> Order
    castOrder "desc" = Desc
    castOrder "asc" = Asc
    castOrder _ = error "Order type can be either `desc` or `asc`"

-- todo: makeTypeArrayForInOperator
parseWhereClause :: (Value -> QueryParam) -> String -> Value -> WhereClause
parseWhereClause mkQueryParam operatorStr val@(String _) = do
  let op_ = parseOperator (T.unpack (T.toLower (T.pack operatorStr)))
  Leaf ((mkQueryParam val), Just op_)
parseWhereClause mkQueryParam lastOp val@(Object clauseObj) = do
  let clauseObj' = KM.toList clauseObj
  case clauseObj' of
    [(operatorStr, value)] -> do
      let op_ = if parseOperator (T.unpack (T.toLower (T.pack (toString operatorStr)))) `elem` comparisonOperator then toString operatorStr else lastOp
      case value of
        Array arr_ -> do
          let clauses = map (parseWhereClause mkQueryParam op_) (V.toList arr_)
          Query (parseOperator (toString operatorStr), clauses)
        String _ -> do
          Leaf ((mkQueryParam val), Just (parseOperator lastOp))
        _ -> error "Invalid where clause, operator must be followed by an array of clauses"
    _ -> error "Invalid where clause, element of where clause array must be an single key object"
parseWhereClause _ _ val = error $ "Invalid where clause, must be a string or an object: " <> show val

parseOperator :: String -> Operator
parseOperator val = case val of
  "and" -> And
  "or" -> Or
  "in" -> In
  "eq" -> Eq
  "gt" -> GreaterThan
  "lt" -> LessThan
  "gte" -> GreaterThanOrEq
  "lte" -> LessThanOrEq
  (L.stripPrefix "not_" -> Just opr) ->
    let popr = parseOperator opr
     in if popr `elem` comparisonOperator then Not popr else error $ "Invalid operator " <> show val
  _ -> error $ "Invalid operator " <> show val

parseTypes :: StorageParserM ()
parseTypes = do
  obj <- gets (dataObject . extraParseInfo)
  let tps = (map processType) <$> (obj ^? ix acc_types . _Value . to mkList)
  modify $ \s -> s {tableDef = (tableDef s) {types = tps}}
  where
    extractFields :: KM.KeyMap Value -> [(String, String)]
    extractFields typeDef = map (\(fieldKey, fieldValue) -> (toString fieldKey, fieldString fieldKey fieldValue)) (KM.toList typeDef)

    fieldString :: KM.Key -> Value -> String
    fieldString fieldKey fieldValue
      | toString fieldKey == "enum" = T.unpack (readEnum fieldValue)
      | otherwise = extractString fieldValue

    extractString :: Value -> String
    extractString (String t) = T.unpack t
    extractString _ = error "Non-string type found in field definition"

    extractSingleton :: Value -> [(String, String)]
    extractSingleton (Object obj) = case KM.toList obj of
      [(fieldKey, fieldValue)] -> [(toString fieldKey, fieldString fieldKey fieldValue)]
      other -> error $ "Only one field in object expected: " <> show other
    extractSingleton value = error $ "Object expected: " <> show value

    splitTypeAndDerivation :: [(String, String)] -> ([(FieldName, FieldType)], [InstanceToDerive], OverrideDefaultDerive)
    splitTypeAndDerivation fields = (bimap FieldName FieldType <$> filter (\(k, _) -> not $ k `elem` ["derive", "recordType", "derive'"]) fields, extractDerive fields, overrideDerives)
      where
        overrideDerives = any (\(nm, _) -> nm == "derive'") fields
        extractDerive :: [(String, String)] -> [InstanceToDerive]
        extractDerive [] = []
        extractDerive ((k, value) : xs)
          | (k == "derive" || k == "derive'") = map (InstanceToDerive . T.unpack) (T.split (== ',') (T.pack value))
          | otherwise = extractDerive xs

    extractRecordType :: [(String, String)] -> RecordType
    extractRecordType flds =
      find ((== "recordType") . fst) flds
        & fmap snd
        & fromMaybe "Data"
        & \case
          "NewType" -> NewType
          "Data" -> Data
          "Type" -> Type
          _ -> error "Not a valid record type"

    processType :: (Key, Value) -> TypeObject
    processType (typeName, val) = do
      let extractedFields = case val of
            Object typeDef -> extractFields typeDef
            Array arr -> concatMap extractSingleton (V.toList arr)
            _ -> error "Expected an object or array in type definition"
      let (fields, derivations, overrideDerives) = splitTypeAndDerivation extractedFields
      TypeObject (extractRecordType extractedFields) (TypeName $ toString typeName) fields derivations overrideDerives

beamFieldsWithExtractors :: String -> String -> [String] -> StorageParserM [(String, String, [String])]
beamFieldsWithExtractors fieldName haskellType extractorFuncs = do
  moduleName <- gets (.extraParseInfo.domainName)
  domainTypeModulePrefix <- asks (.domainTypeModulePrefix)
  definedTypes <- (fromMaybe []) <$> gets (.tableDef.types)
  obj <- gets (.extraParseInfo.dataObject)
  let beamFieldObj = obj ^? (ix acc_beamFields . _Object)
      qualified tp = domainTypeModulePrefix ++ "." ++ moduleName ++ "." ++ tp
      findIfComplexType tpp = find (\(TypeObject _ (TypeName nm) arrOfFields _ _) -> (nm == tpp || tpp == domainTypeModulePrefix ++ "." ++ moduleName ++ "." ++ nm) && all (\(FieldName k, _) -> k /= "enum") arrOfFields) definedTypes
  case beamFieldObj >>= preview (ix (fromString fieldName) . _Object . to Object . to mkList) of
    Just arrOfFields ->
      pure $ foldl (\acc (nm, tpp) -> acc ++ [(nm, tpp, [])]) [] arrOfFields
    Nothing ->
      case findIfComplexType haskellType of
        Just (TypeObject _ _nm arrOfFields _ _) -> do
          foldlM
            ( \acc (FieldName nm, FieldType tpp) -> do
                bFieldWithExt <- beamFieldsWithExtractors (fieldName ++ capitalise nm) tpp (qualified nm : extractorFuncs)
                pure $ acc ++ bFieldWithExt
            )
            []
            arrOfFields
        Nothing ->
          pure [(fromMaybe fieldName (beamFieldObj >>= preview (ix (fromString fieldName) . _String)), haskellType, extractorFuncs)]
  where
    capitalise :: String -> String
    capitalise [] = []
    capitalise (c : cs) = toUpper c : cs

makeTF :: Spec.SpecImports -> String -> TransformerFunction
makeTF specImports func =
  TransformerFunction
    { tfName = qualifiedName,
      tfType = tfType',
      tfIsEmbeddedArgs = isEmbeddedArgs
    }
  where
    (name, details) = L.break (== '|') func
    tfType' = if 'M' `L.elem` details then MonadicT else PureT
    isImported = 'I' `L.elem` details || '.' `L.elem` name || 'E' `L.elem` details
    isEmbeddedArgs = 'E' `L.elem` details
    qualifiedName =
      if isImported
        then
          if '.' `L.elem` name || isEmbeddedArgs
            then name
            else maybe (error $ "Function " <> func <> " not imported") (\nm -> T.unpack nm <> "." <> name) $ SpecUtils.lookupImport specImports (T.pack name)
        else name

qualifyFromSpecImports :: [(String, String)] -> Maybe String -> Maybe [String] -> Maybe [String] -> Maybe String -> Spec.SpecImports -> String -> String
qualifyFromSpecImports defaultTypeImport moduleName excludedList dList defaultImportModule specImports =
  makeTypeQualifiedLookup defaultTypeImport moduleName excludedList dList defaultImportModule $ \tk ->
    T.unpack <$> SpecUtils.lookupImport specImports (T.pack tk) -- TODO T.unpack -> T.pack

-- | Column types for an EncryptedHashedField with no manual beamFields.
-- Strict Text gives Text and DbHash. Maybe Text gives Maybe Text and Maybe DbHash.
defaultEncryptedBeamTypes :: String -> (String, String)
defaultEncryptedBeamTypes haskellType =
  if isMaybeType haskellType
    then ("Maybe Text", "Maybe Kernel.External.Encryption.DbHash")
    else ("Text", "Kernel.External.Encryption.DbHash")

-- | beamFields and encryptExisting would each describe the same columns.
encryptExistingBeamError :: String -> Bool -> Maybe String
encryptExistingBeamError field True = Just $ field <> ": encryptExisting and beamFields both describe this column"
encryptExistingBeamError _ False = Nothing

-- | encryptExisting leftover, hash search, and the fallback helpers are Text.
-- EncryptedHashedWithFallbackField e Int would still emit those helpers and would not compile.
encryptExistingTypeError :: String -> String -> Maybe String
encryptExistingTypeError field haskellType
  | isEncryptExistingTextType haskellType = Nothing
  | otherwise =
    Just $
      field
        <> ": encryptExisting requires EncryptedHashedWithFallbackField e Text or Maybe (EncryptedHashedWithFallbackField e Text), got "
        <> haskellType

-- | EncryptedHashedWithFallbackField is the migration-window type. It is valid
-- only while leftover exists, so the field must be listed in encryptExisting.
fallbackWithoutEncryptExistingError :: [String] -> [FieldDef] -> Maybe String
fallbackWithoutEncryptExistingError encryptNames fields =
  case find (\field -> isFallbackEncryptedType (haskellType field) && fieldName field `notElem` encryptNames) fields of
    Nothing -> Nothing
    Just field ->
      Just $ fieldName field <> ": EncryptedHashedWithFallbackField requires encryptExisting"

isEncryptExistingTextType :: String -> Bool
isEncryptExistingTextType haskellType =
  case words (map unwrapParen (unwrapMaybeType haskellType)) of
    [hashedField, "e", textType] -> isFallbackEncryptedFieldToken hashedField && isTextToken textType
    _ -> False
  where
    unwrapParen '(' = ' '
    unwrapParen ')' = ' '
    unwrapParen c = c

unwrapMaybeType :: String -> String
unwrapMaybeType haskellType =
  let trimmed = L.trim haskellType
      strippedMaybe =
        fromMaybe
          trimmed
          ( L.stripPrefix "Kernel.Prelude.Maybe " trimmed
              `firstJust` L.stripPrefix "Data.Maybe.Maybe " trimmed
              `firstJust` L.stripPrefix "Maybe " trimmed
          )
   in if strippedMaybe == trimmed
        then dropParens trimmed
        else unwrapMaybeType (dropParens strippedMaybe)
  where
    firstJust (Just x) _ = Just x
    firstJust Nothing y = y

dropParens :: String -> String
dropParens haskellType =
  let trimmed = L.trim haskellType
   in case L.stripPrefix "(" trimmed of
        Just rest
          | Just inner <- L.stripSuffix ")" (L.trim rest) -> dropParens inner
        _ -> trimmed

isFallbackEncryptedFieldToken :: String -> Bool
isFallbackEncryptedFieldToken token =
  token == "EncryptedHashedWithFallbackField" || ".EncryptedHashedWithFallbackField" `L.isSuffixOf` token

-- | YAML EncryptedHashedField, not the fallback window type.
isEncryptedHashedYamlType :: String -> Bool
isEncryptedHashedYamlType haskellType =
  "EncryptedHashedField" `L.isInfixOf` haskellType && not (isFallbackEncryptedType haskellType)

-- | EncryptedHashedField and EncryptedHashedWithFallbackField both split into
-- encrypted and hash columns.
isSplitEncryptedYamlType :: String -> Bool
isSplitEncryptedYamlType haskellType =
  isEncryptedHashedYamlType haskellType || isFallbackEncryptedType haskellType

isTextToken :: String -> Bool
isTextToken token =
  token `elem` ["Text", "Kernel.Prelude.Text", "Data.Text.Text"]

-- | A YAML update must name the encrypted field. The Dec param is not a
-- domain field: leftover lives on the fallback value of the encrypted name.
legacyDecQueryParamError :: [String] -> [FieldDef] -> [QueryParam] -> Maybe String
legacyDecQueryParamError encryptNames _fields params =
  case find (\qp -> qp.qpName `elem` map (<> "Dec") encryptNames) params of
    Nothing -> Nothing
    Just qp ->
      let source = fromMaybe qp.qpName (L.stripSuffix "Dec" qp.qpName)
       in Just $ qp.qpName <> " is a legacy field. Use " <> source <> "."

-- | Domain type for an encryptExisting field. The spec import qualifies
-- EncryptedHashedWithFallbackField; generation keeps that module.
fallbackDomainType :: Spec.SpecImports -> String -> String
fallbackDomainType specImports haskellType =
  let _ = fallbackModule specImports
   in haskellType

-- | Module of EncryptedHashedWithFallbackField from the spec imports map.
-- Tools.Encryption is not assumed: a service may not have that module.
fallbackModule :: Spec.SpecImports -> String
fallbackModule = T.unpack . SpecUtils.fallbackModule

-- | Helper from the same module as the fallback type.
fallbackHelper :: Spec.SpecImports -> String -> String
fallbackHelper specImports helper = fallbackModule specImports <> "." <> helper

isFallbackEncryptedType :: String -> Bool
isFallbackEncryptedType = L.isInfixOf "EncryptedHashedWithFallbackField"

-- | Query arguments hold the encrypted view. Domain fields stay polymorphic
-- in @e@, and these type families are not injective, so a free @e@ in a
-- query signature is ambiguous.
encryptedQueryParamType :: String -> String
encryptedQueryParamType haskellType =
  L.replace "EncryptedHashedField e " "EncryptedHashed " $
    L.replace "EncryptedHashedWithFallbackField e " "EncryptedHashedWithFallback " haskellType

nullableBeamType :: String -> String
nullableBeamType beamType
  | isMaybeType beamType = beamType
  | otherwise = "Kernel.Prelude.Maybe " <> beamType

-- | fromTType reads encrypted, hash, and the old plaintext column.
defaultFallbackFromTType :: Spec.SpecImports -> String -> String -> String
defaultFallbackFromTType specImports haskellType fieldName =
  let encrypted = fieldName <> "Encrypted"
      hashed = fieldName <> "Hash"
      helper =
        fallbackHelper specImports $
          if isMaybeType haskellType
            then "fromTTypeMbEncryptedHashedWithFallback"
            else "fromTTypeEncryptedHashedWithFallback"
      -- Strict helper throws InternalError, so fromTType must bind it.
      marker = if isMaybeType haskellType then "|E" else "|ME"
   in helper <> " " <> encrypted <> " " <> hashed <> " " <> fieldName <> marker

-- | Default toTType for the encrypted column and the hash column.
-- Strict Text uses &. Maybe Text uses <&>.
defaultEncryptedToTTypes :: String -> String -> (String, String)
defaultEncryptedToTTypes haskellType fieldName =
  let columnOp = if isMaybeType haskellType then " <&> " else " & "
   in ( "(" <> fieldName <> columnOp <> "unEncrypted . encrypted)",
        "(" <> fieldName <> columnOp <> "hash)"
      )

-- | Default fromTType for an EncryptedHashedField with no manual fromTType.
-- The trailing "|E" is the embedded-expression marker read by makeTF.
defaultEncryptedFromTType :: String -> String -> String
defaultEncryptedFromTType haskellType fieldName =
  let encrypted = fieldName <> "Encrypted"
      hashed = fieldName <> "Hash"
   in if isMaybeType haskellType
        then "EncryptedHashed <$> (Encrypted <$> " <> encrypted <> ") <*> " <> hashed <> "|E"
        else "EncryptedHashed (Encrypted " <> encrypted <> ") " <> hashed <> "|E"

makeBeamFields :: String -> String -> StorageParserM [BeamField]
makeBeamFields fieldName haskellType = do
  sqlTypeMapper <- asks (.sqlMapper)
  defaultImportModule <- asks (.domainTypeModulePrefix)
  moduleName <- gets (.extraParseInfo.domainName)
  defaultTypeImportMap <- asks (.storageDefaultTypeImportMapper)
  excludedList <- gets (.extraParseInfo.excludedImportList)
  dataList <- gets (.extraParseInfo.dList)
  enumList <- gets (.extraParseInfo.enumList)
  specImports <- gets (.tableDef.specImports)
  obj <- gets (.extraParseInfo.dataObject)
  let isSplitEncryptedField = isSplitEncryptedYamlType haskellType
  let constraintsObj = obj ^? (ix acc_constraints . _Object)
      sqlTypeObj = obj ^? (ix acc_sqlType . _Object)
      beamTypeObj = obj ^? (ix acc_beamType . _Object)
      defaultsObj = obj ^? (ix acc_default . _Object)
  if isSplitEncryptedField && not (has (ix acc_beamFields . _Object . ix (fromString fieldName) . _Object) obj)
    then do
      -- its a excrypted field and needs default beam fields --
      let (bEncryptedFieldType, bHashFieldType) = defaultEncryptedBeamTypes haskellType
          bEncryptedFieldName = fieldName ++ "Encrypted"
          bHashFieldName = fieldName ++ "Hash"
          qType = qualifyFromSpecImports defaultTypeImportMap (Just moduleName) (Just excludedList) (Just dataList) (Just defaultImportModule) specImports
          getToTType fn = obj ^? (ix acc_toTType . _Object) >>= preview (ix (fromString fn) . _String . to (makeTF specImports))
          (encryptedToTType, hashToTType) = defaultEncryptedToTTypes haskellType fieldName
          bEncryptedFieldDefaultToTType = TransformerFunction encryptedToTType PureT True
          bHashFieldDefaultToTType = TransformerFunction hashToTType PureT True
      pure $
        [ BeamField
            { bFieldName = bEncryptedFieldName,
              hFieldType = qType haskellType,
              bFieldType = qType bEncryptedFieldType,
              bConstraints = getDefaultFieldConstraints bEncryptedFieldName bEncryptedFieldType ++ parseFieldConstraints constraintsObj (fromString bEncryptedFieldName),
              bFieldUpdates = [], -- not required while creating
              bSqlType = fromMaybe "character varying(255)" (sqlTypeObj >>= preview (ix (fromString bEncryptedFieldName) . _String)),
              bDefaultVal = obj ^? (ix acc_default . _Object . ix (fromString bEncryptedFieldName) . _String),
              bToTType = maybe (pure bEncryptedFieldDefaultToTType) pure (getToTType bEncryptedFieldName),
              bfieldExtractor = [],
              bIsEncrypted = True
            },
          BeamField
            { bFieldName = bHashFieldName,
              hFieldType = qType haskellType,
              bFieldType = qType bHashFieldType,
              bConstraints = getDefaultFieldConstraints bHashFieldName bHashFieldType ++ parseFieldConstraints constraintsObj (fromString bHashFieldName),
              bFieldUpdates = [], -- not required while creating
              bSqlType = fromMaybe "bytea" (sqlTypeObj >>= preview (ix (fromString bHashFieldName) . _String)),
              bDefaultVal = obj ^? (ix acc_default . _Object . ix (fromString bHashFieldName) . _String),
              bToTType = maybe (pure bHashFieldDefaultToTType) pure (getToTType bHashFieldName),
              bfieldExtractor = [],
              bIsEncrypted = True
            }
        ]
    else do
      extractedBeamInfos <- beamFieldsWithExtractors fieldName haskellType []
      let getBeamFieldDef (fName, tpp, extractorFuncs) =
            let fieldKey = fromString fName
                beamType = fromMaybe (findBeamType tpp) (beamTypeObj >>= preview (ix fieldKey . _String))
                sqlType = fromMaybe (findMatchingSqlType sqlTypeMapper enumList tpp beamType) (sqlTypeObj >>= preview (ix fieldKey . _String))
                defaultValue = maybe (sqlDefaultsWrtName fName) pure (defaultsObj >>= preview (ix fieldKey . _String))
                parseToTType = obj ^? (ix acc_toTType . _Object) >>= preview (ix fieldKey . _String . to (makeTF specImports))
                constraints = L.nub $ getDefaultFieldConstraints fName beamType ++ parseFieldConstraints constraintsObj fieldKey
                isEncrypted = isSplitEncryptedYamlType tpp
             in BeamField
                  { bFieldName = fName,
                    hFieldType = qualifyFromSpecImports defaultTypeImportMap (Just moduleName) (Just excludedList) (Just dataList) (Just defaultImportModule) specImports haskellType,
                    bFieldType = qualifyFromSpecImports defaultTypeImportMap (Just moduleName) (Just excludedList) (Just dataList) (Just defaultImportModule) specImports beamType,
                    bConstraints = constraints,
                    bFieldUpdates = [], -- not required while creating
                    bSqlType = sqlType,
                    bDefaultVal = defaultValue,
                    bToTType = parseToTType,
                    bfieldExtractor = extractorFuncs,
                    bIsEncrypted = isEncrypted
                  }
      pure $ map getBeamFieldDef extractedBeamInfos

findBeamType :: String -> String
findBeamType str = concatMap (typeMapper . L.trimStart) (split (whenElt (`elem` typeDelimiter)) str)
  where
    typeDelimiter :: String
    typeDelimiter = "()[]'"
    typeMapper :: String -> String
    typeMapper hkType
      | L.isPrefixOf "Id " hkType || L.isPrefixOf "Kernel.Types.Id.Id " hkType = "Text"
      | L.isPrefixOf "ShortId " hkType || L.isPrefixOf "Kernel.Types.Id.ShortId " hkType = "Text"
      | otherwise = hkType

getDefaultFieldConstraints :: String -> String -> [FieldConstraint]
getDefaultFieldConstraints nm tp = primaryKeyConstraint ++ notNullConstraint
  where
    trimmedTp = L.trim tp
    primaryKeyConstraint = [PrimaryKey | nm == "id"]
    notNullConstraint =
      [ NotNull | not (isMaybeType trimmedTp)
      ]

getProperConstraint :: String -> FieldConstraint
getProperConstraint txt = case L.trim txt of
  "PrimaryKey" -> PrimaryKey
  "SecondaryKey" -> SecondaryKey
  "NotNull" -> NotNull
  "!SecondaryKey" -> Forced SecondaryKey
  s
    | Just rest <- L.stripPrefix "CompositeSecondaryKey " s ->
      let grp = L.trim rest
       in if null grp
            then error "CompositeSecondaryKey requires a group name (e.g., \"CompositeSecondaryKey myGroup\")"
            else CompositeSecondaryKey grp
    | Just rest <- L.stripPrefix "!CompositeSecondaryKey " s ->
      let grp = L.trim rest
       in if null grp
            then error "!CompositeSecondaryKey requires a group name (e.g., \"!CompositeSecondaryKey myGroup\")"
            else Forced (CompositeSecondaryKey grp)
    | Just rest <- L.stripPrefix "!SecondaryKeyPartial " s ->
      Forced (SecondaryKeyPartial (parseSecondaryKeyPartialConditions rest))
    | Just rest <- L.stripPrefix "SecondaryKeyPartial " s ->
      SecondaryKeyPartial (parseSecondaryKeyPartialConditions rest)
    | otherwise -> error $ "Not a proper constraint type: " <> s

parseSecondaryKeyPartialConditions :: String -> [(String, String)]
parseSecondaryKeyPartialConditions rest =
  let conds = L.trim rest
   in if null conds
        then error "SecondaryKeyPartial requires at least one condition (e.g., \"SecondaryKeyPartial fieldName:value\")"
        else validateOperators (map parseCondPair (splitOn "," conds))
  where
    parseCondPair pair = case splitOn ":" (L.trim pair) of
      [f, v] | not (null (L.trim f)) && not (null (L.trim v)) -> (L.trim f, normalizeCondValue pair (L.trim v))
      _ -> error ("SecondaryKeyPartial condition must be of the form \"fieldName:value\" or \"fieldName:!=value\", got: " <> pair)
    normalizeCondValue rawPair condValue = case L.stripPrefix negatedPartialPrefix condValue of
      Just negatedValue
        | null (L.trim negatedValue) -> error ("SecondaryKeyPartial condition \"fieldName:!=value\" needs a value after !=, got: " <> rawPair)
        | otherwise -> negatedPartialPrefix <> L.trim negatedValue
      Nothing -> condValue
    validateOperators parsedConds
      | all (isNegatedPartialValue . snd) parsedConds = parsedConds
      | any (isNegatedPartialValue . snd) parsedConds = error ("SecondaryKeyPartial cannot mix \"fieldName:value\" and \"fieldName:!=value\" conditions in one constraint, got: " <> rest)
      | otherwise = parsedConds

parseFieldConstraints :: Maybe Object -> Key -> [FieldConstraint]
parseFieldConstraints Nothing _ = []
parseFieldConstraints (Just constraintsObj) fieldKey =
  case KM.lookup fieldKey constraintsObj of
    Nothing -> []
    Just (String s) -> map getProperConstraint (splitOn "|" (T.unpack s))
    Just Null ->
      error $
        "Field constraint for '"
          <> toString fieldKey
          <> "' is null. "
          <> "This usually means a YAML tag like `!SecondaryKey` or `!CompositeSecondaryKey` was written without quotes — "
          <> "the YAML parser strips the tag and leaves the value as null, silently dropping the constraint. "
          <> "Quote it: \"!SecondaryKey\" or \"!CompositeSecondaryKey <groupName>\""
    Just other ->
      error $
        "Field constraint for '"
          <> toString fieldKey
          <> "' must be a string of '|'-separated constraints, got: "
          <> show other

toModelList :: Object -> [(String, Object)]
toModelList obj =
  KM.toList obj >>= \(k, v) -> case v of
    Object o -> [(toString k, o)]
    _ -> []

mkListObject :: Value -> [(String, Object)]
mkListObject (Object obj) =
  KM.toList obj >>= \(k, v) -> case v of
    Object t -> [(toString k, t)]
    _ -> []
mkListObject _ = []

-- SQL Types --
findMatchingSqlType :: [(String, String)] -> [String] -> String -> String -> String
findMatchingSqlType sqlMapper allEnums haskellType beamType
  | haskellType `elem` allEnums = "text"
  | otherwise = case filter ((haskellType =~) . fst) sqlMapper of
    [] -> case filter ((beamType =~) . fst) sqlMapper of
      [] -> "text"
      ((_, sqlType) : _) -> sqlType
    ((_, sqlType) : _) -> sqlType

sqlDefaultsWrtName :: String -> Maybe String
sqlDefaultsWrtName = \case
  "createdAt" -> Just "CURRENT_TIMESTAMP"
  "updatedAt" -> Just "CURRENT_TIMESTAMP"
  _ -> Nothing

isEnumType :: TypeObject -> Bool
isEnumType (TypeObject _ _ arrOfFields _ _) = any (\(FieldName k, _) -> k == "enum") arrOfFields

-- SQL reverse parse
findMatchingHaskellType :: [(String, String)] -> String -> String
findMatchingHaskellType sqlTypeWrtType sqlType =
  case filter ((sqlType =~) . fst) (haskellTypeWrtSqlType sqlTypeWrtType) of
    [] -> error $ "Type not found " <> sqlType
    ((_, haskellType) : _) -> haskellType

haskellTypeWrtSqlType :: [(String, String)] -> [(String, String)]
haskellTypeWrtSqlType sqlTypeWrtType = map (first (T.unpack . T.replace "(" "\\(" . T.replace ")" "\\)" . T.replace "[" "\\[" . T.replace "]" "\\]" . T.pack) . second (T.unpack . T.replace "\\[" "[" . T.replace "\\]" "]" . T.pack) . swap) sqlTypeWrtType

getAllFieldsUsedInQueries :: [QueryDef] -> StorageParserM [String]
getAllFieldsUsedInQueries queries = do
  fields <- gets (.tableDef.fields)
  pure $ L.nub $ concatMap (getAllFieldsInQuery fields) queries
  where
    getAllFieldsInQuery :: [FieldDef] -> QueryDef -> [String]
    getAllFieldsInQuery fdefs (QueryDef {..}) = L.nub ((maybe [] fst orderBy) : (concatMap (getAllBeamFieldsUsedInQueryParam fdefs) (params <> allWhereClauseQueryParams whereClause)))

    allWhereClauseQueryParams :: WhereClause -> [QueryParam]
    allWhereClauseQueryParams = \case
      EmptyWhere -> []
      Leaf (qp, _) -> [qp]
      Query (_, clauses) -> concatMap allWhereClauseQueryParams clauses

    getAllBeamFieldsUsedInQueryParam :: [FieldDef] -> QueryParam -> [String]
    getAllBeamFieldsUsedInQueryParam fdefs (QueryParam {..}) =
      case qpIsBeam of
        True -> [qpName]
        False -> case find (\fdef -> fieldName fdef == qpName) fdefs of
          Just (FieldDef {..}) -> map bFieldName beamFields
          Nothing -> []
