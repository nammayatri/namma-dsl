module NammaDSL.Lib.Interpreter where

import Control.Monad.Writer hiding (Writer)
import qualified Data.List as L
import qualified Language.Haskell.TH as TH
import qualified Language.Haskell.TH.Ppr as Ppr
import qualified Language.Haskell.TH.PprLib as Ppr
import NammaDSL.Lib.Types
import qualified Text.PrettyPrint as Pretty
import Prelude

interpreter :: r -> Writer r CodeUnit -> Maybe String
interpreter env unitW = interpret <$> codeTreeOf env unitW

-- Same declarations as `interpreter`, printed by TH as GHC 9.8 emits them,
-- before clause semicolons are restored.
interpreterRaw :: r -> Writer r CodeUnit -> Maybe String
interpreterRaw env unitW = interpretRaw <$> codeTreeOf env unitW

codeTreeOf :: r -> Writer r CodeUnit -> Maybe CodeTree
codeTreeOf env unitW =
  let codeTree = foldMap mkCodeTree (runQ env . execWriterT $ unitW)
   in if codeTree == mempty then Nothing else Just codeTree

mkCodeTree :: CodeUnit -> CodeTree
mkCodeTree (CodeDec codeDecs) = mempty{codeDecs = codeDecs}
-- mkCodeTree (CodeImport codeImport) = mempty{codeImports = [codeImport]}
-- mkCodeTree (CodeExtension codeExtension) = mempty{codeExtensions = [codeExtension]}
mkCodeTree (CodeSplice codeSplice') = mempty{codeSplices = [codeSplice']}

interpret :: CodeTree -> String
interpret CodeTree {..} = do
  -- interpret :: String -> CodeTree -> String
  -- interpret moduleName CodeTree {..} = do
  -- L.intercalate "\n" (interpretExtension <$> codeExtensions)
  --   <> "\n\n"
  --   <> "module "
  --   <> moduleName
  --   <> " where"
  -- <> "\n\n"
  -- <> L.intercalate "\n" (interpretImport <$> codeImports)
  -- <> "\n\n"
  interpretDecs codeDecs
    <> "\n\n"
    <> L.intercalate "\n\n" (interpretSplice <$> codeSplices)
    <> "\n\n"

interpretRaw :: CodeTree -> String
interpretRaw CodeTree {..} =
  pprintRaw codeDecs
    <> "\n\n"
    <> L.intercalate "\n\n" (rawSplice <$> codeSplices)
    <> "\n\n"

interpretDecs :: [TH.Dec] -> String
interpretDecs = pprint'

rawSplice :: Splice -> String
rawSplice (Splice e) = "$(" <> pprintRaw e <> ")"

-- interpretImport :: Import -> String
-- interpretImport (Import m) = "import " <> m
-- interpretImport (ImportQualified m (Just syn)) = "import qualified " <> m <> " as " <> syn
-- interpretImport (ImportQualified m Nothing) = "import qualified " <> m

-- interpretExtension :: Extension -> String
-- interpretExtension (Extension e) = "{-# LANGUAGE " <> e <> " #-}"

interpretSplice :: Splice -> String
interpretSplice (Splice e) = "$(" <> pprint' e <> ")"

myStyle :: Pretty.Style
myStyle = Pretty.style {Pretty.lineLength = 300}

pprintRaw :: Ppr.Ppr a => a -> String
pprintRaw x = Pretty.renderStyle myStyle $ Ppr.to_HPJ_Doc $ Ppr.ppr x

pprint' :: Ppr.Ppr a => a -> String
pprint' = flattenInfixChains . separateBracedClauses . pprintRaw

-- GHC 9.8's TH pretty-printer wraps a where-block in braces and splits the
-- clauses of one function with newlines only. Inside braces a newline is
-- whitespace, not a separator, so the second equation is a parse error
-- (`parse error on input '='`). A semicolon between those clauses is what
-- the layout rule used to insert on its own. A line that already ends in
-- ',' is a record field, not a clause: those stay comma-separated.
separateBracedClauses :: String -> String
separateBracedClauses src =
  let fixed = L.intercalate "\n" (go 0 (lines src))
   in if not (null src) && last src == '\n' then fixed <> "\n" else fixed
  where
    go :: Int -> [String] -> [String]
    go _ [] = []
    go depth (line : rest) =
      let depth' = depth + braceDelta line
          line'
            -- Only while the braces opened on this line are still open.
            -- A `where { ... }` that closes on the same line is already one
            -- declaration, and a semicolon after it would split the next one.
            | depth' > 0,
              next : _ <- rest,
              isClauseLine next,
              '=' `elem` line,
              let trimmed = trimEnd line,
              not (L.isSuffixOf ";" trimmed),
              not (L.isSuffixOf "," trimmed) =
              line <> ";"
            | otherwise = line
       in line' : go depth' rest
    -- A following `where { app_prec = ... }` is the local where of this
    -- equation, not its next clause. A semicolon in front of it closes the
    -- equation and leaves `where` as a sibling declaration.
    isClauseLine line =
      case dropWhile (== ' ') line of
        rest@(c : _) -> isIdentStart c && '=' `elem` line && not (startsWithKeyword "where" rest)
        [] -> False
    startsWithKeyword kw rest =
      case L.stripPrefix kw rest of
        Just (c : _) -> not (isIdentCont c)
        Just [] -> True
        Nothing -> False
    isIdentStart c = c == '_' || c == '(' || (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
    isIdentCont c = c == '_' || c == '\'' || (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9')
    braceDelta :: String -> Int
    braceDelta = sum . map (\c -> case c of '{' -> 1; '}' -> -1; _ -> 0)
    trimEnd = reverse . dropWhile (`elem` (" \t" :: String)) . reverse

data Associativity = LeftAssoc | RightAssoc | NonAssoc
  deriving (Eq)

data OpFixity = OpFixity
  { opName :: String,
    opPrec :: Int,
    opAssoc :: Associativity
  }
  deriving (Eq)

-- Parentheses are stripped only for operators listed here. A higher
-- precedence binds tighter, as in Haskell. An operator that is not listed
-- keeps every parenthesis Template Haskell printed around it.
infixFixities :: [OpFixity]
infixFixities =
  [ OpFixity ":>" 4 RightAssoc,
    OpFixity ":<|>" 3 RightAssoc,
    OpFixity "->" 0 RightAssoc
  ]

-- GHC 9.8 parenthesizes every infix type that is an operand of another infix
-- type, without looking at fixity. This pass drops a pair when the listed
-- precedence and associativity make it redundant (`(a :> b) :<|> c`,
-- `a :<|> (b :<|> c)`) and keeps it when they do not (`a :> (b :<|> c)`,
-- `Id (Id Person)`, anything involving an unlisted operator).
flattenInfixChains :: String -> String
flattenInfixChains = restore . go
  where
    go src =
      let (dropping, keeping) = L.partition (uncurry (removable src)) (innermost src)
       in if not (null dropping)
            then go (deleteIndices [i | (open, close) <- dropping, i <- [open, close]] src)
            else
              if not (null keeping)
                then go (mask keeping src)
                else src
    -- A kept group such as `(Kernel.Types.Id.Id Person)` hides the paren
    -- around `MandatoryQueryParam ... (Id Person) :> Get` from the innermost
    -- scan. Mask it, then the outer paren can be judged on its own.
    mask groups src =
      [ case lookup i (opens ++ closes) of
          Just rep -> rep
          Nothing -> c
        | (i, c) <- zip [(0 :: Int) ..] src
      ]
      where
        opens = [(open, '\0') | (open, _) <- groups]
        closes = [(close, '\1') | (_, close) <- groups]
    restore = map (\c -> if c == '\0' then '(' else if c == '\1' then ')' else c)

innermost :: String -> [(Int, Int)]
innermost src = groups
  where
    (_, _, _, groups) = L.foldl' step (False, False, [] :: [(Int, Bool)], [] :: [(Int, Int)]) (zip [(0 :: Int) ..] src)
    step (inString, escaped, stack, groups') (i, c)
      | escaped = (inString, False, stack, groups')
      | c == '\\' && inString = (inString, True, stack, groups')
      | c == '"' = (not inString, False, stack, groups')
      | inString = (inString, False, stack, groups')
      | c == '(' = (inString, False, (i, False) : markParent stack, groups')
      | c == ')' =
        case stack of
          (open, hasChild) : rest ->
            (inString, False, rest, if hasChild then groups' else (open, i) : groups')
          [] -> (inString, False, stack, groups')
      | otherwise = (inString, False, stack, groups')
    markParent [] = []
    markParent ((open, _) : rest) = (open, True) : rest

data OperandSide = OnLeft | OnRight

data Interior = Opaque | Atom | InfixRoot OpFixity

data AdjOp = NoOp | UnknownOp | KnownOp OpFixity
  deriving (Eq)

removable :: String -> Int -> Int -> Bool
removable src open close =
  case scanInterior (take (close - open - 1) (drop (open + 1) src)) of
    InfixRoot inner ->
      let before = classifyOp . reverse . takeWhile isHsSymbol . dropWhile isHsSpace . reverse . take open $ src
          after = classifyOp . takeWhile isHsSymbol . dropWhile isHsSpace . drop (close + 1) $ src
          ok OnRight (KnownOp outer) = not (parensRequired outer inner OnRight)
          ok OnLeft (KnownOp outer) = not (parensRequired outer inner OnLeft)
          ok _ NoOp = True
          ok _ UnknownOp = False
       in (before /= NoOp || after /= NoOp) && ok OnRight before && ok OnLeft after
    _ -> False

-- | Does `inner`, standing on `side` of `outer`, need parentheses?
-- Equal precedence chains for any names when both operators associate the
-- same way (`a + b - c`, `x : xs ++ ys`). NonAssoc, or left mixed with
-- right, does not.
parensRequired :: OpFixity -> OpFixity -> OperandSide -> Bool
parensRequired outer inner side
  | opPrec inner > opPrec outer = False
  | opPrec inner < opPrec outer = True
  | otherwise = case (opAssoc outer, opAssoc inner, side) of
    (RightAssoc, RightAssoc, OnRight) -> False
    (LeftAssoc, LeftAssoc, OnLeft) -> False
    _ -> True

scanInterior :: String -> Interior
scanInterior = go Atom
  where
    go acc [] = acc
    go Opaque _ = Opaque
    go acc (c : cs)
      | isHsSpace c = go acc cs
      | c == '\0' = go acc (dropMask cs)
      | c == '"' = go acc (dropString cs)
      | isNameStart c = go acc (dropQualName cs)
      | isHsSymbol c =
        let (run, rest) = L.span isHsSymbol (c : cs)
         in case L.find ((== run) . opName) infixFixities of
              Just op -> go (mergeRoot acc op) rest
              Nothing -> Opaque
      | otherwise = go acc cs
    mergeRoot Atom op = InfixRoot op
    mergeRoot Opaque _ = Opaque
    mergeRoot (InfixRoot prev) op
      | opPrec op < opPrec prev = InfixRoot op
      | opPrec op > opPrec prev = InfixRoot prev
      | chainsAtSamePrec prev op = InfixRoot op
      | otherwise = Opaque
    -- Same precedence is one chain only when both associate the same way.
    chainsAtSamePrec prev op = case (opAssoc prev, opAssoc op) of
      (LeftAssoc, LeftAssoc) -> True
      (RightAssoc, RightAssoc) -> True
      _ -> False
    dropMask cs = case dropWhile (/= '\1') cs of
      [] -> []
      (_ : rest) -> rest
    dropString [] = []
    dropString ('\\' : _ : cs) = dropString cs
    dropString ('"' : cs) = cs
    dropString (_ : cs) = dropString cs
    dropQualName cs =
      let rest = dropWhile isNameCont cs
       in case rest of
            ('.' : c : cs') | isNameStart c -> dropQualName (c : cs')
            _ -> rest

classifyOp :: String -> AdjOp
classifyOp [] = NoOp
classifyOp run = maybe UnknownOp KnownOp (L.find ((== run) . opName) infixFixities)

isNameStart :: Char -> Bool
isNameStart c = c == '_' || (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')

isNameCont :: Char -> Bool
isNameCont c = isNameStart c || c == '\'' || (c >= '0' && c <= '9')

isHsSymbol :: Char -> Bool
isHsSymbol c = c `elem` (":!#$%&*+./<=>?@\\^|-~" :: String)

isHsSpace :: Char -> Bool
isHsSpace c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

deleteIndices :: [Int] -> String -> String
deleteIndices idxs src =
  [c | (i, c) <- zip [(0 :: Int) ..] src, i `L.notElem` idxs]
