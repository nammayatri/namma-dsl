module NammaDSL.Lib.Interpreter where

import Control.Monad.Writer hiding (Writer)
import qualified Data.List as L
import qualified Language.Haskell.TH as TH
import qualified Language.Haskell.TH.Ppr as Ppr
import qualified Language.Haskell.TH.PprLib as Ppr
import qualified Language.Haskell.TH.Syntax as TH
import NammaDSL.Lib.Types
import qualified Text.PrettyPrint as Pretty
import Prelude

interpreter :: r -> Writer r CodeUnit -> Maybe String
interpreter env unitW = do
  let codeUnits = runQ env . execWriterT $ unitW
  let codeTree = foldMap mkCodeTree codeUnits
  if codeTree == mempty
    then Nothing
    else Just $ interpret codeTree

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

interpretDecs :: [TH.Dec] -> String
interpretDecs decs
  | any isServantApiDec decs = legacyRenderDoc . Ppr.vcat $ map legacyPprDec decs
  | otherwise = pprint' decs

isServantApiDec :: TH.Dec -> Bool
isServantApiDec (TH.TySynD _ _ rhs) = hasServantOperator rhs
isServantApiDec _ = False

hasServantOperator :: TH.Type -> Bool
hasServantOperator (TH.UInfixT x n y) = TH.nameBase n `elem` [":>", ":<|>"] || hasServantOperator x || hasServantOperator y
hasServantOperator (TH.InfixT x n y) = TH.nameBase n `elem` [":>", ":<|>"] || hasServantOperator x || hasServantOperator y
hasServantOperator (TH.AppT x y) = hasServantOperator x || hasServantOperator y
hasServantOperator (TH.ParensT t) = hasServantOperator t
hasServantOperator _ = False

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

pprint' :: Ppr.Ppr a => a -> String
pprint' = legacyRenderDoc . Ppr.ppr

legacyRenderDoc :: Ppr.Doc -> String
legacyRenderDoc = Pretty.renderStyle myStyle . Ppr.to_HPJ_Doc

legacyPprDec :: TH.Dec -> Ppr.Doc
legacyPprDec (TH.SigD f t) = Ppr.pprPrefixOcc f Ppr.<+> Ppr.text "::" Ppr.<+> legacyPprType t
legacyPprDec (TH.TySynD t xs rhs) =
  Ppr.text "type" Ppr.<+> (Ppr.pprName' TH.Applied t Ppr.<+> Ppr.hsep (map Ppr.ppr xs)) Ppr.<+> Ppr.text "=" Ppr.<+> legacyPprType rhs
legacyPprDec d = Ppr.ppr d

legacyPprType :: TH.Type -> Ppr.Doc
legacyPprType (TH.ForallT tvars ctxt ty) = Ppr.sep [Ppr.pprForall tvars ctxt, legacyPprType ty]
legacyPprType (TH.ForallVisT tvars ty) = Ppr.sep [Ppr.pprForallVis tvars [], legacyPprType ty]
legacyPprType ty = legacyPprTyApp (Ppr.split ty)

legacyPprTypeArg :: Ppr.TypeArg -> Ppr.Doc
legacyPprTypeArg (Ppr.TANormal ty) = Ppr.parensIf (Ppr.isStarT ty) (legacyPprType ty)
legacyPprTypeArg (Ppr.TyArg ki) = Ppr.char '@' Ppr.<> Ppr.parensIf (Ppr.isStarT ki) (legacyPprType ki)

legacyPprParendTypeArg :: Ppr.TypeArg -> Ppr.Doc
legacyPprParendTypeArg (Ppr.TANormal ty) = Ppr.parensIf (Ppr.isStarT ty) (legacyPprParendType ty)
legacyPprParendTypeArg (Ppr.TyArg ki) = Ppr.char '@' Ppr.<> Ppr.parensIf (Ppr.isStarT ki) (legacyPprParendType ki)

legacyPprTyApp :: (TH.Type, [Ppr.TypeArg]) -> Ppr.Doc
legacyPprTyApp (TH.MulArrowT, [Ppr.TANormal (TH.PromotedT c), Ppr.TANormal arg1, Ppr.TANormal arg2])
  | c == TH.oneName = Ppr.sep [legacyPprFunArgType arg1 Ppr.<+> Ppr.text "%1 ->", legacyPprType arg2]
  | c == TH.manyName = Ppr.sep [legacyPprFunArgType arg1 Ppr.<+> Ppr.text "->", legacyPprType arg2]
legacyPprTyApp (TH.MulArrowT, [Ppr.TANormal argm, Ppr.TANormal arg1, Ppr.TANormal arg2]) =
  Ppr.sep [legacyPprFunArgType arg1 Ppr.<+> Ppr.text "%" Ppr.<> legacyPprType argm Ppr.<+> Ppr.text "->", legacyPprType arg2]
legacyPprTyApp (TH.ArrowT, [Ppr.TANormal arg1, Ppr.TANormal arg2]) = Ppr.sep [legacyPprFunArgType arg1 Ppr.<+> Ppr.text "->", legacyPprType arg2]
legacyPprTyApp (TH.EqualityT, [Ppr.TANormal arg1, Ppr.TANormal arg2]) = Ppr.sep [legacyPprFunArgType arg1 Ppr.<+> Ppr.text "~", legacyPprType arg2]
legacyPprTyApp (TH.ListT, [Ppr.TANormal arg]) = Ppr.brackets (legacyPprType arg)
legacyPprTyApp (TH.TupleT 1, args) = legacyPprTyApp (TH.ConT (TH.tupleTypeName 1), args)
legacyPprTyApp (TH.PromotedTupleT 1, args) = legacyPprTyApp (TH.PromotedT (TH.tupleDataName 1), args)
legacyPprTyApp (TH.TupleT n, args)
  | length args == n, Just args' <- traverse legacyFromTANormal args = Ppr.parens (legacyCommaSepTypes args')
legacyPprTyApp (TH.PromotedTupleT n, args)
  | length args == n, Just args' <- traverse legacyFromTANormal args = Ppr.quoteParens (legacyCommaSepTypes args')
legacyPprTyApp (fun, args) = legacyPprParendType fun Ppr.<+> Ppr.sep (map legacyPprParendTypeArg args)

legacyFromTANormal :: Ppr.TypeArg -> Maybe TH.Type
legacyFromTANormal (Ppr.TANormal arg) = Just arg
legacyFromTANormal (Ppr.TyArg _) = Nothing

legacyCommaSepTypes :: [TH.Type] -> Ppr.Doc
legacyCommaSepTypes = Ppr.sep . Ppr.punctuate Ppr.comma . map legacyPprType

legacyPprFunArgType :: TH.Type -> Ppr.Doc
legacyPprFunArgType ty@TH.ForallT {} = Ppr.parens (legacyPprType ty)
legacyPprFunArgType ty@TH.ForallVisT {} = Ppr.parens (legacyPprType ty)
legacyPprFunArgType ty@(((TH.MulArrowT `TH.AppT` _) `TH.AppT` _) `TH.AppT` _) = Ppr.parens (legacyPprType ty)
legacyPprFunArgType ty@((TH.ArrowT `TH.AppT` _) `TH.AppT` _) = Ppr.parens (legacyPprType ty)
legacyPprFunArgType ty@(TH.SigT _ _) = Ppr.parens (legacyPprType ty)
legacyPprFunArgType ty = legacyPprType ty

legacyPprParendType :: TH.Type -> Ppr.Doc
legacyPprParendType (TH.SigT ty k) = Ppr.parens (legacyPprType ty Ppr.<+> Ppr.text "::" Ppr.<+> legacyPprType k)
legacyPprParendType (TH.InfixT x n y) = Ppr.parens (legacyPprType x Ppr.<+> Ppr.pprName' TH.Infix n Ppr.<+> legacyPprType y)
legacyPprParendType t@TH.UInfixT {} = Ppr.parens (legacyPprUInfixT t)
legacyPprParendType (TH.ParensT t) = legacyPprType t
legacyPprParendType tuple
  | (TH.TupleT n, args) <- Ppr.split tuple,
    length args == n =
    Ppr.parens (Ppr.sep (Ppr.punctuate Ppr.comma (map legacyPprTypeArg args)))
legacyPprParendType (TH.ImplicitParamT n t) = Ppr.text ('?' : n) Ppr.<+> Ppr.text "::" Ppr.<+> legacyPprType t
legacyPprParendType t@TH.ForallT {} = Ppr.parens (legacyPprType t)
legacyPprParendType t@TH.ForallVisT {} = Ppr.parens (legacyPprType t)
legacyPprParendType t@TH.AppT {} = Ppr.parens (legacyPprType t)
legacyPprParendType t@TH.AppKindT {} = Ppr.parens (legacyPprType t)
legacyPprParendType t = Ppr.pprParendType t

legacyPprUInfixT :: TH.Type -> Ppr.Doc
legacyPprUInfixT (TH.UInfixT x n y) = legacyPprUInfixT x Ppr.<+> Ppr.pprName' TH.Infix n Ppr.<+> legacyPprUInfixT y
legacyPprUInfixT t = legacyPprType t
