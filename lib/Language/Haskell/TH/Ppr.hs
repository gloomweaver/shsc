{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}

-- | Syntax trees as Haskell source.
module Language.Haskell.TH.Ppr where

import Data.Char (chr, toLower)
import qualified Data.List.NonEmpty as NE
import Data.Ratio (denominator, numerator)
import Data.Word (Word8)
import Language.Haskell.TH.PprLib
import Language.Haskell.TH.Syntax
import Text.PrettyPrint (render)
import Prelude hiding ((<>))

nestDepth :: Int
nestDepth = 4

-- | How tightly the surroundings bind: from `noPrec`, where nothing needs
-- parentheses, to `appPrec` for arguments.
type Precedence = Int

appPrec, opPrec, unopPrec, funPrec, qualPrec, sigPrec, noPrec :: Precedence
appPrec = 4
opPrec = 3
unopPrec = 2
funPrec = 1
qualPrec = 1
sigPrec = 1
noPrec = 0

parensIf :: Bool -> Doc -> Doc
parensIf b d = if b then parens d else d

-- | Source text for a syntax tree.
pprint :: (Ppr a) => a -> String
pprint x = render (to_HPJ_Doc (ppr x))

-- | Things that can be shown as source.
class Ppr a where
  ppr :: a -> Doc
  ppr_list :: [a] -> Doc
  ppr_list = vcat . map ppr

instance (Ppr a) => Ppr [a] where ppr = ppr_list

instance Ppr Name where ppr = pprName

-- Lists.

sepWith :: Doc -> (a -> Doc) -> [a] -> Doc
sepWith d f = sep . punctuate d . map f

commaSepWith, semiSepWith :: (a -> Doc) -> [a] -> Doc
commaSepWith = sepWith comma
semiSepWith = sepWith semi

commaSep, semiSep :: (Ppr a) => [a] -> Doc
commaSep = commaSepWith ppr
semiSep = semiSepWith ppr

commaSepApplied :: [Name] -> Doc
commaSepApplied = commaSepWith (pprName' Applied)

hashParens, quoteParens :: Doc -> Doc
hashParens d = text "(# " <> d <> text " #)"
quoteParens d = text "'(" <> d <> text ")"

bar :: Doc
bar = char '|'

showtextl :: (Show a) => a -> Doc
showtextl = text . map toLower . show

unboxedSumBars :: Doc -> SumAlt -> SumArity -> Doc
unboxedSumBars d alt arity = hashParens (bars (alt - 1) <> d <> bars (arity - alt))
  where
    bars i = hsep (replicate i bar)

pprPrefixOcc :: Name -> Doc
pprPrefixOcc = pprName' Applied

isSymOcc :: Name -> Bool
isSymOcc n = case nameBase n of
  c : _ -> c `notElem` "_[(" && not (c `elem` ['a' .. 'z'] || c `elem` ['A' .. 'Z'] || c > '\x7f')
  [] -> False

-- Expressions.

instance Ppr Exp where ppr = pprExp noPrec

pprInfixExp :: Exp -> Doc
pprInfixExp = \case
  VarE v -> pprName' Infix v
  ConE v -> pprName' Infix v
  UnboundVarE v -> pprName' Infix v
  e -> text "`" <> ppr e <> text "`"

pprMaybeExp :: Precedence -> Maybe Exp -> Doc
pprMaybeExp p = maybe empty (pprExp p)

pprExp :: Precedence -> Exp -> Doc
pprExp i = \case
  VarE v -> pprName' Applied v
  ConE c -> pprName' Applied c
  UnboundVarE v -> pprName' Applied v
  LabelE s -> char '#' <> text s
  ImplicitParamVarE n -> text ('?' : n)
  LitE l -> pprLit i l
  AppE f x -> parensIf (i >= appPrec) (pprExp opPrec f <+> pprExp appPrec x)
  AppTypeE f t -> parensIf (i >= appPrec) (pprExp opPrec f <+> char '@' <> pprParendType t)
  ParensE e -> parens (pprExp noPrec e)
  UInfixE a op b -> parensIf (i > unopPrec) (pprExp unopPrec a <+> pprInfixExp op <+> pprExp unopPrec b)
  InfixE (Just a) op (Just b) -> parensIf (i >= opPrec) (pprExp opPrec a <+> pprInfixExp op <+> pprExp opPrec b)
  InfixE a op b -> parens (pprMaybeExp noPrec a <+> pprInfixExp op <+> pprMaybeExp noPrec b)
  LamE [] e -> pprExp i e
  LamE ps e -> parensIf (i > noPrec) (char '\\' <> hsep (map (pprPat appPrec) ps) <+> arrow <+> ppr e)
  LamCaseE ms -> parensIf (i > noPrec) (text "\\case" $$ braces (semiSep ms))
  LamCasesE ms -> parensIf (i > noPrec) (text "\\cases" $$ braces (sep (punctuate semi (map (pprClause False) ms))))
  TupE [Just e] -> pprExp i (ConE (tupleDataName 1) `AppE` e)
  TupE es -> parens (commaSepWith (pprMaybeExp noPrec) es)
  UnboxedTupE es -> hashParens (commaSepWith (pprMaybeExp noPrec) es)
  UnboxedSumE e alt arity -> unboxedSumBars (ppr e) alt arity
  MultiIfE [] -> text "if {}"
  MultiIfE (alt : alts) -> parensIf (i > noPrec) (vcat (text "if" <+> pprGuarded arrow alt : map (nest 3 . pprGuarded arrow) alts))
  CondE c t e -> parensIf (i > noPrec) (sep [text "if" <+> ppr c, nest 1 (text "then" <+> ppr t), nest 1 (text "else" <+> ppr e)])
  LetE ds e -> parensIf (i > noPrec) (text "let" <+> decs ds $$ text " in" <+> ppr e)
  CaseE e ms -> parensIf (i > noPrec) (text "case" <+> ppr e <+> text "of" $$ braces (semiSep ms))
  DoE m ss -> parensIf (i > noPrec) (qualified m <> text "do" <+> stmts ss)
  MDoE m ss -> parensIf (i > noPrec) (qualified m <> text "mdo" <+> stmts ss)
  CompE [] -> text "<<Empty CompExp>>"
  CompE ss
    | null (init ss) -> text "[" <> ppr (last ss) <> text "]"
    | otherwise -> text "[" <> ppr (last ss) <+> bar <+> commaSep (init ss) <> text "]"
  ArithSeqE r -> ppr r
  ListE es -> brackets (commaSep es)
  SigE e t -> parensIf (i > noPrec) (pprExp sigPrec e <+> dcolon <+> pprType sigPrec t)
  RecConE c fs -> pprName' Applied c <> braces (pprFields fs)
  RecUpdE e fs -> pprExp appPrec e <> braces (pprFields fs)
  StaticE e -> parensIf (i >= appPrec) (text "static" <+> pprExp appPrec e)
  GetFieldE e f -> pprExp appPrec e <> text ('.' : f)
  ProjectionE xs -> parens (hcat (map (\x -> char '.' <> text x) (NE.toList xs)))
  TypedBracketE e -> text "[||" <> ppr e <> text "||]"
  TypedSpliceE e -> text "$$" <> pprExp appPrec e
  TypeE t -> text "type" <+> ppr t
  where
    decs [] = empty
    decs [d] = ppr d
    decs ds = braces (semiSep ds)
    stmts [] = empty
    stmts [s] = ppr s
    stmts ss = braces (semiSep ss)
    qualified = maybe empty (\(ModName m) -> text m <> char '.')

pprFields :: [(Name, Exp)] -> Doc
pprFields = sep . punctuate comma . map (\(s, e) -> pprName' Applied s <+> equals <+> ppr e)

instance Ppr Stmt where
  ppr (BindS p e) = ppr p <+> text "<-" <+> ppr e
  ppr (LetS ds) = text "let" <+> braces (semiSep ds)
  ppr (NoBindS e) = ppr e
  ppr (ParS sss) = sep (punctuate bar (map commaSep sss))
  ppr (RecS ss) = text "rec" <+> braces (semiSep ss)

instance Ppr Match where
  ppr (Match p rhs ds) = pprMatchPat p <+> pprBody False rhs $$ where_clause ds

pprMatchPat :: Pat -> Doc
pprMatchPat p@(SigP _ _) = parens (ppr p)
pprMatchPat p = ppr p

pprGuarded :: Doc -> (Guard, Exp) -> Doc
pprGuarded eq (NormalG g, e) = bar <+> ppr g <+> eq <+> ppr e
pprGuarded eq (PatG ss, e) = bar <+> vcat (punctuate comma (map ppr ss)) $$ nest nestDepth (eq <+> ppr e)

pprBody :: Bool -> Body -> Doc
pprBody eq body = case body of
  GuardedB xs -> nest nestDepth (vcat (map (pprGuarded sign) xs))
  NormalB e -> sign <+> ppr e
  where
    sign = if eq then equals else arrow

pprClause :: Bool -> Clause -> Doc
pprClause eq (Clause ps rhs ds) = hsep (map (pprPat appPrec) ps) <+> pprBody eq rhs $$ where_clause ds

instance Ppr Clause where ppr = pprClause True

instance Ppr Range where
  ppr = brackets . range
    where
      range (FromR a) = ppr a <+> text ".."
      range (FromThenR a b) = ppr a <> text "," <+> ppr b <+> text ".."
      range (FromToR a b) = ppr a <+> text ".." <+> ppr b
      range (FromThenToR a b c) = ppr a <> text "," <+> ppr b <+> text ".." <+> ppr c

-- Literals.

instance Ppr Lit where ppr = pprLit noPrec

pprLit :: Precedence -> Lit -> Doc
pprLit i = \case
  IntegerL x -> parensIf (i > noPrec && x < 0) (integer x)
  IntPrimL x -> parensIf (i > noPrec && x < 0) (integer x <> char '#')
  WordPrimL x -> integer x <> text "##"
  FloatPrimL x -> parensIf (i > noPrec && x < 0) (float (fromRational x) <> char '#')
  DoublePrimL x -> parensIf (i > noPrec && x < 0) (double (fromRational x) <> text "##")
  CharL c -> text (show c)
  CharPrimL c -> text (show c) <> char '#'
  StringL s -> pprString s
  StringPrimL s -> pprString (bytesToString s) <> char '#'
  BytesPrimL _ -> pprString "<binary data>"
  RationalL r | Just s <- decimal r -> parensIf (i > noPrec && r < 0) (text s)
  RationalL r -> parensIf (i > noPrec) (integer (numerator r) <+> char '/' <+> integer (denominator r))

-- | A fraction such as @2.5@ or @1e-3@, if it has an end.
decimal :: Rational -> Maybe String
decimal r
  | r < 0 = ('-' :) <$> decimal (negate r)
  | r == 0 = Just "0.0"
  | without 5 (without 2 (denominator r)) /= 1 = Nothing
  | point > 7 || point < 0 = Just (take 1 digits ++ (if null more then "" else '.' : more) ++ "e" ++ show (point - 1))
  | point <= 0 = Just ("0." ++ digits)
  | otherwise = Just (whole ++ "." ++ if null part then "0" else part)
  where
    without k n = if n `mod` k == 0 then without k (n `div` k) else n
    places = head [k | k <- [0 ..], denominator (r * 10 ^ k) == 1] :: Int
    ds = show (numerator (r * 10 ^ places))
    point = length ds - places
    digits = reverse (dropWhile (== '0') (reverse ds))
    more = drop 1 digits
    (whole, part) = splitAt point (digits ++ replicate (point - length digits) '0')

bytesToString :: [Word8] -> String
bytesToString = map (chr . fromIntegral)

pprString :: String -> Doc
pprString s = case pieces s of
  [] -> text "\"\""
  ps -> vcat (zipWith3 (\a p b -> text (a ++ init (drop 1 (show p)) ++ b)) ("\"" : repeat "\\") ps (map (const "\\") (drop 1 ps) ++ ["\""]))
  where
    pieces t = case break (== '\n') t of
      ([], []) -> []
      (a, '\n' : b) -> (a ++ "\n") : pieces b
      (a, _) -> [a]

-- Patterns.

instance Ppr Pat where ppr = pprPat noPrec

pprPat :: Precedence -> Pat -> Doc
pprPat i = \case
  LitP l -> pprLit i l
  VarP v -> pprName' Applied v
  TupP [p] -> pprPat i (ConP (tupleDataName 1) [] [p])
  TupP ps -> parens (commaSep ps)
  UnboxedTupP ps -> hashParens (commaSep ps)
  UnboxedSumP p alt arity -> unboxedSumBars (ppr p) alt arity
  ConP s [] [] -> pprName' Applied s
  ConP s ts ps -> parensIf (i >= appPrec) (pprName' Applied s <+> sep (map (\t -> char '@' <> pprParendType t) ts) <+> sep (map (pprPat appPrec) ps))
  InfixP a n b -> parensIf (i >= opPrec) (pprPat opPrec a <+> pprName' Infix n <+> pprPat opPrec b)
  UInfixP a n b -> parensIf (i > unopPrec) (pprPat unopPrec a <+> pprName' Infix n <+> pprPat unopPrec b)
  ParensP p -> parens (pprPat noPrec p)
  TildeP p -> parensIf (i > noPrec) (char '~' <> pprPat appPrec p)
  BangP p -> parensIf (i > noPrec) (char '!' <> pprPat appPrec p)
  AsP v p -> parensIf (i > noPrec) (ppr v <> char '@' <> pprPat appPrec p)
  WildP -> text "_"
  RecP n fs -> parens (pprName' Applied n <+> braces (sep (punctuate comma (map (\(s, p) -> pprName' Applied s <+> equals <+> ppr p) fs))))
  ListP ps -> brackets (commaSep ps)
  SigP p t -> parensIf (i > noPrec) (ppr p <+> dcolon <+> ppr t)
  ViewP e p -> parensIf (i > noPrec) (pprExp noPrec e <+> arrow <+> pprPat noPrec p)
  TypeP t -> parensIf (i > noPrec) (text "type" <+> ppr t)
  InvisP t -> char '@' <> pprParendType t

-- Declarations.

instance Ppr Dec where ppr = ppr_dec True

where_clause :: [Dec] -> Doc
where_clause [] = empty
where_clause ds = nest nestDepth (text "where" <+> braces (semiSepWith (ppr_dec False) ds))

-- | The flag says that the declaration is at the top level.
ppr_dec :: Bool -> Dec -> Doc
ppr_dec top = \case
  FunD f cs -> vcat (map (\c -> pprName' Applied f <+> ppr c) cs)
  ValD p r ds -> ppr p <+> pprBody True r $$ where_clause ds
  TySynD t xs rhs -> ppr_tySyn empty (Just t) (hsep (map ppr xs)) rhs
  DataD ctx t xs k cs ds -> ppr_data top empty ctx (Just t) (hsep (map ppr xs)) k cs ds
  NewtypeD ctx t xs k c ds -> ppr_newtype top empty ctx (Just t) (sep (map ppr xs)) k c ds
  TypeDataD t xs k cs -> ppr_type_data top empty [] (Just t) (hsep (map ppr xs)) k cs []
  ClassD ctx c xs fds ds -> text "class" <+> pprCxt ctx <+> pprName' Applied c <+> hsep (map ppr xs) <+> ppr fds $$ where_clause ds
  InstanceD o ctx i ds -> text "instance" <+> maybe empty ppr_overlap o <+> pprCxt ctx <+> ppr i $$ where_clause ds
  SigD f t -> ppr_sig f t
  KiSigD f k -> text "type" <+> pprName' Applied f <+> dcolon <+> ppr k
  ForeignD f -> ppr f
  InfixD fx ns n -> pprFixity n fx ns
  DefaultD ts -> text "default" <+> parens (sep (punctuate comma (map ppr ts)))
  PragmaD p -> ppr p
  DataFamilyD tc tvs k -> text "data" <+> family <+> pprName' Applied tc <+> hsep (map ppr tvs) <+> maybe empty (\x -> dcolon <+> ppr x) k
  DataInstD ctx bs ty k cs ds -> ppr_data top (inst <+> ppr_bndrs bs) ctx Nothing (ppr ty) k cs ds
  NewtypeInstD ctx bs ty k c ds -> ppr_newtype top (inst <+> ppr_bndrs bs) ctx Nothing (ppr ty) k c ds
  TySynInstD eqn -> text "type" <+> inst <+> equation eqn
  OpenTypeFamilyD h -> text "type" <+> family <+> ppr_tf_head h
  ClosedTypeFamilyD h eqns -> hang (text "type family" <+> ppr_tf_head h <+> text "where") nestDepth (vcat (map equation eqns))
  RoleAnnotD n roles -> hsep ([text "type role", pprName' Applied n] ++ map ppr roles)
  StandaloneDerivD ds cx ty -> hsep [text "deriving", maybe empty ppr_deriv_strategy ds, text "instance", pprCxt cx, ppr ty]
  DefaultSigD n ty -> hsep [text "default", pprName' Applied n, dcolon, ppr ty]
  PatSynD n args dir pat ->
    text "pattern" <+> pats n args <+> direction dir <+> pprPat noPrec pat $$ case dir of
      ExplBidir cls -> nest nestDepth (text "where" <+> vcat (map (\c -> pprName' Applied n <+> ppr c) cls))
      _ -> empty
  PatSynSigD n ty -> pprPatSynSig n ty
  ImplicitParamBindD n e -> hsep [text ('?' : n), text "=", ppr e]
  where
    family = if top then text "family" else empty
    inst = if top then text "instance" else empty
    equation (TySynEqn bs l r) = ppr_bndrs bs <+> ppr l <+> equals <+> ppr r
    pats n (InfixPatSyn a b) = ppr a <+> pprName' Infix n <+> ppr b
    pats n (PrefixPatSyn as) = pprName' Applied n <+> hsep (map ppr as)
    pats n (RecordPatSyn as) = pprName' Applied n <+> braces (sep (punctuate comma (map (pprName' Applied) as)))
    direction ImplBidir = text "="
    direction _ = text "<-"

ppr_sig :: Name -> Type -> Doc
ppr_sig f t = pprName' Applied f <+> dcolon <+> ppr t

ppr_deriv_strategy :: DerivStrategy -> Doc
ppr_deriv_strategy = \case
  StockStrategy -> text "stock"
  AnyclassStrategy -> text "anyclass"
  NewtypeStrategy -> text "newtype"
  ViaStrategy t -> text "via" <+> pprParendType t

ppr_overlap :: Overlap -> Doc
ppr_overlap o = text (case o of Overlaps -> "{-# OVERLAPS #-}"; Overlappable -> "{-# OVERLAPPABLE #-}"; Overlapping -> "{-# OVERLAPPING #-}"; Incoherent -> "{-# INCOHERENT #-}")

ppr_data, ppr_type_data :: Bool -> Doc -> Cxt -> Maybe Name -> Doc -> Maybe Kind -> [Con] -> [DerivClause] -> Doc
ppr_data = ppr_typedef "data"
ppr_type_data = ppr_typedef "type data"

ppr_newtype :: Bool -> Doc -> Cxt -> Maybe Name -> Doc -> Maybe Kind -> Con -> [DerivClause] -> Doc
ppr_newtype top inst ctx t args k c = ppr_typedef "newtype" top inst ctx t args k [c]

ppr_typedef :: String -> Bool -> Doc -> Cxt -> Maybe Name -> Doc -> Maybe Kind -> [Con] -> [DerivClause] -> Doc
ppr_typedef keyword _ inst ctx t args k cs ds =
  sep
    [ text keyword <+> inst <+> pprCxt ctx <+> maybe args (\n -> pprName' Applied n <+> args) t <+> maybe empty (\x -> dcolon <+> ppr x) k <+> (if gadt then text "where" else empty),
      nest nestDepth (if gadt then vcat (map ppr cs) else vcat (bars (map ppr cs))),
      if null ds then empty else nest nestDepth (vcat (map ppr_deriv_clause ds))
    ]
  where
    gadt = any isGadt cs
    isGadt = \case
      GadtC {} -> True
      RecGadtC {} -> True
      ForallC _ _ c -> isGadt c
      _ -> False
    bars [] = []
    bars (d : rest) = (char '=' <+> d) : map (bar <+>) rest

ppr_deriv_clause :: DerivClause -> Doc
ppr_deriv_clause (DerivClause ds ctx) = case ds of
  Just s@(ViaStrategy _) -> text "deriving" <+> classes <+> ppr_deriv_strategy s
  Just s -> text "deriving" <+> ppr_deriv_strategy s <+> classes
  Nothing -> text "deriving" <+> classes
  where
    classes = ppr_cxt_preds appPrec ctx

ppr_tySyn :: Doc -> Maybe Name -> Doc -> Type -> Doc
ppr_tySyn inst t args rhs = text "type" <+> inst <+> maybe args (\n -> pprName' Applied n <+> args) t <+> text "=" <+> ppr rhs

ppr_tf_head :: TypeFamilyHead -> Doc
ppr_tf_head (TypeFamilyHead tc tvs res inj) = pprName' Applied tc <+> hsep (map ppr tvs) <+> ppr res <+> maybe empty ppr inj

ppr_bndrs :: (PprFlag flag) => Maybe [TyVarBndr flag] -> Doc
ppr_bndrs (Just bs) = text "forall" <+> sep (map ppr bs) <+> text "."
ppr_bndrs Nothing = empty

pprFixity :: Name -> Fixity -> NamespaceSpecifier -> Doc
pprFixity _ f _ | f == defaultFixity = empty
pprFixity v (Fixity i d) ns = text word <+> int i <+> pprNamespaceSpecifier ns <+> pprName' Infix v
  where
    word = case d of InfixL -> "infixl"; InfixR -> "infixr"; InfixN -> "infix"

pprNamespaceSpecifier :: NamespaceSpecifier -> Doc
pprNamespaceSpecifier = \case
  NoNamespaceSpecifier -> empty
  TypeNamespaceSpecifier -> text "type"
  DataNamespaceSpecifier -> text "data"

pprPatSynSig :: Name -> PatSynType -> Doc
pprPatSynSig n ty = text "pattern" <+> pprName' Applied n <+> dcolon <+> pprPatSynType ty

pprPatSynType :: PatSynType -> Doc
pprPatSynType ty@(ForallT uni [] (ForallT ex prov t))
  | null ex, null prov, null uni = text "() => () =>" <+> ppr t
  | null uni, null ex = text "() =>" <+> ppr (ForallT [] prov t)
  | null uni = text "() =>" <+> ppr (ForallT ex prov t)
  | otherwise = ppr ty
pprPatSynType ty = ppr ty

instance Ppr FunDep where
  ppr (FunDep xs ys) = hsep (map ppr xs) <+> arrow <+> hsep (map ppr ys)
  ppr_list [] = empty
  ppr_list xs = bar <+> commaSep xs

instance Ppr FamilyResultSig where
  ppr = \case
    NoSig -> empty
    KindSig k -> dcolon <+> ppr k
    TyVarSig b -> text "=" <+> ppr b

instance Ppr InjectivityAnn where
  ppr (InjectivityAnn l r) = bar <+> ppr l <+> arrow <+> hsep (map ppr r)

instance Ppr Foreign where
  ppr (ImportF callconv safety impent as typ) = text "foreign import" <+> showtextl callconv <+> showtextl safety <+> text (show impent) <+> pprName' Applied as <+> dcolon <+> ppr typ
  ppr (ExportF callconv expent as typ) = text "foreign export" <+> showtextl callconv <+> text (show expent) <+> pprName' Applied as <+> dcolon <+> ppr typ

instance Ppr Pragma where
  ppr = \case
    InlineP n inline rm phases -> pragma (ppr inline <+> ppr rm <+> ppr phases <+> pprName' Applied n)
    OpaqueP n -> pragma (text "OPAQUE" <+> pprName' Applied n)
    SpecialiseP n ty inline phases -> pragma (text "SPECIALISE" <+> maybe empty ppr inline <+> ppr phases <+> sep [pprName' Applied n <+> dcolon, nest 2 (ppr ty)])
    SpecialiseInstP inst -> pragma (text "SPECIALISE instance" <+> ppr inst)
    RuleP n tys tms lhs rhs phases ->
      sep [text "{-# RULES" <+> pprString n <+> ppr phases, nest 4 (forTypes tys <+> forTerms (null tys) tms <+> ppr lhs), nest 4 (char '=' <+> ppr rhs <+> text "#-}")]
    AnnP tgt e -> pragma (text "ANN" <+> target tgt <+> pprExp appPrec e)
    LineP line file -> text "{-# LINE" <+> int line <+> text (show file) <+> text "#-}"
    CompleteP cls mty -> pragma (text "COMPLETE" <+> fsep (punctuate comma (map (pprName' Applied) cls)) <+> maybe empty (\ty -> dcolon <+> pprName' Applied ty) mty)
    SCCP nm s -> pragma (text "SCC" <+> pprName' Applied nm <+> maybe empty pprString s)
    where
      pragma d = text "{-#" <+> d <+> text "#-}"
      forTypes = maybe empty (\bs -> text "forall" <+> fsep (map ppr bs) <+> char '.')
      forTerms _ [] = empty
      forTerms _ bs = text "forall" <+> fsep (map ppr bs) <+> char '.'
      target ModuleAnnotation = text "module"
      target (TypeAnnotation t) = text "type" <+> ppr t
      target (ValueAnnotation v) = ppr v

instance Ppr Inline where ppr i = text (case i of NoInline -> "NOINLINE"; Inline -> "INLINE"; Inlinable -> "INLINABLE")

instance Ppr RuleMatch where
  ppr ConLike = text "CONLIKE"
  ppr FunLike = empty

instance Ppr Phases where
  ppr AllPhases = empty
  ppr (FromPhase i) = brackets (int i)
  ppr (BeforePhase i) = brackets (char '~' <> int i)

instance Ppr RuleBndr where
  ppr (RuleVar n) = ppr n
  ppr (TypedRuleVar n ty) = parens (ppr n <+> dcolon <+> ppr ty)

instance Ppr Con where
  ppr = \case
    NormalC c sts -> pprName' Applied c <+> sep (map pprBangType sts)
    RecC c vsts -> pprName' Applied c <+> braces (sep (punctuate comma (map pprVarBangType vsts)))
    InfixC st1 c st2 -> pprBangType st1 <+> pprName' Infix c <+> pprBangType st2
    ForallC ns ctx (GadtC c sts ty) -> commaSepApplied c <+> dcolon <+> pprForall ns ctx <+> pprGadtRHS sts ty
    ForallC ns ctx (RecGadtC c vsts ty) -> commaSepApplied c <+> dcolon <+> pprForall ns ctx <+> pprRecFields vsts ty
    ForallC ns ctx con -> pprForall ns ctx <+> ppr con
    GadtC c sts ty -> commaSepApplied c <+> dcolon <+> pprGadtRHS sts ty
    RecGadtC c vsts ty -> commaSepApplied c <+> dcolon <+> pprRecFields vsts ty

pprRecFields :: [(Name, Strict, Type)] -> Type -> Doc
pprRecFields vsts ty = braces (sep (punctuate comma (map pprVarBangType vsts))) <+> arrow <+> ppr ty

pprGadtRHS :: [(Strict, Type)] -> Type -> Doc
pprGadtRHS [] ty = ppr ty
pprGadtRHS sts ty = sep (punctuate (space <> arrow) (map pprBangType sts)) <+> arrow <+> ppr ty

pprVarBangType, pprVarStrictType :: (Name, Bang, Type) -> Doc
pprVarBangType (v, bang, t) = pprName' Applied v <+> dcolon <+> pprBangType (bang, t)
pprVarStrictType = pprVarBangType

pprBangType, pprStrictType :: (Bang, Type) -> Doc
pprBangType (Bang NoSourceUnpackedness NoSourceStrictness, t) = pprParendType t
pprBangType (Bang NoSourceUnpackedness s, t) = ppr s <> pprParendType t
pprBangType (Bang u NoSourceStrictness, t) = ppr u <+> pprParendType t
pprBangType (Bang u s, t) = ppr u <+> ppr s <> pprParendType t
pprStrictType = pprBangType

instance Ppr Bang where ppr (Bang u s) = ppr u <+> ppr s

instance Ppr SourceUnpackedness where
  ppr = \case
    NoSourceUnpackedness -> empty
    SourceNoUnpack -> text "{-# NOUNPACK #-}"
    SourceUnpack -> text "{-# UNPACK #-}"

instance Ppr SourceStrictness where
  ppr = \case
    NoSourceStrictness -> empty
    SourceLazy -> char '~'
    SourceStrict -> char '!'

instance Ppr DecidedStrictness where
  ppr = \case
    DecidedLazy -> empty
    DecidedStrict -> char '!'
    DecidedUnpack -> text "{-# UNPACK #-} !"

instance Ppr Role where ppr r = text (case r of NominalR -> "nominal"; RepresentationalR -> "representational"; PhantomR -> "phantom"; InferR -> "_")

-- Types.

instance Ppr Type where ppr = pprType noPrec

data TypeArg = TANormal Type | TyArg Kind

instance Ppr TypeArg where
  ppr (TANormal t) = ppr t
  ppr (TyArg k) = char '@' <> pprParendType k

data ForallVisFlag = ForallVis | ForallInvis deriving (Show)

-- | The flags of type variables, which show in how these are written.
class PprFlag flag where pprTyVarBndr :: TyVarBndr flag -> Doc

instance PprFlag () where
  pprTyVarBndr (PlainTV nm _) = ppr nm
  pprTyVarBndr (KindedTV nm _ k) = parens (ppr nm <+> dcolon <+> ppr k)

instance PprFlag Specificity where
  pprTyVarBndr (PlainTV nm SpecifiedSpec) = ppr nm
  pprTyVarBndr (PlainTV nm InferredSpec) = braces (ppr nm)
  pprTyVarBndr (KindedTV nm SpecifiedSpec k) = parens (ppr nm <+> dcolon <+> ppr k)
  pprTyVarBndr (KindedTV nm InferredSpec k) = braces (ppr nm <+> dcolon <+> ppr k)

instance PprFlag BndrVis where
  pprTyVarBndr (PlainTV nm vis) = pprBndrVis vis (ppr nm)
  pprTyVarBndr (KindedTV nm vis k) = pprBndrVis vis (parens (ppr nm <+> dcolon <+> ppr k))

instance (PprFlag flag) => Ppr (TyVarBndr flag) where ppr = pprTyVarBndr

pprBndrVis :: BndrVis -> Doc -> Doc
pprBndrVis BndrReq d = d
pprBndrVis BndrInvis d = char '@' <> d

pprForall :: [TyVarBndr Specificity] -> Cxt -> Doc
pprForall = pprForall' ForallInvis

pprForallVis :: [TyVarBndr ()] -> Cxt -> Doc
pprForallVis = pprForall' ForallVis

pprForall' :: (PprFlag flag) => ForallVisFlag -> [TyVarBndr flag] -> Cxt -> Doc
pprForall' fvf tvs cx
  | [] <- tvs = pprCxt cx
  | otherwise = text "forall" <+> hsep (map ppr tvs) <+> dot <+> pprCxt cx
  where
    dot = case fvf of ForallVis -> arrow; ForallInvis -> char '.'

pprCxt :: Cxt -> Doc
pprCxt [] = empty
pprCxt ts = ppr_cxt_preds funPrec ts <+> text "=>"

ppr_cxt_preds :: Precedence -> Cxt -> Doc
ppr_cxt_preds _ [] = text "()"
ppr_cxt_preds p [t] = pprType (max p funPrec) t
ppr_cxt_preds _ ts = parens (commaSep ts)

pprParendType :: Type -> Doc
pprParendType = pprType appPrec

pprFunArgType :: Type -> Doc
pprFunArgType = pprType funPrec

pprInfixT :: Precedence -> Type -> Doc
pprInfixT p = \case
  InfixT x n y -> op x n y "" opPrec
  UInfixT x n y -> op x n y "" unopPrec
  PromotedInfixT x n y -> op x n y "'" opPrec
  PromotedUInfixT x n y -> op x n y "'" unopPrec
  t -> pprParendType t
  where
    op x n y tick q = parensIf (p >= q) (pprType q x <+> text tick <> pprName' Infix n <+> pprType q y)

pprType :: Precedence -> Type -> Doc
pprType p = \case
  ForallT tvars ctx ty -> parensIf (p >= funPrec) (sep [pprForall tvars ctx, pprType qualPrec' ty])
  ForallVisT tvars ty -> parensIf (p >= funPrec) (sep [pprForallVis tvars [], pprType qualPrec' ty])
  t@InfixT {} -> pprInfixT p t
  t@UInfixT {} -> pprInfixT p t
  t@PromotedInfixT {} -> pprInfixT p t
  t@PromotedUInfixT {} -> pprInfixT p t
  ParensT t -> parens (pprType noPrec t)
  VarT v -> pprName' Applied v
  ConT c -> pprName' Applied c
  TupleT 0 -> text "()"
  TupleT 1 -> pprName' Applied (tupleTypeName 1)
  TupleT n -> parens (hcat (replicate (n - 1) comma))
  UnboxedTupleT n -> hashParens (hcat (replicate (n - 1) comma))
  UnboxedSumT n -> hashParens (hsep (replicate (n - 1) bar))
  ArrowT -> parens arrow
  MulArrowT -> text "FUN"
  ListT -> text "[]"
  LitT l -> ppr l
  PromotedT c -> text "'" <> pprName' Applied c
  PromotedTupleT 0 -> text "'()"
  PromotedTupleT n -> quoteParens (hcat (replicate (n - 1) comma))
  PromotedNilT -> text "'[]"
  PromotedConsT -> text "'(:)"
  StarT -> char '*'
  ConstraintT -> text "Constraint"
  EqualityT -> text "(~)"
  WildCardT -> char '_'
  SigT ty k -> parensIf (p >= sigPrec) (pprType sigPrec ty <+> dcolon <+> pprType sigPrec k)
  ImplicitParamT n ty -> parensIf (p >= sigPrec) (text ('?' : n) <+> dcolon <+> pprType sigPrec ty)
  t@(AppT (AppT ArrowT _) _) | (args, r) <- function t -> parensIf (p >= funPrec) (sep (punctuate (space <> arrow) (map (pprType funPrec) args ++ [pprType noPrec r])))
  t@AppT {} -> pprTyApp p (split t)
  t@AppKindT {} -> pprTyApp p (split t)
  where
    qualPrec' = noPrec
    function (AppT (AppT ArrowT a) b) = case function b of (as, r) -> (a : as, r)
    function t = ([], t)

pprTyApp :: Precedence -> (Type, [TypeArg]) -> Doc
pprTyApp p = \case
  (EqualityT, [TANormal a, TANormal b]) -> parensIf (p >= opPrec) (sep [pprType opPrec a <+> text "~", pprType opPrec b])
  (ListT, [TANormal a]) -> brackets (pprType noPrec a)
  (TupleT n, args) | n /= 1, Just ts <- normal n args -> parens (commaSep ts)
  (UnboxedTupleT n, args) | Just ts <- normal n args -> hashParens (commaSep ts)
  (PromotedTupleT n, args) | Just ts <- normal n args -> quoteParens (commaSep ts)
  (f, args) -> parensIf (p >= appPrec) (pprType opPrec f <+> sep (map pprParendTypeArg args))
  where
    normal n args
      | length args == n = mapM fromTANormal args
      | otherwise = Nothing

pprParendTypeArg :: TypeArg -> Doc
pprParendTypeArg (TANormal t) = pprParendType t
pprParendTypeArg (TyArg k) = char '@' <> pprParendType k

fromTANormal :: TypeArg -> Maybe Type
fromTANormal (TANormal t) = Just t
fromTANormal _ = Nothing

isStarT :: Type -> Bool
isStarT StarT = True
isStarT _ = False

-- | The head and the arguments of a type.
split :: Type -> (Type, [TypeArg])
split = go []
  where
    go args (AppT f x) = go (TANormal x : args) f
    go args (AppKindT f k) = go (TyArg k : args) f
    go args f = (f, args)

instance Ppr TyLit where ppr = pprTyLit

pprTyLit :: TyLit -> Doc
pprTyLit = \case
  NumTyLit n -> integer n
  StrTyLit s -> text (show s)
  CharTyLit c -> text (show c)

-- What `reify` gives.

instance Ppr Info where
  ppr = \case
    TyConI d -> ppr d
    ClassI d is -> ppr d $$ vcat (map ppr is)
    FamilyI d is -> ppr d $$ vcat (map ppr is)
    PrimTyConI n arity unlifted -> text "Primitive" <+> (if unlifted then text "unlifted" else empty) <+> text "type constructor" <+> quotes (ppr n) <+> parens (text "arity" <+> int arity)
    ClassOpI v ty cls -> text "Class op from" <+> ppr cls <> colon <+> ppr_sig v ty
    DataConI v ty tc -> text "Constructor from" <+> ppr tc <> colon <+> ppr_sig v ty
    PatSynI n ty -> pprPatSynSig n ty
    TyVarI v ty -> text "Type variable" <+> ppr v <+> equals <+> ppr ty
    VarI v ty d -> vcat [ppr_sig v ty, maybe empty ppr d]

instance Ppr Module where ppr (Module pkg m) = text (pkgString pkg) <+> text (modString m)

instance Ppr ModuleInfo where ppr (ModuleInfo imps) = text "Module" <+> vcat (map ppr imps)

instance Ppr Loc where
  ppr (Loc _ pkg m (sl, sc) (el, ec)) = hcat [text pkg, colon, text m, colon, parens (int sl <> comma <> int sc), text "-", parens (int el <> comma <> int ec)]
