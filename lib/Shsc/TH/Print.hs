-- | Syntax trees as program text for the compiler, which puts it in the place
-- of a splice. Unlike "Language.Haskell.TH.Ppr" this is not for people: all is
-- on one line, with every brace and parenthesis, and global names say which
-- module and package they are from.
module Shsc.TH.Print (expText, patText, typeText, decText, decsText, nameText, qualifier) where

import Data.Char (isAlpha, isAlphaNum, isAscii, ord)
import Data.List (intercalate)
import Data.List.NonEmpty (toList)
import Data.Ratio (denominator, numerator)
import Language.Haskell.TH.Syntax
import Numeric (showHex)

-- Names.

commas :: [String] -> String
commas = intercalate ", "

semis :: [String] -> String
semis = intercalate "; " . filter (not . null)

parens, braces :: String -> String
parens s = "(" ++ s ++ ")"
braces s = "{" ++ s ++ "}"

-- | A module of a package as one qualifier. The compiler reads it back.
qualifier :: String -> String -> String
qualifier p m = "Th'" ++ concatMap enc (p ++ ":" ++ m)
  where
    enc c
      | isAscii c && isAlphaNum c = [c]
      | otherwise = '\'' : showHex (ord c) "'"

isWord :: String -> Bool
isWord (c : _) = isAlpha c || c `elem` "_(["
isWord [] = True

-- | The name where it is defined.
raw :: Name -> String
raw (Name (OccName o) f) = case f of
  NameU u -> numbered u
  NameL u -> numbered u
  _ -> o
  where
    numbered u
      | isWord o = o ++ "'u" ++ show u
      | take 1 o == ":" = "Op'u" ++ show u
      | otherwise = "op'u" ++ show u

data Space = Value | TypeLevel deriving (Eq)

-- | The name where it is used.
ref :: Space -> Name -> String
ref space n@(Name (OccName o) f) = case f of
  NameQ (ModName m) -> m ++ "." ++ o
  NameG _ (PkgName p) (ModName m) -> case special of
    Just s -> s
    Nothing -> qualifier p m ++ "." ++ o
    where
      special
        | o `elem` ["[]", ":", "()", "->"] || take 2 o `elem` ["(,", "(#"] = Just o
        | space == Value || m `notElem` ["GHC.Tuple", "GHC.Types", "GHC.Tuple.Prim"] = Nothing
        | o == "Unit" = Just "()"
        | o == "List" = Just "[]"
        | Just k <- tuple o = Just (parens (replicate (k - 1) ','))
        | otherwise = Nothing
  _ -> raw n
  where
    tuple ('T' : 'u' : 'p' : 'l' : 'e' : ds@(_ : _)) | all (`elem` ['0' .. '9']) ds = Just (read ds :: Int)
    tuple _ = Nothing

-- | Its part after the qualifier, which says whether it is an operator.
word :: Name -> Bool
word n@(Name (OccName o) f) = case f of
  NameU _ -> True
  NameL _ -> True
  _ -> isWord o && o /= "->" || null (raw n)

prefix, infx :: Space -> Name -> String
prefix s n = if word n then ref s n else parens (ref s n)
infx s n = if word n then "`" ++ ref s n ++ "`" else ref s n

nameText :: Name -> String
nameText = prefix Value

binder :: Name -> String
binder n = if word n then raw n else parens (raw n)

binderInfix :: Name -> String
binderInfix n = if word n then "`" ++ raw n ++ "`" else raw n

field :: Name -> String
field = prefix Value

-- Literals.

base :: String -> String
base = ("B'." ++)

litText :: Lit -> String
litText l = case l of
  CharL c -> show c
  StringL s -> show s
  IntegerL n -> signed n ""
  RationalL r -> parens (base "fromRational " ++ parens (signed (numerator r) "" ++ " B'.:% " ++ show (denominator r)))
  IntPrimL n -> signed n "#"
  WordPrimL n -> show n ++ "##"
  FloatPrimL r -> decimal "#" r
  DoublePrimL r -> decimal "##" r
  StringPrimL ws -> show (map (toEnum . fromIntegral) ws :: String) ++ "#"
  CharPrimL c -> show c ++ "#"
  BytesPrimL b -> show (show b) ++ "#"

signed :: Integer -> String -> String
signed n end = if n < 0 then parens (show n ++ end) else show n ++ end

-- | An exact decimal number, or the nearest `Double`.
decimal :: String -> Rational -> String
decimal end r
  | r < 0 = parens ('-' : decimal end (negate r))
  | Just k <- digits = let (a, b) = quotRem (numerator (r * 10 ^ k)) (10 ^ k); s = show b in show a ++ "." ++ replicate (k - length s) '0' ++ s ++ end
  | otherwise = show (fromRational r :: Double) ++ end
  where
    digits = case [k | k <- [1 .. 1100 :: Int], (10 ^ k) `mod` denominator r == 0] of
      k : _ -> Just k
      [] -> Nothing

litPat :: Lit -> String
litPat (RationalL r) = decimal "" r
litPat l = litText l

-- Expressions. Each is an atom unless it says otherwise.

expText :: Exp -> String
expText e = case e of
  VarE n -> prefix Value n
  ConE n -> prefix Value n
  UnboundVarE n -> prefix Value n
  LitE l -> litText l
  AppE f x -> parens (app f ++ " " ++ expText x)
  AppTypeE f t -> parens (app f ++ " @" ++ typeText t)
  InfixE Nothing o Nothing -> expText o
  InfixE a o b
    | Just s <- operator o -> case (a, b) of
        (Just x, Just y) -> parens (expText x ++ " " ++ s ++ " " ++ expText y)
        (Just x, Nothing) -> parens (expText x ++ " " ++ s)
        (_, Just y)
          | s == "-" || drop (length s - 2) s == ".-" -> parens (base "subtract " ++ expText y)
          | otherwise -> parens (s ++ " " ++ expText y)
        _ -> expText o
    | otherwise -> case (a, b) of
        (Just x, Just y) -> parens (expText o ++ " " ++ expText x ++ " " ++ expText y)
        (Just x, Nothing) -> parens (expText o ++ " " ++ expText x)
        (_, Just y) -> parens (base "flip " ++ expText o ++ " " ++ expText y)
        _ -> expText o
  UInfixE {} -> parens (chain e)
  ParensE x -> parens (expText x)
  LamE [] x -> expText x
  LamE ps x -> parens ("\\" ++ unwords (map patText ps) ++ " -> " ++ expText x)
  LamCaseE ms -> parens ("\\case " ++ braces (semis (map match ms)))
  LamCasesE cs -> parens ("\\cases " ++ braces (semis [unwords (map patText ps) ++ body " -> " b ds | Clause ps b ds <- cs]))
  TupE [] -> "()"
  TupE [Just x] -> parens (qualifier "base" "Data.Tuple" ++ ".MkSolo " ++ expText x)
  TupE xs -> parens (intercalate "," (map (maybe "" expText) xs))
  UnboxedTupE xs -> "(# " ++ intercalate ", " (map (maybe "" expText) xs) ++ " #)"
  UnboxedSumE x a n -> sumText (expText x) a n
  CondE c x y -> parens ("if " ++ expText c ++ " then " ++ expText x ++ " else " ++ expText y)
  MultiIfE alts -> parens ("if " ++ unwords ["| " ++ guardText g ++ " -> " ++ expText x | (g, x) <- alts])
  LetE ds x -> parens ("let " ++ braces (decsText ds) ++ " in " ++ expText x)
  CaseE x ms -> parens ("case " ++ expText x ++ " of " ++ braces (semis (map match ms)))
  DoE m ss -> parens (from m ++ "do " ++ braces (semis (map stmt ss)))
  MDoE m ss -> parens (from m ++ "mdo " ++ braces (semis (map stmt ss)))
  CompE ss -> case (init ss, last ss) of
    ([ParS parts], NoBindS x) -> "[" ++ expText x ++ concat [" | " ++ commas (map stmt p) | p <- parts] ++ "]"
    (qs, NoBindS x) -> "[" ++ expText x ++ " | " ++ commas (map stmt qs) ++ "]"
    _ -> error "a comprehension has to end with an expression"
  ArithSeqE r -> case r of
    FromR a -> "[" ++ expText a ++ " ..]"
    FromThenR a b -> "[" ++ expText a ++ ", " ++ expText b ++ " ..]"
    FromToR a b -> "[" ++ expText a ++ " .. " ++ expText b ++ "]"
    FromThenToR a b c -> "[" ++ expText a ++ ", " ++ expText b ++ " .. " ++ expText c ++ "]"
  ListE xs -> "[" ++ commas (map expText xs) ++ "]"
  SigE x t -> parens (expText x ++ " :: " ++ typeText t)
  RecConE n fs -> parens (prefix Value n ++ " " ++ fields fs)
  RecUpdE x fs -> parens (parens (expText x) ++ " " ++ fields fs)
  LabelE s -> parens (base "fromLabel @" ++ show s)
  GetFieldE x s -> parens (base "getField @" ++ show s ++ " " ++ expText x)
  ProjectionE ss -> parens ("\\r'p -> " ++ foldl (\r s -> parens (base "getField @" ++ show s ++ " " ++ r)) "r'p" (toList ss))
  ImplicitParamVarE s -> '?' : s
  StaticE x -> parens ("static " ++ expText x)
  TypedBracketE _ -> error "a splice with a typed quote in it is not supported"
  TypedSpliceE _ -> error "a splice with a splice in it is not supported"
  TypeE t -> parens ("type " ++ typeText t)
  where
    app (AppE f x) = app f ++ " " ++ expText x
    app (AppTypeE f t) = app f ++ " @" ++ typeText t
    app f = expText f
    fields fs = braces (commas [field n ++ " = " ++ expText x | (n, x) <- fs])

-- | As an operator, for names.
operator :: Exp -> Maybe String
operator (VarE n) = Just (infx Value n)
operator (ConE n) = Just (infx Value n)
operator (UnboundVarE n) = Just (infx Value n)
operator _ = Nothing

-- | Operators whose precedence the compiler has to find.
chain :: Exp -> String
chain (UInfixE a o b) = case operator o of
  Just s -> chain a ++ " " ++ s ++ " " ++ chain b
  Nothing -> error "UInfixE with an operator that is not a name"
chain e = expText e

sumText :: String -> Int -> Int -> String
sumText x a n = "(# " ++ concat (replicate (a - 1) "| ") ++ x ++ concat (replicate (n - a) " |") ++ " #)"

match :: Match -> String
match (Match p b ds) = patText p ++ body " -> " b ds

body :: String -> Body -> [Dec] -> String
body sep b ds = rhs ++ (if null ds then "" else " where " ++ braces (decsText ds))
  where
    rhs = case b of
      NormalB e -> sep ++ expText e
      GuardedB gs -> concat [" | " ++ guardText g ++ sep ++ expText e | (g, e) <- gs]

guardText :: Guard -> String
guardText (NormalG e) = expText e
guardText (PatG ss) = commas (map stmt ss)

-- The module of a qualified @do@, with its dot.
from :: Maybe ModName -> String
from = maybe "" (\(ModName m) -> m ++ ".")

stmt :: Stmt -> String
stmt s = case s of
  BindS p e -> patText p ++ " <- " ++ expText e
  LetS ds -> "let " ++ braces (decsText ds)
  NoBindS e -> expText e
  ParS _ -> error "a parallel statement outside of a comprehension"
  RecS ss -> "rec " ++ braces (semis (map stmt ss))

-- Patterns.

patText :: Pat -> String
patText p = case p of
  LitP l -> litPat l
  VarP n -> binder n
  TupP [] -> "()"
  TupP [x] -> parens (qualifier "base" "Data.Tuple" ++ ".MkSolo " ++ patText x)
  TupP ps -> parens (commas (map patText ps))
  UnboxedTupP ps -> "(# " ++ commas (map patText ps) ++ " #)"
  UnboxedSumP x a n -> sumText (patText x) a n
  ConP n [] [] -> prefix Value n
  ConP n ts ps -> parens (unwords (prefix Value n : map (('@' :) . typeText) ts ++ map patText ps))
  InfixP a n b -> parens (patText a ++ " " ++ infx Value n ++ " " ++ patText b)
  UInfixP {} -> parens (chainP p)
  ParensP x -> parens (patText x)
  TildeP x -> parens ('~' : patText x)
  BangP x -> parens ('!' : patText x)
  AsP n x -> parens (binder n ++ "@" ++ patText x)
  WildP -> "_"
  RecP n fs -> parens (prefix Value n ++ " " ++ braces (commas [field f ++ " = " ++ patText x | (f, x) <- fs]))
  ListP ps -> "[" ++ commas (map patText ps) ++ "]"
  SigP x t -> parens (patText x ++ " :: " ++ typeText t)
  ViewP e x -> parens (expText e ++ " -> " ++ patText x)
  TypeP t -> parens ("type " ++ typeText t)
  InvisP t -> '@' : typeText t
  where
    chainP (UInfixP a n b) = chainP a ++ " " ++ infx Value n ++ " " ++ chainP b
    chainP x = patText x

-- Types.

typeText :: Type -> String
typeText t = case t of
  ForallT bs cx x -> parens (forall_ bs ++ context cx ++ typeText x)
  ForallVisT bs x -> parens (forall_ bs ++ typeText x)
  AppT {} -> applied t []
  AppKindT x _ -> typeText x
  SigT x k -> parens (typeText x ++ " :: " ++ typeText k)
  VarT n -> prefix TypeLevel n
  ConT n -> prefix TypeLevel n
  PromotedT n -> promoted n
  InfixT a n b -> parens (typeText a ++ " " ++ infx TypeLevel n ++ " " ++ typeText b)
  UInfixT {} -> parens (chainT t)
  PromotedInfixT a n b -> parens (typeText a ++ " '" ++ infx Value n ++ " " ++ typeText b)
  PromotedUInfixT {} -> parens (chainT t)
  ParensT x -> parens (typeText x)
  TupleT 0 -> "()"
  TupleT 1 -> prefix TypeLevel (tupleTypeName 1)
  TupleT n -> parens (replicate (n - 1) ',')
  UnboxedTupleT n -> "(#" ++ replicate (n - 1) ',' ++ "#)"
  UnboxedSumT n -> "(#" ++ replicate (n - 1) '|' ++ "#)"
  ArrowT -> "(->)"
  MulArrowT -> "(->)"
  EqualityT -> "(~)"
  ListT -> "[]"
  PromotedTupleT n -> "'(" ++ replicate (n - 1) ',' ++ ")"
  PromotedNilT -> "'[]"
  PromotedConsT -> "'(:)"
  StarT -> qualifier "base" "Data.Kind" ++ ".Type"
  ConstraintT -> qualifier "base" "Data.Kind" ++ ".Constraint"
  LitT (NumTyLit n) -> show n
  LitT (StrTyLit s) -> show s
  LitT (CharTyLit c) -> show c
  WildCardT -> "_"
  ImplicitParamT s x -> parens ('?' : s ++ " :: " ++ typeText x)
  where
    chainT (UInfixT a n b) = chainT a ++ " " ++ infx TypeLevel n ++ " " ++ chainT b
    chainT (PromotedUInfixT a n b) = chainT a ++ " '" ++ infx Value n ++ " " ++ chainT b
    chainT x = typeText x

promoted :: Name -> String
promoted n = '\'' : prefix Value n

applied :: Type -> [Type] -> String
applied (AppT f x) args = applied f (x : args)
applied (ParensT f) args = applied f args
applied (AppKindT f _) args = applied f args
applied f args = case (f, args) of
  (ArrowT, [a, b]) -> arrow a b
  (MulArrowT, [_, a, b]) -> arrow a b
  (ConT (Name (OccName "->") _), [a, b]) -> arrow a b
  (EqualityT, [a, b]) -> parens (typeText a ++ " ~ " ++ typeText b)
  (ListT, [a]) -> "[" ++ typeText a ++ "]"
  (TupleT n, _) | n == length args -> parens (commas (map typeText args))
  (UnboxedTupleT n, _) | n == length args -> "(# " ++ commas (map typeText args) ++ " #)"
  (UnboxedSumT n, _) | n == length args -> "(# " ++ intercalate " | " (map typeText args) ++ " #)"
  (PromotedTupleT n, _) | n == length args -> "'( " ++ commas (map typeText args) ++ ")"
  (PromotedConsT, [a, b]) -> parens (typeText a ++ " ': " ++ typeText b)
  _ -> parens (unwords (typeText f : map typeText args))
  where
    arrow a b = parens (typeText a ++ " -> " ++ typeText b)

forall_ :: [TyVarBndr f] -> String
forall_ [] = ""
forall_ bs = "forall " ++ unwords (map tyvar bs) ++ ". "

tyvar :: TyVarBndr f -> String
tyvar (PlainTV n _) = raw n
tyvar (KindedTV n _ k) = parens (raw n ++ " :: " ++ typeText k)

context :: Cxt -> String
context [] = ""
context ts = parens (commas (map typeText ts)) ++ " => "

-- | A type without the outer parentheses, for the head of an instance.
headText :: Type -> String
headText t = case t of
  AppT {} -> spine t []
  ParensT x -> headText x
  InfixT a n b -> typeText a ++ " " ++ infx TypeLevel n ++ " " ++ typeText b
  _ -> typeText t
  where
    spine (AppT f x) args = spine f (x : args)
    spine f args = unwords (typeText f : map typeText args)

-- Declarations.

decsText :: [Dec] -> String
decsText = semis . map decText

decText :: Dec -> String
decText d = case d of
  FunD n cs -> semis [unwords (binder n : map patText ps) ++ body " = " b ds | Clause ps b ds <- cs]
  ValD p b ds -> patText p ++ body " = " b ds
  DataD cx n bs k cs ders -> dataText ("data " ++ context cx ++ declared n bs) k cs ders
  NewtypeD cx n bs k c ders -> dataText ("newtype " ++ context cx ++ declared n bs) k [c] ders
  TypeDataD n bs k cs -> dataText ("type data " ++ declared n bs) k cs []
  TySynD n bs t -> "type " ++ declared n bs ++ " = " ++ typeText t
  ClassD cx n bs deps ds -> "class " ++ context cx ++ declared n bs ++ fundeps deps ++ members ds
  InstanceD o cx t ds -> "instance " ++ maybe "" overlap o ++ context cx ++ headText t ++ members ds
  SigD n t -> binder n ++ " :: " ++ typeText t
  KiSigD n k -> "type " ++ binder n ++ " :: " ++ typeText k
  ForeignD (ImportF cc s ent n t) -> "foreign import " ++ callconv cc ++ " " ++ safety s ++ " " ++ show ent ++ " " ++ binder n ++ " :: " ++ typeText t
  ForeignD (ExportF cc ent n t) -> "foreign export " ++ callconv cc ++ " " ++ show ent ++ " " ++ prefix Value n ++ " :: " ++ typeText t
  InfixD (Fixity p dir) _ n -> direction dir ++ " " ++ show p ++ " " ++ binderInfix n
  DefaultD ts -> "default " ++ parens (commas (map typeText ts))
  PragmaD _ -> ""
  DataFamilyD n bs k -> "data family " ++ declared n bs ++ kind k
  DataInstD cx _ t k cs ders -> dataText ("data instance " ++ context cx ++ headText t) k cs ders
  NewtypeInstD cx _ t k c ders -> dataText ("newtype instance " ++ context cx ++ headText t) k [c] ders
  TySynInstD (TySynEqn _ l r) -> "type instance " ++ headText l ++ " = " ++ typeText r
  OpenTypeFamilyD h -> "type family " ++ family h
  ClosedTypeFamilyD h eqs -> "type family " ++ family h ++ " where " ++ braces (semis [headText l ++ " = " ++ typeText r | TySynEqn _ l r <- eqs])
  RoleAnnotD n rs -> "type role " ++ unwords (prefix TypeLevel n : map role rs)
  StandaloneDerivD s cx t -> "deriving " ++ maybe "" strategy s ++ "instance " ++ context cx ++ headText t
  DefaultSigD n t -> "default " ++ binder n ++ " :: " ++ typeText t
  PatSynD n args dir p -> "pattern " ++ patSyn n args dir p
  PatSynSigD n t -> "pattern " ++ binder n ++ " :: " ++ typeText t
  ImplicitParamBindD s e -> '?' : s ++ " = " ++ expText e
  where
    declared n bs = unwords (binder n : map tyvar bs)
    kind = maybe "" ((" :: " ++) . typeText)
    members [] = ""
    members ds = " where " ++ braces (decsText ds)
    fundeps [] = ""
    fundeps ds = " | " ++ commas [unwords (map raw a) ++ " -> " ++ unwords (map raw b) | FunDep a b <- ds]
    direction InfixL = "infixl"
    direction InfixR = "infixr"
    direction InfixN = "infix"
    family (TypeFamilyHead n bs r inj) = declared n bs ++ result r ++ maybe "" injective inj
    result NoSig = ""
    result (KindSig k) = " :: " ++ typeText k
    result (TyVarSig b) = " = " ++ tyvar b
    injective (InjectivityAnn a bs) = " | " ++ raw a ++ " -> " ++ unwords (map raw bs)

overlap :: Overlap -> String
overlap o = case o of
  Overlappable -> "{-# OVERLAPPABLE #-} "
  Overlapping -> "{-# OVERLAPPING #-} "
  Overlaps -> "{-# OVERLAPS #-} "
  Incoherent -> "{-# INCOHERENT #-} "

callconv :: Callconv -> String
callconv c = case c of
  CCall -> "ccall"
  StdCall -> "stdcall"
  CApi -> "capi"
  Prim -> "prim"
  JavaScript -> "javascript"

safety :: Safety -> String
safety Unsafe = "unsafe"
safety _ = "safe"

role :: Role -> String
role r = case r of
  NominalR -> "nominal"
  RepresentationalR -> "representational"
  PhantomR -> "phantom"
  InferR -> "_"

strategy :: DerivStrategy -> String
strategy s = case s of
  StockStrategy -> "stock "
  AnyclassStrategy -> "anyclass "
  NewtypeStrategy -> "newtype "
  ViaStrategy t -> "via " ++ typeText t ++ " "

dataText :: String -> Maybe Kind -> [Con] -> [DerivClause] -> String
dataText start k cs ders
  | any gadt cs = start ++ sig ++ " where " ++ braces (semis (map gadtText cs)) ++ derivs
  | null cs = start ++ sig ++ derivs
  | otherwise = start ++ sig ++ " = " ++ intercalate " | " (map conText cs) ++ derivs
  where
    sig = maybe "" ((" :: " ++) . typeText) k
    derivs = concatMap deriv ders
    gadt c = case c of
      GadtC {} -> True
      RecGadtC {} -> True
      ForallC _ _ x -> gadt x
      _ -> False

deriv :: DerivClause -> String
deriv (DerivClause s cx) = " deriving " ++ before ++ parens (commas (map typeText cx)) ++ after
  where
    (before, after) = case s of
      Just (ViaStrategy t) -> ("", " via " ++ typeText t)
      Just x -> (strategy x, "")
      Nothing -> ("", "")

bang :: Bang -> Type -> String
bang (Bang _ s) t = case s of
  SourceStrict -> '!' : typeText t
  _ -> typeText t

conText :: Con -> String
conText c = case c of
  NormalC n ts -> unwords (binder n : [bang b t | (b, t) <- ts])
  RecC n fs -> binder n ++ " " ++ record fs
  InfixC (a, s) n (b, t) -> bang a s ++ " " ++ binderInfix n ++ " " ++ bang b t
  ForallC bs cx x -> forall_ bs ++ context cx ++ conText x
  _ -> gadtText c

record :: [VarBangType] -> String
record fs = braces (commas [binder n ++ " :: " ++ bang b t | (n, b, t) <- fs])

gadtText :: Con -> String
gadtText = go ""
  where
    go pre c = case c of
      ForallC bs cx x -> go (pre ++ forall_ bs ++ context cx) x
      GadtC ns ts r -> commas (map binder ns) ++ " :: " ++ pre ++ concat [bang b t ++ " -> " | (b, t) <- ts] ++ typeText r
      RecGadtC ns fs r -> commas (map binder ns) ++ " :: " ++ pre ++ record fs ++ " -> " ++ typeText r
      _ -> conText c

patSyn :: Name -> PatSynArgs -> PatSynDir -> Pat -> String
patSyn n args dir p = lhs ++ arrow ++ patText p ++ rest
  where
    lhs = case args of
      PrefixPatSyn as -> unwords (binder n : map raw as)
      InfixPatSyn a b -> raw a ++ " " ++ binderInfix n ++ " " ++ raw b
      RecordPatSyn as -> binder n ++ " " ++ braces (commas (map raw as))
    (arrow, rest) = case dir of
      Unidir -> (" <- ", "")
      ImplBidir -> (" = ", "")
      ExplBidir cs -> (" <- ", " where " ++ braces (decText (FunD n cs)))
