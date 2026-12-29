-- | The pretty printer of "Text.PrettyPrint.HughesPJ" for documents with
-- names. Names from `newName` are numbered from 0 in the order in which they
-- appear.
module Language.Haskell.TH.PprLib
  ( Doc,
    PprM (..),
    empty,
    semi,
    comma,
    colon,
    dcolon,
    space,
    equals,
    arrow,
    lparen,
    rparen,
    lbrack,
    rbrack,
    lbrace,
    rbrace,
    text,
    char,
    ptext,
    int,
    integer,
    float,
    double,
    rational,
    parens,
    brackets,
    braces,
    quotes,
    doubleQuotes,
    (<>),
    (<+>),
    hcat,
    hsep,
    ($$),
    ($+$),
    vcat,
    sep,
    cat,
    fsep,
    fcat,
    nest,
    hang,
    punctuate,
    isEmpty,
    to_HPJ_Doc,
    pprName,
    pprName',
  )
where

import qualified Data.Map as Map
import Language.Haskell.TH.Syntax
import qualified Text.PrettyPrint.HughesPJ as HPJ
import Prelude hiding ((<>))

infixl 6 <>

infixl 6 <+>

infixl 5 $$, $+$

type State = (Map.Map Name Name, Uniq)

-- | Something that knows the new numbers of names.
newtype PprM a = PprM {runPprM :: State -> (a, State)}

instance Functor PprM where fmap f (PprM m) = PprM (\s -> case m s of (a, t) -> (f a, t))

instance Applicative PprM where
  pure x = PprM (\s -> (x, s))
  PprM f <*> PprM m = PprM (\s -> case f s of (g, t) -> case m t of (a, u) -> (g a, u))

instance Monad PprM where PprM m >>= k = PprM (\s -> case m s of (a, t) -> runPprM (k a) t)

type Doc = PprM HPJ.Doc

instance Show Doc where show = HPJ.render . to_HPJ_Doc

to_HPJ_Doc :: Doc -> HPJ.Doc
to_HPJ_Doc d = fst (runPprM d (Map.empty, 0))

pprName :: Name -> Doc
pprName = pprName' Alone

-- | A name by itself, before arguments, or as an operator.
pprName' :: NameIs -> Name -> Doc
pprName' ni n@(Name o (NameU _)) = PprM number
  where
    number s@(known, i) = case Map.lookup n known of
      Just d -> (shown d, s)
      Nothing -> let d = Name o (NameU i) in (shown d, (Map.insert n d known, i + 1))
    shown = HPJ.text . showName' ni
pprName' ni n = text (showName' ni n)

isEmpty :: Doc -> PprM Bool
isEmpty = fmap HPJ.isEmpty

empty, semi, comma, colon, dcolon, space, equals, arrow, lparen, rparen, lbrack, rbrack, lbrace, rbrace :: Doc
empty = pure HPJ.empty
semi = pure HPJ.semi
comma = pure HPJ.comma
colon = pure HPJ.colon
dcolon = text "::"
space = pure HPJ.space
equals = pure HPJ.equals
arrow = text "->"
lparen = pure HPJ.lparen
rparen = pure HPJ.rparen
lbrack = pure HPJ.lbrack
rbrack = pure HPJ.rbrack
lbrace = pure HPJ.lbrace
rbrace = pure HPJ.rbrace

text, ptext :: String -> Doc
text = pure . HPJ.text
ptext = pure . HPJ.ptext

char :: Char -> Doc
char = pure . HPJ.char

int :: Int -> Doc
int = pure . HPJ.int

integer :: Integer -> Doc
integer = pure . HPJ.integer

float :: Float -> Doc
float = pure . HPJ.float

double :: Double -> Doc
double = pure . HPJ.double

rational :: Rational -> Doc
rational = pure . HPJ.rational

parens, brackets, braces, quotes, doubleQuotes :: Doc -> Doc
parens = fmap HPJ.parens
brackets = fmap HPJ.brackets
braces = fmap HPJ.braces
quotes = fmap HPJ.quotes
doubleQuotes = fmap HPJ.doubleQuotes

(<>), (<+>), ($$), ($+$) :: Doc -> Doc -> Doc
a <> b = (HPJ.<>) <$> a <*> b
a <+> b = (HPJ.<+>) <$> a <*> b
a $$ b = (HPJ.$$) <$> a <*> b
a $+$ b = (HPJ.$+$) <$> a <*> b

hcat, hsep, vcat, cat, sep, fcat, fsep :: [Doc] -> Doc
hcat = fmap HPJ.hcat . sequence
hsep = fmap HPJ.hsep . sequence
vcat = fmap HPJ.vcat . sequence
cat = fmap HPJ.cat . sequence
sep = fmap HPJ.sep . sequence
fcat = fmap HPJ.fcat . sequence
fsep = fmap HPJ.fsep . sequence

nest :: Int -> Doc -> Doc
nest n = fmap (HPJ.nest n)

hang :: Doc -> Int -> Doc -> Doc
hang a n b = (\x y -> HPJ.hang x n y) <$> a <*> b

punctuate :: Doc -> [Doc] -> [Doc]
punctuate _ [] = []
punctuate _ [d] = [d]
punctuate p (d : ds) = (d <> p) : punctuate p ds
