-- | John Hughes's and Simon Peyton Jones's pretty printer combinators.
module Text.PrettyPrint.HughesPJ (Doc, TextDetails (..), char, text, ptext, sizedText, zeroWidthText, int, integer, float, double, rational, semi, comma, colon, space, equals, lparen, rparen, lbrack, rbrack, lbrace, rbrace, parens, brackets, braces, quotes, doubleQuotes, maybeParens, maybeBrackets, maybeBraces, maybeQuotes, maybeDoubleQuotes, empty, (<>), (<+>), hcat, hsep, ($$), ($+$), vcat, sep, cat, fsep, fcat, nest, hang, punctuate, isEmpty, render, Style (..), style, renderStyle, Mode (..), fullRender, txtPrinter) where

import Data.Semigroup qualified as S
import Data.String (IsString (..))
import Prelude hiding ((<>))

infixl 6 <>, <+>

infixl 5 $$, $+$

data TextDetails = Chr Char | Str String | PStr String deriving (Eq, Show)

-- | Reduced documents are built from the constructors up to `NoDoc`; in
-- `Union p q` every first line of p is at least as long as those of q.
data Doc
  = Empty
  | NilAbove Doc
  | TextBeside TextDetails !Int Doc
  | Nest !Int Doc
  | Union Doc Doc
  | NoDoc
  | Beside Doc Bool Doc
  | Above Doc Bool Doc

-- | Beside, as `Data.Semigroup.<>`, but with the precedence of `<+>`.
(<>) :: Doc -> Doc -> Doc
p <> q = beside_ p False q

instance Semigroup Doc where (<>) = beside'

beside' :: Doc -> Doc -> Doc
beside' p q = beside_ p False q

instance Monoid Doc where mempty = Empty

instance IsString Doc where fromString = text

instance Show Doc where
  showsPrec _ d cont = fullRender (mode style) (lineLength style) (ribbonsPerLine style) txtPrinter cont d

instance Eq Doc where a == b = render a == render b

char :: Char -> Doc
char c = textBeside_ (Chr c) 1 Empty

text, ptext, zeroWidthText :: String -> Doc
text s = case length s of n -> textBeside_ (Str s) n Empty
ptext s = case length s of n -> textBeside_ (PStr s) n Empty
zeroWidthText = sizedText 0

sizedText :: Int -> String -> Doc
sizedText n s = textBeside_ (Str s) n Empty

empty, semi, comma, colon, space, equals, lparen, rparen, lbrack, rbrack, lbrace, rbrace :: Doc
empty = Empty
semi = char ';'
comma = char ','
colon = char ':'
space = char ' '
equals = char '='
lparen = char '('
rparen = char ')'
lbrack = char '['
rbrack = char ']'
lbrace = char '{'
rbrace = char '}'

int :: Int -> Doc
int = text . show

integer :: Integer -> Doc
integer = text . show

float :: Float -> Doc
float = text . show

double :: Double -> Doc
double = text . show

rational :: Rational -> Doc
rational = text . show

parens, brackets, braces, quotes, doubleQuotes :: Doc -> Doc
quotes p = char '\'' <> p <> char '\''
doubleQuotes p = char '"' <> p <> char '"'
parens p = char '(' <> p <> char ')'
brackets p = char '[' <> p <> char ']'
braces p = char '{' <> p <> char '}'

maybeParens, maybeBrackets, maybeBraces, maybeQuotes, maybeDoubleQuotes :: Bool -> Doc -> Doc
maybeParens b = if b then parens else id
maybeBrackets b = if b then brackets else id
maybeBraces b = if b then braces else id
maybeQuotes b = if b then quotes else id
maybeDoubleQuotes b = if b then doubleQuotes else id

isEmpty :: Doc -> Bool
isEmpty Empty = True
isEmpty _ = False

(<+>), ($$), ($+$) :: Doc -> Doc -> Doc
p <+> q = beside_ p True q
p $$ q = above_ p False q
p $+$ q = above_ p True q

hcat, hsep, vcat, sep, cat, fsep, fcat :: [Doc] -> Doc
hcat = foldr (\p q -> beside_ p False q) empty
hsep = foldr (\p q -> beside_ p True q) empty
vcat = foldr (\p q -> above_ p False q) empty
sep = sepX True
cat = sepX False
fsep = fill True
fcat = fill False

nest :: Int -> Doc -> Doc
nest k p = mkNest k (reduceDoc p)

hang :: Doc -> Int -> Doc -> Doc
hang d1 n d2 = sep [d1, nest n d2]

punctuate :: Doc -> [Doc] -> [Doc]
punctuate _ [] = []
punctuate p (x : xs) = go x xs
  where
    go y [] = [y]
    go y (z : zs) = (y <> p) : go z zs

beside_, above_ :: Doc -> Bool -> Doc -> Doc
beside_ p _ Empty = p
beside_ Empty _ q = q
beside_ p g q = Beside p g q
above_ p _ Empty = p
above_ Empty _ q = q
above_ p g q = Above p g q

mkNest :: Int -> Doc -> Doc
mkNest k _ | k `seq` False = undefined
mkNest k (Nest k1 p) = mkNest (k + k1) p
mkNest _ NoDoc = NoDoc
mkNest _ Empty = Empty
mkNest 0 p = p
mkNest k p = Nest k p

mkUnion :: Doc -> Doc -> Doc
mkUnion Empty _ = Empty
mkUnion p q = Union p q

nilAbove_ :: Doc -> Doc
nilAbove_ = NilAbove

textBeside_ :: TextDetails -> Int -> Doc -> Doc
textBeside_ = TextBeside

reduceDoc :: Doc -> Doc
reduceDoc (Beside p g q) = beside p g (reduceDoc q)
reduceDoc (Above p g q) = above p g (reduceDoc q)
reduceDoc p = p

above :: Doc -> Bool -> Doc -> Doc
above (Above p g1 q1) g2 q2 = above p g1 (above q1 g2 q2)
above p@(Beside _ _ _) g q = aboveNest (reduceDoc p) g 0 (reduceDoc q)
above p g q = aboveNest p g 0 (reduceDoc q)

nilAboveNest :: Bool -> Int -> Doc -> Doc
nilAboveNest _ k _ | k `seq` False = undefined
nilAboveNest _ _ Empty = Empty
nilAboveNest g k (Nest k1 q) = nilAboveNest g (k + k1) q
nilAboveNest g k q
  | not g && k > 0 = textBeside_ (Str (replicate k ' ')) k q
  | otherwise = nilAbove_ (mkNest k q)

aboveNest :: Doc -> Bool -> Int -> Doc -> Doc
aboveNest _ _ k _ | k `seq` False = undefined
aboveNest NoDoc _ _ _ = NoDoc
aboveNest (Union p1 p2) g k q = Union (aboveNest p1 g k q) (aboveNest p2 g k q)
aboveNest Empty _ k q = mkNest k q
aboveNest (Nest k1 p) g k q = Nest k1 (aboveNest p g (k - k1) q)
aboveNest (NilAbove p) g k q = nilAbove_ (aboveNest p g k q)
aboveNest (TextBeside s sl p) g k q = TextBeside s sl rest
  where
    k1 = k - sl
    rest = case p of
      Empty -> nilAboveNest g k1 q
      _ -> aboveNest p g k1 q
aboveNest _ _ _ _ = error "aboveNest"

beside :: Doc -> Bool -> Doc -> Doc
beside NoDoc _ _ = NoDoc
beside (Union p1 p2) g q = Union (beside p1 g q) (beside p2 g q)
beside Empty _ q = q
beside (Nest k p) g q = Nest k $! beside p g q
beside p@(Beside p1 g1 q1) g2 q2
  | g1 == g2 = beside p1 g1 $! beside q1 g2 q2
  | otherwise = beside (reduceDoc p) g2 q2
beside p@(Above _ _ _) g q = let d = reduceDoc p in d `seq` beside d g q
beside (NilAbove p) g q = nilAbove_ $! beside p g q
beside (TextBeside s sl p) g q = TextBeside s sl rest
  where
    rest = case p of
      Empty -> nilBeside g q
      _ -> beside p g q

nilBeside :: Bool -> Doc -> Doc
nilBeside _ Empty = Empty
nilBeside g (Nest _ p) = nilBeside g p
nilBeside g p
  | g = textBeside_ (Chr ' ') 1 p
  | otherwise = p

sepX :: Bool -> [Doc] -> Doc
sepX _ [] = empty
sepX x (p : ps) = sep1 x (reduceDoc p) 0 ps

sep1 :: Bool -> Doc -> Int -> [Doc] -> Doc
sep1 _ _ k _ | k `seq` False = undefined
sep1 _ NoDoc _ _ = NoDoc
sep1 g (Union p q) k ys = Union (sep1 g p k ys) (aboveNest q False k (reduceDoc (vcat ys)))
sep1 g Empty k ys = mkNest k (sepX g ys)
sep1 g (Nest n p) k ys = Nest n (sep1 g p (k - n) ys)
sep1 _ (NilAbove p) k ys = nilAbove_ (aboveNest p False k (reduceDoc (vcat ys)))
sep1 g (TextBeside s sl p) k ys = TextBeside s sl (sepNB g p (k - sl) ys)
sep1 _ _ _ _ = error "sep1"

sepNB :: Bool -> Doc -> Int -> [Doc] -> Doc
sepNB g (Nest _ p) k ys = sepNB g p k ys
sepNB g Empty k ys = mkUnion (oneLiner (nilBeside g (reduceDoc rest))) (nilAboveNest False k (reduceDoc (vcat ys)))
  where
    rest
      | g = hsep ys
      | otherwise = hcat ys
sepNB g p k ys = sep1 g p k ys

fill :: Bool -> [Doc] -> Doc
fill _ [] = empty
fill g (p : ps) = fill1 g (reduceDoc p) 0 ps

fill1 :: Bool -> Doc -> Int -> [Doc] -> Doc
fill1 _ _ k _ | k `seq` False = undefined
fill1 _ NoDoc _ _ = NoDoc
fill1 g (Union p q) k ys = Union (fill1 g p k ys) (aboveNest q False k (fill g ys))
fill1 g Empty k ys = mkNest k (fill g ys)
fill1 g (Nest n p) k ys = Nest n (fill1 g p (k - n) ys)
fill1 g (NilAbove p) k ys = nilAbove_ (aboveNest p False k (fill g ys))
fill1 g (TextBeside s sl p) k ys = TextBeside s sl (fillNB g p (k - sl) ys)
fill1 _ _ _ _ = error "fill1"

fillNB :: Bool -> Doc -> Int -> [Doc] -> Doc
fillNB _ _ k _ | k `seq` False = undefined
fillNB g (Nest _ p) k ys = fillNB g p k ys
fillNB _ Empty _ [] = Empty
fillNB g Empty k (Empty : ys) = fillNB g Empty k ys
fillNB g Empty k (y : ys) = fillNBE g k y ys
fillNB g p k ys = fill1 g p k ys

fillNBE :: Bool -> Int -> Doc -> [Doc] -> Doc
fillNBE g k y ys =
  nilBeside g (fill1 g ((elideNest . oneLiner . reduceDoc) y) k' ys)
    `mkUnion` nilAboveNest False k (fill g (y : ys))
  where
    k' = if g then k - 1 else k

elideNest :: Doc -> Doc
elideNest (Nest _ d) = d
elideNest d = d

oneLiner :: Doc -> Doc
oneLiner NoDoc = NoDoc
oneLiner Empty = Empty
oneLiner (NilAbove _) = NoDoc
oneLiner (TextBeside s sl p) = TextBeside s sl (oneLiner p)
oneLiner (Nest k p) = Nest k (oneLiner p)
oneLiner (Union p _) = oneLiner p
oneLiner _ = error "oneLiner"

best :: Int -> Int -> Doc -> Doc
best w0 r = get w0
  where
    get _ Empty = Empty
    get _ NoDoc = NoDoc
    get w (NilAbove p) = nilAbove_ (get w p)
    get w (TextBeside s sl p) = TextBeside s sl (get1 w sl p)
    get w (Nest k p) = Nest k (get (w - k) p)
    get w (Union p q) = nicest w r (get w p) (get w q)
    get _ _ = error "best get"
    get1 _ _ Empty = Empty
    get1 _ _ NoDoc = NoDoc
    get1 w sl (NilAbove p) = nilAbove_ (get (w - sl) p)
    get1 w sl (TextBeside s tl p) = TextBeside s tl (get1 w (sl + tl) p)
    get1 w sl (Nest _ p) = get1 w sl p
    get1 w sl (Union p q) = nicest1 w r sl (get1 w sl p) (get1 w sl q)
    get1 _ _ _ = error "best get1"

nicest :: Int -> Int -> Doc -> Doc -> Doc
nicest w r = nicest1 w r 0

nicest1 :: Int -> Int -> Int -> Doc -> Doc -> Doc
nicest1 w r sl p q
  | fits ((w `min` r) - sl) p = p
  | otherwise = q

fits :: Int -> Doc -> Bool
fits n _ | n < 0 = False
fits _ NoDoc = False
fits _ Empty = True
fits _ (NilAbove _) = True
fits n (TextBeside _ sl p) = fits (n - sl) p
fits _ _ = error "fits"

nonEmptySet :: Doc -> Bool
nonEmptySet NoDoc = False
nonEmptySet (Union _ _) = True
nonEmptySet Empty = True
nonEmptySet (NilAbove _) = True
nonEmptySet (TextBeside _ _ p) = nonEmptySet p
nonEmptySet (Nest _ p) = nonEmptySet p
nonEmptySet _ = error "nonEmptySet"

data Mode = PageMode | ZigZagMode | LeftMode | OneLineMode deriving (Eq, Show)

data Style = Style {mode :: Mode, lineLength :: Int, ribbonsPerLine :: Float} deriving (Eq, Show)

style :: Style
style = Style {lineLength = 100, ribbonsPerLine = 1.5, mode = PageMode}

render :: Doc -> String
render = renderStyle style

renderStyle :: Style -> Doc -> String
renderStyle s = fullRender (mode s) (lineLength s) (ribbonsPerLine s) txtPrinter ""

txtPrinter :: TextDetails -> String -> String
txtPrinter (Chr c) s = c : s
txtPrinter (Str s1) s2 = s1 ++ s2
txtPrinter (PStr s1) s2 = s1 ++ s2

fullRender :: Mode -> Int -> Float -> (TextDetails -> a -> a) -> a -> Doc -> a
fullRender OneLineMode _ _ txt end doc = easyDisplay (Chr ' ') (\_ y -> y) txt end (reduceDoc doc)
fullRender LeftMode _ _ txt end doc = easyDisplay (Chr '\n') first txt end (reduceDoc doc)
  where
    first p q
      | nonEmptySet p = p
      | otherwise = q
fullRender m lineLen ribbons txt rest doc = display m lineLen ribbonLen txt rest doc'
  where
    doc' = best bestLineLen ribbonLen (reduceDoc doc)
    ribbonLen = round (fromIntegral lineLen / ribbons)
    bestLineLen = case m of
      ZigZagMode -> maxBound
      _ -> lineLen

easyDisplay :: TextDetails -> (Doc -> Doc -> Doc) -> (TextDetails -> a -> a) -> a -> Doc -> a
easyDisplay nlSpace choose txt end = lay
  where
    lay NoDoc = error "easyDisplay: NoDoc"
    lay (Union p q) = lay (choose p q)
    lay (Nest _ p) = lay p
    lay Empty = end
    lay (NilAbove p) = nlSpace `txt` lay p
    lay (TextBeside s _ p) = s `txt` lay p
    lay _ = error "easyDisplay"

display :: Mode -> Int -> Int -> (TextDetails -> a -> a) -> a -> Doc -> a
display m width ribbon txt end doc = lay 0 doc
  where
    gap = width - ribbon
    half = gap `quot` 2
    lay k _ | k `seq` False = undefined
    lay k (Nest k1 p) = lay (k + k1) p
    lay _ Empty = end
    lay k (NilAbove p) = Chr '\n' `txt` lay k p
    lay k (TextBeside s sl p) = case m of
      ZigZagMode
        | k >= gap -> Chr '\n' `txt` (Str (replicate half '/') `txt` (Chr '\n' `txt` lay1 (k - half) s sl p))
        | k < 0 -> Chr '\n' `txt` (Str (replicate half '\\') `txt` (Chr '\n' `txt` lay1 (k + half) s sl p))
      _ -> lay1 k s sl p
    lay _ _ = error "display lay"
    lay1 k s sl p = let r = k + sl in indent k (s `txt` lay2 r p)
    lay2 k _ | k `seq` False = undefined
    lay2 k (NilAbove p) = Chr '\n' `txt` lay k p
    lay2 k (TextBeside s sl p) = s `txt` lay2 (k + sl) p
    lay2 k (Nest _ p) = lay2 k p
    lay2 _ Empty = end
    lay2 _ _ = error "display lay2"
    indent n r = if n <= 0 then r else Str (replicate n ' ') `txt` r
