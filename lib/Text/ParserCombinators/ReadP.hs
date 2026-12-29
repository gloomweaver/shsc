-- | Parsers that try all alternatives side by side, without backtracking.
module Text.ParserCombinators.ReadP
  ( ReadP,
    get,
    look,
    (+++),
    (<++),
    gather,
    pfail,
    eof,
    satisfy,
    char,
    string,
    munch,
    munch1,
    skipSpaces,
    choice,
    count,
    between,
    option,
    optional,
    many,
    many1,
    skipMany,
    skipMany1,
    sepBy,
    sepBy1,
    endBy,
    endBy1,
    chainr,
    chainl,
    chainl1,
    chainr1,
    manyTill,
    ReadS,
    readP_to_S,
    readS_to_P,
  )
where

import Control.Monad
import Data.Char (isSpace)
import Shsc.Base (P (..), ReadP (..), readP_to_S, readS_to_P, runP, unR, (<|>))

infixr 5 +++, <++

get :: ReadP Char
get = R Get

look :: ReadP String
look = R Look

pfail :: ReadP a
pfail = R (const Fail)

(+++) :: ReadP a -> ReadP a -> ReadP a
(+++) = (<|>)

-- | The right parser only counts when the left one finds nothing.
(<++) :: ReadP a -> ReadP a -> ReadP a
R f0 <++ q = do
  s <- look
  probe (f0 (`Result` Fail)) s (0 :: Int)
  where
    probe (Get f) (c : s) n = probe (f c) s (n + 1)
    probe (Look f) s n = probe (f s) s n
    probe p@(Result _ _) _ n = discard n >> R (p >>=)
    probe (Final r) _ _ = R (Final r >>=)
    probe _ _ _ = q
    discard 0 = return ()
    discard n = get >> discard (n - 1)

-- | Also gives the characters that were read.
gather :: ReadP a -> ReadP (String, a)
gather (R m) = R (\k -> gath id (m (\a -> Result (\s -> k (s, a)) Fail)))
  where
    gath :: (String -> String) -> P (String -> P b) -> P b
    gath l (Get f) = Get (\c -> gath (l . (c :)) (f c))
    gath _ Fail = Fail
    gath l (Look f) = Look (gath l . f)
    gath l (Result k p) = k (l []) <|> gath l p
    gath _ (Final _) = errorWithoutStackTrace "do not use readS_to_P in gather!"

satisfy :: (Char -> Bool) -> ReadP Char
satisfy p = do c <- get; if p c then return c else pfail

char :: Char -> ReadP Char
char c = satisfy (c ==)

eof :: ReadP ()
eof = do s <- look; unless (null s) pfail

string :: String -> ReadP String
string this = look >>= scan this
  where
    scan [] _ = return this
    scan (x : xs) (y : ys) | x == y = get >> scan xs ys
    scan _ _ = pfail

munch :: (Char -> Bool) -> ReadP String
munch p = look >>= scan
  where
    scan (c : cs) | p c = get >> fmap (c :) (scan cs)
    scan _ = return ""

munch1 :: (Char -> Bool) -> ReadP String
munch1 p = do c <- get; if p c then fmap (c :) (munch p) else pfail

choice :: [ReadP a] -> ReadP a
choice [] = pfail
choice [p] = p
choice (p : ps) = p +++ choice ps

skipSpaces :: ReadP ()
skipSpaces = look >>= skip
  where
    skip (c : s) | isSpace c = get >> skip s
    skip _ = return ()

count :: Int -> ReadP a -> ReadP [a]
count = replicateM

between :: ReadP open -> ReadP close -> ReadP a -> ReadP a
between open close p = do _ <- open; x <- p; _ <- close; return x

option :: a -> ReadP a -> ReadP a
option x p = p +++ return x

optional :: ReadP a -> ReadP ()
optional p = void p +++ return ()

many :: ReadP a -> ReadP [a]
many p = return [] +++ many1 p

many1 :: ReadP a -> ReadP [a]
many1 p = liftM2 (:) p (many p)

skipMany :: ReadP a -> ReadP ()
skipMany p = void (many p)

skipMany1 :: ReadP a -> ReadP ()
skipMany1 p = p >> skipMany p

sepBy, sepBy1, endBy, endBy1 :: ReadP a -> ReadP sep -> ReadP [a]
sepBy p sep = sepBy1 p sep +++ return []
sepBy1 p sep = liftM2 (:) p (many (sep >> p))
endBy p sep = many (do x <- p; _ <- sep; return x)
endBy1 p sep = many1 (do x <- p; _ <- sep; return x)

chainr, chainl :: ReadP a -> ReadP (a -> a -> a) -> a -> ReadP a
chainr p op x = chainr1 p op +++ return x
chainl p op x = chainl1 p op +++ return x

chainr1, chainl1 :: ReadP a -> ReadP (a -> a -> a) -> ReadP a
chainr1 p op = scan
  where
    scan = p >>= rest
    rest x = (do f <- op; f x <$> scan) +++ return x
chainl1 p op = p >>= rest
  where
    rest x = (do f <- op; y <- p; rest (f x y)) +++ return x

manyTill :: ReadP a -> ReadP end -> ReadP [a]
manyTill p end = scan
  where
    scan = (end >> return []) <++ liftM2 (:) p scan
