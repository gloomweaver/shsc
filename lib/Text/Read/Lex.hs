-- | The tokens of Haskell, for instances of `Read`.
module Text.Read.Lex (Lexeme (..), Number, numberToInteger, numberToFixed, numberToRational, numberToRangedRational, lex, expect, hsLex, lexChar, readBinP, readIntP, readOctP, readDecP, readHexP, isSymbolChar) where

import Control.Monad
import Data.Char
import Data.Ratio
import qualified Shsc.Base as B
import Text.ParserCombinators.ReadP
import Prelude hiding (lex)

data Lexeme
  = Char Char
  | String String
  | Punc String
  | Ident String
  | Symbol String
  | Number Number
  | EOF
  deriving (Eq, Show)

data Number
  = -- | Base and digits.
    MkNumber Int [Int]
  | -- | Digits, digits after the point, exponent.
    MkDecimal [Int] (Maybe [Int]) (Maybe Integer)
  deriving (Eq, Show)

digits :: Integer -> [Int] -> Integer
digits b = foldl (\n d -> n * b + toInteger d) 0

numberToInteger :: Number -> Maybe Integer
numberToInteger (MkNumber b ds) = Just (digits (toInteger b) ds)
numberToInteger (MkDecimal ds Nothing Nothing) = Just (digits 10 ds)
numberToInteger _ = Nothing

-- | The whole part, and the given number of digits after the point.
numberToFixed :: Integer -> Number -> Maybe (Integer, Integer)
numberToFixed _ (MkNumber b ds) = Just (digits (toInteger b) ds, 0)
numberToFixed _ (MkDecimal ds Nothing Nothing) = Just (digits 10 ds, 0)
numberToFixed a (MkDecimal ds (Just fs) Nothing) =
  let k = fromInteger a in Just (digits 10 ds, digits 10 (take k (fs ++ repeat 0)))
numberToFixed _ _ = Nothing

-- | `Nothing` when the number is certainly outside of the range of exponents.
numberToRangedRational :: (Int, Int) -> Number -> Maybe Rational
numberToRangedRational (neg, pos) n@(MkDecimal ds mf (Just e))
  | e > toInteger (maxBound :: Int) || e < toInteger (minBound :: Int) = Nothing
  | otherwise = case dropWhile (== 0) ds of
      [] -> case span (== 0) (maybe [] id mf) of
        (_, []) -> Just 0
        (zs, _) -> range (fromInteger e - length zs)
      ds' -> range (fromInteger e + length ds')
  where
    range d
      | d > pos + 3 = Nothing
      | d < neg - 3 = Just 0
      | otherwise = Just (numberToRational n)
numberToRangedRational _ n = Just (numberToRational n)

numberToRational :: Number -> Rational
numberToRational (MkNumber b ds) = digits (toInteger b) ds % 1
numberToRational (MkDecimal ds mf me) = scale (maybe 0 id me - toInteger (length fs))
  where
    fs = maybe [] id mf
    n = digits 10 (ds ++ fs)
    scale e
      | e >= 0 = (n * 10 ^ e) % 1
      | otherwise = n % (10 ^ negate e)

lex :: ReadP Lexeme
lex = skipSpaces >> token

expect :: Lexeme -> ReadP ()
expect l = do skipSpaces; t <- token; unless (t == l) pfail

-- | The token as it is written.
hsLex :: ReadP String
hsLex = do skipSpaces; (s, _) <- gather token; return s

token :: ReadP Lexeme
token = end +++ character +++ str +++ punctuation +++ symbol +++ ident +++ number
  where
    end = eof >> return EOF
    punctuation = do c <- satisfy (`elem` ",;()[]{}`"); return (Punc [c])
    symbol = do
      s <- munch1 isSymbolChar
      return (if s `elem` ["..", "::", "=", "\\", "|", "<-", "->", "@", "~", "=>"] then Punc s else Symbol s)
    ident = do
      c <- satisfy (\x -> isAlpha x || x == '_')
      s <- munch (\x -> isAlphaNum x || x `elem` "_'")
      return (Ident (c : s))
    character = do
      _ <- char '\''
      (c, esc) <- charE
      guard (esc || c /= '\'')
      _ <- char '\''
      return (Char c)
    str = char '"' >> body id
    body f = (do (c, esc) <- strE; if c /= '"' || esc then body (f . (c :)) else return (String (f "")))
    strE = (string "\\&" >> strE) +++ gap +++ charE
    gap = do
      _ <- char '\\'
      _ <- munch1 isSpace
      _ <- char '\\'
      strE

isSymbolChar :: Char -> Bool
isSymbolChar c = case generalCategory c of
  MathSymbol -> True
  CurrencySymbol -> True
  ModifierSymbol -> c /= '`'
  OtherSymbol -> True
  DashPunctuation -> True
  OtherPunctuation -> c `notElem` "'\""
  ConnectorPunctuation -> c /= '_'
  _ -> False

-- | A character of a string literal, with the @\\&@ after it.
lexChar :: ReadP Char
lexChar = do
  (c, _) <- charE
  empties
  return c
  where
    empties = do
      s <- look
      case s of
        '\\' : '&' : _ -> string "\\&" >> empties
        _ -> return ()

-- | A character, and whether it was escaped.
charE :: ReadP (Char, Bool)
charE = do
  s <- look
  case s of
    '\\' : _ -> do
      (c, t) <- pick (B.lexLitChar s)
      _ <- count (length s - length t) get
      return (B.unesc c, True)
    _ -> do c <- get; return (c, False)
  where
    pick (x : _) = return x
    pick [] = pfail

number :: ReadP Lexeme
number = based <++ decimal
  where
    based = do
      _ <- char '0'
      c <- get
      b <- case toLower c of 'x' -> return 16; 'o' -> return 8; 'b' -> return 2; _ -> pfail
      Number . MkNumber b <$> some' b
    decimal = do
      ds <- some' 10
      fs <- option' (char '.' >> some' 10)
      e <- option' expo
      return (Number (MkDecimal ds fs e))
    option' p = fmap Just p <++ return Nothing
    expo = do
      _ <- satisfy (`elem` "eE")
      sign <- (char '-' >> return negate) +++ (char '+' >> return id) +++ return id
      sign . digits 10 <$> some' 10
    some' b = do
      s <- munch1 (\c -> isHexDigit c && digitToInt c < b)
      return (map digitToInt s)

readIntP :: (Num a) => a -> (Char -> Bool) -> (Char -> Int) -> ReadP a
readIntP base isDig val = do
  s <- munch1 isDig
  return (foldl (\n d -> n * base + fromIntegral (val d)) 0 s)

readBinP, readOctP, readDecP, readHexP :: (Eq a, Num a) => ReadP a
readBinP = readIntP 2 (`elem` "01") digitToInt
readOctP = readIntP 8 isOctDigit digitToInt
readDecP = readIntP 10 isDigit digitToInt
readHexP = readIntP 16 isHexDigit digitToInt
