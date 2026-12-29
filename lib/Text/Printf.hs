-- | C's @printf@, for any number of arguments. The arguments have to fit the format; that is
-- checked only when the program runs.
--
-- >>> printf "%s has %d of %.1f%%\n" "Ann" (3 :: Int) (12.345 :: Double)
-- Ann has 3 of 12.3%
module Text.Printf (printf, hPrintf, PrintfArg (..), FieldFormatter, FieldFormat (..), FormatAdjustment (..), FormatSign (..), vFmt, ModifierParser, FormatParse (..), formatString, formatChar, formatInt, formatInteger, formatRealFloat, errorBadFormat, errorShortFormat, errorMissingArgument, errorBadArgument, perror, PrintfType, HPrintfType, IsChar (..)) where

import Data.Char
import Data.Int
import Data.Word
import Numeric
import Numeric.Natural
import System.IO

type FieldFormatter = FieldFormat -> ShowS

type ModifierParser = String -> FormatParse

data FormatAdjustment = LeftAdjust | ZeroPad

data FormatSign = SignPlus | SignSpace

data FieldFormat = FieldFormat
  { fmtWidth :: Maybe Int,
    fmtPrecision :: Maybe Int,
    fmtAdjust :: Maybe FormatAdjustment,
    fmtSign :: Maybe FormatSign,
    fmtAlternate :: Bool,
    fmtModifiers :: String,
    fmtChar :: Char
  }

data FormatParse = FormatParse {fpModifiers :: String, fpChar :: Char, fpRest :: String}

type UPrintf = (ModifierParser, FieldFormatter)

-- | Types that 'printf' can print.
class PrintfArg a where
  {-# MINIMAL formatArg #-}
  formatArg :: a -> FieldFormatter
  parseFormat :: a -> ModifierParser
  parseFormat _ (c : cs) = FormatParse "" c cs
  parseFormat _ "" = errorShortFormat

class IsChar c where
  toChar :: c -> Char
  fromChar :: Char -> c

instance IsChar Char where
  toChar c = c
  fromChar c = c

instance PrintfArg Char where
  formatArg = formatChar
  parseFormat _ cf = parseIntFormat (undefined :: Int) cf

instance (IsChar c) => PrintfArg [c] where formatArg = formatString

instance PrintfArg Int where formatArg = formatInt; parseFormat = parseIntFormat

instance PrintfArg Int8 where formatArg = formatInt; parseFormat = parseIntFormat

instance PrintfArg Int16 where formatArg = formatInt; parseFormat = parseIntFormat

instance PrintfArg Int32 where formatArg = formatInt; parseFormat = parseIntFormat

instance PrintfArg Int64 where formatArg = formatInt; parseFormat = parseIntFormat

instance PrintfArg Word where formatArg = formatInt; parseFormat = parseIntFormat

instance PrintfArg Word8 where formatArg = formatInt; parseFormat = parseIntFormat

instance PrintfArg Word16 where formatArg = formatInt; parseFormat = parseIntFormat

instance PrintfArg Word32 where formatArg = formatInt; parseFormat = parseIntFormat

instance PrintfArg Word64 where formatArg = formatInt; parseFormat = parseIntFormat

instance PrintfArg Integer where formatArg = formatInteger; parseFormat = parseIntFormat

instance PrintfArg Natural where formatArg = formatInteger . toInteger; parseFormat = parseIntFormat

instance PrintfArg Float where formatArg = formatRealFloat

instance PrintfArg Double where formatArg = formatRealFloat

-- | What 'printf' can be: a text, an action, or a function that takes more arguments.
class PrintfType t where spr :: String -> [UPrintf] -> t

instance (IsChar c) => PrintfType [c] where spr fmts args = map fromChar (uprintf fmts (reverse args))

instance (a ~ ()) => PrintfType (IO a) where spr fmts args = putStr (uprintf fmts (reverse args))

instance (PrintfArg a, PrintfType r) => PrintfType (a -> r) where spr fmts args = \a -> spr fmts ((parseFormat a, formatArg a) : args)

-- | What 'hPrintf' can be: an action, or a function that takes more arguments.
class HPrintfType t where hspr :: Handle -> String -> [UPrintf] -> t

instance (a ~ ()) => HPrintfType (IO a) where hspr h fmts args = hPutStr h (uprintf fmts (reverse args))

instance (PrintfArg a, HPrintfType r) => HPrintfType (a -> r) where hspr h fmts args = \a -> hspr h fmts ((parseFormat a, formatArg a) : args)

-- | Prints values in a format, or gives the text if a 'String' is expected. Numbers may need
-- a type.
--
-- * @%d@ whole number, @%x@ hexadecimal, @%o@ octal, @%b@ binary, @%c@ character
-- * @%s@ text, @%v@ whatever fits the argument
-- * @%f@ fraction, @%e@ with an exponent, @%g@ the shorter of both
-- * @%5d@ at least 5 wide, @%-5d@ on the left, @%05d@ with zeros, @%+d@ with a sign
-- * @%.2f@ two digits after the point, @%%@ a percent sign
--
-- >>> printf "%5d|%-5d|%05d\n" (42 :: Int) (42 :: Int) (42 :: Int)
--    42|42   |00042
-- >>> printf "%.2f" (3.14159 :: Double) :: String
-- "3.14"
printf :: (PrintfType r) => String -> r
printf fmts = spr fmts []

-- | Like 'printf', for a file or 'stderr'.
hPrintf :: (HPrintfType r) => Handle -> String -> r
hPrintf h fmts = hspr h fmts []

perror :: String -> a
perror s = errorWithoutStackTrace ("printf: " ++ s)

errorBadFormat :: Char -> a
errorBadFormat c = perror ("bad formatting char " ++ show c)

errorShortFormat, errorMissingArgument, errorBadArgument :: a
errorShortFormat = perror "formatting string ended prematurely"
errorMissingArgument = perror "argument list ended prematurely"
errorBadArgument = perror "bad argument"

-- The format string

uprintf :: String -> [UPrintf] -> String
uprintf "" [] = ""
uprintf "" _ = errorShortFormat
uprintf ('%' : '%' : cs) us = '%' : uprintf cs us
uprintf ('%' : _) [] = errorMissingArgument
uprintf ('%' : cs) us@(_ : _) = spec cs us
uprintf (c : cs) us = c : uprintf cs us

data Flags = Flags {left, zero, plus, space, alt :: Bool}

spec :: String -> [UPrintf] -> String
spec cs0 us0 =
  let (fl, cs1) = flags (Flags False False False False False) cs0
      (w0, cs2, us1) = number cs1 us0
      (prec, cs3, us2) = case cs2 of
        '.' : r -> let (p, r', u) = number r us1 in (Just (maybe 0 id p), r', u)
        _ -> (Nothing, cs2, us1)
      (fl', w) = case w0 of
        Just n | n < 0 -> (fl {left = True}, Just (negate n))
        n -> (fl, n)
   in case us2 of
        [] -> errorMissingArgument
        (parse, format) : us ->
          let FormatParse ms c rest = case cs3 of "" -> errorShortFormat; _ -> parse cs3
              adjust = if left fl' then Just LeftAdjust else if zero fl' then Just ZeroPad else Nothing
              sign = if plus fl' then Just SignPlus else if space fl' then Just SignSpace else Nothing
           in format (FieldFormat w prec adjust sign (alt fl') ms c) (uprintf rest us)

flags :: Flags -> String -> (Flags, String)
flags f ('-' : r) = flags f {left = True} r
flags f ('0' : r) = flags f {zero = True} r
flags f ('+' : r) = flags f {plus = True} r
flags f (' ' : r) = flags f {space = True} r
flags f ('#' : r) = flags f {alt = True} r
flags f r = (f, r)

number :: String -> [UPrintf] -> (Maybe Int, String, [UPrintf])
number ('*' : r) us = case us of
  (_, f) : us' -> (Just (read (f (vFmt 'd' (FieldFormat Nothing Nothing Nothing Nothing False "" 'd')) "")), r, us')
  _ -> errorMissingArgument
number r us = case span isDigit r of
  ("", _) -> (Nothing, r, us)
  (ds, r') -> (Just (read ds), r', us)

-- Formatting one argument

vFmt :: Char -> FieldFormat -> FieldFormat
vFmt c ufmt@(FieldFormat {fmtChar = 'v'}) = ufmt {fmtChar = c}
vFmt _ ufmt = ufmt

parseIntFormat :: a -> String -> FormatParse
parseIntFormat _ s = case dropWhile (`elem` "hlLqjzt") s of
  c : cs -> FormatParse (takeWhile (`elem` "hlLqjzt") s) c cs
  "" -> errorShortFormat

formatChar :: Char -> FieldFormatter
formatChar x ufmt = case fmtChar (vFmt 'c' ufmt) of
  'c' -> pad ufmt ("", trunc (fmtPrecision ufmt) [x])
  _ -> formatIntegral (Just 0) (toInteger (ord x)) (vFmt 'c' ufmt)
  where
    trunc p s = maybe s (`take` s) p

formatString :: (IsChar c) => [c] -> FieldFormatter
formatString x ufmt = case fmtChar (vFmt 's' ufmt) of
  's' -> pad ufmt ("", maybe id take (fmtPrecision ufmt) (map toChar x))
  c -> errorBadFormat c

formatInt :: (Integral a, Bounded a) => a -> FieldFormatter
formatInt x = formatIntegral (Just (toInteger (minBound `asTypeOf` x))) (toInteger x)

formatInteger :: Integer -> FieldFormatter
formatInteger = formatIntegral Nothing

formatIntegral :: Maybe Integer -> Integer -> FieldFormatter
formatIntegral m n ufmt0 = case fmtChar ufmt of
  'd' -> pad ufmt signed
  'i' -> pad ufmt signed
  'u' -> pad ufmt ("", digits (show wrapped))
  'x' -> pad ufmt (prefix "0x", digits (showHex wrapped ""))
  'X' -> pad ufmt (prefix "0X", digits (map toUpper (showHex wrapped "")))
  'b' -> pad ufmt (prefix "0b", digits (showBin wrapped ""))
  'o' -> pad ufmt (prefix "0", digits (showOct wrapped ""))
  'c'
    | n >= 0 && n <= 0x10ffff && null (maybe "" show (fmtPrecision ufmt)) && null (fmtModifiers ufmt) -> pad ufmt ("", [chr (fromInteger n)])
    | otherwise -> perror "illegal char conversion"
  c -> errorBadFormat c
  where
    ufmt = vFmt 'd' (case ufmt0 of FieldFormat {fmtPrecision = Just _, fmtAdjust = Just ZeroPad} -> ufmt0 {fmtAdjust = Nothing}; _ -> ufmt0)
    signed = (if n < 0 then "-" else signOf ufmt, digits (show (abs n)))
    digits s = maybe s (\p -> replicate (p - length s) '0' ++ s) (fmtPrecision ufmt)
    prefix p = if fmtAlternate ufmt && n /= 0 then p else ""
    wrapped
      | n >= 0 = n
      | Just k <- m = n - 2 * k
      | otherwise = perror "bad formatting char for negative Integer"

signOf :: FieldFormat -> String
signOf f = case fmtSign f of
  Just SignPlus -> "+"
  Just SignSpace -> " "
  Nothing -> ""

formatRealFloat :: (RealFloat a) => a -> FieldFormatter
formatRealFloat x ufmt0 = case c of
  _ | c `elem` "eEfFgG" -> case real of
    '-' : r -> pad ufmt ("-", r)
    r -> pad ufmt (signOf ufmt, r)
  _ -> errorBadFormat c
  where
    ufmt = vFmt 'g' ufmt0
    c = fmtChar ufmt
    prec = fmtPrecision ufmt
    alternate = fmtAlternate ufmt
    real =
      (if isUpper c then map toUpper else id)
        ( case toLower c of
            'e' -> showEFloat prec x ""
            'f' -> (if alternate then showFFloatAlt else showFFloat) prec x ""
            _ -> (if alternate then showGFloatAlt else showGFloat) prec x ""
        )

-- | Sign or prefix, and the rest.
pad :: FieldFormat -> (String, String) -> ShowS
pad f (pre, s) = case fmtAdjust f of
  Just LeftAdjust -> showString pre . showString s . fill ' '
  Just ZeroPad -> showString pre . fill '0' . showString s
  Nothing -> fill ' ' . showString pre . showString s
  where
    fill c = showString (replicate (maybe 0 id (fmtWidth f) - length pre - length s) c)
