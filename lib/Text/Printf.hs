module Text.Printf (printf, hPrintf, PrintfType, PrintfArg (..), HPrintfType, IsChar (..), UArg) where

import Data.Char
import Data.Int
import Data.Word
import Numeric
import System.IO

data UArg = UChar Char | UString String | UInteger Integer Integer | UDouble Double

class PrintfArg a where toUArg :: a -> UArg

class IsChar c where toChar :: c -> Char; fromChar :: Char -> c

instance IsChar Char where toChar c = c; fromChar c = c

instance PrintfArg Char where toUArg = UChar

instance (IsChar c) => PrintfArg [c] where toUArg = UString . map toChar

instance PrintfArg Int where toUArg = bounded

instance PrintfArg Word where toUArg = bounded

instance PrintfArg Int8 where toUArg = bounded

instance PrintfArg Int16 where toUArg = bounded

instance PrintfArg Int32 where toUArg = bounded

instance PrintfArg Int64 where toUArg = bounded

instance PrintfArg Word8 where toUArg = bounded

instance PrintfArg Word16 where toUArg = bounded

instance PrintfArg Word32 where toUArg = bounded

instance PrintfArg Word64 where toUArg = bounded

instance PrintfArg Integer where toUArg = UInteger 0

instance PrintfArg Double where toUArg = UDouble

instance PrintfArg Float where toUArg = UDouble . realToFrac

bounded :: (Integral a, Bounded a) => a -> UArg
bounded x = UInteger (toInteger (minBound `asTypeOf` x)) (toInteger x)

class PrintfType t where spr :: String -> [UArg] -> t

instance (IsChar c) => PrintfType [c] where spr fmts args = map fromChar (uprintf fmts (reverse args))

instance (a ~ ()) => PrintfType (IO a) where spr fmts args = putStr (uprintf fmts (reverse args))

instance (PrintfArg a, PrintfType r) => PrintfType (a -> r) where spr fmts args = \a -> spr fmts (toUArg a : args)

class HPrintfType t where hspr :: Handle -> String -> [UArg] -> t

instance (a ~ ()) => HPrintfType (IO a) where hspr h fmts args = hPutStr h (uprintf fmts (reverse args))

instance (PrintfArg a, HPrintfType r) => HPrintfType (a -> r) where hspr h fmts args = \a -> hspr h fmts (toUArg a : args)

printf :: (PrintfType r) => String -> r
printf fmts = spr fmts []

hPrintf :: (HPrintfType r) => Handle -> String -> r
hPrintf h fmts = hspr h fmts []

perror :: String -> a
perror s = errorWithoutStackTrace ("printf: " ++ s)

argerr :: a
argerr = perror "argument list ended prematurely"

data Flags = Flags {left, zero, plus, space, alt :: Bool}

uprintf :: String -> [UArg] -> String
uprintf "" [] = ""
uprintf "" _ = perror "formatting string ended prematurely"
uprintf ('%' : '%' : cs) us = '%' : uprintf cs us
uprintf ('%' : cs) us = spec cs us
uprintf (c : cs) us = c : uprintf cs us

spec :: String -> [UArg] -> String
spec cs0 us0 =
  let (fl, cs1) = flags (Flags False False False False False) cs0
      (w0, cs2, us1) = number cs1 us0
      (prec, cs3, us2) = case cs2 of
        '.' : r -> let (p, r', u) = number r us1 in (Just (maybe 0 id p), r', u)
        _ -> (Nothing, cs2, us1)
      (fl', w) = case w0 of
        Just n | n < 0 -> (fl {left = True}, negate n)
        Just n -> (fl, n)
        Nothing -> (fl, 0)
      cs4 = dropWhile (`elem` "hlLqjzt") cs3
   in case (cs4, us2) of
        ([], _) -> argerr
        (_, []) -> argerr
        (c : rest, u : us) -> pad fl' w (one fl' prec c u) ++ uprintf rest us

flags :: Flags -> String -> (Flags, String)
flags f ('-' : r) = flags f {left = True} r
flags f ('0' : r) = flags f {zero = True} r
flags f ('+' : r) = flags f {plus = True} r
flags f (' ' : r) = flags f {space = True} r
flags f ('#' : r) = flags f {alt = True} r
flags f r = (f, r)

number :: String -> [UArg] -> (Maybe Int, String, [UArg])
number ('*' : r) us = case us of
  UInteger _ n : us' -> (Just (fromInteger n), r, us')
  _ -> argerr
number r us = case span isDigit r of
  ("", _) -> (Nothing, r, us)
  (ds, r') -> (Just (read ds), r', us)

-- | Sign or prefix, and the rest.
pad :: Flags -> Int -> (String, String) -> String
pad f w (pre, s)
  | left f = pre ++ s ++ replicate n ' '
  | zero f = pre ++ replicate n '0' ++ s
  | otherwise = replicate n ' ' ++ pre ++ s
  where
    n = w - length pre - length s

one :: Flags -> Maybe Int -> Char -> UArg -> (String, String)
one f prec c u = case (c, u) of
  ('v', UChar _) -> one f prec 'c' u
  ('v', UString _) -> one f prec 's' u
  ('v', UInteger _ _) -> one f prec 'd' u
  ('v', UDouble _) -> one f prec 'g' u
  ('c', UChar x) -> ("", [x])
  ('s', UString s) -> ("", maybe s (`take` s) prec)
  (_, UChar x) | c `elem` "dioxXbu" -> one f prec c (UInteger 0 (toInteger (ord x)))
  (_, UInteger _ n) | c `elem` "di" -> signed (n < 0) (digits (show (abs n)))
  ('u', UInteger m n) -> ("", digits (show (wrap m n)))
  ('x', UInteger m n) -> (prefix n "0x", digits (showHex (wrap m n) ""))
  ('X', UInteger m n) -> (prefix n "0X", digits (map toUpper (showHex (wrap m n) "")))
  ('o', UInteger m n) -> (prefix n "0", digits (showOct (wrap m n) ""))
  ('b', UInteger m n) -> (prefix n "0b", digits (showBin (wrap m n) ""))
  ('c', UInteger _ n) -> ("", [chr (fromInteger n)])
  (_, UDouble d)
    | c `elem` "eEfFgG" ->
        let s = real c prec d
         in case s of
              '-' : r -> ("-", r)
              _ -> signed False s
  _ -> perror ("bad formatting char " ++ show c)
  where
    signed neg s = (if neg then "-" else if plus f then "+" else if space f then " " else "", s)
    digits s = maybe s (\p -> replicate (p - length s) '0' ++ s) prec
    prefix n p = if alt f && n /= 0 then p else ""
    wrap m n
      | n >= 0 = n
      | m == 0 = perror "bad formatting char for negative Integer"
      | otherwise = n - 2 * m

real :: Char -> Maybe Int -> Double -> String
real c prec d = case c of
  'e' -> showEFloat prec d ""
  'E' -> map toUpper (showEFloat prec d "")
  'f' -> showFFloat prec d ""
  'F' -> map toUpper (showFFloat prec d "")
  'g' -> general
  _ -> map toUpper general
  where
    general
      | d /= 0 && (abs d < 0.1 || abs d >= 10000000) = showEFloat prec d ""
      | otherwise = showFFloat prec d ""
