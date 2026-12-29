{-# LANGUAGE NoImplicitPrelude #-}

-- | Reading and writing numbers in other forms than 'show' and 'read'.
module Numeric
  ( showSigned,
    showIntAtBase,
    showInt,
    showBin,
    showHex,
    showOct,
    showEFloat,
    showFFloat,
    showGFloat,
    showGFloatAlt,
    showHFloat,
    Floating (..),
    showFFloatAlt,
    showFloat,
    floatToDigits,
    readSigned,
    readInt,
    readBin,
    readDec,
    readOct,
    readHex,
    readFloat,
    lexDigits,
    fromRat,
  )
where

import Shsc.Base

showSigned :: (Real a) => (a -> ShowS) -> Int -> a -> ShowS
showSigned showPos p x
  | x < 0 = showParen (p > 6) (showChar '-' . showPos (negate x))
  | otherwise = showPos x

-- | Shows a number that is not negative.
showInt :: (Integral a) => a -> ShowS
showInt n r
  | n < 0 = errorWithoutStackTrace "Numeric.showInt: can't show negative numbers"
  | otherwise = shows (toInteger n) r

-- | Shows a number in any base, with a function for the digits.
--
-- >>> showIntAtBase 3 intToDigit 14 ""
-- "112"
showIntAtBase :: (Integral a) => a -> (Int -> Char) -> a -> ShowS
showIntAtBase base toChr n0 r0
  | base <= 1 = errorWithoutStackTrace "Numeric.showIntAtBase: applied to unsupported base"
  | n0 < 0 = errorWithoutStackTrace "Numeric.showIntAtBase: applied to negative number"
  | otherwise = showIt (quotRem n0 base) r0
  where
    showIt (n, d) r = let c = toChr (fromIntegral d); r' = c : r in c `seq` (if n == 0 then r' else showIt (quotRem n base) r')

-- | Shows a number as binary, without a prefix. It must not be negative.
--
-- >>> showBin 5 ""
-- "101"
showBin :: (Integral a) => a -> ShowS
-- | Shows a number as hexadecimal, without a prefix. It must not be negative.
--
-- >>> showHex 255 ""
-- "ff"
showHex :: (Integral a) => a -> ShowS
showHex = showIntAtBase 16 intToDigit

-- | Shows a number as octal, without a prefix. It must not be negative.
showOct :: (Integral a) => a -> ShowS
showOct = showIntAtBase 8 intToDigit

showBin = showIntAtBase 2 intToDigit

-- The digits come from the value as a Double or a Float.
digitsFor :: (RealFloat a) => FFFormat -> Maybe Int -> a -> String
digitsFor fmt d x = if floatDigits x == 24 then formatRealFloat fmt d (narrow x) else formatRealFloat fmt d (wide x)
  where
    narrow :: (RealFloat a) => a -> Float
    narrow v = conv v
    wide :: (RealFloat a) => a -> Double
    wide v = conv v
    conv :: (RealFloat a, RealFloat b) => a -> b
    conv v
      | isNaN v = 0 / 0
      | isInfinite v = if v < 0 then -1 / 0 else 1 / 0
      | isNegativeZero v = -0.0
      | otherwise = case decodeFloat v of (m, n) -> encodeFloat m n

showFFloatAlt :: (RealFloat a) => Maybe Int -> a -> ShowS
-- | Shows a fraction with an exponent, and with this many digits after the point.
--
-- >>> showEFloat (Just 2) 1234.5 ""
-- "1.23e3"
showEFloat :: (RealFloat a) => Maybe Int -> a -> ShowS
showEFloat d x = showString (digitsFor FFExponent d x)

-- | Shows a fraction without an exponent, and with this many digits after the point.
--
-- >>> showFFloat (Just 2) 3.14159 ""
-- "3.14"
showFFloat :: (RealFloat a) => Maybe Int -> a -> ShowS
showFFloat d x = showString (digitsFor FFFixed d x)

-- | Like 'showFFloat' for numbers from 0.1 to 10,000,000, otherwise like 'showEFloat'.
showGFloat :: (RealFloat a) => Maybe Int -> a -> ShowS
showGFloat d x
  | x /= 0 && (abs x < 0.1 || abs x >= 10000000) = showEFloat d x
  | otherwise = showFFloat d x

showFFloatAlt d x = let s = digitsFor FFFixed d x in showString (if '.' `elem` s then s else s ++ ".")

-- | Shows a fraction as 'show' does.
showFloat :: (RealFloat a) => a -> ShowS
showFloat x = showString (digitsFor FFGeneric Nothing x)

-- | The digits of a fraction in a base, and where the point is.
floatToDigits :: (RealFloat a) => Integer -> a -> ([Int], Int)
floatToDigits _ 0 = ([0], 0)
floatToDigits 10 x = case decodeFloat x of
  (m, n)
    | floatDigits x == 24 -> shortestDigits (encodeFloat m n :: Float)
    | otherwise -> shortestDigits (encodeFloat m n :: Double)
floatToDigits base x = gen (toRational x)
  where
    gen r = let e = expo r 0 in (digits (r / (toRational base ^^ e)), e)
    expo r e
      | r >= 1 = expo (r / toRational base) (e + 1)
      | r * toRational base < 1 = expo (r * toRational base) (e - 1)
      | otherwise = e
    digits r
      | r == 0 = []
      | otherwise = let v = r * toRational base; d = truncate v in d : digits (v - toRational d)

fromRat :: (RealFloat a) => Rational -> a
fromRat = fromRational

-- | Reads a number in any base, with functions for what is a digit and what it is worth.
readInt :: (Num a) => a -> (Char -> Bool) -> (Char -> Int) -> ReadS a
readInt base isDig valDigit r = case span isDig r of
  ([], _) -> []
  (ds, t) -> [(foldl (\n d -> n * base + fromIntegral (valDigit d)) 0 ds, t)]

-- | Reads a binary number without a prefix.
readBin :: (Eq a, Num a) => ReadS a
readBin = readInt 2 (`elem` "01") digitToInt

-- | Reads a decimal number.
readDec :: (Eq a, Num a) => ReadS a
readDec = readInt 10 isDigit digitToInt

-- | Reads an octal number without a prefix.
readOct :: (Eq a, Num a) => ReadS a
readOct = readInt 8 isOctDigit digitToInt

-- | Reads a hexadecimal number without a prefix.
--
-- >>> readHex "ff" :: [(Int, String)]
-- [(255,"")]
readHex :: (Eq a, Num a) => ReadS a
readHex = readInt 16 isHexDigit digitToInt

-- | Reads a number that may have a minus in front.
readSigned :: (Real a) => ReadS a -> ReadS a
readSigned readPos = readParen False read'
  where
    read' r = read'' r ++ [(negate x, t) | ("-", s) <- lex r, (x, t) <- read'' s]
    read'' r = [(n, s) | (str, s) <- lex r, (n, "") <- readPos str]

-- | Reads a fraction.
readFloat :: (RealFrac a) => ReadS a
readFloat r =
  [(fromRational ((n % 1) * 10 ^^ (k - d)), t) | (n, d, s) <- readFix r, (k, t) <- readExp s]
    ++ [(0 / 0, t) | ("NaN", t) <- lex r]
    ++ [(1 / 0, t) | ("Infinity", t) <- lex r]
  where
    readFix s = [(readBase 10 (ds ++ ds'), length ds', t) | (ds, d) <- lexDigits s, (ds', t) <- lexFrac d]
    lexFrac ('.' : ds) | (c : _) <- ds, isDigit c = lexDigits ds
    lexFrac s = [("", s)]
    readExp (e : s) | e `elem` "eE", k@(_ : _) <- readExp' s = k
    readExp s = [(0, s)]
    readExp' ('-' : s) = [(negate k, t) | (k, t) <- readDec s]
    readExp' ('+' : s) = readDec s
    readExp' s = readDec s

lexDigits :: ReadS String
lexDigits s = case span isDigit s of
  ([], _) -> []
  p -> [p]

showGFloatAlt :: (RealFloat a) => Maybe Int -> a -> ShowS
showGFloatAlt d x
  | x /= 0 && (abs x < 0.1 || abs x >= 10000000) = let s = digitsFor FFExponent d x in showString (point s)
  | otherwise = showFFloatAlt d x
  where
    point s = case break (== 'e') s of
      (m, e) -> (if '.' `elem` m then m else m ++ ".") ++ e

-- | Shows a fraction as hexadecimal, which is exact.
showHFloat :: (RealFloat a) => a -> ShowS
showHFloat = showString . fmt
  where
    fmt x
      | isNaN x = "NaN"
      | isInfinite x = (if x < 0 then "-" else "") ++ "Infinity"
      | x < 0 || isNegativeZero x = '-' : cvt (negate x)
      | otherwise = cvt x
    cvt x
      | x == 0 = "0x0p+0"
      | otherwise = case floatToDigits 2 x of
          (d : ds, e) -> "0x" ++ show d ++ frac ds ++ "p" ++ show (e - 1)
          _ -> errorWithoutStackTrace "Impossible happened: showHFloat"
    frac digits
      | all (== 0) digits = ""
      | otherwise = "." ++ mk digits
    mk [] = ""
    mk (a : b : c : d : r) = showHex (8 * a + 4 * b + 2 * c + d) (mk r)
    mk r = mk (take 4 (r ++ repeat 0))
