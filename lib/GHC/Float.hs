{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | What 'Float' and 'Double' are made of, and their operations by name.
module GHC.Float (Float (..), Double (..), Float#, Double#, Floating (..), RealFloat (..), FFFormat (..), showFloat, showSignedFloat, floatToDigits, formatRealFloat, formatRealFloatAlt, fromRat, fromRat', roundTo, clamp, log1mexpOrd, expt, minExpt, maxExpt, maxExpt10, expts, expts10, integerToBinaryFloat', integerToDouble#, integerToFloat#, naturalToDouble#, naturalToFloat#, int2Double, int2Float, word2Double, word2Float, double2Int, float2Int, double2Float, float2Double, castWord32ToFloat, castFloatToWord32, castWord64ToDouble, castDoubleToWord64, castWord32ToFloat#, castFloatToWord32#, castWord64ToDouble#, castDoubleToWord64#, stgDoubleToWord64, stgFloatToWord32, stgWord32ToFloat, stgWord64ToDouble, expFloat, logFloat, sqrtFloat, sinFloat, cosFloat, tanFloat, asinFloat, acosFloat, atanFloat, sinhFloat, coshFloat, tanhFloat, asinhFloat, acoshFloat, atanhFloat, expm1Float, log1pFloat, negateFloat, fabsFloat, plusFloat, minusFloat, timesFloat, divideFloat, powerFloat, eqFloat, gtFloat, geFloat, ltFloat, leFloat, ceilingFloat, floorFloat, roundFloat, truncateFloat, properFractionFloat, isFloatNaN, isFloatInfinite, isFloatDenormalized, isFloatNegativeZero, isFloatFinite, rationalToFloat, expDouble, logDouble, sqrtDouble, sinDouble, cosDouble, tanDouble, asinDouble, acosDouble, atanDouble, sinhDouble, coshDouble, tanhDouble, asinhDouble, acoshDouble, atanhDouble, expm1Double, log1pDouble, negateDouble, fabsDouble, plusDouble, minusDouble, timesDouble, divideDouble, powerDouble, eqDouble, gtDouble, geDouble, ltDouble, leDouble, ceilingDouble, floorDouble, roundDouble, truncateDouble, properFractionDouble, isDoubleNaN, isDoubleInfinite, isDoubleDenormalized, isDoubleNegativeZero, isDoubleFinite, rationalToDouble) where

import GHC.Arr (Array, listArray)
import GHC.Num.Natural (Natural)
import GHC.Prim
  ( Word32#,
    Word64#,
    castDoubleToWord64#,
    castFloatToWord32#,
    castWord32ToFloat#,
    castWord64ToDouble#,
  )
import GHC.Word (Word32 (..), Word64 (..))
import Numeric (floatToDigits, fromRat, showEFloat, showFFloat, showFFloatAlt, showFloat, showGFloat, showGFloatAlt)
import Shsc.Base hiding (formatRealFloat, rationalToDouble, rationalToFloat, roundTo, showSignedFloat)

-- | The value whose bits these are.
castWord32ToFloat :: Word32 -> Float
castWord32ToFloat (W32# w) = F# (castWord32ToFloat# w)

castWord64ToDouble :: Word64 -> Double
castWord64ToDouble (W64# w) = D# (castWord64ToDouble# w)

-- | The bits of a value.
castFloatToWord32 :: Float -> Word32
castFloatToWord32 (F# x) = W32# (castFloatToWord32# x)

castDoubleToWord64 :: Double -> Word64
castDoubleToWord64 (D# x) = W64# (castDoubleToWord64# x)

stgDoubleToWord64 :: Double# -> Word64#
stgDoubleToWord64 = castDoubleToWord64#

stgFloatToWord32 :: Float# -> Word32#
stgFloatToWord32 = castFloatToWord32#

stgWord32ToFloat :: Word32# -> Float#
stgWord32ToFloat = castWord32ToFloat#

stgWord64ToDouble :: Word64# -> Double#
stgWord64ToDouble = castWord64ToDouble#

int2Float :: Int -> Float
int2Float = fromIntegral

float2Int :: Float -> Int
float2Int = truncate

word2Double :: Word -> Double
word2Double = fromIntegral

word2Float :: Word -> Float
word2Float = fromIntegral

integerToDouble# :: Integer -> Double#
integerToDouble# n = case fromInteger n of D# x -> x

integerToFloat# :: Integer -> Float#
integerToFloat# n = case fromInteger n of F# x -> x

naturalToDouble# :: Natural -> Double#
naturalToDouble# n = integerToDouble# (toInteger n)

naturalToFloat# :: Natural -> Float#
naturalToFloat# n = integerToFloat# (toInteger n)

integerToBinaryFloat' :: (RealFloat a) => Integer -> a
integerToBinaryFloat' = fromInteger

fromRat' :: (RealFloat a) => Rational -> a
fromRat' = fromRational

-- | Shows a value that may be negative, with a function for the others.
showSignedFloat :: (RealFloat a) => (a -> ShowS) -> Int -> a -> ShowS
showSignedFloat showPos p x
  | x < 0 || isNegativeZero x = showParen (p > 6) (showChar '-' . showPos (negate x))
  | otherwise = showPos x

formatRealFloat :: (RealFloat a) => FFFormat -> Maybe Int -> a -> String
formatRealFloat f d = formatRealFloatAlt f d False

-- | The flag asks for a point even without digits after it.
formatRealFloatAlt :: (RealFloat a) => FFFormat -> Maybe Int -> Bool -> a -> String
formatRealFloatAlt f d alt x = case f of
  FFExponent -> showEFloat d x ""
  FFFixed -> (if alt then showFFloatAlt else showFFloat) d x ""
  FFGeneric -> (if isNothing' d && not alt then showFloat else if x /= 0 && (abs x < 0.1 || abs x >= 10000000) then showEFloat d else if alt then showFFloatAlt d else showFFloat d) x ""
  where
    isNothing' Nothing = True
    isNothing' _ = False

-- | Rounds digits of a base to so many. The first result is 1 when there is one more digit in front.
roundTo :: Int -> Int -> [Int] -> (Int, [Int])
roundTo base d is = case go d True is of
  (1, xs) -> (1, 1 : xs)
  r -> r
  where
    half = base `quot` 2
    go n _ [] = (0, replicate n 0)
    go 0 e (x : xs)
      | x == half && e && all (== 0) xs = (0, [])
      | otherwise = (if x >= half then 1 else 0, [])
    go n _ (x : xs) =
      let (c, rest) = go (n - 1) (even x) xs
          y = c + x
       in if y == base then (1, 0 : rest) else (0, y : rest)

-- | The nearest number from minus the bound up to the bound.
clamp :: Int -> Int -> Int
clamp bound k = max (negate bound) (min bound k)

log1mexpOrd :: (Ord a, Floating a) => a -> a
log1mexpOrd a = if a > negate (log 2) then log (negate (expm1 a)) else log1p (negate (exp a))

-- | A power.
expt :: Integer -> Int -> Integer
expt b n = b ^ n

minExpt, maxExpt, maxExpt10 :: Int
minExpt = 0
maxExpt = 1100
maxExpt10 = 324

-- | Powers of 2 and of 10.
expts, expts10 :: Array Int Integer
expts = listArray (minExpt, maxExpt) (iterate (* 2) 1)
expts10 = listArray (minExpt, maxExpt10) (iterate (* 10) 1)

expFloat, logFloat, sqrtFloat, sinFloat, cosFloat, tanFloat, asinFloat, acosFloat, atanFloat, sinhFloat, coshFloat, tanhFloat, asinhFloat, acoshFloat, atanhFloat, expm1Float, log1pFloat, negateFloat, fabsFloat :: Float -> Float
expFloat = exp
logFloat = log
sqrtFloat = sqrt
sinFloat = sin
cosFloat = cos
tanFloat = tan
asinFloat = asin
acosFloat = acos
atanFloat = atan
sinhFloat = sinh
coshFloat = cosh
tanhFloat = tanh
asinhFloat = asinh
acoshFloat = acosh
atanhFloat = atanh
expm1Float = expm1
log1pFloat = log1p
negateFloat = negate
fabsFloat = abs

plusFloat, minusFloat, timesFloat, divideFloat, powerFloat :: Float -> Float -> Float
plusFloat = (+)
minusFloat = (-)
timesFloat = (*)
divideFloat = (/)
powerFloat = (**)

eqFloat, gtFloat, geFloat, ltFloat, leFloat :: Float -> Float -> Bool
eqFloat = (==)
gtFloat = (>)
geFloat = (>=)
ltFloat = (<)
leFloat = (<=)

ceilingFloat, floorFloat, roundFloat, truncateFloat :: (Integral b) => Float -> b
ceilingFloat = ceiling
floorFloat = floor
roundFloat = round
truncateFloat = truncate

properFractionFloat :: (Integral b) => Float -> (b, Float)
properFractionFloat = properFraction

-- These give 1 for true and 0 for false.
isFloatNaN, isFloatInfinite, isFloatDenormalized, isFloatNegativeZero, isFloatFinite :: Float -> Int
isFloatNaN = fromEnum . isNaN
isFloatInfinite = fromEnum . isInfinite
isFloatDenormalized = fromEnum . isDenormalized
isFloatNegativeZero = fromEnum . isNegativeZero
isFloatFinite = fromEnum . (\x -> not (isNaN x || isInfinite x))

-- | Numerator and denominator.
rationalToFloat :: Integer -> Integer -> Float
rationalToFloat n d = fromRational (n % d)

expDouble, logDouble, sqrtDouble, sinDouble, cosDouble, tanDouble, asinDouble, acosDouble, atanDouble, sinhDouble, coshDouble, tanhDouble, asinhDouble, acoshDouble, atanhDouble, expm1Double, log1pDouble, negateDouble, fabsDouble :: Double -> Double
expDouble = exp
logDouble = log
sqrtDouble = sqrt
sinDouble = sin
cosDouble = cos
tanDouble = tan
asinDouble = asin
acosDouble = acos
atanDouble = atan
sinhDouble = sinh
coshDouble = cosh
tanhDouble = tanh
asinhDouble = asinh
acoshDouble = acosh
atanhDouble = atanh
expm1Double = expm1
log1pDouble = log1p
negateDouble = negate
fabsDouble = abs

plusDouble, minusDouble, timesDouble, divideDouble, powerDouble :: Double -> Double -> Double
plusDouble = (+)
minusDouble = (-)
timesDouble = (*)
divideDouble = (/)
powerDouble = (**)

eqDouble, gtDouble, geDouble, ltDouble, leDouble :: Double -> Double -> Bool
eqDouble = (==)
gtDouble = (>)
geDouble = (>=)
ltDouble = (<)
leDouble = (<=)

ceilingDouble, floorDouble, roundDouble, truncateDouble :: (Integral b) => Double -> b
ceilingDouble = ceiling
floorDouble = floor
roundDouble = round
truncateDouble = truncate

properFractionDouble :: (Integral b) => Double -> (b, Double)
properFractionDouble = properFraction

-- These give 1 for true and 0 for false.
isDoubleNaN, isDoubleInfinite, isDoubleDenormalized, isDoubleNegativeZero, isDoubleFinite :: Double -> Int
isDoubleNaN = fromEnum . isNaN
isDoubleInfinite = fromEnum . isInfinite
isDoubleDenormalized = fromEnum . isDenormalized
isDoubleNegativeZero = fromEnum . isNegativeZero
isDoubleFinite = fromEnum . (\x -> not (isNaN x || isInfinite x))

-- | Numerator and denominator.
rationalToDouble :: Integer -> Integer -> Double
rationalToDouble n d = fromRational (n % d)
