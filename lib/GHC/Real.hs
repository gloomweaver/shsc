{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}

module GHC.Real
  ( Ratio (..),
    Rational,
    Real (..),
    Integral (..),
    Fractional (..),
    RealFrac (..),
    ratioPrec,
    ratioPrec1,
    infinity,
    notANumber,
    (%),
    numerator,
    denominator,
    reduce,
    fromIntegral,
    realToFrac,
    showSigned,
    even,
    odd,
    (^),
    (^^),
    (^%^),
    (^^%^^),
    powImpl,
    powImplAcc,
    gcd,
    lcm,
    divZeroError,
    ratioZeroDenominatorError,
    overflowError,
    underflowError,
    numericEnumFrom,
    numericEnumFromThen,
    numericEnumFromTo,
    numericEnumFromThenTo,
    integralEnumFrom,
    integralEnumFromThen,
    integralEnumFromTo,
    integralEnumFromThenTo,
    FractionalExponentBase (..),
    mkRationalBase2,
    mkRationalBase10,
    mkRationalWithExponentBase,
  )
where

import Numeric (showSigned)
import Shsc.Base

infixr 8 ^%^, ^^%^^

ratioPrec, ratioPrec1 :: Int
ratioPrec = 7
ratioPrec1 = 8

infinity, notANumber :: Rational
infinity = 1 :% 0
notANumber = 0 :% 0

ratioZeroDenominatorError, underflowError :: a
ratioZeroDenominatorError = throw RatioZeroDenominator
underflowError = throw Underflow

(^%^), (^^%^^) :: (Integral a) => Rational -> a -> Rational
(n :% d) ^%^ e = (n ^ e) :% (d ^ e)
(n :% d) ^^%^^ e
  | e > 0 = (n ^ e) :% (d ^ e)
  | e == 0 = 1 :% 1
  | n > 0 = (d ^ negate e) :% (n ^ negate e)
  | n == 0 = ratioZeroDenominatorError
  | otherwise = let nn = d ^ negate e; dd = negate n ^ negate e in if even e then nn :% dd else negate nn :% dd

powImpl :: (Num a, Integral b) => a -> b -> a
powImpl f n
  | even n = powImpl (f * f) (n `quot` 2)
  | n == 1 = f
  | otherwise = powImplAcc (f * f) (n `quot` 2) f

powImplAcc :: (Num a, Integral b) => a -> b -> a -> a
powImplAcc f n z
  | even n = powImplAcc (f * f) (n `quot` 2) z
  | n == 1 = f * z
  | otherwise = powImplAcc (f * f) (n `quot` 2) (f * z)

integralEnumFrom :: (Integral a, Bounded a) => a -> [a]
integralEnumFrom n = map fromInteger [toInteger n .. toInteger (maxBound `asTypeOf` n)]

integralEnumFromThen :: (Integral a, Bounded a) => a -> a -> [a]
integralEnumFromThen a b
  | b >= a = map fromInteger [toInteger a, toInteger b .. toInteger (maxBound `asTypeOf` a)]
  | otherwise = map fromInteger [toInteger a, toInteger b .. toInteger (minBound `asTypeOf` a)]

integralEnumFromTo :: (Integral a) => a -> a -> [a]
integralEnumFromTo a b = map fromInteger [toInteger a .. toInteger b]

integralEnumFromThenTo :: (Integral a) => a -> a -> a -> [a]
integralEnumFromThenTo a b c = map fromInteger [toInteger a, toInteger b .. toInteger c]

data FractionalExponentBase = Base2 | Base10 deriving (Show)

mkRationalBase2, mkRationalBase10 :: Rational -> Integer -> Rational
mkRationalBase2 r e = mkRationalWithExponentBase r e Base2
mkRationalBase10 r e = mkRationalWithExponentBase r e Base10

mkRationalWithExponentBase :: Rational -> Integer -> FractionalExponentBase -> Rational
mkRationalWithExponentBase r e base = r * (case base of Base2 -> 2; Base10 -> 10) ^^ e
