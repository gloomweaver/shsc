{-# LANGUAGE MagicHash #-}

-- | Integers that are never negative.
module Numeric.Natural.Type (Natural (..), minusNaturalMaybe) where

import Control.Exception (ArithException (..), throw)
import Data.Bits
import Data.Ix
import Shsc.Base (Natural (..))

natural :: Integer -> Natural
natural n = if n < 0 then throw Underflow else Natural n

minusNaturalMaybe :: Natural -> Natural -> Maybe Natural
minusNaturalMaybe (Natural a) (Natural b) = if a < b then Nothing else Just (Natural (a - b))

instance Show Natural where showsPrec d (Natural n) = showsPrec d n

instance Read Natural where readsPrec d s = [(Natural n, r) | (n, r) <- readsPrec d s, n >= 0]

instance Num Natural where
  Natural a + Natural b = Natural (a + b)
  Natural a - Natural b = natural (a - b)
  Natural a * Natural b = Natural (a * b)
  negate (Natural n) = natural (negate n)
  abs n = n
  signum (Natural n) = Natural (signum n)
  fromInteger = natural

instance Real Natural where toRational (Natural n) = toRational n

instance Integral Natural where
  toInteger (Natural n) = n
  quotRem (Natural a) (Natural b) = case quotRem a b of (q, r) -> (Natural q, Natural r)
  divMod = quotRem
  quot (Natural a) (Natural b) = Natural (quot a b)
  rem (Natural a) (Natural b) = Natural (rem a b)
  gcd# (Natural a) (Natural b) = Natural (gcd# a b)
  div = quot
  mod = rem

instance Enum Natural where
  succ (Natural n) = Natural (n + 1)
  pred (Natural 0) = errorWithoutStackTrace "Enum.pred{Natural}: tried to take `pred' of 0"
  pred (Natural n) = Natural (n - 1)
  toEnum n = natural (toInteger n)
  fromEnum (Natural n) = fromEnum n
  enumFrom (Natural n) = map Natural [n ..]
  enumFromTo (Natural a) (Natural b) = map Natural [a .. b]
  enumFromThen (Natural a) (Natural b) = map Natural (if b >= a then [a, b ..] else [a, b .. 0])
  enumFromThenTo (Natural a) (Natural b) (Natural c) = map Natural [a, b .. c]

instance Bits Natural where
  Natural a .&. Natural b = Natural (a .&. b)
  Natural a .|. Natural b = Natural (a .|. b)
  xor (Natural a) (Natural b) = Natural (xor a b)
  complement _ = errorWithoutStackTrace "Bits.complement: Natural complement undefined"
  zeroBits = Natural 0
  bit i = Natural (bit i)
  testBit (Natural n) i = testBit n i
  clearBit x i = x `xor` (bit i .&. x)
  bitSizeMaybe _ = Nothing
  bitSize _ = errorWithoutStackTrace "Data.Bits.bitSize(Natural)"
  isSigned _ = False
  shiftL (Natural n) i = Natural (shiftL n i)
  shiftR (Natural n) i = Natural (shiftR n i)
  shift (Natural n) i = Natural (shift n i)
  rotate (Natural n) i = Natural (shift n i)
  popCount (Natural n) = popCount n
