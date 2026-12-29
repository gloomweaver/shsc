{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE ViewPatterns #-}

-- | The older names.
module GHC.Natural (Natural (NatS#, NatJ#), mkNatural, isValidNatural, plusNatural, minusNatural, minusNaturalMaybe, timesNatural, negateNatural, signumNatural, quotRemNatural, quotNatural, remNatural, gcdNatural, lcmNatural, andNatural, orNatural, xorNatural, bitNatural, testBitNatural, popCountNatural, shiftLNatural, shiftRNatural, naturalToInteger, naturalToWord, naturalToWordMaybe, wordToNatural, wordToNatural#, naturalFromInteger, intToNatural, naturalToInt, powModNatural) where

import Data.Bits
import GHC.Num.Integer
import GHC.Num.Natural
import GHC.Prim
import Numeric.Natural (minusNaturalMaybe)
import Shsc.Std hiding (integerFromWord, integerLog2, integerShiftL, integerShiftR, integerToInt)

pattern NatS# :: Word# -> Natural
pattern NatS# w = NS w

pattern NatJ# :: ByteArray# -> Natural
pattern NatJ# b = NB b

{-# COMPLETE NatS#, NatJ# #-}

mkNatural :: [Word] -> Natural
mkNatural = foldr (\w n -> shiftL n 32 .|. fromIntegral (w .&. 0xffffffff)) 0

isValidNatural :: Natural -> Bool
isValidNatural _ = True

plusNatural, minusNatural, timesNatural, quotNatural, remNatural, gcdNatural, lcmNatural, andNatural, orNatural, xorNatural :: Natural -> Natural -> Natural
plusNatural = (+)
minusNatural = (-)
timesNatural = (*)
quotNatural = quot
remNatural = rem
gcdNatural = gcd
lcmNatural = lcm
andNatural = (.&.)
orNatural = (.|.)
xorNatural = xor

negateNatural, signumNatural :: Natural -> Natural
negateNatural = negate
signumNatural = signum

quotRemNatural :: Natural -> Natural -> (Natural, Natural)
quotRemNatural = quotRem

bitNatural :: Int# -> Natural
bitNatural n = bit (I# n)

testBitNatural :: Natural -> Int -> Bool
testBitNatural = testBit

popCountNatural :: Natural -> Int
popCountNatural = popCount

shiftLNatural, shiftRNatural :: Natural -> Int -> Natural
shiftLNatural = shiftL
shiftRNatural = shiftR

naturalToInteger :: Natural -> Integer
naturalToInteger = toInteger

naturalToWordMaybe :: Natural -> Maybe Word
naturalToWordMaybe n = if n <= 18446744073709551615 then Just (fromIntegral n) else Nothing

wordToNatural, wordToNatural# :: Word -> Natural
wordToNatural = fromIntegral
wordToNatural# = fromIntegral

intToNatural :: Int -> Natural
intToNatural = fromIntegral

naturalToInt :: Natural -> Int
naturalToInt = fromIntegral

naturalFromInteger :: Integer -> Natural
naturalFromInteger = fromInteger

powModNatural :: Natural -> Natural -> Natural -> Natural
powModNatural = naturalPowMod
