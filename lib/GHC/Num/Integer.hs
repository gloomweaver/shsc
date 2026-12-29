{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE ViewPatterns #-}

-- | GHC's names for the operations of `Integer`. Its constructors for large
-- numbers are pattern synonyms here.
module GHC.Num.Integer
  ( Integer (IS, IP, IN),
    integerAdd,
    integerMul,
    integerQuot,
    integerRem,
    integerAnd,
    integerOr,
    integerXor,
    integerGcd,
    integerLcm,
    integerEq,
    integerEq#,
    integerNe,
    integerNe#,
    integerLt,
    integerLt#,
    integerLe,
    integerLe#,
    integerGt,
    integerGt#,
    integerGe,
    integerGe#,
    integerCompare,
    integerQuotRem,
    integerQuotRem#,
    integerNegate,
    integerSignum,
    integerSqr,
    integerZero,
    integerOne,
    integerIsZero,
    integerIsOne,
    integerBit,
    integerBit#,
    integerTestBit,
    integerTestBit#,
    integerShiftL,
    integerShiftL#,
    integerShiftR,
    integerShiftR#,
    integerLog2,
    integerLog2#,
    integerLogBase,
    integerLogBase#,
    integerLogBaseWord,
    integerLogBaseWord#,
    integerFromWord,
    integerFromWord#,
    integerToWord,
    integerToWord#,
    integerCheck,
    integerCheck#,
    integerSizeInBase#,
    integerEncodeDouble#,
    integerEncodeFloat#,
    integerSub,
    integerAbs,
    integerDiv,
    integerMod,
    integerDivMod,
    integerDivMod#,
    integerComplement,
    integerPopCount#,
    integerSignum#,
    integerIsNegative,
    integerIsNegative#,
    integerFromInt,
    integerFromInt#,
    integerFromInt64#,
    integerFromWord64#,
    integerToInt,
    integerToInt#,
    integerToInt64#,
    integerToWord64#,
    integerFromNatural,
    integerToNatural,
    integerToNaturalClamp,
    integerToNaturalThrow,
    integerDecodeDouble#,
    integerEncodeDouble,
    integerToDouble#,
    integerToFloat#,
    integerGcde,
    integerGcde#,
    integerFromWordList,
    integerFromBigNat#,
    integerFromBigNatNeg#,
    integerFromBigNatSign#,
    integerToBigNatClamp#,
    integerToBigNatSign#,
  )
where

import Data.Bits
import GHC.Prim
import Numeric.Natural.Type
import Shsc.Std hiding (integerFromWord, integerLog2, integerShiftL, integerShiftR, integerToInt, toList)
import qualified Shsc.Base as B

foreign import prim "c:hs_big_limbs" bigLimbs# :: BigInt# -> ByteArray#

foreign import prim "c:hs_big_from_limbs" bigFromLimbs# :: ByteArray# -> Int# -> BigInt#

foreign import prim "c:hs_big_negative" bigNegative# :: BigInt# -> Int#

large :: Integer -> (# Int#, ByteArray# #)
large (IB b) = (# bigNegative# b, bigLimbs# b #)
large (IS _) = (# 2#, unsafeCoerce# () #)

-- | Numbers above the largest `Int`, by their words, and those below the
-- smallest.
pattern IP, IN :: ByteArray# -> Integer
pattern IP b <- (large -> (# 0#, b #)) where IP b = integerFromBigNat# b
pattern IN b <- (large -> (# 1#, b #)) where IN b = integerFromBigNatNeg# b

{-# COMPLETE IS, IP, IN #-}

logBase' :: Integer -> Integer -> Word
logBase' b a = go b
  where
    go p = snd (up p)
    up p
      | a < p = (a, 0)
      | otherwise = case up (p * p) of (q, e) -> if q < p then (q, 2 * e) else (quot q p, 2 * e + 1)

integerAdd :: Integer -> Integer -> Integer
integerAdd = (+)

integerMul :: Integer -> Integer -> Integer
integerMul = (*)

integerQuot :: Integer -> Integer -> Integer
integerQuot = quot

integerRem :: Integer -> Integer -> Integer
integerRem = rem

integerAnd :: Integer -> Integer -> Integer
integerAnd = (.&.)

integerOr :: Integer -> Integer -> Integer
integerOr = (.|.)

integerXor :: Integer -> Integer -> Integer
integerXor = xor

integerGcd :: Integer -> Integer -> Integer
integerGcd = gcd

integerLcm :: Integer -> Integer -> Integer
integerLcm = lcm

integerEq :: Integer -> Integer -> Bool
integerEq = (==)

integerEq# :: Integer -> Integer -> Int#
integerEq# a b = case a == b of True -> 1#; False -> 0#

integerNe :: Integer -> Integer -> Bool
integerNe = (/=)

integerNe# :: Integer -> Integer -> Int#
integerNe# a b = case a /= b of True -> 1#; False -> 0#

integerLt :: Integer -> Integer -> Bool
integerLt = (<)

integerLt# :: Integer -> Integer -> Int#
integerLt# a b = case a < b of True -> 1#; False -> 0#

integerLe :: Integer -> Integer -> Bool
integerLe = (<=)

integerLe# :: Integer -> Integer -> Int#
integerLe# a b = case a <= b of True -> 1#; False -> 0#

integerGt :: Integer -> Integer -> Bool
integerGt = (>)

integerGt# :: Integer -> Integer -> Int#
integerGt# a b = case a > b of True -> 1#; False -> 0#

integerGe :: Integer -> Integer -> Bool
integerGe = (>=)

integerGe# :: Integer -> Integer -> Int#
integerGe# a b = case a >= b of True -> 1#; False -> 0#

integerCompare :: Integer -> Integer -> Ordering
integerCompare = compare

integerQuotRem :: Integer -> Integer -> (Integer, Integer)
integerQuotRem = quotRem

integerQuotRem# :: Integer -> Integer -> (# Integer, Integer #)
integerQuotRem# a b = case quotRem a b of (q, r) -> (# q, r #)

integerNegate :: Integer -> Integer
integerNegate = negate

integerSignum :: Integer -> Integer
integerSignum = signum

integerSqr :: Integer -> Integer
integerSqr a = a * a

integerZero :: Integer
integerZero = 0

integerOne :: Integer
integerOne = 1

integerIsZero :: Integer -> Bool
integerIsZero a = a == 0

integerIsOne :: Integer -> Bool
integerIsOne a = a == 1

integerBit :: Word -> Integer
integerBit n = bit (fromIntegral n)

integerBit# :: Word# -> Integer
integerBit# n = bit (I# (word2Int# n))

integerTestBit :: Integer -> Word -> Bool
integerTestBit a n = testBit a (fromIntegral n)

integerTestBit# :: Integer -> Word# -> Int#
integerTestBit# a n = case testBit a (I# (word2Int# n)) of True -> 1#; False -> 0#

integerShiftL :: Integer -> Word -> Integer
integerShiftL a n = shiftL a (fromIntegral n)

integerShiftL# :: Integer -> Word# -> Integer
integerShiftL# a n = shiftL a (I# (word2Int# n))

integerShiftR :: Integer -> Word -> Integer
integerShiftR a n = shiftR a (fromIntegral n)

integerShiftR# :: Integer -> Word# -> Integer
integerShiftR# a n = shiftR a (I# (word2Int# n))

integerLog2 :: Integer -> Word
integerLog2 a = fromIntegral (B.integerLog2 a)

integerLog2# :: Integer -> Word#
integerLog2# a = case integerLog2 a of W# w -> w

integerLogBase :: Integer -> Integer -> Word
integerLogBase b a = if a < 1 then 0 else logBase' (toInteger b) (toInteger a)

integerLogBase# :: Integer -> Integer -> Word#
integerLogBase# b a = case integerLogBase b a of W# w -> w

integerLogBaseWord :: Word -> Integer -> Word
integerLogBaseWord b a = integerLogBase (fromIntegral b) a

integerLogBaseWord# :: Word# -> Integer -> Word#
integerLogBaseWord# b a = case integerLogBaseWord (W# b) a of W# w -> w

integerFromWord :: Word -> Integer
integerFromWord = fromIntegral

integerFromWord# :: Word# -> Integer
integerFromWord# w = fromIntegral (W# w)

integerToWord :: Integer -> Word
integerToWord = fromIntegral

integerToWord# :: Integer -> Word#
integerToWord# a = case fromIntegral a of W# w -> w

integerCheck :: Integer -> Bool
integerCheck _ = True

integerCheck# :: Integer -> Int#
integerCheck# _ = 1#

integerSizeInBase# :: Word# -> Integer -> Word#
integerSizeInBase# b a = case a of 0 -> 0##; _ -> plusWord# (case integerLogBaseWord (W# b) (abs a) of W# w -> w) 1##

integerEncodeDouble# :: Integer -> Int# -> Double#
integerEncodeDouble# a e = case encodeFloat (toInteger a) (I# e) of D# d -> d

integerEncodeFloat# :: Integer -> Int# -> Float#
integerEncodeFloat# a e = case encodeFloat (toInteger a) (I# e) of F# d -> d

integerSub :: Integer -> Integer -> Integer
integerSub = (-)

integerAbs :: Integer -> Integer
integerAbs = abs

integerDiv :: Integer -> Integer -> Integer
integerDiv = div

integerMod :: Integer -> Integer -> Integer
integerMod = mod

integerDivMod :: Integer -> Integer -> (Integer, Integer)
integerDivMod = divMod

integerDivMod# :: Integer -> Integer -> (# Integer, Integer #)
integerDivMod# a b = case divMod a b of (q, r) -> (# q, r #)

integerComplement :: Integer -> Integer
integerComplement = complement

integerPopCount# :: Integer -> Int#
integerPopCount# a = case popCount a of I# n -> n

integerSignum# :: Integer -> Int#
integerSignum# a = integerToInt# (signum a)

integerIsNegative :: Integer -> Bool
integerIsNegative a = a < 0

integerIsNegative# :: Integer -> Int#
integerIsNegative# a = integerLt# a 0

integerFromInt :: Int -> Integer
integerFromInt = toInteger

integerFromInt# :: Int# -> Integer
integerFromInt# = IS

integerFromInt64# :: Int64# -> Integer
integerFromInt64# = IS

integerFromWord64# :: Word64# -> Integer
integerFromWord64# = integerFromWord#

integerToInt :: Integer -> Int
integerToInt = B.integerToInt

integerToInt# :: Integer -> Int#
integerToInt# a = case B.integerToInt a of I# n -> n

integerToInt64# :: Integer -> Int64#
integerToInt64# = integerToInt#

integerToWord64# :: Integer -> Word64#
integerToWord64# = integerToWord#

integerFromNatural :: Natural -> Integer
integerFromNatural = toInteger

integerToNatural :: Integer -> Natural
integerToNatural a = Natural (abs a)

integerToNaturalClamp :: Integer -> Natural
integerToNaturalClamp a = if a < 0 then 0 else Natural a

integerToNaturalThrow :: Integer -> Natural
integerToNaturalThrow = fromInteger

integerDecodeDouble# :: Double# -> (# Integer, Int# #)
integerDecodeDouble# a = case decodeFloat (D# a) of (m, I# e) -> (# m, e #)

integerEncodeDouble :: Integer -> Int -> Double
integerEncodeDouble = encodeFloat

integerToDouble# :: Integer -> Double#
integerToDouble# a = case fromInteger a of D# x -> x

integerToFloat# :: Integer -> Float#
integerToFloat# a = case fromInteger a of F# x -> x

integerGcde :: Integer -> Integer -> (Integer, Integer, Integer)
integerGcde a b = go a b 1 0 0 1
  where
    go r 0 s _ t _ = if r < 0 then (negate r, negate s, negate t) else (r, s, t)
    go r r' s s' t t' = case quotRem r r' of (q, r2) -> go r' r2 s' (s - q * s') t' (t - q * t')

integerGcde# :: Integer -> Integer -> (# Integer, Integer, Integer #)
integerGcde# a b = case integerGcde a b of (g, x, y) -> (# g, x, y #)

integerFromWordList :: Bool -> [Word] -> Integer
integerFromWordList neg ws = (if neg then negate else id) (foldl (\n w -> shiftL n 64 .|. toInteger w) 0 ws)

integerFromBigNat# :: ByteArray# -> Integer
integerFromBigNat# b = norm# (bigFromLimbs# b 0#)

integerFromBigNatNeg# :: ByteArray# -> Integer
integerFromBigNatNeg# b = norm# (bigFromLimbs# b 1#)

integerFromBigNatSign# :: Int# -> ByteArray# -> Integer
integerFromBigNatSign# s b = norm# (bigFromLimbs# b s)

integerToBigNatClamp# :: Integer -> ByteArray#
integerToBigNatClamp# a = bigLimbs# (toBig# (if a < 0 then 0 else a))

integerToBigNatSign# :: Integer -> (# Int#, ByteArray# #)
integerToBigNatSign# a = (# integerIsNegative# a, bigLimbs# (toBig# a) #)
