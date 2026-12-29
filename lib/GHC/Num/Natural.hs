{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | GHC's names for the operations of `Natural`.
module GHC.Num.Natural
  ( Natural (NS, NB),
    naturalAdd,
    naturalMul,
    naturalQuot,
    naturalRem,
    naturalAnd,
    naturalOr,
    naturalXor,
    naturalGcd,
    naturalLcm,
    naturalEq,
    naturalEq#,
    naturalNe,
    naturalNe#,
    naturalLt,
    naturalLt#,
    naturalLe,
    naturalLe#,
    naturalGt,
    naturalGt#,
    naturalGe,
    naturalGe#,
    naturalCompare,
    naturalQuotRem,
    naturalQuotRem#,
    naturalNegate,
    naturalSignum,
    naturalSqr,
    naturalZero,
    naturalOne,
    naturalIsZero,
    naturalIsOne,
    naturalBit,
    naturalBit#,
    naturalTestBit,
    naturalTestBit#,
    naturalShiftL,
    naturalShiftL#,
    naturalShiftR,
    naturalShiftR#,
    naturalLog2,
    naturalLog2#,
    naturalLogBase,
    naturalLogBase#,
    naturalLogBaseWord,
    naturalLogBaseWord#,
    naturalFromWord,
    naturalFromWord#,
    naturalToWord,
    naturalToWord#,
    naturalCheck,
    naturalCheck#,
    naturalSizeInBase#,
    naturalEncodeDouble#,
    naturalEncodeFloat#,
    naturalSubThrow,
    naturalSubUnsafe,
    naturalPopCount,
    naturalPopCount#,
    naturalToWordClamp,
    naturalToWordClamp#,
    naturalAndNot,
    naturalSetBit,
    naturalSetBit#,
    naturalClearBit,
    naturalClearBit#,
    naturalComplementBit,
    naturalComplementBit#,
    naturalFromWordList,
    naturalFromWord2#,
    naturalPowMod,
    naturalFromBigNat#,
    naturalToBigNat#,
    naturalFromAddr,
    naturalFromAddr#,
    naturalFromByteArray#,
    naturalIsPowerOf2#,
    naturalSub,
    naturalToAddr,
    naturalToAddr#,
    naturalToMutableByteArray#,
    naturalToWordMaybe#,
  )
where

import Data.Bits
import GHC.Num.Integer
import GHC.Prim
import Numeric.Natural.Type
import qualified Shsc.Base as B
import Shsc.Std hiding (integerFromWord, integerLog2, integerShiftL, integerShiftR, integerToInt, toList)

small :: Natural -> (# Int#, Word# #)
small a = if a <= 18446744073709551615 then (# 1#, naturalToWord# a #) else (# 0#, 0## #)

pattern NS :: Word# -> Natural
pattern NS w <- (small -> (# 1#, w #)) where NS w = naturalFromWord# w

pattern NB :: ByteArray# -> Natural
pattern NB b <- (naturalToBigNat# -> b) where NB b = naturalFromBigNat# b

{-# COMPLETE NS, NB #-}

logBase' :: Integer -> Integer -> Word
logBase' = integerLogBase

naturalAdd :: Natural -> Natural -> Natural
naturalAdd = (+)

naturalMul :: Natural -> Natural -> Natural
naturalMul = (*)

naturalQuot :: Natural -> Natural -> Natural
naturalQuot = quot

naturalRem :: Natural -> Natural -> Natural
naturalRem = rem

naturalAnd :: Natural -> Natural -> Natural
naturalAnd = (.&.)

naturalOr :: Natural -> Natural -> Natural
naturalOr = (.|.)

naturalXor :: Natural -> Natural -> Natural
naturalXor = xor

naturalGcd :: Natural -> Natural -> Natural
naturalGcd = gcd

naturalLcm :: Natural -> Natural -> Natural
naturalLcm = lcm

naturalEq :: Natural -> Natural -> Bool
naturalEq = (==)

naturalEq# :: Natural -> Natural -> Int#
naturalEq# a b = case a == b of True -> 1#; False -> 0#

naturalNe :: Natural -> Natural -> Bool
naturalNe = (/=)

naturalNe# :: Natural -> Natural -> Int#
naturalNe# a b = case a /= b of True -> 1#; False -> 0#

naturalLt :: Natural -> Natural -> Bool
naturalLt = (<)

naturalLt# :: Natural -> Natural -> Int#
naturalLt# a b = case a < b of True -> 1#; False -> 0#

naturalLe :: Natural -> Natural -> Bool
naturalLe = (<=)

naturalLe# :: Natural -> Natural -> Int#
naturalLe# a b = case a <= b of True -> 1#; False -> 0#

naturalGt :: Natural -> Natural -> Bool
naturalGt = (>)

naturalGt# :: Natural -> Natural -> Int#
naturalGt# a b = case a > b of True -> 1#; False -> 0#

naturalGe :: Natural -> Natural -> Bool
naturalGe = (>=)

naturalGe# :: Natural -> Natural -> Int#
naturalGe# a b = case a >= b of True -> 1#; False -> 0#

naturalCompare :: Natural -> Natural -> Ordering
naturalCompare = compare

naturalQuotRem :: Natural -> Natural -> (Natural, Natural)
naturalQuotRem = quotRem

naturalQuotRem# :: Natural -> Natural -> (# Natural, Natural #)
naturalQuotRem# a b = case quotRem a b of (q, r) -> (# q, r #)

naturalNegate :: Natural -> Natural
naturalNegate = negate

naturalSignum :: Natural -> Natural
naturalSignum = signum

naturalSqr :: Natural -> Natural
naturalSqr a = a * a

naturalZero :: Natural
naturalZero = 0

naturalOne :: Natural
naturalOne = 1

naturalIsZero :: Natural -> Bool
naturalIsZero a = a == 0

naturalIsOne :: Natural -> Bool
naturalIsOne a = a == 1

naturalBit :: Word -> Natural
naturalBit n = bit (fromIntegral n)

naturalBit# :: Word# -> Natural
naturalBit# n = bit (I# (word2Int# n))

naturalTestBit :: Natural -> Word -> Bool
naturalTestBit a n = testBit a (fromIntegral n)

naturalTestBit# :: Natural -> Word# -> Int#
naturalTestBit# a n = case testBit a (I# (word2Int# n)) of True -> 1#; False -> 0#

naturalShiftL :: Natural -> Word -> Natural
naturalShiftL a n = shiftL a (fromIntegral n)

naturalShiftL# :: Natural -> Word# -> Natural
naturalShiftL# a n = shiftL a (I# (word2Int# n))

naturalShiftR :: Natural -> Word -> Natural
naturalShiftR a n = shiftR a (fromIntegral n)

naturalShiftR# :: Natural -> Word# -> Natural
naturalShiftR# a n = shiftR a (I# (word2Int# n))

naturalLog2 :: Natural -> Word
naturalLog2 a = fromIntegral (B.integerLog2 (toInteger a))

naturalLog2# :: Natural -> Word#
naturalLog2# a = case naturalLog2 a of W# w -> w

naturalLogBase :: Natural -> Natural -> Word
naturalLogBase b a = if a < 1 then 0 else logBase' (toInteger b) (toInteger a)

naturalLogBase# :: Natural -> Natural -> Word#
naturalLogBase# b a = case naturalLogBase b a of W# w -> w

naturalLogBaseWord :: Word -> Natural -> Word
naturalLogBaseWord b a = naturalLogBase (fromIntegral b) a

naturalLogBaseWord# :: Word# -> Natural -> Word#
naturalLogBaseWord# b a = case naturalLogBaseWord (W# b) a of W# w -> w

naturalFromWord :: Word -> Natural
naturalFromWord = fromIntegral

naturalFromWord# :: Word# -> Natural
naturalFromWord# w = fromIntegral (W# w)

naturalToWord :: Natural -> Word
naturalToWord = fromIntegral

naturalToWord# :: Natural -> Word#
naturalToWord# a = case fromIntegral a of W# w -> w

naturalCheck :: Natural -> Bool
naturalCheck _ = True

naturalCheck# :: Natural -> Int#
naturalCheck# _ = 1#

naturalSizeInBase# :: Word# -> Natural -> Word#
naturalSizeInBase# b a = case a of 0 -> 0##; _ -> plusWord# (case naturalLogBaseWord (W# b) (abs a) of W# w -> w) 1##

naturalEncodeDouble# :: Natural -> Int# -> Double#
naturalEncodeDouble# a e = case encodeFloat (toInteger a) (I# e) of D# d -> d

naturalEncodeFloat# :: Natural -> Int# -> Float#
naturalEncodeFloat# a e = case encodeFloat (toInteger a) (I# e) of F# d -> d

naturalSubThrow :: Natural -> Natural -> Natural
naturalSubThrow = (-)

naturalSubUnsafe :: Natural -> Natural -> Natural
naturalSubUnsafe = (-)

naturalPopCount :: Natural -> Word
naturalPopCount a = fromIntegral (popCount a)

naturalPopCount# :: Natural -> Word#
naturalPopCount# a = case naturalPopCount a of W# w -> w

naturalToWordClamp :: Natural -> Word
naturalToWordClamp a = if a > 18446744073709551615 then maxBound else fromIntegral a

naturalToWordClamp# :: Natural -> Word#
naturalToWordClamp# a = case naturalToWordClamp a of W# w -> w

naturalAndNot :: Natural -> Natural -> Natural
naturalAndNot a b = a `xor` (a .&. b)

naturalSetBit :: Natural -> Word -> Natural
naturalSetBit a n = setBit a (fromIntegral n)

naturalSetBit# :: Natural -> Word# -> Natural
naturalSetBit# a n = setBit a (I# (word2Int# n))

naturalClearBit :: Natural -> Word -> Natural
naturalClearBit a n = clearBit a (fromIntegral n)

naturalClearBit# :: Natural -> Word# -> Natural
naturalClearBit# a n = clearBit a (I# (word2Int# n))

naturalComplementBit :: Natural -> Word -> Natural
naturalComplementBit a n = complementBit a (fromIntegral n)

naturalComplementBit# :: Natural -> Word# -> Natural
naturalComplementBit# a n = complementBit a (I# (word2Int# n))

naturalFromWordList :: [Word] -> Natural
naturalFromWordList ws = Natural (integerFromWordList False ws)

naturalFromWord2# :: Word# -> Word# -> Natural
naturalFromWord2# h l = naturalFromWordList [W# h, W# l]

naturalFromBigNat# :: ByteArray# -> Natural
naturalFromBigNat# b = Natural (integerFromBigNat# b)

naturalToBigNat# :: Natural -> ByteArray#
naturalToBigNat# a = integerToBigNatClamp# (toInteger a)

naturalFromAddr :: Word# -> Addr# -> Int# -> IO Natural
naturalFromAddr n a b = IO (naturalFromAddr# n a b)

naturalFromAddr# :: Word# -> Addr# -> Int# -> State# s -> (# State# s, Natural #)
naturalFromAddr# n a b s = case integerFromAddr# n a b s of (# t, x #) -> (# t, Natural x #)

naturalFromByteArray# :: Word# -> ByteArray# -> Word# -> Int# -> State# s -> (# State# s, Natural #)
naturalFromByteArray# n a at b s = case integerFromByteArray# n a at b s of (# t, x #) -> (# t, Natural x #)

naturalToAddr :: Natural -> Addr# -> Int# -> IO Word
naturalToAddr (Natural x) = integerToAddr x

naturalToAddr# :: Natural -> Addr# -> Int# -> State# s -> (# State# s, Word# #)
naturalToAddr# (Natural x) = integerToAddr# x

naturalToMutableByteArray# :: Natural -> MutableByteArray# s -> Word# -> Int# -> State# s -> (# State# s, Word# #)
naturalToMutableByteArray# (Natural x) = integerToMutableByteArray# x

naturalIsPowerOf2# :: Natural -> (# (# #) | Word# #)
naturalIsPowerOf2# (Natural x) = integerIsPowerOf2# x

-- | Nothing on the left when the result would be negative.
naturalSub :: Natural -> Natural -> (# (# #) | Natural #)
naturalSub a b = if a < b then (# (# #) | #) else (# | a - b #)

naturalToWordMaybe# :: Natural -> (# (# #) | Word# #)
naturalToWordMaybe# a = if a > 18446744073709551615 then (# (# #) | #) else (# | naturalToWord# a #)
