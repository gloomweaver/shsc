{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Large numbers by their words, the lowest first, without zeros at the top.
module GHC.Num.BigNat (BigNat (..), BigNat#, WordArray#, bigNatAdd, bigNatMul, bigNatQuot, bigNatRem, bigNatAnd, bigNatOr, bigNatXor, bigNatGcd, bigNatLcm, bigNatSubUnsafe, bigNatAndNot, bigNatSub, bigNatEq, bigNatEq#, bigNatNe, bigNatNe#, bigNatLt, bigNatLt#, bigNatLe, bigNatLe#, bigNatGt, bigNatGt#, bigNatGe, bigNatGe#, bigNatEqWord#, bigNatLeWord, bigNatLeWord#, bigNatGtWord, bigNatGtWord#, bigNatCompare, bigNatCompareWord, bigNatCompareWord#, bigNatAddWord, bigNatAddWord#, bigNatMulWord, bigNatMulWord#, bigNatQuotWord, bigNatQuotWord#, bigNatAndWord#, bigNatOrWord#, bigNatXorWord#, bigNatAndNotWord#, bigNatSubWordUnsafe, bigNatSubWordUnsafe#, bigNatSubWord#, bigNatRemWord, bigNatRemWord#, bigNatQuotRem#, bigNatQuotRemWord#, bigNatGcdWord#, bigNatLcmWord#, bigNatSqr, bigNatPowMod, bigNatPowModWord#, bigNatShiftL, bigNatShiftL#, bigNatShiftR, bigNatShiftR#, bigNatSetBit#, bigNatClearBit#, bigNatComplementBit#, bigNatTestBit, bigNatTestBit#, bigNatBit, bigNatBit#, bigNatPopCount, bigNatPopCount#, bigNatLog2, bigNatLog2#, bigNatLogBase, bigNatLogBase#, bigNatLogBaseWord, bigNatLogBaseWord#, bigNatSizeInBase#, bigNatSize, bigNatSize#, bigNatIndex, bigNatIndex#, bigNatCtz, bigNatCtz#, bigNatZero, bigNatOne, bigNatZero#, bigNatOne#, bigNatIsZero, bigNatIsZero#, bigNatIsOne, bigNatIsOne#, bigNatIsTwo, bigNatIsTwo#, bigNatIsPowerOf2#, bigNatFromWord, bigNatFromWord#, bigNatFromWord2#, bigNatFromAbsInt#, bigNatFromWordList, bigNatToWordList, bigNatToWord, bigNatToWord#, bigNatToInt, bigNatToInt#, bigNatToWordMaybe#, bigNatEncodeDouble#, bigNatCheck, bigNatCheck#) where

import Data.Bits
import GHC.Exts
import GHC.Num.Integer (Integer (IS))
import GHC.Num.Natural

type WordArray# = ByteArray#

type BigNat# = WordArray#

data BigNat = BN# {unBigNat :: BigNat#}

instance Eq BigNat where BN# a == BN# b = bigNatEq a b

instance Ord BigNat where compare (BN# a) (BN# b) = bigNatCompare a b

of# :: BigNat# -> Natural
of# a = naturalFromBigNat# a

to# :: Natural -> BigNat#
to# n = naturalToBigNat# n

word :: Word# -> Natural
word w = naturalFromWord# w

bool# :: Bool -> Int#
bool# b = if b then 1# else 0#

bigNatAdd :: BigNat# -> BigNat# -> BigNat#
bigNatAdd a b = to# (of# a + of# b)

bigNatMul :: BigNat# -> BigNat# -> BigNat#
bigNatMul a b = to# (of# a * of# b)

bigNatQuot :: BigNat# -> BigNat# -> BigNat#
bigNatQuot a b = to# (of# a `quot` of# b)

bigNatRem :: BigNat# -> BigNat# -> BigNat#
bigNatRem a b = to# (of# a `rem` of# b)

bigNatAnd :: BigNat# -> BigNat# -> BigNat#
bigNatAnd a b = to# (of# a .&. of# b)

bigNatOr :: BigNat# -> BigNat# -> BigNat#
bigNatOr a b = to# (of# a .|. of# b)

bigNatXor :: BigNat# -> BigNat# -> BigNat#
bigNatXor a b = to# (of# a `xor` of# b)

bigNatGcd :: BigNat# -> BigNat# -> BigNat#
bigNatGcd a b = to# (of# a `gcd` of# b)

bigNatLcm :: BigNat# -> BigNat# -> BigNat#
bigNatLcm a b = to# (of# a `lcm` of# b)

bigNatSubUnsafe :: BigNat# -> BigNat# -> BigNat#
bigNatSubUnsafe a b = to# (of# a - of# b)

bigNatAndNot :: BigNat# -> BigNat# -> BigNat#
bigNatAndNot a b = to# (naturalAndNot (of# a) (of# b))

bigNatSub :: BigNat# -> BigNat# -> (# (# #) | BigNat# #)
bigNatSub a b = if of# a < of# b then (# (# #) | #) else (# | to# (of# a - of# b) #)

bigNatEq :: BigNat# -> BigNat# -> Bool
bigNatEq a b = of# a == of# b

bigNatEq# :: BigNat# -> BigNat# -> Int#
bigNatEq# a b = bool# (of# a == of# b)

bigNatNe :: BigNat# -> BigNat# -> Bool
bigNatNe a b = of# a /= of# b

bigNatNe# :: BigNat# -> BigNat# -> Int#
bigNatNe# a b = bool# (of# a /= of# b)

bigNatLt :: BigNat# -> BigNat# -> Bool
bigNatLt a b = of# a < of# b

bigNatLt# :: BigNat# -> BigNat# -> Int#
bigNatLt# a b = bool# (of# a < of# b)

bigNatLe :: BigNat# -> BigNat# -> Bool
bigNatLe a b = of# a <= of# b

bigNatLe# :: BigNat# -> BigNat# -> Int#
bigNatLe# a b = bool# (of# a <= of# b)

bigNatGt :: BigNat# -> BigNat# -> Bool
bigNatGt a b = of# a > of# b

bigNatGt# :: BigNat# -> BigNat# -> Int#
bigNatGt# a b = bool# (of# a > of# b)

bigNatGe :: BigNat# -> BigNat# -> Bool
bigNatGe a b = of# a >= of# b

bigNatGe# :: BigNat# -> BigNat# -> Int#
bigNatGe# a b = bool# (of# a >= of# b)

bigNatEqWord# :: BigNat# -> Word# -> Int#
bigNatEqWord# a b = bool# (of# a == word b)

bigNatLeWord :: BigNat# -> Word -> Bool
bigNatLeWord a b = of# a <= fromIntegral b

bigNatLeWord# :: BigNat# -> Word# -> Int#
bigNatLeWord# a b = bool# (of# a <= word b)

bigNatGtWord :: BigNat# -> Word -> Bool
bigNatGtWord a b = of# a > fromIntegral b

bigNatGtWord# :: BigNat# -> Word# -> Int#
bigNatGtWord# a b = bool# (of# a > word b)

bigNatCompare :: BigNat# -> BigNat# -> Ordering
bigNatCompare a b = compare (of# a) (of# b)

bigNatCompareWord :: BigNat# -> Word -> Ordering
bigNatCompareWord a b = compare (of# a) (fromIntegral b)

bigNatCompareWord# :: BigNat# -> Word# -> Ordering
bigNatCompareWord# a b = compare (of# a) (word b)

bigNatAddWord :: BigNat# -> Word -> BigNat#
bigNatAddWord a b = to# (of# a + fromIntegral b)

bigNatAddWord# :: BigNat# -> Word# -> BigNat#
bigNatAddWord# a b = to# (of# a + word b)

bigNatMulWord :: BigNat# -> Word -> BigNat#
bigNatMulWord a b = to# (of# a * fromIntegral b)

bigNatMulWord# :: BigNat# -> Word# -> BigNat#
bigNatMulWord# a b = to# (of# a * word b)

bigNatQuotWord :: BigNat# -> Word -> BigNat#
bigNatQuotWord a b = to# (of# a `quot` fromIntegral b)

bigNatQuotWord# :: BigNat# -> Word# -> BigNat#
bigNatQuotWord# a b = to# (of# a `quot` word b)

bigNatAndWord# :: BigNat# -> Word# -> BigNat#
bigNatAndWord# a b = to# (of# a .&. word b)

bigNatOrWord# :: BigNat# -> Word# -> BigNat#
bigNatOrWord# a b = to# (of# a .|. word b)

bigNatXorWord# :: BigNat# -> Word# -> BigNat#
bigNatXorWord# a b = to# (of# a `xor` word b)

bigNatAndNotWord# :: BigNat# -> Word# -> BigNat#
bigNatAndNotWord# a b = to# (naturalAndNot (of# a) (word b))

bigNatSubWordUnsafe :: BigNat# -> Word -> BigNat#
bigNatSubWordUnsafe a b = to# (of# a - fromIntegral b)

bigNatSubWordUnsafe# :: BigNat# -> Word# -> BigNat#
bigNatSubWordUnsafe# a b = to# (of# a - word b)

bigNatSubWord# :: BigNat# -> Word# -> (# (# #) | BigNat# #)
bigNatSubWord# a b = if of# a < word b then (# (# #) | #) else (# | to# (of# a - word b) #)

bigNatRemWord :: BigNat# -> Word -> Word
bigNatRemWord a b = fromIntegral (of# a `rem` fromIntegral b)

bigNatRemWord# :: BigNat# -> Word# -> Word#
bigNatRemWord# a b = naturalToWord# (of# a `rem` word b)

bigNatQuotRem# :: BigNat# -> BigNat# -> (# BigNat#, BigNat# #)
bigNatQuotRem# a b = case of# a `quotRem` of# b of (q, r) -> (# to# q, to# r #)

bigNatQuotRemWord# :: BigNat# -> Word# -> (# BigNat#, Word# #)
bigNatQuotRemWord# a b = case of# a `quotRem` word b of (q, r) -> (# to# q, naturalToWord# r #)

bigNatGcdWord# :: BigNat# -> Word# -> Word#
bigNatGcdWord# a b = naturalToWord# (of# a `gcd` word b)

bigNatLcmWord# :: BigNat# -> Word# -> BigNat#
bigNatLcmWord# a b = to# (of# a `lcm` word b)

bigNatSqr :: BigNat# -> BigNat#
bigNatSqr a = to# (of# a * of# a)

bigNatPowMod :: BigNat# -> BigNat# -> BigNat# -> BigNat#
bigNatPowMod a b m = to# (naturalPowMod (of# a) (of# b) (of# m))

bigNatPowModWord# :: BigNat# -> BigNat# -> Word# -> Word#
bigNatPowModWord# a b m = naturalToWord# (naturalPowMod (of# a) (of# b) (word m))

bigNatShiftL :: BigNat# -> Word -> BigNat#
bigNatShiftL a n = to# (naturalShiftL (of# a) n)

bigNatShiftL# :: BigNat# -> Word# -> BigNat#
bigNatShiftL# a n = to# (naturalShiftL# (of# a) n)

bigNatShiftR :: BigNat# -> Word -> BigNat#
bigNatShiftR a n = to# (naturalShiftR (of# a) n)

bigNatShiftR# :: BigNat# -> Word# -> BigNat#
bigNatShiftR# a n = to# (naturalShiftR# (of# a) n)

bigNatSetBit# :: BigNat# -> Word# -> BigNat#
bigNatSetBit# a n = to# (naturalSetBit# (of# a) n)

bigNatClearBit# :: BigNat# -> Word# -> BigNat#
bigNatClearBit# a n = to# (naturalClearBit# (of# a) n)

bigNatComplementBit# :: BigNat# -> Word# -> BigNat#
bigNatComplementBit# a n = to# (naturalComplementBit# (of# a) n)

bigNatTestBit :: BigNat# -> Word -> Bool
bigNatTestBit a n = naturalTestBit (of# a) n

bigNatTestBit# :: BigNat# -> Word# -> Int#
bigNatTestBit# a n = naturalTestBit# (of# a) n

bigNatBit :: Word -> BigNat#
bigNatBit n = to# (naturalBit n)

bigNatBit# :: Word# -> BigNat#
bigNatBit# n = to# (naturalBit# n)

bigNatPopCount :: BigNat# -> Word
bigNatPopCount a = naturalPopCount (of# a)

bigNatPopCount# :: BigNat# -> Word#
bigNatPopCount# a = naturalPopCount# (of# a)

bigNatLog2 :: BigNat# -> Word
bigNatLog2 a = naturalLog2 (of# a)

bigNatLog2# :: BigNat# -> Word#
bigNatLog2# a = naturalLog2# (of# a)

bigNatLogBase :: BigNat# -> BigNat# -> Word
bigNatLogBase b a = naturalLogBase (of# b) (of# a)

bigNatLogBase# :: BigNat# -> BigNat# -> Word#
bigNatLogBase# b a = naturalLogBase# (of# b) (of# a)

bigNatLogBaseWord :: Word -> BigNat# -> Word
bigNatLogBaseWord b a = naturalLogBaseWord b (of# a)

bigNatLogBaseWord# :: Word# -> BigNat# -> Word#
bigNatLogBaseWord# b a = naturalLogBaseWord# b (of# a)

bigNatSizeInBase# :: Word# -> BigNat# -> Word#
bigNatSizeInBase# b a = naturalSizeInBase# b (of# a)

bigNatSize :: BigNat# -> Word
bigNatSize a = W# (int2Word# (bigNatSize# a))

bigNatSize# :: BigNat# -> Int#
bigNatSize# a = uncheckedIShiftRL# (sizeofByteArray# a) 3#

bigNatIndex :: BigNat# -> Int# -> Word
bigNatIndex a i = W# (bigNatIndex# a i)

bigNatIndex# :: BigNat# -> Int# -> Word#
bigNatIndex# a i = indexWordArray# a i

bigNatCtz :: BigNat# -> Word
bigNatCtz a = W# (bigNatCtz# a)

bigNatCtz# :: BigNat# -> Word#
bigNatCtz# a = case of# a of n -> if n == 0 then 0## else (case naturalPopCount (n `xor` (n - 1)) of W# k -> minusWord# k 1##)

bigNatZero :: BigNat
bigNatZero = BN# (to# 0)

bigNatOne :: BigNat
bigNatOne = BN# (to# 1)

bigNatZero# :: (# #) -> BigNat#
bigNatZero# _ = to# 0

bigNatOne# :: (# #) -> BigNat#
bigNatOne# _ = to# 1

bigNatIsZero :: BigNat# -> Bool
bigNatIsZero a = of# a == 0

bigNatIsZero# :: BigNat# -> Int#
bigNatIsZero# a = bool# (of# a == 0)

bigNatIsOne :: BigNat# -> Bool
bigNatIsOne a = of# a == 1

bigNatIsOne# :: BigNat# -> Int#
bigNatIsOne# a = bool# (of# a == 1)

bigNatIsTwo :: BigNat# -> Bool
bigNatIsTwo a = of# a == 2

bigNatIsTwo# :: BigNat# -> Int#
bigNatIsTwo# a = bool# (of# a == 2)

bigNatIsPowerOf2# :: BigNat# -> (# (# #) | Word# #)
bigNatIsPowerOf2# a = if naturalPopCount (of# a) == 1 then (# | bigNatLog2# a #) else (# (# #) | #)

bigNatFromWord :: Word -> BigNat#
bigNatFromWord w = to# (naturalFromWord w)

bigNatFromWord# :: Word# -> BigNat#
bigNatFromWord# w = to# (word w)

bigNatFromWord2# :: Word# -> Word# -> BigNat#
bigNatFromWord2# h l = to# (naturalFromWord2# h l)

bigNatFromAbsInt# :: Int# -> BigNat#
bigNatFromAbsInt# i = to# (fromInteger (abs (IS i)))

bigNatFromWordList :: [Word] -> BigNat#
bigNatFromWordList l = to# (naturalFromWordList l)

bigNatToWordList :: BigNat# -> [Word]
bigNatToWordList a = go (bigNatSize# a)
  where
    go 0# = []
    go i = bigNatIndex a (i -# 1#) : go (i -# 1#)

bigNatToWord :: BigNat# -> Word
bigNatToWord a = naturalToWord (of# a)

bigNatToWord# :: BigNat# -> Word#
bigNatToWord# a = naturalToWord# (of# a)

bigNatToInt :: BigNat# -> Int
bigNatToInt a = I# (bigNatToInt# a)

bigNatToInt# :: BigNat# -> Int#
bigNatToInt# a = word2Int# (bigNatToWord# a)

bigNatToWordMaybe# :: BigNat# -> (# (# #) | Word# #)
bigNatToWordMaybe# a = if of# a > 18446744073709551615 then (# (# #) | #) else (# | bigNatToWord# a #)

bigNatEncodeDouble# :: BigNat# -> Int# -> Double#
bigNatEncodeDouble# a e = naturalEncodeDouble# (of# a) e

bigNatCheck :: BigNat# -> Bool
bigNatCheck _ = True

bigNatCheck# :: BigNat# -> Int#
bigNatCheck# _ = 1#
