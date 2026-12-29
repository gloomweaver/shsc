{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE ViewPatterns #-}

-- | The older names of what is in "GHC.Num.Integer" and "GHC.Num.BigNat".
module GHC.Integer.GMP.Internals
  ( Integer (S#, Jp#, Jn#, IS, IP, IN),
    module GHC.Integer,
    BigNat (..),
    GmpLimb,
    GmpLimb#,
    GmpSize,
    GmpSize#,
    gcdExtInteger,
    powModInteger,
    recipModInteger,
    sqrInteger,
    wordToNegInteger,
    isValidInteger#,
    sizeInBaseInteger,
    sizeInBaseBigNat,
    sizeInBaseWord#,
    exportIntegerToAddr,
    exportIntegerToMutableByteArray,
    importIntegerFromAddr,
    importIntegerFromByteArray,
    exportBigNatToAddr,
    exportBigNatToMutableByteArray,
    importBigNatFromAddr,
    importBigNatFromByteArray,
    byteArrayToBigNat#,
    wordToBigNat,
    wordToBigNat2,
    bigNatToInt,
    bigNatToWord,
    bigNatToInteger,
    bigNatToNegInteger,
    indexBigNat#,
    sizeofBigNat#,
    isValidBigNat#,
    isZeroBigNat,
    zeroBigNat,
    oneBigNat,
    plusBigNat,
    plusBigNatWord,
    minusBigNat,
    minusBigNatWord,
    timesBigNat,
    timesBigNatWord,
    sqrBigNat,
    quotBigNat,
    quotBigNatWord,
    remBigNat,
    remBigNatWord,
    quotRemBigNat,
    quotRemBigNatWord,
    gcdBigNat,
    gcdBigNatWord,
    andBigNat,
    orBigNat,
    xorBigNat,
    bitBigNat,
    setBitBigNat,
    clearBitBigNat,
    complementBitBigNat,
    testBitBigNat,
    popCountBigNat,
    shiftLBigNat,
    shiftRBigNat,
    compareBigNat,
    compareBigNatWord,
    eqBigNat,
    eqBigNat#,
    eqBigNatWord,
    eqBigNatWord#,
    gtBigNatWord#,
  )
where

import GHC.Exts
import GHC.Integer
import GHC.Num.BigNat hiding (bigNatToInt, bigNatToWord)
import GHC.Num.Integer

type GmpLimb = Word

type GmpLimb# = Word#

type GmpSize = Int

type GmpSize# = Int#

pattern S# :: Int# -> Integer
pattern S# i = IS i

pattern Jp#, Jn# :: BigNat -> Integer
pattern Jp# b <- IP (BN# -> b) where Jp# (BN# b) = IP b
pattern Jn# b <- IN (BN# -> b) where Jn# (BN# b) = IN b

{-# COMPLETE S#, Jp#, Jn# #-}

-- | The greatest common divisor, and what the first number is multiplied with to get it.
gcdExtInteger :: Integer -> Integer -> (# Integer, Integer #)
gcdExtInteger a b = case integerGcde a b of (g, x, _) -> (# g, x #)

powModInteger :: Integer -> Integer -> Integer -> Integer
powModInteger b e m = case integerPowMod# b e (fromInteger (abs m)) of
  (# r | #) -> toInteger r
  (# | _ #) -> 0

-- | 0 if there is none.
recipModInteger :: Integer -> Integer -> Integer
recipModInteger x m = case integerRecipMod# x (fromInteger (abs m)) of
  (# r | #) -> toInteger r
  (# | _ #) -> 0

sqrInteger :: Integer -> Integer
sqrInteger = integerSqr

wordToNegInteger :: Word# -> Integer
wordToNegInteger = integerFromWordNeg#

isValidInteger# :: Integer -> Int#
isValidInteger# = integerCheck#

sizeInBaseInteger :: Integer -> Int# -> Word#
sizeInBaseInteger x b = integerSizeInBase# (int2Word# b) x

sizeInBaseBigNat :: BigNat -> Int# -> Word#
sizeInBaseBigNat (BN# a) b = bigNatSizeInBase# (int2Word# b) a

sizeInBaseWord# :: Word# -> Int# -> Word#
sizeInBaseWord# w b = integerSizeInBase# (int2Word# b) (integerFromWord# w)

exportIntegerToAddr :: Integer -> Addr# -> Int# -> IO Word
exportIntegerToAddr = integerToAddr

exportIntegerToMutableByteArray :: Integer -> MutableByteArray# RealWorld -> Word# -> Int# -> IO Word
exportIntegerToMutableByteArray = integerToMutableByteArray

importIntegerFromAddr :: Addr# -> Word# -> Int# -> IO Integer
importIntegerFromAddr a n = integerFromAddr n a

importIntegerFromByteArray :: ByteArray# -> Word# -> Word# -> Int# -> Integer
importIntegerFromByteArray a at n = integerFromByteArray n a at

exportBigNatToAddr :: BigNat -> Addr# -> Int# -> IO Word
exportBigNatToAddr b = integerToAddr (bigNatToInteger b)

exportBigNatToMutableByteArray :: BigNat -> MutableByteArray# RealWorld -> Word# -> Int# -> IO Word
exportBigNatToMutableByteArray b = integerToMutableByteArray (bigNatToInteger b)

importBigNatFromAddr :: Addr# -> Word# -> Int# -> IO BigNat
importBigNatFromAddr a n big = fmap integerToBigNat (integerFromAddr n a big)

importBigNatFromByteArray :: ByteArray# -> Word# -> Word# -> Int# -> BigNat
importBigNatFromByteArray a at n big = integerToBigNat (integerFromByteArray n a at big)

integerToBigNat :: Integer -> BigNat
integerToBigNat x = BN# (integerToBigNatClamp# x)

-- | The first words of an array.
byteArrayToBigNat# :: ByteArray# -> GmpSize# -> BigNat
byteArrayToBigNat# a n = integerToBigNat (integerFromByteArray (int2Word# (n *# 8#)) a 0## 0#)

wordToBigNat :: Word# -> BigNat
wordToBigNat w = BN# (bigNatFromWord# w)

wordToBigNat2 :: Word# -> Word# -> BigNat
wordToBigNat2 h l = BN# (bigNatFromWord2# h l)

bigNatToInt :: BigNat -> Int#
bigNatToInt (BN# a) = bigNatToInt# a

bigNatToWord :: BigNat -> Word#
bigNatToWord (BN# a) = bigNatToWord# a

bigNatToInteger :: BigNat -> Integer
bigNatToInteger (BN# a) = integerFromBigNat# a

bigNatToNegInteger :: BigNat -> Integer
bigNatToNegInteger (BN# a) = integerFromBigNatNeg# a

indexBigNat# :: BigNat -> GmpSize# -> GmpLimb#
indexBigNat# (BN# a) i = bigNatIndex# a i

sizeofBigNat# :: BigNat -> GmpSize#
sizeofBigNat# (BN# a) = bigNatSize# a

isValidBigNat# :: BigNat -> Int#
isValidBigNat# (BN# a) = bigNatCheck# a

isZeroBigNat :: BigNat -> Bool
isZeroBigNat (BN# a) = bigNatIsZero a

zeroBigNat, oneBigNat :: BigNat
zeroBigNat = bigNatZero
oneBigNat = bigNatOne

plusBigNat, minusBigNat, timesBigNat, quotBigNat, remBigNat, gcdBigNat, andBigNat, orBigNat, xorBigNat :: BigNat -> BigNat -> BigNat
plusBigNat (BN# a) (BN# b) = BN# (bigNatAdd a b)
minusBigNat (BN# a) (BN# b) = BN# (bigNatSubUnsafe a b)
timesBigNat (BN# a) (BN# b) = BN# (bigNatMul a b)
quotBigNat (BN# a) (BN# b) = BN# (bigNatQuot a b)
remBigNat (BN# a) (BN# b) = BN# (bigNatRem a b)
gcdBigNat (BN# a) (BN# b) = BN# (bigNatGcd a b)
andBigNat (BN# a) (BN# b) = BN# (bigNatAnd a b)
orBigNat (BN# a) (BN# b) = BN# (bigNatOr a b)
xorBigNat (BN# a) (BN# b) = BN# (bigNatXor a b)

plusBigNatWord, minusBigNatWord, timesBigNatWord, quotBigNatWord :: BigNat -> GmpLimb# -> BigNat
plusBigNatWord (BN# a) w = BN# (bigNatAddWord# a w)
minusBigNatWord (BN# a) w = BN# (bigNatSubWordUnsafe# a w)
timesBigNatWord (BN# a) w = BN# (bigNatMulWord# a w)
quotBigNatWord (BN# a) w = BN# (bigNatQuotWord# a w)

sqrBigNat :: BigNat -> BigNat
sqrBigNat (BN# a) = BN# (bigNatSqr a)

remBigNatWord, gcdBigNatWord :: BigNat -> GmpLimb# -> Word#
remBigNatWord (BN# a) w = bigNatRemWord# a w
gcdBigNatWord (BN# a) w = bigNatGcdWord# a w

quotRemBigNat :: BigNat -> BigNat -> (# BigNat, BigNat #)
quotRemBigNat (BN# a) (BN# b) = case bigNatQuotRem# a b of (# q, r #) -> (# BN# q, BN# r #)

quotRemBigNatWord :: BigNat -> GmpLimb# -> (# BigNat, GmpLimb# #)
quotRemBigNatWord (BN# a) w = case bigNatQuotRemWord# a w of (# q, r #) -> (# BN# q, r #)

bitBigNat :: Int# -> BigNat
bitBigNat i = BN# (bigNatBit# (int2Word# i))

setBitBigNat, clearBitBigNat, complementBitBigNat, shiftLBigNat, shiftRBigNat :: BigNat -> Int# -> BigNat
setBitBigNat (BN# a) i = BN# (bigNatSetBit# a (int2Word# i))
clearBitBigNat (BN# a) i = BN# (bigNatClearBit# a (int2Word# i))
complementBitBigNat (BN# a) i = BN# (bigNatComplementBit# a (int2Word# i))
shiftLBigNat (BN# a) i = BN# (bigNatShiftL# a (int2Word# i))
shiftRBigNat (BN# a) i = BN# (bigNatShiftR# a (int2Word# i))

testBitBigNat :: BigNat -> Int# -> Bool
testBitBigNat (BN# a) i = isTrue# (bigNatTestBit# a (int2Word# i))

popCountBigNat :: BigNat -> Int#
popCountBigNat (BN# a) = word2Int# (bigNatPopCount# a)

compareBigNat :: BigNat -> BigNat -> Ordering
compareBigNat (BN# a) (BN# b) = bigNatCompare a b

compareBigNatWord :: BigNat -> GmpLimb# -> Ordering
compareBigNatWord (BN# a) w = bigNatCompareWord# a w

eqBigNat :: BigNat -> BigNat -> Bool
eqBigNat (BN# a) (BN# b) = bigNatEq a b

eqBigNat# :: BigNat -> BigNat -> Int#
eqBigNat# (BN# a) (BN# b) = bigNatEq# a b

eqBigNatWord :: BigNat -> GmpLimb# -> Bool
eqBigNatWord (BN# a) w = isTrue# (bigNatEqWord# a w)

eqBigNatWord#, gtBigNatWord# :: BigNat -> GmpLimb# -> Int#
eqBigNatWord# (BN# a) w = bigNatEqWord# a w
gtBigNatWord# (BN# a) w = bigNatGtWord# a w
