{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- Fixed-width integers, each held in a full Int#.
module Shsc.Sized (Int8 (..), Int16 (..), Int32 (..), Int64 (..), Word8 (..), Word16 (..), Word32 (..), Word64 (..), byteSwap16, byteSwap32, byteSwap64, bitReverse8, bitReverse16, bitReverse32, bitReverse64) where

import Data.Bits
import Shsc.Base

data Int8 = I8# Int#

instance Eq Int8 where
  I8# a == I8# b = isTrue# (a ==# b)
  I8# a /= I8# b = isTrue# (a /=# b)

instance Ord Int8 where
  compare (I8# a) (I8# b) = case (<#) a b of 0# -> case a ==# b of { 0# -> GT; _ -> EQ }; _ -> LT
  I8# a < I8# b = isTrue# ((<#) a b)
  I8# a <= I8# b = isTrue# ((<=#) a b)
  I8# a > I8# b = isTrue# ((<#) b a)
  I8# a >= I8# b = isTrue# ((<=#) b a)

instance Show Int8 where showsPrec p x = showsPrec p (case x of I8# a -> I# a)

instance Read Int8 where readsPrec p s = [(fromInteger x, r) | (x, r) <- readsPrec p s]

instance Bounded Int8 where minBound = I8# -128#; maxBound = I8# 127#

instance Num Int8 where
  I8# a + I8# b = I8# (narrowS8# (a +# b))
  I8# a - I8# b = I8# (narrowS8# (a -# b))
  I8# a * I8# b = I8# (narrowS8# (a *# b))
  negate (I8# a) = I8# (narrowS8# (negateInt# a))
  abs x = if x < 0 then negate x else x
  signum x = if x < 0 then -1 else if x == 0 then 0 else 1
  fromInteger n = case integerToInt n of I# a -> I8# (narrowS8# a)

instance Real Int8 where toRational x = toInteger x :% 1

instance Enum Int8 where
  succ x
    | x /= maxBound = x + 1
    | otherwise = succError "Int8"
  pred x
    | x /= minBound = x - 1
    | otherwise = predError "Int8"
  toEnum i@(I# a)
    | toInteger i >= (-128) && toInteger i <= 127 = I8# a
    | otherwise = errorWithoutStackTrace ("Enum.toEnum{Int8}: tag (" ++ show i ++ ") is outside of bounds " ++ show (minBound :: Int8, maxBound :: Int8))
  fromEnum (I8# a) = I# a
  enumFrom x = enumFromTo x maxBound
  enumFromTo a b = map fromIntegral [fromEnum a .. fromEnum b]
  enumFromThen a b = enumFromThenTo a b (if b >= a then maxBound else minBound)
  enumFromThenTo a b c = map fromIntegral [fromEnum a, fromEnum b .. fromEnum c]

instance Integral Int8 where
  quot x@(I8# a) (I8# b) = case b of 0# -> divZeroError; -1# -> if x == minBound then overflowError else negate x; _ -> I8# (quotInt# a b)
  rem (I8# a) (I8# b) = case b of 0# -> divZeroError; -1# -> 0; _ -> I8# (remInt# a b)
  quotRem x y = if y == 0 then divZeroError else (quot x y, rem x y)
  div x y = let q = quot x y; r = rem x y in if r /= 0 && (r < 0) /= (y < 0) then q - 1 else q
  mod x y = let r = rem x y in if r /= 0 && (r < 0) /= (y < 0) then r + y else r
  divMod x y = if y == 0 then divZeroError else (div x y, mod x y)
  toInteger (I8# a) = IS a

instance Ix Int8 where
  range (m, n) = enumFromTo m n
  unsafeIndex (m, _) i = fromIntegral (i - m)
  inRange (m, n) i = m <= i && i <= n

instance Bits Int8 where
  I8# a .&. I8# b = I8# (andI# a b)
  I8# a .|. I8# b = I8# (orI# a b)
  xor (I8# a) (I8# b) = I8# (xorI# a b)
  complement (I8# a) = I8# (narrowS8# (notI# a))
  zeroBits = 0
  bit i = shiftL 1 i
  testBit x i = (x .&. bit i) /= 0
  bitSizeMaybe _ = Just 8
  isSigned _ = True
  shiftL (I8# a) (I# k) = case k <# 0# of
    0# -> case k >=# 8# of 0# -> I8# (narrowS8# (shlI# a k)); _ -> 0
    _ -> throw Overflow
  shiftR (I8# a) (I# k) = case k <# 0# of
    0# -> case k >=# 8# of 0# -> I8# (sraI# a k); _ -> if isTrue# (a <# 0#) then -1 else 0
    _ -> throw Overflow
  rotate x@(I8# a) (I# k0) = case andI# k0 7# of
    0# -> x
    k -> let m = andI# a 255# in I8# (narrowS8# (orI# (shlI# m k) (srlI# m (8# -# k))))
  popCount (I8# a) = I# (popCnt# (andI# a 255#))

instance FiniteBits Int8 where
  finiteBitSize _ = 8
  countLeadingZeros (I8# a) = I# (clz# (andI# a 255#) -# 56#)
  countTrailingZeros x@(I8# a) = if x == 0 then 8 else I# (ctz# a)

data Int16 = I16# Int#

instance Eq Int16 where
  I16# a == I16# b = isTrue# (a ==# b)
  I16# a /= I16# b = isTrue# (a /=# b)

instance Ord Int16 where
  compare (I16# a) (I16# b) = case (<#) a b of 0# -> case a ==# b of { 0# -> GT; _ -> EQ }; _ -> LT
  I16# a < I16# b = isTrue# ((<#) a b)
  I16# a <= I16# b = isTrue# ((<=#) a b)
  I16# a > I16# b = isTrue# ((<#) b a)
  I16# a >= I16# b = isTrue# ((<=#) b a)

instance Show Int16 where showsPrec p x = showsPrec p (case x of I16# a -> I# a)

instance Read Int16 where readsPrec p s = [(fromInteger x, r) | (x, r) <- readsPrec p s]

instance Bounded Int16 where minBound = I16# -32768#; maxBound = I16# 32767#

instance Num Int16 where
  I16# a + I16# b = I16# (narrowS16# (a +# b))
  I16# a - I16# b = I16# (narrowS16# (a -# b))
  I16# a * I16# b = I16# (narrowS16# (a *# b))
  negate (I16# a) = I16# (narrowS16# (negateInt# a))
  abs x = if x < 0 then negate x else x
  signum x = if x < 0 then -1 else if x == 0 then 0 else 1
  fromInteger n = case integerToInt n of I# a -> I16# (narrowS16# a)

instance Real Int16 where toRational x = toInteger x :% 1

instance Enum Int16 where
  succ x
    | x /= maxBound = x + 1
    | otherwise = succError "Int16"
  pred x
    | x /= minBound = x - 1
    | otherwise = predError "Int16"
  toEnum i@(I# a)
    | toInteger i >= (-32768) && toInteger i <= 32767 = I16# a
    | otherwise = errorWithoutStackTrace ("Enum.toEnum{Int16}: tag (" ++ show i ++ ") is outside of bounds " ++ show (minBound :: Int16, maxBound :: Int16))
  fromEnum (I16# a) = I# a
  enumFrom x = enumFromTo x maxBound
  enumFromTo a b = map fromIntegral [fromEnum a .. fromEnum b]
  enumFromThen a b = enumFromThenTo a b (if b >= a then maxBound else minBound)
  enumFromThenTo a b c = map fromIntegral [fromEnum a, fromEnum b .. fromEnum c]

instance Integral Int16 where
  quot x@(I16# a) (I16# b) = case b of 0# -> divZeroError; -1# -> if x == minBound then overflowError else negate x; _ -> I16# (quotInt# a b)
  rem (I16# a) (I16# b) = case b of 0# -> divZeroError; -1# -> 0; _ -> I16# (remInt# a b)
  quotRem x y = if y == 0 then divZeroError else (quot x y, rem x y)
  div x y = let q = quot x y; r = rem x y in if r /= 0 && (r < 0) /= (y < 0) then q - 1 else q
  mod x y = let r = rem x y in if r /= 0 && (r < 0) /= (y < 0) then r + y else r
  divMod x y = if y == 0 then divZeroError else (div x y, mod x y)
  toInteger (I16# a) = IS a

instance Ix Int16 where
  range (m, n) = enumFromTo m n
  unsafeIndex (m, _) i = fromIntegral (i - m)
  inRange (m, n) i = m <= i && i <= n

instance Bits Int16 where
  I16# a .&. I16# b = I16# (andI# a b)
  I16# a .|. I16# b = I16# (orI# a b)
  xor (I16# a) (I16# b) = I16# (xorI# a b)
  complement (I16# a) = I16# (narrowS16# (notI# a))
  zeroBits = 0
  bit i = shiftL 1 i
  testBit x i = (x .&. bit i) /= 0
  bitSizeMaybe _ = Just 16
  isSigned _ = True
  shiftL (I16# a) (I# k) = case k <# 0# of
    0# -> case k >=# 16# of 0# -> I16# (narrowS16# (shlI# a k)); _ -> 0
    _ -> throw Overflow
  shiftR (I16# a) (I# k) = case k <# 0# of
    0# -> case k >=# 16# of 0# -> I16# (sraI# a k); _ -> if isTrue# (a <# 0#) then -1 else 0
    _ -> throw Overflow
  rotate x@(I16# a) (I# k0) = case andI# k0 15# of
    0# -> x
    k -> let m = andI# a 65535# in I16# (narrowS16# (orI# (shlI# m k) (srlI# m (16# -# k))))
  popCount (I16# a) = I# (popCnt# (andI# a 65535#))

instance FiniteBits Int16 where
  finiteBitSize _ = 16
  countLeadingZeros (I16# a) = I# (clz# (andI# a 65535#) -# 48#)
  countTrailingZeros x@(I16# a) = if x == 0 then 16 else I# (ctz# a)

data Int32 = I32# Int#

instance Eq Int32 where
  I32# a == I32# b = isTrue# (a ==# b)
  I32# a /= I32# b = isTrue# (a /=# b)

instance Ord Int32 where
  compare (I32# a) (I32# b) = case (<#) a b of 0# -> case a ==# b of { 0# -> GT; _ -> EQ }; _ -> LT
  I32# a < I32# b = isTrue# ((<#) a b)
  I32# a <= I32# b = isTrue# ((<=#) a b)
  I32# a > I32# b = isTrue# ((<#) b a)
  I32# a >= I32# b = isTrue# ((<=#) b a)

instance Show Int32 where showsPrec p x = showsPrec p (case x of I32# a -> I# a)

instance Read Int32 where readsPrec p s = [(fromInteger x, r) | (x, r) <- readsPrec p s]

instance Bounded Int32 where minBound = I32# -2147483648#; maxBound = I32# 2147483647#

instance Num Int32 where
  I32# a + I32# b = I32# (narrowS32# (a +# b))
  I32# a - I32# b = I32# (narrowS32# (a -# b))
  I32# a * I32# b = I32# (narrowS32# (a *# b))
  negate (I32# a) = I32# (narrowS32# (negateInt# a))
  abs x = if x < 0 then negate x else x
  signum x = if x < 0 then -1 else if x == 0 then 0 else 1
  fromInteger n = case integerToInt n of I# a -> I32# (narrowS32# a)

instance Real Int32 where toRational x = toInteger x :% 1

instance Enum Int32 where
  succ x
    | x /= maxBound = x + 1
    | otherwise = succError "Int32"
  pred x
    | x /= minBound = x - 1
    | otherwise = predError "Int32"
  toEnum i@(I# a)
    | toInteger i >= (-2147483648) && toInteger i <= 2147483647 = I32# a
    | otherwise = errorWithoutStackTrace ("Enum.toEnum{Int32}: tag (" ++ show i ++ ") is outside of bounds " ++ show (minBound :: Int32, maxBound :: Int32))
  fromEnum (I32# a) = I# a
  enumFrom x = enumFromTo x maxBound
  enumFromTo a b = map fromIntegral [fromEnum a .. fromEnum b]
  enumFromThen a b = enumFromThenTo a b (if b >= a then maxBound else minBound)
  enumFromThenTo a b c = map fromIntegral [fromEnum a, fromEnum b .. fromEnum c]

instance Integral Int32 where
  quot x@(I32# a) (I32# b) = case b of 0# -> divZeroError; -1# -> if x == minBound then overflowError else negate x; _ -> I32# (quotInt# a b)
  rem (I32# a) (I32# b) = case b of 0# -> divZeroError; -1# -> 0; _ -> I32# (remInt# a b)
  quotRem x y = if y == 0 then divZeroError else (quot x y, rem x y)
  div x y = let q = quot x y; r = rem x y in if r /= 0 && (r < 0) /= (y < 0) then q - 1 else q
  mod x y = let r = rem x y in if r /= 0 && (r < 0) /= (y < 0) then r + y else r
  divMod x y = if y == 0 then divZeroError else (div x y, mod x y)
  toInteger (I32# a) = IS a

instance Ix Int32 where
  range (m, n) = enumFromTo m n
  unsafeIndex (m, _) i = fromIntegral (i - m)
  inRange (m, n) i = m <= i && i <= n

instance Bits Int32 where
  I32# a .&. I32# b = I32# (andI# a b)
  I32# a .|. I32# b = I32# (orI# a b)
  xor (I32# a) (I32# b) = I32# (xorI# a b)
  complement (I32# a) = I32# (narrowS32# (notI# a))
  zeroBits = 0
  bit i = shiftL 1 i
  testBit x i = (x .&. bit i) /= 0
  bitSizeMaybe _ = Just 32
  isSigned _ = True
  shiftL (I32# a) (I# k) = case k <# 0# of
    0# -> case k >=# 32# of 0# -> I32# (narrowS32# (shlI# a k)); _ -> 0
    _ -> throw Overflow
  shiftR (I32# a) (I# k) = case k <# 0# of
    0# -> case k >=# 32# of 0# -> I32# (sraI# a k); _ -> if isTrue# (a <# 0#) then -1 else 0
    _ -> throw Overflow
  rotate x@(I32# a) (I# k0) = case andI# k0 31# of
    0# -> x
    k -> let m = andI# a 4294967295# in I32# (narrowS32# (orI# (shlI# m k) (srlI# m (32# -# k))))
  popCount (I32# a) = I# (popCnt# (andI# a 4294967295#))

instance FiniteBits Int32 where
  finiteBitSize _ = 32
  countLeadingZeros (I32# a) = I# (clz# (andI# a 4294967295#) -# 32#)
  countTrailingZeros x@(I32# a) = if x == 0 then 32 else I# (ctz# a)

data Int64 = I64# Int#

instance Eq Int64 where
  I64# a == I64# b = isTrue# (a ==# b)
  I64# a /= I64# b = isTrue# (a /=# b)

instance Ord Int64 where
  compare (I64# a) (I64# b) = case (<#) a b of 0# -> case a ==# b of { 0# -> GT; _ -> EQ }; _ -> LT
  I64# a < I64# b = isTrue# ((<#) a b)
  I64# a <= I64# b = isTrue# ((<=#) a b)
  I64# a > I64# b = isTrue# ((<#) b a)
  I64# a >= I64# b = isTrue# ((<=#) b a)

instance Show Int64 where showsPrec p x = showsPrec p (case x of I64# a -> I# a)

instance Read Int64 where readsPrec p s = [(fromInteger x, r) | (x, r) <- readsPrec p s]

instance Bounded Int64 where minBound = I64# -9223372036854775808#; maxBound = I64# 9223372036854775807#

instance Num Int64 where
  I64# a + I64# b = I64# (a +# b)
  I64# a - I64# b = I64# (a -# b)
  I64# a * I64# b = I64# (a *# b)
  negate (I64# a) = I64# (negateInt# a)
  abs x = if x < 0 then negate x else x
  signum x = if x < 0 then -1 else if x == 0 then 0 else 1
  fromInteger n = case integerToInt n of I# a -> I64# a

instance Real Int64 where toRational x = toInteger x :% 1

instance Enum Int64 where
  succ x
    | x /= maxBound = x + 1
    | otherwise = succError "Int64"
  pred x
    | x /= minBound = x - 1
    | otherwise = predError "Int64"
  toEnum i@(I# a)
    | toInteger i >= (-9223372036854775808) && toInteger i <= 9223372036854775807 = I64# a
    | otherwise = errorWithoutStackTrace ("Enum.toEnum{Int64}: tag (" ++ show i ++ ") is outside of bounds " ++ show (minBound :: Int64, maxBound :: Int64))
  fromEnum (I64# a) = I# a
  enumFrom x = enumFromTo x maxBound
  enumFromTo a b = map fromIntegral [fromEnum a .. fromEnum b]
  enumFromThen a b = enumFromThenTo a b (if b >= a then maxBound else minBound)
  enumFromThenTo a b c = map fromIntegral [fromEnum a, fromEnum b .. fromEnum c]

instance Integral Int64 where
  quot x@(I64# a) (I64# b) = case b of 0# -> divZeroError; -1# -> if x == minBound then overflowError else negate x; _ -> I64# (quotInt# a b)
  rem (I64# a) (I64# b) = case b of 0# -> divZeroError; -1# -> 0; _ -> I64# (remInt# a b)
  quotRem x y = if y == 0 then divZeroError else (quot x y, rem x y)
  div x y = let q = quot x y; r = rem x y in if r /= 0 && (r < 0) /= (y < 0) then q - 1 else q
  mod x y = let r = rem x y in if r /= 0 && (r < 0) /= (y < 0) then r + y else r
  divMod x y = if y == 0 then divZeroError else (div x y, mod x y)
  toInteger (I64# a) = IS a

instance Ix Int64 where
  range (m, n) = enumFromTo m n
  unsafeIndex (m, _) i = fromIntegral (i - m)
  inRange (m, n) i = m <= i && i <= n

instance Bits Int64 where
  I64# a .&. I64# b = I64# (andI# a b)
  I64# a .|. I64# b = I64# (orI# a b)
  xor (I64# a) (I64# b) = I64# (xorI# a b)
  complement (I64# a) = I64# (notI# a)
  zeroBits = 0
  bit i = shiftL 1 i
  testBit x i = (x .&. bit i) /= 0
  bitSizeMaybe _ = Just 64
  isSigned _ = True
  shiftL (I64# a) (I# k) = case k <# 0# of
    0# -> case k >=# 64# of 0# -> I64# (shlI# a k); _ -> 0
    _ -> throw Overflow
  shiftR (I64# a) (I# k) = case k <# 0# of
    0# -> case k >=# 64# of 0# -> I64# (sraI# a k); _ -> if isTrue# (a <# 0#) then -1 else 0
    _ -> throw Overflow
  rotate x@(I64# a) (I# k0) = case andI# k0 63# of
    0# -> x
    k -> let m = a in I64# (orI# (shlI# m k) (srlI# m (64# -# k)))
  popCount (I64# a) = I# (popCnt# a)

instance FiniteBits Int64 where
  finiteBitSize _ = 64
  countLeadingZeros (I64# a) = I# (clz# a -# 0#)
  countTrailingZeros x@(I64# a) = if x == 0 then 64 else I# (ctz# a)

data Word8 = W8# Word#

instance Eq Word8 where
  W8# a == W8# b = isTrue# (eqWord# a b)
  W8# a /= W8# b = isTrue# (word2Int# a /=# word2Int# b)

instance Ord Word8 where
  compare (W8# a) (W8# b) = case ltWord# a b of 0# -> case eqWord# a b of { 0# -> GT; _ -> EQ }; _ -> LT
  W8# a < W8# b = isTrue# (ltWord# a b)
  W8# a <= W8# b = isTrue# (leWord# a b)
  W8# a > W8# b = isTrue# (ltWord# b a)
  W8# a >= W8# b = isTrue# (leWord# b a)

instance Show Word8 where showsPrec p (W8# a) = showsPrec p (W# a)

instance Read Word8 where readsPrec p s = [(fromInteger x, r) | (x, r) <- readsPrec p s]

instance Bounded Word8 where minBound = W8# 0##; maxBound = W8# 255##

instance Num Word8 where
  W8# a + W8# b = W8# (narrowU8# (plusWord# a b))
  W8# a - W8# b = W8# (narrowU8# (minusWord# a b))
  W8# a * W8# b = W8# (narrowU8# (timesWord# a b))
  negate (W8# a) = W8# (narrowU8# (int2Word# (negateInt# (word2Int# a))))
  abs x = x
  signum x = if x == 0 then 0 else 1
  fromInteger n = case integerToInt n of I# a -> W8# (narrowU8# (int2Word# a))

instance Real Word8 where toRational x = toInteger x :% 1

instance Enum Word8 where
  succ x
    | x /= maxBound = x + 1
    | otherwise = succError "Word8"
  pred x
    | x /= minBound = x - 1
    | otherwise = predError "Word8"
  toEnum i@(I# a)
    | i >= 0 && i <= 255 = W8# (int2Word# a)
    | otherwise = errorWithoutStackTrace ("Enum.toEnum{Word8}: tag (" ++ show i ++ ") is outside of bounds " ++ show (minBound :: Word8, maxBound :: Word8))
  fromEnum (W8# a) = I# (word2Int# a)
  enumFrom x = enumFromTo x maxBound
  enumFromTo a b = map fromIntegral [fromEnum a .. fromEnum b]
  enumFromThenTo a b c = map fromIntegral [fromEnum a, fromEnum b .. fromEnum c]
  enumFromThen a b = enumFromThenTo a b (if b >= a then maxBound else minBound)

instance Integral Word8 where
  quot (W8# a) (W8# b) = case word2Int# b of 0# -> divZeroError; _ -> W8# (quotWord# a b)
  rem (W8# a) (W8# b) = case word2Int# b of 0# -> divZeroError; _ -> W8# (remWord# a b)
  quotRem (W8# a) (W8# b) = case word2Int# b of 0# -> divZeroError; _ -> (W8# (quotWord# a b), W8# (remWord# a b))
  div = quot
  mod = rem
  divMod = quotRem
  toInteger (W8# a) = IS (word2Int# a)

instance Ix Word8 where
  range (m, n) = enumFromTo m n
  unsafeIndex (m, _) i = fromIntegral (i - m)
  inRange (m, n) i = m <= i && i <= n

instance Bits Word8 where
  W8# a .&. W8# b = W8# (int2Word# (andI# (word2Int# a) (word2Int# b)))
  W8# a .|. W8# b = W8# (int2Word# (orI# (word2Int# a) (word2Int# b)))
  xor (W8# a) (W8# b) = W8# (int2Word# (xorI# (word2Int# a) (word2Int# b)))
  complement (W8# a) = W8# (narrowU8# (int2Word# (notI# (word2Int# a))))
  zeroBits = 0
  bit i = shiftL 1 i
  testBit x i = (x .&. bit i) /= 0
  bitSizeMaybe _ = Just 8
  isSigned _ = False
  shiftL (W8# a) (I# k) = case k <# 0# of
    0# -> case k >=# 8# of 0# -> W8# (narrowU8# (int2Word# (shlI# (word2Int# a) k))); _ -> 0
    _ -> throw Overflow
  shiftR (W8# a) (I# k) = case k <# 0# of
    0# -> case k >=# 8# of 0# -> W8# (int2Word# (srlI# (word2Int# a) k)); _ -> 0
    _ -> throw Overflow
  unsafeShiftL (W8# a) (I# k) = W8# (narrowU8# (int2Word# (shlI# (word2Int# a) k)))
  unsafeShiftR (W8# a) (I# k) = W8# (int2Word# (srlI# (word2Int# a) k))
  rotate x@(W8# a) (I# k0) = case andI# k0 7# of
    0# -> x
    k -> let m = word2Int# a in W8# (narrowU8# (int2Word# (orI# (shlI# m k) (srlI# m (8# -# k)))))
  popCount (W8# a) = I# (popCnt# (word2Int# a))

instance FiniteBits Word8 where
  finiteBitSize _ = 8
  countLeadingZeros (W8# a) = I# (clz# (word2Int# a) -# 56#)
  countTrailingZeros x@(W8# a) = if x == 0 then 8 else I# (ctz# (word2Int# a))

data Word16 = W16# Word#

instance Eq Word16 where
  W16# a == W16# b = isTrue# (eqWord# a b)
  W16# a /= W16# b = isTrue# (word2Int# a /=# word2Int# b)

instance Ord Word16 where
  compare (W16# a) (W16# b) = case ltWord# a b of 0# -> case eqWord# a b of { 0# -> GT; _ -> EQ }; _ -> LT
  W16# a < W16# b = isTrue# (ltWord# a b)
  W16# a <= W16# b = isTrue# (leWord# a b)
  W16# a > W16# b = isTrue# (ltWord# b a)
  W16# a >= W16# b = isTrue# (leWord# b a)

instance Show Word16 where showsPrec p (W16# a) = showsPrec p (W# a)

instance Read Word16 where readsPrec p s = [(fromInteger x, r) | (x, r) <- readsPrec p s]

instance Bounded Word16 where minBound = W16# 0##; maxBound = W16# 65535##

instance Num Word16 where
  W16# a + W16# b = W16# (narrowU16# (plusWord# a b))
  W16# a - W16# b = W16# (narrowU16# (minusWord# a b))
  W16# a * W16# b = W16# (narrowU16# (timesWord# a b))
  negate (W16# a) = W16# (narrowU16# (int2Word# (negateInt# (word2Int# a))))
  abs x = x
  signum x = if x == 0 then 0 else 1
  fromInteger n = case integerToInt n of I# a -> W16# (narrowU16# (int2Word# a))

instance Real Word16 where toRational x = toInteger x :% 1

instance Enum Word16 where
  succ x
    | x /= maxBound = x + 1
    | otherwise = succError "Word16"
  pred x
    | x /= minBound = x - 1
    | otherwise = predError "Word16"
  toEnum i@(I# a)
    | i >= 0 && i <= 65535 = W16# (int2Word# a)
    | otherwise = errorWithoutStackTrace ("Enum.toEnum{Word16}: tag (" ++ show i ++ ") is outside of bounds " ++ show (minBound :: Word16, maxBound :: Word16))
  fromEnum (W16# a) = I# (word2Int# a)
  enumFrom x = enumFromTo x maxBound
  enumFromTo a b = map fromIntegral [fromEnum a .. fromEnum b]
  enumFromThenTo a b c = map fromIntegral [fromEnum a, fromEnum b .. fromEnum c]
  enumFromThen a b = enumFromThenTo a b (if b >= a then maxBound else minBound)

instance Integral Word16 where
  quot (W16# a) (W16# b) = case word2Int# b of 0# -> divZeroError; _ -> W16# (quotWord# a b)
  rem (W16# a) (W16# b) = case word2Int# b of 0# -> divZeroError; _ -> W16# (remWord# a b)
  quotRem (W16# a) (W16# b) = case word2Int# b of 0# -> divZeroError; _ -> (W16# (quotWord# a b), W16# (remWord# a b))
  div = quot
  mod = rem
  divMod = quotRem
  toInteger (W16# a) = IS (word2Int# a)

instance Ix Word16 where
  range (m, n) = enumFromTo m n
  unsafeIndex (m, _) i = fromIntegral (i - m)
  inRange (m, n) i = m <= i && i <= n

instance Bits Word16 where
  W16# a .&. W16# b = W16# (int2Word# (andI# (word2Int# a) (word2Int# b)))
  W16# a .|. W16# b = W16# (int2Word# (orI# (word2Int# a) (word2Int# b)))
  xor (W16# a) (W16# b) = W16# (int2Word# (xorI# (word2Int# a) (word2Int# b)))
  complement (W16# a) = W16# (narrowU16# (int2Word# (notI# (word2Int# a))))
  zeroBits = 0
  bit i = shiftL 1 i
  testBit x i = (x .&. bit i) /= 0
  bitSizeMaybe _ = Just 16
  isSigned _ = False
  shiftL (W16# a) (I# k) = case k <# 0# of
    0# -> case k >=# 16# of 0# -> W16# (narrowU16# (int2Word# (shlI# (word2Int# a) k))); _ -> 0
    _ -> throw Overflow
  shiftR (W16# a) (I# k) = case k <# 0# of
    0# -> case k >=# 16# of 0# -> W16# (int2Word# (srlI# (word2Int# a) k)); _ -> 0
    _ -> throw Overflow
  unsafeShiftL (W16# a) (I# k) = W16# (narrowU16# (int2Word# (shlI# (word2Int# a) k)))
  unsafeShiftR (W16# a) (I# k) = W16# (int2Word# (srlI# (word2Int# a) k))
  rotate x@(W16# a) (I# k0) = case andI# k0 15# of
    0# -> x
    k -> let m = word2Int# a in W16# (narrowU16# (int2Word# (orI# (shlI# m k) (srlI# m (16# -# k)))))
  popCount (W16# a) = I# (popCnt# (word2Int# a))

instance FiniteBits Word16 where
  finiteBitSize _ = 16
  countLeadingZeros (W16# a) = I# (clz# (word2Int# a) -# 48#)
  countTrailingZeros x@(W16# a) = if x == 0 then 16 else I# (ctz# (word2Int# a))

data Word32 = W32# Word#

instance Eq Word32 where
  W32# a == W32# b = isTrue# (eqWord# a b)
  W32# a /= W32# b = isTrue# (word2Int# a /=# word2Int# b)

instance Ord Word32 where
  compare (W32# a) (W32# b) = case ltWord# a b of 0# -> case eqWord# a b of { 0# -> GT; _ -> EQ }; _ -> LT
  W32# a < W32# b = isTrue# (ltWord# a b)
  W32# a <= W32# b = isTrue# (leWord# a b)
  W32# a > W32# b = isTrue# (ltWord# b a)
  W32# a >= W32# b = isTrue# (leWord# b a)

instance Show Word32 where showsPrec p (W32# a) = showsPrec p (W# a)

instance Read Word32 where readsPrec p s = [(fromInteger x, r) | (x, r) <- readsPrec p s]

instance Bounded Word32 where minBound = W32# 0##; maxBound = W32# 4294967295##

instance Num Word32 where
  W32# a + W32# b = W32# (narrowU32# (plusWord# a b))
  W32# a - W32# b = W32# (narrowU32# (minusWord# a b))
  W32# a * W32# b = W32# (narrowU32# (timesWord# a b))
  negate (W32# a) = W32# (narrowU32# (int2Word# (negateInt# (word2Int# a))))
  abs x = x
  signum x = if x == 0 then 0 else 1
  fromInteger n = case integerToInt n of I# a -> W32# (narrowU32# (int2Word# a))

instance Real Word32 where toRational x = toInteger x :% 1

instance Enum Word32 where
  succ x
    | x /= maxBound = x + 1
    | otherwise = succError "Word32"
  pred x
    | x /= minBound = x - 1
    | otherwise = predError "Word32"
  toEnum i@(I# a)
    | i >= 0 && i <= 4294967295 = W32# (int2Word# a)
    | otherwise = errorWithoutStackTrace ("Enum.toEnum{Word32}: tag (" ++ show i ++ ") is outside of bounds " ++ show (minBound :: Word32, maxBound :: Word32))
  fromEnum (W32# a) = I# (word2Int# a)
  enumFrom x = enumFromTo x maxBound
  enumFromTo a b = map fromIntegral [fromEnum a .. fromEnum b]
  enumFromThenTo a b c = map fromIntegral [fromEnum a, fromEnum b .. fromEnum c]
  enumFromThen a b = enumFromThenTo a b (if b >= a then maxBound else minBound)

instance Integral Word32 where
  quot (W32# a) (W32# b) = case word2Int# b of 0# -> divZeroError; _ -> W32# (quotWord# a b)
  rem (W32# a) (W32# b) = case word2Int# b of 0# -> divZeroError; _ -> W32# (remWord# a b)
  quotRem (W32# a) (W32# b) = case word2Int# b of 0# -> divZeroError; _ -> (W32# (quotWord# a b), W32# (remWord# a b))
  div = quot
  mod = rem
  divMod = quotRem
  toInteger (W32# a) = IS (word2Int# a)

instance Ix Word32 where
  range (m, n) = enumFromTo m n
  unsafeIndex (m, _) i = fromIntegral (i - m)
  inRange (m, n) i = m <= i && i <= n

instance Bits Word32 where
  W32# a .&. W32# b = W32# (int2Word# (andI# (word2Int# a) (word2Int# b)))
  W32# a .|. W32# b = W32# (int2Word# (orI# (word2Int# a) (word2Int# b)))
  xor (W32# a) (W32# b) = W32# (int2Word# (xorI# (word2Int# a) (word2Int# b)))
  complement (W32# a) = W32# (narrowU32# (int2Word# (notI# (word2Int# a))))
  zeroBits = 0
  bit i = shiftL 1 i
  testBit x i = (x .&. bit i) /= 0
  bitSizeMaybe _ = Just 32
  isSigned _ = False
  shiftL (W32# a) (I# k) = case k <# 0# of
    0# -> case k >=# 32# of 0# -> W32# (narrowU32# (int2Word# (shlI# (word2Int# a) k))); _ -> 0
    _ -> throw Overflow
  shiftR (W32# a) (I# k) = case k <# 0# of
    0# -> case k >=# 32# of 0# -> W32# (int2Word# (srlI# (word2Int# a) k)); _ -> 0
    _ -> throw Overflow
  unsafeShiftL (W32# a) (I# k) = W32# (narrowU32# (int2Word# (shlI# (word2Int# a) k)))
  unsafeShiftR (W32# a) (I# k) = W32# (int2Word# (srlI# (word2Int# a) k))
  rotate x@(W32# a) (I# k0) = case andI# k0 31# of
    0# -> x
    k -> let m = word2Int# a in W32# (narrowU32# (int2Word# (orI# (shlI# m k) (srlI# m (32# -# k)))))
  popCount (W32# a) = I# (popCnt# (word2Int# a))

instance FiniteBits Word32 where
  finiteBitSize _ = 32
  countLeadingZeros (W32# a) = I# (clz# (word2Int# a) -# 32#)
  countTrailingZeros x@(W32# a) = if x == 0 then 32 else I# (ctz# (word2Int# a))

data Word64 = W64# Word#

instance Eq Word64 where
  W64# a == W64# b = isTrue# (eqWord# a b)
  W64# a /= W64# b = isTrue# (word2Int# a /=# word2Int# b)

instance Ord Word64 where
  compare (W64# a) (W64# b) = case ltWord# a b of 0# -> case eqWord# a b of { 0# -> GT; _ -> EQ }; _ -> LT
  W64# a < W64# b = isTrue# (ltWord# a b)
  W64# a <= W64# b = isTrue# (leWord# a b)
  W64# a > W64# b = isTrue# (ltWord# b a)
  W64# a >= W64# b = isTrue# (leWord# b a)

instance Show Word64 where showsPrec p (W64# a) = showsPrec p (W# a)

instance Read Word64 where readsPrec p s = [(fromInteger x, r) | (x, r) <- readsPrec p s]

instance Bounded Word64 where minBound = W64# 0##; maxBound = W64# 18446744073709551615##

instance Num Word64 where
  W64# a + W64# b = W64# (plusWord# a b)
  W64# a - W64# b = W64# (minusWord# a b)
  W64# a * W64# b = W64# (timesWord# a b)
  negate (W64# a) = W64# (int2Word# (negateInt# (word2Int# a)))
  abs x = x
  signum x = if x == 0 then 0 else 1
  fromInteger n = case integerToInt n of I# a -> W64# (int2Word# a)

instance Real Word64 where toRational x = toInteger x :% 1

instance Enum Word64 where
  succ x
    | x /= maxBound = x + 1
    | otherwise = succError "Word64"
  pred x
    | x /= minBound = x - 1
    | otherwise = predError "Word64"
  toEnum i@(I# a)
    | i >= 0 = W64# (int2Word# a)
    | otherwise = errorWithoutStackTrace ("Enum.toEnum{Word64}: tag (" ++ show i ++ ") is outside of bounds " ++ show (minBound :: Word64, maxBound :: Word64))
  fromEnum (W64# a) = I# (word2Int# a)
  enumFrom x = enumFromTo x maxBound
  enumFromTo a b = if a > b then [] else go a where go x = x : (if x == b then [] else go (x + 1))
  enumFromThenTo a b c = map fromInteger (enumFromThenTo (toInteger a) (toInteger b) (toInteger c))
  enumFromThen a b = enumFromThenTo a b (if b >= a then maxBound else minBound)

instance Integral Word64 where
  quot (W64# a) (W64# b) = case word2Int# b of 0# -> divZeroError; _ -> W64# (quotWord# a b)
  rem (W64# a) (W64# b) = case word2Int# b of 0# -> divZeroError; _ -> W64# (remWord# a b)
  quotRem (W64# a) (W64# b) = case word2Int# b of 0# -> divZeroError; _ -> (W64# (quotWord# a b), W64# (remWord# a b))
  div = quot
  mod = rem
  divMod = quotRem
  toInteger (W64# a) = integerFromWord (W# a)

instance Ix Word64 where
  range (m, n) = enumFromTo m n
  unsafeIndex (m, _) i = fromIntegral (i - m)
  inRange (m, n) i = m <= i && i <= n

instance Bits Word64 where
  W64# a .&. W64# b = W64# (int2Word# (andI# (word2Int# a) (word2Int# b)))
  W64# a .|. W64# b = W64# (int2Word# (orI# (word2Int# a) (word2Int# b)))
  xor (W64# a) (W64# b) = W64# (int2Word# (xorI# (word2Int# a) (word2Int# b)))
  complement (W64# a) = W64# (int2Word# (notI# (word2Int# a)))
  zeroBits = 0
  bit i = shiftL 1 i
  testBit x i = (x .&. bit i) /= 0
  bitSizeMaybe _ = Just 64
  isSigned _ = False
  shiftL (W64# a) (I# k) = case k <# 0# of
    0# -> case k >=# 64# of 0# -> W64# (int2Word# (shlI# (word2Int# a) k)); _ -> 0
    _ -> throw Overflow
  shiftR (W64# a) (I# k) = case k <# 0# of
    0# -> case k >=# 64# of 0# -> W64# (int2Word# (srlI# (word2Int# a) k)); _ -> 0
    _ -> throw Overflow
  unsafeShiftL (W64# a) (I# k) = W64# (int2Word# (shlI# (word2Int# a) k))
  unsafeShiftR (W64# a) (I# k) = W64# (int2Word# (srlI# (word2Int# a) k))
  rotate x@(W64# a) (I# k0) = case andI# k0 63# of
    0# -> x
    k -> let m = word2Int# a in W64# (int2Word# (orI# (shlI# m k) (srlI# m (64# -# k))))
  popCount (W64# a) = I# (popCnt# (word2Int# a))

instance FiniteBits Word64 where
  finiteBitSize _ = 64
  countLeadingZeros (W64# a) = I# (clz# (word2Int# a) -# 0#)
  countTrailingZeros x@(W64# a) = if x == 0 then 64 else I# (ctz# (word2Int# a))

byteSwap16 :: Word16 -> Word16
byteSwap16 (W16# w) = W16# (srl# (bswap# w) 48#)

byteSwap32 :: Word32 -> Word32
byteSwap32 (W32# w) = W32# (srl# (bswap# w) 32#)

byteSwap64 :: Word64 -> Word64
byteSwap64 (W64# w) = W64# (bswap# w)

bitReverse8 :: Word8 -> Word8
bitReverse8 (W8# w) = W8# (srl# (bitrev# w) 56#)

bitReverse16 :: Word16 -> Word16
bitReverse16 (W16# w) = W16# (srl# (bitrev# w) 48#)

bitReverse32 :: Word32 -> Word32
bitReverse32 (W32# w) = W32# (srl# (bitrev# w) 32#)

bitReverse64 :: Word64 -> Word64
bitReverse64 (W64# w) = W64# (bitrev# w)

srl# :: Word# -> Int# -> Word#
srl# w n = int2Word# (srlI# (word2Int# w) n)

foreign import prim "int_bswap" bswap# :: Word# -> Word#

foreign import prim "int_bitrev" bitrev# :: Word# -> Word#
