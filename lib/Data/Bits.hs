{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | Working with the bits of numbers.
module Data.Bits (Bits (..), FiniteBits (..), And (..), Ior (..), Xor (..), Iff (..), oneBits, toIntegralSized, bitDefault, testBitDefault, popCountDefault, (.^.), (.>>.), (.<<.), (!>>.), (!<<.)) where

import Data.Functor.Const (Const (..))
import Data.Functor.Identity (Identity (..))
import Shsc.Base

infixl 8 `shift`, `rotate`, `shiftL`, `shiftR`, `rotateL`, `rotateR`, .>>., .<<., !>>., !<<.

infixl 7 .&.

infixl 6 `xor`, .^.

infixl 5 .|.

-- | Types whose bits can be reached. Bit 0 is the lowest one.
class (Eq a) => Bits a where
  -- | Bits that are set in both.
  --
  -- >>> 12 .&. 10
  -- 8
  (.&.) :: a -> a -> a

  -- | Bits that are set in at least one.
  --
  -- >>> 12 .|. 10
  -- 14
  (.|.) :: a -> a -> a

  -- | Bits that are set in exactly one.
  --
  -- >>> 12 `xor` 10
  -- 6
  xor :: a -> a -> a

  -- | Turns all bits around.
  complement :: a -> a

  -- | Shifts to the left, or to the right for a negative number.
  shift :: a -> Int -> a

  -- | Like 'shift', and what falls out on one side comes in on the other.
  rotate :: a -> Int -> a

  -- | No bit set.
  zeroBits :: a

  -- | Only this bit set.
  --
  -- >>> bit 4 :: Int
  -- 16
  bit :: Int -> a

  -- | Sets a bit.
  setBit :: a -> Int -> a

  -- | Clears a bit.
  clearBit :: a -> Int -> a

  -- | Turns a bit around.
  complementBit :: a -> Int -> a

  -- | Is this bit set?
  --
  -- >>> testBit 5 0
  -- True
  testBit :: a -> Int -> Bool

  -- | The number of bits, or 'Nothing' for types without a limit.
  bitSizeMaybe :: a -> Maybe Int

  bitSize :: a -> Int

  -- | Can the type hold negative numbers?
  isSigned :: a -> Bool

  -- | Shifts to the left. The number must not be negative.
  --
  -- >>> 1 `shiftL` 10
  -- 1024
  shiftL :: a -> Int -> a

  -- | Like 'shiftL', without a check. The number must be less than the size of the type.
  unsafeShiftL :: a -> Int -> a

  -- | Shifts to the right. Of a negative number the sign stays.
  shiftR :: a -> Int -> a

  -- | Like 'shiftR', without a check. The number must be less than the size of the type.
  unsafeShiftR :: a -> Int -> a

  -- | Rotates to the left.
  rotateL :: a -> Int -> a

  -- | Rotates to the right.
  rotateR :: a -> Int -> a

  -- | The number of bits that are set.
  --
  -- >>> popCount 255
  -- 8
  popCount :: a -> Int

  shift x n
    | n >= 0 = shiftL x n
    | otherwise = shiftR x (negate n)
  rotate x n
    | n == 0 = x
    | n < 0 = rotateR x (negate n)
    | otherwise = rotateL x n
  zeroBits = clearBit (bit 0) 0
  setBit x i = x .|. bit i
  clearBit x i = x .&. complement (bit i)
  complementBit x i = x `xor` bit i
  bitSize b = case bitSizeMaybe b of
    Just n -> n
    Nothing -> errorWithoutStackTrace "bitSize is undefined"
  shiftL x i = shift x i
  shiftR x i = shift x (negate i)
  unsafeShiftL = shiftL
  unsafeShiftR = shiftR
  rotateL x i = rotate x i
  rotateR x i = rotate x (negate i)

-- | Types with a fixed number of bits.
class (Bits b) => FiniteBits b where
  -- | The number of bits. The argument is not evaluated.
  finiteBitSize :: b -> Int

  -- | The number of zeros above the highest bit that is set.
  countLeadingZeros :: b -> Int

  -- | The number of zeros below the lowest bit that is set.
  --
  -- >>> countTrailingZeros (8 :: Int)
  -- 3
  countTrailingZeros :: b -> Int

  countLeadingZeros x = (w - 1) - go (w - 1)
    where
      go i
        | i < 0 = i
        | testBit x i = i
        | otherwise = go (i - 1)
      w = finiteBitSize x
  countTrailingZeros x = go 0
    where
      go i
        | i >= w = i
        | testBit x i = i
        | otherwise = go (i + 1)
      w = finiteBitSize x

bitDefault :: (Bits a, Num a) => Int -> a
bitDefault i = 1 `shiftL` i

testBitDefault :: (Bits a, Num a) => a -> Int -> Bool
testBitDefault x i = (x .&. bit i) /= 0

popCountDefault :: (Bits a, Num a) => a -> Int
popCountDefault = go 0
  where
    go c w
      | w == 0 = c
      | otherwise = c `seq` go (c + 1) (w .&. (w - 1))

-- | 'xor' as an operator.
(.^.) :: (Bits a) => a -> a -> a
(.^.) = xor

(.>>.), (.<<.), (!>>.), (!<<.) :: (Bits a) => a -> Int -> a
(.>>.) = shiftR
(.<<.) = shiftL
(!>>.) = unsafeShiftR
(!<<.) = unsafeShiftL

-- | Converts between types of whole numbers, or gives 'Nothing' if the number does not fit.
--
-- >>> toIntegralSized 300 :: Maybe Word8
-- Nothing
toIntegralSized :: (Integral a, Integral b, Bits a, Bits b) => a -> Maybe b
toIntegralSized x = let y = fromIntegral x in if toInteger x == toInteger y then Just y else Nothing

overflow :: a
overflow = throw Overflow

instance Bits Int where
  I# a .&. I# b = I# (andI# a b)
  I# a .|. I# b = I# (orI# a b)
  xor (I# a) (I# b) = I# (xorI# a b)
  complement (I# a) = I# (notI# a)
  zeroBits = 0
  bit i = shiftL 1 i
  testBit x i = (x .&. bit i) /= 0
  bitSizeMaybe _ = Just 64
  isSigned _ = True
  shiftL (I# a) (I# n) = case n <# 0# of
    0# -> case n >=# 64# of 0# -> I# (shlI# a n); _ -> 0
    _ -> overflow
  shiftR (I# a) (I# n) = case n <# 0# of
    0# -> case n >=# 64# of 0# -> I# (sraI# a n); _ -> if isTrue# (a <# 0#) then -1 else 0
    _ -> overflow
  unsafeShiftL (I# a) (I# n) = I# (shlI# a n)
  unsafeShiftR (I# a) (I# n) = I# (sraI# a n)
  rotate (I# a) (I# n) = case andI# n 63# of
    0# -> I# a
    k -> I# (orI# (shlI# a k) (srlI# a (64# -# k)))
  popCount (I# a) = I# (popCnt# a)

instance FiniteBits Int where
  finiteBitSize _ = 64
  countLeadingZeros (I# a) = I# (clz# a)
  countTrailingZeros (I# a) = I# (ctz# a)

instance Bits Word where
  W# a .&. W# b = W# (int2Word# (andI# (word2Int# a) (word2Int# b)))
  W# a .|. W# b = W# (int2Word# (orI# (word2Int# a) (word2Int# b)))
  xor (W# a) (W# b) = W# (int2Word# (xorI# (word2Int# a) (word2Int# b)))
  complement (W# a) = W# (int2Word# (notI# (word2Int# a)))
  zeroBits = 0
  bit i = shiftL 1 i
  testBit x i = (x .&. bit i) /= 0
  bitSizeMaybe _ = Just 64
  isSigned _ = False
  shiftL (W# a) (I# n) = case n <# 0# of
    0# -> case n >=# 64# of 0# -> W# (int2Word# (shlI# (word2Int# a) n)); _ -> 0
    _ -> overflow
  shiftR (W# a) (I# n) = case n <# 0# of
    0# -> case n >=# 64# of 0# -> W# (int2Word# (srlI# (word2Int# a) n)); _ -> 0
    _ -> overflow
  rotate (W# a) (I# n) = case andI# n 63# of
    0# -> W# a
    k -> W# (int2Word# (orI# (shlI# (word2Int# a) k) (srlI# (word2Int# a) (64# -# k))))
  popCount (W# a) = I# (popCnt# (word2Int# a))

instance FiniteBits Word where
  finiteBitSize _ = 64
  countLeadingZeros (W# a) = I# (clz# (word2Int# a))
  countTrailingZeros (W# a) = I# (ctz# (word2Int# a))

instance Bits Bool where
  (.&.) = (&&)
  (.|.) = (||)
  xor = (/=)
  complement = not
  shift x 0 = x
  shift _ _ = False
  rotate x _ = x
  bit i = i == 0
  testBit x i = x && i == 0
  bitSizeMaybe _ = Just 1
  isSigned _ = False
  popCount False = 0
  popCount True = 1
  zeroBits = False

instance FiniteBits Bool where finiteBitSize _ = 1

instance Bits Integer where
  a .&. b = big bigAnd# a b
  a .|. b = big bigOr# a b
  xor a b = big bigXor# a b
  complement a = negate a - 1
  zeroBits = 0
  bit i = shiftL 1 i
  testBit x i = odd (shiftR x i)
  bitSizeMaybe _ = Nothing
  isSigned _ = True
  shiftL x n = if n < 0 then overflow else integerShiftL x n
  shiftR x n = if n < 0 then overflow else integerShiftR x n
  rotate x i = shift x i
  popCount x
    | x < 0 = negate (popCount (complement x)) - 1
    | otherwise = go 0 x
    where
      go c 0 = c
      go c n = let c' = c + popCount (fromInteger n :: Int) in c' `seq` go c' (integerShiftR (if fromInteger n < (0 :: Int) then n else n) 64)

big :: (BigInt# -> BigInt# -> BigInt#) -> Integer -> Integer -> Integer
big op a b = norm# (op (toBig# a) (toBig# b))

-- | All bits set.
oneBits :: (FiniteBits a) => a
oneBits = complement zeroBits

deriving newtype instance (Bits a) => Bits (Identity a)

deriving newtype instance (FiniteBits a) => FiniteBits (Identity a)

deriving newtype instance (Bits a) => Bits (Const a b)

deriving newtype instance (FiniteBits a) => FiniteBits (Const a b)

-- | Numbers joined by '(.&.)'.
newtype And a = And {getAnd :: a}
  deriving newtype (Bounded, Enum, Bits, FiniteBits, Eq)
  deriving stock (Show, Read)

instance (Bits a) => Semigroup (And a) where And x <> And y = And (x .&. y)

instance (FiniteBits a) => Monoid (And a) where mempty = And oneBits

-- | Numbers joined by '(.|.)'.
newtype Ior a = Ior {getIor :: a}
  deriving newtype (Bounded, Enum, Bits, FiniteBits, Eq)
  deriving stock (Show, Read)

instance (Bits a) => Semigroup (Ior a) where Ior x <> Ior y = Ior (x .|. y)

instance (Bits a) => Monoid (Ior a) where mempty = Ior zeroBits

-- | Numbers joined by 'xor'.
newtype Xor a = Xor {getXor :: a}
  deriving newtype (Bounded, Enum, Bits, FiniteBits, Eq)
  deriving stock (Show, Read)

instance (Bits a) => Semigroup (Xor a) where Xor x <> Xor y = Xor (x `xor` y)

instance (Bits a) => Monoid (Xor a) where mempty = Xor zeroBits

-- | True where both bits are the same.
newtype Iff a = Iff {getIff :: a}
  deriving newtype (Bounded, Enum, Bits, FiniteBits, Eq)
  deriving stock (Show, Read)

instance (FiniteBits a) => Semigroup (Iff a) where Iff x <> Iff y = Iff (complement (x `xor` y))

instance (FiniteBits a) => Monoid (Iff a) where mempty = Iff oneBits
