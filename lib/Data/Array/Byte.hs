{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Byte arrays in a box, with the usual instances.
module Data.Array.Byte (ByteArray (..), MutableByteArray (..)) where

import Control.Monad.ST (runST)
import Data.Data
import GHC.Base (Int (..), isTrue#)
import GHC.IsList (IsList (..))
import GHC.Prim
import GHC.ST (ST (..))
import GHC.Word (Word8 (..))
import Numeric (showHex)

-- | Bytes that do not change.
data ByteArray = ByteArray ByteArray#

-- | Bytes that can be written in the state thread `s`.
data MutableByteArray s = MutableByteArray (MutableByteArray# s)

instance Data ByteArray where
  toConstr _ = errorWithoutStackTrace "Data.Array.Byte.ByteArray: toConstr"
  gunfold _ _ = errorWithoutStackTrace "Data.Array.Byte.ByteArray: gunfold"
  dataTypeOf _ = mkNoRepType "Data.Array.Byte.ByteArray"

instance (Typeable s) => Data (MutableByteArray s) where
  toConstr _ = errorWithoutStackTrace "Data.Array.Byte.MutableByteArray: toConstr"
  gunfold _ _ = errorWithoutStackTrace "Data.Array.Byte.MutableByteArray: gunfold"
  dataTypeOf _ = mkNoRepType "Data.Array.Byte.MutableByteArray"

instance Eq (MutableByteArray s) where
  MutableByteArray a == MutableByteArray b = isTrue# (sameMutableByteArray# a b)

size :: ByteArray -> Int
size (ByteArray a) = I# (sizeofByteArray# a)

instance Eq ByteArray where
  a == b = size a == size b && compareBytes a b == EQ

-- | The shorter array comes first; arrays of one size compare byte by byte.
instance Ord ByteArray where
  compare a b = compare (size a) (size b) <> compareBytes a b

compareBytes :: ByteArray -> ByteArray -> Ordering
compareBytes a@(ByteArray x) (ByteArray y) = case size a of
  I# n -> compare (I# (compareByteArrays# x 0# y 0# n)) 0

instance Show ByteArray where
  showsPrec _ a = showString "[" . go (toList a) . showString "]"
    where
      go [] = id
      go [x] = byte x
      go (x : xs) = byte x . showString ", " . go xs
      byte x = showString "0x" . (if x < 16 then showChar '0' else id) . showHex x

build :: Int -> (forall s. MutableByteArray# s -> ST s ()) -> ByteArray
build (I# n) fill =
  runST
    ( ST
        ( \s -> case newByteArray# n s of
            (# s1, m #) -> case fill m of
              ST f -> case f s1 of
                (# s2, _ #) -> case unsafeFreezeByteArray# m s2 of
                  (# s3, a #) -> (# s3, ByteArray a #)
        )
    )

copy :: ByteArray -> MutableByteArray# s -> Int -> ST s ()
copy a@(ByteArray x) m (I# at) = case size a of
  I# n -> ST (\s -> case copyByteArray# x 0# m at n s of s1 -> (# s1, () #))

instance Semigroup ByteArray where
  a <> b
    | size a == 0 = b
    | size b == 0 = a
    | otherwise = build (size a + size b) (\m -> copy a m 0 >> copy b m (size a))
  stimes n a
    | n < 0 = errorWithoutStackTrace "stimes: negative multiplier"
    | otherwise = mconcat (replicate (fromIntegral n) a)

instance Monoid ByteArray where
  mempty = build 0 (\_ -> pure ())
  mconcat l = build (sum (map size l)) (go 0 l)
    where
      go :: Int -> [ByteArray] -> MutableByteArray# s -> ST s ()
      go _ [] _ = pure ()
      go i (x : xs) m = copy x m i >> go (i + size x) xs m

instance IsList ByteArray where
  type Item ByteArray = Word8
  fromList l = fromListN (length l) l
  fromListN n l = build n (go 0 l)
    where
      go :: Int -> [Word8] -> MutableByteArray# s -> ST s ()
      go i [] _
        | i == n = pure ()
        | otherwise = errorWithoutStackTrace "Data.Array.Byte.fromListN: the list has another length"
      go i@(I# k) (W8# x : xs) m
        | i >= n = errorWithoutStackTrace "Data.Array.Byte.fromListN: the list has another length"
        | otherwise = ST (\s -> case writeWord8Array# m k x s of s1 -> (# s1, () #)) >> go (i + 1) xs m
  toList a@(ByteArray x) = [W8# (indexWord8Array# x i) | I# i <- [0 .. size a - 1]]
