{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Text in UTF-8 in memory. The null character is written as two bytes, so that C
-- code does not stop at it, and it also stands for bytes that are no character.
module GHC.Encoding.UTF8
  ( utf8DecodeCharAddr#,
    utf8DecodeCharPtr,
    utf8DecodeCharByteArray#,
    utf8DecodeByteArray#,
    utf8DecodeForeignPtr,
    utf8CountCharsByteArray#,
    utf8CompareByteArray#,
    utf8EncodePtr,
    utf8EncodeByteArray#,
    utf8EncodedLength,
  )
where

import Data.Bits (shiftR, (.&.), (.|.))
import Data.Char (ord)
import Data.Word (Word8)
import Foreign.Storable (pokeElemOff)
import GHC.Exts
import GHC.ForeignPtr (ForeignPtr, unsafeForeignPtrToPtr, unsafeWithForeignPtr)
import GHC.ST (ST (..), runST)
import GHC.Word (Word8 (..))
import System.IO.Unsafe (unsafeDupablePerformIO)

-- | The character at the start of what the function gives, and its length. Where
-- the bytes are no character, it is the null character, and the length is the
-- number of bytes before the first wrong one. No byte after that one is read.
decode# :: (Int# -> Word8#) -> (# Char#, Int# #)
decode# at
  | isTrue# (x <# 0x80#) = (# chr# x, 1# #)
  | isTrue# (x <# 0xC0#) = wrong 1#
  | isTrue# (x <# 0xE0#) =
      let !a = rest 1#
       in if bad a then wrong 1# else (# chr# (((x -# 0xC0#) *# 64#) +# a), 2# #)
  | isTrue# (x <# 0xF0#) =
      let !a = rest 1#
       in if bad a
            then wrong 1#
            else
              let !b = rest 2#
               in if bad b then wrong 2# else (# chr# (((x -# 0xE0#) *# 4096#) +# (a *# 64#) +# b), 3# #)
  | isTrue# (x <# 0xF8#) =
      let !a = rest 1#
       in if bad a
            then wrong 1#
            else
              let !b = rest 2#
               in if bad b
                    then wrong 2#
                    else
                      let !c = rest 3#
                       in if bad c
                            then wrong 3#
                            else (# chr# (((x -# 0xF0#) *# 262144#) +# (a *# 4096#) +# (b *# 64#) +# c), 4# #)
  | otherwise = wrong 1#
  where
    !x = word2Int# (word8ToWord# (at 0#))
    -- The six bits of a later byte, or something of 64 or more.
    rest :: Int# -> Int#
    rest i = word2Int# (xor# (word8ToWord# (at i)) 0x80##)
    bad :: Int# -> Bool
    bad r = isTrue# (r >=# 64#)
    wrong :: Int# -> (# Char#, Int# #)
    wrong n = (# '\0'#, n #)

-- | The character at an offset from an address, and how many bytes it takes.
utf8DecodeCharAddr# :: Addr# -> Int# -> (# Char#, Int# #)
utf8DecodeCharAddr# a o = decode# (\i -> indexWord8OffAddr# a (o +# i))

-- | The character at an address, and how many bytes it takes.
utf8DecodeCharPtr :: Ptr Word8 -> (Char, Int)
utf8DecodeCharPtr (Ptr a) = case utf8DecodeCharAddr# a 0# of (# c, n #) -> (C# c, I# n)

-- | The character at an offset in an array, and how many bytes it takes.
utf8DecodeCharByteArray# :: ByteArray# -> Int# -> (# Char#, Int# #)
utf8DecodeCharByteArray# a o = decode# (\i -> indexWord8Array# a (o +# i))

-- | All characters of an array.
utf8DecodeByteArray# :: ByteArray# -> [Char]
utf8DecodeByteArray# a = go 0#
  where
    go i
      | isTrue# (i >=# sizeofByteArray# a) = []
      | otherwise = case utf8DecodeCharByteArray# a i of (# c, n #) -> C# c : go (i +# n)

-- | The characters in some bytes, given their offset and number. They are read when
-- they are needed.
utf8DecodeForeignPtr :: ForeignPtr Word8 -> Int -> Int -> [Char]
utf8DecodeForeignPtr fp offset len = go start
  where
    !start = unsafeForeignPtrToPtr fp `plusPtr'` offset
    !end = start `plusPtr'` len
    plusPtr' (Ptr a) (I# n) = Ptr (plusAddr# a n)
    go p
      | p >= end = []
      | otherwise = case unsafeDupablePerformIO (unsafeWithForeignPtr fp (\_ -> pure $! char p)) of
          (c, n) -> c : go (p `plusPtr'` n)
    char p = case utf8DecodeCharPtr p of r@(!_, !_) -> r

-- | The number of characters in an array.
utf8CountCharsByteArray# :: ByteArray# -> Int
utf8CountCharsByteArray# a = go 0# 0
  where
    go i !k
      | isTrue# (i >=# sizeofByteArray# a) = k
      | otherwise = case utf8DecodeCharByteArray# a i of (# _, n #) -> go (i +# n) (k + 1)

-- | Compares texts character by character.
utf8CompareByteArray# :: ByteArray# -> ByteArray# -> Ordering
utf8CompareByteArray# a b = go 0#
  where
    m = sizeofByteArray# a
    n = sizeofByteArray# b
    go i
      | isTrue# (i >=# m) = if isTrue# (i >=# n) then EQ else LT
      | isTrue# (i >=# n) = GT
      | x == y = go (i +# 1#)
      -- The null character is the smallest, although its first byte is not.
      | x == 0xC0 = LT
      | y == 0xC0 = GT
      | otherwise = compare x y
      where
        x = W8# (indexWord8Array# a i)
        y = W8# (indexWord8Array# b i)

bytes :: Char -> [Word8]
bytes c
  | n > 0 && n < 0x80 = [fromIntegral n]
  | n < 0x800 = [0xC0 .|. top 6, low 0]
  | n < 0x10000 = [0xE0 .|. top 12, low 6, low 0]
  | otherwise = [0xF0 .|. top 18, low 12, low 6, low 0]
  where
    n = ord c
    top k = fromIntegral (n `shiftR` k)
    low k = 0x80 .|. (fromIntegral (n `shiftR` k) .&. 0x3F)

-- | Writes a string, which needs 'utf8EncodedLength' bytes.
utf8EncodePtr :: Ptr Word8 -> String -> IO ()
utf8EncodePtr p = go 0 . concatMap bytes
  where
    go _ [] = pure ()
    go i (b : r) = pokeElemOff p i b >> go (i + 1 :: Int) r

data Bytes = Bytes ByteArray#

-- | A string as an array.
utf8EncodeByteArray# :: String -> ByteArray#
utf8EncodeByteArray# str = case made of Bytes a -> a
  where
    !(I# n) = utf8EncodedLength str
    made = runST (ST (\s -> case newByteArray# n s of (# s', a #) -> go a 0# (concatMap bytes str) s'))
    go a _ [] s = case unsafeFreezeByteArray# a s of (# s', b #) -> (# s', Bytes b #)
    go a i (W8# b : r) s = go a (i +# 1#) r (writeWord8Array# a i b s)

-- | How many bytes a string takes.
utf8EncodedLength :: String -> Int
utf8EncodedLength = go 0
  where
    go !n [] = n
    go !n (c : r) = go (n + size (ord c)) r
    size k
      | k > 0 && k < 0x80 = 1
      | k < 0x800 = 2
      | k < 0x10000 = 3
      | otherwise = 4
