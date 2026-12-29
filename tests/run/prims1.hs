{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- GHC's primitive operations: numbers, byte arrays, addresses.
module Main (main) where

import GHC.Exts
import GHC.ST (ST (..), runST)
import GHC.Int
import GHC.Word
import GHC.IO (IO (..))
import Control.Monad (forM_)
import System.Mem (performGC)

data BA = BA ByteArray#

data MBA s = MBA (MutableByteArray# s)

newBA :: Int -> ST s (MBA s)
newBA (I# n) = ST (\s -> case newByteArray# n s of (# t, a #) -> (# t, MBA a #))

freeze :: MBA s -> ST s BA
freeze (MBA a) = ST (\s -> case unsafeFreezeByteArray# a s of (# t, b #) -> (# t, BA b #))

bytes :: BA -> [Word8]
bytes (BA a) = [W8# (indexWord8Array# a i) | I# i <- [0 .. I# (sizeofByteArray# a) - 1]]

fill :: MBA s -> (Int -> Word8) -> ST s ()
fill (MBA a) f = go 0
  where
    !n = I# (sizeofMutableByteArray# a)
    go i@(I# i#)
      | i >= n = pure ()
      | otherwise = case f i of W8# w -> ST (\s -> (# writeWord8Array# a i# w s, () #)) >> go (i + 1)

ramp :: Int -> BA
ramp n = runST (newBA n >>= \a -> fill a (\i -> fromIntegral (i * 37 + 5)) >> freeze a)

numbers :: IO ()
numbers = do
  let ws = [0, 1, 2, 63, 255, 256, 0x8000, 0x12345678, 0x123456789abcdef0, maxBound] :: [Word]
  forM_ ws $ \(W# w) -> print [W# (popCnt# w), W# (clz# w), W# (ctz# w), W# (popCnt8# w), W# (clz8# w), W# (ctz8# w), W# (clz16# w), W# (ctz16# w), W# (clz32# w), W# (ctz32# w)]
  forM_ ws $ \(W# w) -> print [W# (byteSwap# w), W# (narrow16Word# (byteSwap16# w)), W# (byteSwap32# w), W# (bitReverse# w), W# (bitReverse8# w), W# (bitReverse16# w), W# (bitReverse32# w)]
  print [case timesWord2# a b of (# h, l #) -> (W# h, W# l) | W# a <- ws, W# b <- drop 6 ws]
  print [case plusWord2# a b of (# h, l #) -> (W# h, W# l) | W# a <- drop 7 ws, W# b <- drop 7 ws]
  print [case addWordC# a b of (# r, c #) -> (W# r, I# c) | W# a <- drop 7 ws, W# b <- drop 7 ws]
  print [case subWordC# a b of (# r, c #) -> (W# r, I# c) | W# a <- drop 7 ws, W# b <- drop 7 ws]
  print (case quotRemWord2# 5## 77## 1234567## of (# q, r #) -> (W# q, W# r))
  let is = [0, 1, -1, 1000, -98765, maxBound, minBound] :: [Int]
  print [case addIntC# a b of (# r, c #) -> (I# r, isTrue# (c /=# 0#)) | I# a <- is, I# b <- is]
  print [case subIntC# a b of (# r, c #) -> (I# r, isTrue# (c /=# 0#)) | I# a <- is, I# b <- is]
  print [case timesInt2# a b of (# c, h, l #) -> (I# c, I# h, I# l) | I# a <- is, I# b <- is]
  print [case quotRemInt# a 7# of (# q, r #) -> (I# q, I# r) | I# a <- is]
  print [(I8# (intToInt8# a), I16# (intToInt16# a), I32# (intToInt32# a), W8# (wordToWord8# (int2Word# a))) | I# a <- is]
  print [(I8# (plusInt8# a b), I8# (timesInt8# a b), I8# (subInt8# a b)) | I8# a <- [100, -128, 7], I8# b <- [100, -3]]
  print [(W16# (plusWord16# a b), W16# (timesWord16# a b), W16# (subWord16# a b)) | W16# a <- [100, 65535], W16# b <- [100, 9]]
  print [I8# (uncheckedShiftRLInt8# a 2#) | I8# a <- [100, -128, -1]]
  print [W# (pdep# 0x1234## 0xff00ff00ff##), W# (pext# 0x123456789abc## 0xff00ff00ff##), W# (pdep8# 5## 0xaa##)]
  print (W# (uncheckedShiftL# 1## 40#), W# (shiftL# 1## 64#), I# (iShiftRA# -5# 70#))

floats :: IO ()
floats = do
  print (F# (plusFloat# 1.5# 2.25#), F# (divideFloat# 1.0# 3.0#), F# (sqrtFloat# 2.0#), D# (word2Double# 0xffffffffffffffff##))
  print (D# (2.0## **## 0.5##), D# (fmaddDouble# 2.0## 3.0## 4.0##), F# (fnmaddFloat# 2.0# 3.0# 4.0#))
  print (case decodeDouble_Int64# 0.1## of (# m, e #) -> (I64# m, I# e))
  print (case decodeFloat_Int# 0.1# of (# m, e #) -> (I# m, I# e))
  print (case decodeDouble_2Int# -0.1## of (# s, h, l, e #) -> (I# s, W# h, W# l, I# e))
  print [double2Int d | d <- [1.9, -1.9, 1e10]]
  where
    double2Int (D# d) = I# (double2Int# d)

arrays :: IO ()
arrays = do
  let r = ramp 32
      !(BA b) = r
  print (bytes r)
  print (I# (indexIntArray# b 1#), W16# (indexWord16Array# b 3#), I32# (indexInt32Array# b 2#), I8# (indexInt8Array# b 9#))
  print (W32# (indexWord8ArrayAsWord32# b 3#), W# (indexWord8ArrayAsWord# b 5#), D# (indexWord8ArrayAsDouble# b 1#), C# (indexCharArray# b 2#))
  print (bytes (runST (newBA 24 >>= \m@(MBA a) -> fill m (const 0) >> ST (\s -> (# copyByteArray# b 3# a 5# 10# s, () #)) >> freeze m)))
  print (bytes (runST (newBA 24 >>= \m@(MBA a) -> fill m fromIntegral >> ST (\s -> (# copyMutableByteArray# a 3# a 5# 10# s, () #)) >> freeze m)))
  print (bytes (runST (newBA 24 >>= \m@(MBA a) -> fill m fromIntegral >> ST (\s -> (# setByteArray# a 2# 7# 255# s, () #)) >> freeze m)))
  print (bytes (runST (newBA 24 >>= \m@(MBA a) -> fill m fromIntegral >> ST (\s -> (# shrinkMutableByteArray# a 6# s, () #)) >> freeze m)))
  print (bytes (runST (newBA 4 >>= \m@(MBA a) -> fill m fromIntegral >> ST (\s -> case resizeMutableByteArray# a 9# s of (# t, c #) -> (# setByteArray# c 4# 5# 1# t, MBA c #)) >>= freeze)))
  print [signum (I# (compareByteArrays# b i b j n)) | (I# i, I# j, I# n) <- [(0, 0, 32), (0, 1, 5), (7, 3, 4), (3, 3, 0)]]
  x <- IO (\s -> case newByteArray# 16# s of (# t, a #) -> case writeIntArray# a 0# 5# (writeIntArray# a 1# 9# t) of {
    t1 -> case fetchAddIntArray# a 0# 3# t1 of
      (# t2, p #) -> case casIntArray# a 1# 9# 11# t2 of
        (# t3, q #) -> case casIntArray# a 1# 9# 12# t3 of
          (# t4, q2 #) -> case fetchXorIntArray# a 0# 1# t4 of
            (# t5, p2 #) -> case readIntArray# a 0# t5 of (# t6, e #) -> (# t6, [I# p, I# q, I# q2, I# p2, I# e] #)})
  print x

data P = P (MutableByteArray# RealWorld)

pinned :: IO ()
pinned = do
  ps <- mapM (\n@(I# n#) -> IO (\s -> case newAlignedPinnedByteArray# n# 64# s of
          (# t, a #) -> case mutableByteArrayContents# a of p -> case setAddrRange# p n# (n# `andI#` 255#) t of u -> (# u, (n, P a, I# (addr2Int# p)) #))) [1 .. 600]
  print (and [a `rem` 64 == 0 | (_, _, a) <- ps])
  let keep = [p | p@(n, _, _) <- ps, n `rem` 7 == 0]
  performGC
  let junk = sum [length (show i) | i <- [1 .. 200000 :: Int]]
  print junk
  performGC
  ok <- mapM (\(I# n, P a, I# old) -> IO (\s -> case mutableByteArrayContents# a of
          p -> case readWord8OffAddr# p (n -# 1#) s of
            (# t, w #) -> (# t, isTrue# (addr2Int# p ==# old) && W8# w == fromIntegral (I# n) && I# (sizeofMutableByteArray# a) == I# n && isTrue# (isMutableByteArrayPinned# a) #))) keep
  print (length ok, and ok)

data Color = Red | Green | Blue deriving (Show)

main :: IO ()
main = do
  numbers
  floats
  arrays
  pinned
  print [tagToEnum# i :: Color | I# i <- [0, 1, 2]]
  print (tagToEnum# (3# ># 2#) :: Bool, I# (dataToTag# Blue))
  print (I# (cstringLength# "hello"#), C# (indexCharOffAddr# "hello"# 1#))
