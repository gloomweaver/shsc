{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}

-- C gets the address of the first byte of an array.
module Main where

import Foreign.C.Types
import GHC.Exts
import GHC.IO (IO (..))

foreign import ccall unsafe "strlen" lenOf :: ByteArray# -> CSize

foreign import ccall unsafe "memcmp" compareBytes :: ByteArray# -> ByteArray# -> CSize -> IO CInt

foreign import ccall unsafe "memset" fill :: MutableByteArray# RealWorld -> CInt -> CSize -> IO (Ptr ())

data Bytes = Bytes ByteArray#

filled :: Int -> CInt -> IO Bytes
filled (I# n) c = do
  m <- IO (\s -> case newPinnedByteArray# (n +# 1#) s of (# t, a #) -> (# t, Box a #))
  case m of
    Box a -> do
      _ <- fill a 0 (fromIntegral (I# n) + 1)
      _ <- fill a c (fromIntegral (I# n))
      IO (\s -> case unsafeFreezeByteArray# a s of (# t, b #) -> (# t, Bytes b #))

data Box = Box (MutableByteArray# RealWorld)

main :: IO ()
main = do
  Bytes a <- filled 10 97
  Bytes b <- filled 10 98
  print (lenOf a, I# (sizeofByteArray# a), C# (indexCharArray# b 9#))
  x <- compareBytes a b 10
  y <- compareBytes a a 10
  print (signum x, y)
