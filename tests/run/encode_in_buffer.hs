-- Also with -O.
{-# LANGUAGE BangPatterns #-}
-- An encoder that writes each character as two bytes: the value of a shift is used by
-- code that is looked at more than once.
module Main (main) where

import Data.Bits (shiftR)
import Data.Char (chr, ord)
import Data.Word (Word8)
import Foreign.ForeignPtr
import Foreign.Storable

data Progress = Underflow | Overflow | Invalid deriving (Eq, Show)
data Buffer e = Buffer { raw :: !(ForeignPtr e), size :: !Int, left :: !Int, right :: !Int }

readChar :: ForeignPtr Char -> Int -> IO (Char, Int)
readChar p i = withForeignPtr p (\q -> do { c <- peekElemOff q i; return (c, i + 1) })

write :: ForeignPtr Word8 -> Int -> Word8 -> IO ()
write p i w = withForeignPtr p (\q -> pokeByteOff q i w)

encode :: Buffer Char -> Buffer Word8 -> IO (Progress, Buffer Char, Buffer Word8)
encode input@Buffer { raw = iraw, left = ir0, right = iw } output@Buffer { raw = oraw, right = ow0, size = os } =
  let done why !ir !ow = return (why, if ir == iw then input { left = 0, right = 0 } else input { left = ir }, output { right = ow })
      loop !ir !ow
        | ir >= iw = done Underflow ir ow
        | os - ow < 2 = done Overflow ir ow
        | otherwise = do
            (c, ir') <- readChar iraw ir
            case ord c of
              x | x < 0x10000 -> do
                    write oraw ow (fromIntegral x)
                    write oraw (ow + 1) (fromIntegral (x `shiftR` 8))
                    loop ir' (ow + 2)
                | otherwise -> done Invalid ir ow
  in loop ir0 ow0

run :: Int -> String -> IO ()
run n s = do
  i <- mallocForeignPtrArray (length s + 1)
  withForeignPtr i (\p -> mapM_ (uncurry (pokeElemOff p)) (zip [0 ..] s))
  o <- mallocForeignPtrArray n
  (why, a, b) <- encode (Buffer i (length s) 0 (length s)) (Buffer o n 0 0)
  bytes <- withForeignPtr o (\p -> mapM (peekElemOff p) [0 .. right b - 1])
  print (why, left a, right a, bytes)

main :: IO ()
main = do
  run 20 "abc"
  run 20 [chr 0x416, 'x', chr 0x4e2d]
  run 4 "abc"
  run 20 ['a', chr 0x1f600, 'b']
  run 2 ""
