{-# LANGUAGE TypeApplications #-}
import Foreign
import Foreign.C
import Foreign.Marshal.Pool
import Foreign.Marshal.Unsafe
import qualified Foreign.Concurrent as FC
import System.Posix.Types
import System.Mem
import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.IORef
foreign import ccall "wrapper" mkD :: (Double -> Float -> Int8 -> Double) -> IO (FunPtr (Double -> Float -> Int8 -> Double))
foreign import ccall "dynamic" callD :: FunPtr (Double -> Float -> Int8 -> Double) -> Double -> Float -> Int8 -> Double
foreign import ccall "toupper" up :: CInt -> CInt
foreign import ccall "fabsf" absf :: Float -> Float
foreign import ccall "close" c_close :: CInt -> IO CInt
foreign import ccall "wrapper" mkMany :: (Int->Int->Int->Int->Int->Int->Int->Int->Int->Int->IO Int) -> IO (FunPtr (Int->Int->Int->Int->Int->Int->Int->Int->Int->Int->IO Int))
foreign import ccall "dynamic" callMany :: FunPtr (Int->Int->Int->Int->Int->Int->Int->Int->Int->Int->IO Int) -> Int->Int->Int->Int->Int->Int->Int->Int->Int->Int->IO Int
main :: IO ()
main = do
  f <- mkD (\a b c -> a * 2 + realToFrac b + fromIntegral c)
  print (callD f 1.5 0.25 (-3))
  g <- mkMany (\a b c d e f g h i j -> do { let {l = [a,b,c,d,e,f,g,h,i,j]}; print l; return (sum l) })
  callMany g 1 2 3 4 5 6 7 8 9 10 >>= print
  print (toEnum (fromIntegral (up 97)) :: Char, absf (-2.5))
  r <- try (throwErrnoIfMinus1_ "close" (c_close 9999)) :: IO (Either IOException ())
  print r
  alloca $ \p -> do { poke p (0x0102030405060708 :: Word64); bs <- peekArray 8 (castPtr p :: Ptr Word8); print bs }
  xs <- withPool $ \pool -> do { p <- pooledNewArray pool [1.5, 2.5 :: Double]; q <- pooledReallocArray pool p 100; peekArray 2 q }
  print xs
  print (nullPtr `plusPtr` 255 :: Ptr ())
  -- The last pointer may still be on the stack, so ask for all but a few.
  n <- newIORef (0 :: Int)
  let one i = do { p <- malloc :: IO (Ptr Int); fp <- FC.newForeignPtr p (free p >> modifyIORef n (+ 1)); withForeignPtr fp (`poke` i); withForeignPtr fp peek }
  ys <- mapM one [1 .. 100]
  print (sum ys)
  performGC
  threadDelay 1000
  readIORef n >>= print . (> 90)
  withCString "naïve ☃" peekCString >>= putStrLn
  withCStringLen "naïve" (print . snd)
  withCWString "ab☃" peekCWString >>= print
  print (sizeOf (0 :: CLong), alignment (0 :: CShort), maxBound :: CUShort, fromIntegral (300 :: Int) :: CUChar)
  print (unsafeLocalState (with (7::Int) peek), Fd 3, CPid 4)
  fp <- mallocForeignPtr :: IO (ForeignPtr Int32)
  addForeignPtrFinalizer finalizerFree =<< newForeignPtr_ =<< malloc @Int
  withForeignPtr fp $ \p -> poke p 9 >> peek p >>= print
