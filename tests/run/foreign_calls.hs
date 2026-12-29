{-# LANGUAGE ForeignFunctionInterface #-}
import Foreign
import Foreign.C
import Control.Monad
foreign import ccall "some_file.c sin" c_sin :: Double -> Double
foreign import ccall "strlen" c_strlen :: CString -> IO CSize
foreign import ccall "stdlib.h qsort" c_qsort :: Ptr CInt -> CSize -> CSize -> FunPtr (Ptr CInt -> Ptr CInt -> IO CInt) -> IO ()
foreign import ccall "wrapper" mk :: (Ptr CInt -> Ptr CInt -> IO CInt) -> IO (FunPtr (Ptr CInt -> Ptr CInt -> IO CInt))
foreign import ccall "dynamic" call :: FunPtr (Double -> Double) -> Double -> Double
foreign import ccall "&cos" p_cos :: FunPtr (Double -> Double)
main :: IO ()
main = do
  print (c_sin 1)
  withCString "héllo" c_strlen >>= print
  f <- mk (\a b -> do x <- peek a; y <- peek b; return (fromIntegral (fromEnum (compare x y) - 1)))
  xs <- withArrayLen [5,3,9,-1,7] $ \n p -> c_qsort p (fromIntegral n) 4 f >> peekArray n p
  print xs
  freeHaskellFunPtr f
  print (call p_cos 0)
  forM_ [1..2000::Int] $ \i -> do
    p <- mallocForeignPtrArray 1000 :: IO (ForeignPtr Int)
    withForeignPtr p $ \q -> poke q i
  s <- newStablePtr (Just 'x')
  deRefStablePtr s >>= print
  freeStablePtr s
