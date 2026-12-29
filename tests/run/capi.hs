{-# LANGUAGE CApiFFI #-}

-- | Macros and constants of C headers.
import Data.Int
import Data.Word
import Foreign
import Foreign.C

foreign import capi "ctype.h toupper" upper :: CInt -> CInt

foreign import capi "math.h value M_PI" piC :: CDouble

foreign import capi "stdint.h value INT8_MIN" int8Min :: Int8

foreign import capi "errno.h value EINTR" eintr :: CInt

foreign import capi "math.h isnan" cIsNaN :: CDouble -> CInt

foreign import capi unsafe "string.h strlen" cLength :: CString -> IO CSize

foreign import capi "stdlib.h free" cFree :: Ptr a -> IO ()

foreign import capi "stdlib.h malloc" cMalloc :: CSize -> IO (Ptr a)

foreign import capi "stdlib.h &free" pFree :: FunPtr (Ptr a -> IO ())

foreign import capi "stdio.h snprintf" format2 :: CString -> CSize -> CString -> CInt -> CDouble -> IO CInt

main :: IO ()
main = do
  print (upper 97, piC, int8Min, Errno eintr == eINTR)
  print (cIsNaN 1.5, cIsNaN (0 / 0) /= 0)
  withCString "hello" cLength >>= print
  p <- cMalloc 8 :: IO (Ptr Word64)
  poke p 77
  peek p >>= print
  cFree p
  print (pFree == nullFunPtr)
  allocaBytes 50 $ \b -> do
    n <- withCString "%d and %.2f" $ \f -> format2 b 50 f 42 2.5
    s <- peekCString b
    print (n, s)
