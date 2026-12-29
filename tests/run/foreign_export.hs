import Foreign.C
import Foreign
foreign export ccall "addTwo" add :: CInt -> CInt -> CInt
foreign export ccall "half" halfOf :: Float -> IO Float
foreign export ccall noisy :: CInt -> IO ()
foreign import ccall "addTwo" back :: CInt -> CInt -> IO CInt
foreign import ccall "&half" h :: FunPtr (Float -> IO Float)
foreign import ccall "dynamic" callH :: FunPtr (Float -> IO Float) -> Float -> IO Float
foreign import ccall "noisy" n2 :: CInt -> IO ()
add :: Num a => a -> a -> a
add x y = x + y
halfOf x = return (x / 2)
noisy n = print n
main = do { back 3 4 >>= print; callH h 5 >>= print; n2 5 }
