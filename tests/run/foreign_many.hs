-- C functions, callbacks and exports with more arguments than registers.
import C "foreign_many.h" as X
import Data.Int
import Data.Word
import Foreign
import Foreign.C.Types

type Back = CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> Int8 -> Int16 -> Int32 -> Word8 -> Int64 -> CInt -> Double -> IO Int64
type Floats = Float -> Float -> Float -> Float -> Float -> Float -> Float -> Float -> Float -> Float -> Double -> Float -> IO Float

foreign import ccall "wrapper" mkBack :: Back -> IO (FunPtr Back)
foreign import ccall "dynamic" runBack :: FunPtr Back -> Back
foreign import ccall "wrapper" mkFloats :: Floats -> IO (FunPtr Floats)
foreign import ccall "dynamic" runFloats :: FunPtr Floats -> Floats
foreign export ccall "exported_back" back :: Back
foreign export ccall "exported_floats" floats :: Floats
foreign import ccall "&exported_back" backPtr :: FunPtr Back
foreign import ccall "&exported_floats" floatsPtr :: FunPtr Floats

back :: Back
back a b c d e f g h i j k l m n x = do
  print [a, b, c, d, e, f, g, h, n]
  print (i, j, k, l, m, x)
  pure (fromIntegral i + fromIntegral j + fromIntegral k + fromIntegral l + m + fromIntegral n)

floats :: Floats
floats a b c d e f g h i j k l = do
  print [a, b, c, d, e, f, g, h, i, j, realToFrac k, l]
  pure (a + h + i * 10 + j * 100 + realToFrac k * 1000 + l * 10000)

main :: IO ()
main = do
  X.many 1 2 3 4 5 6 7 8 (-9) 10 (-11) 250 (2 ^ 40) True (-13) 0.5 >>= print
  X.floats 1 2 3 4 5 6 7 8 9 10 11 12 >>= print
  p <- mkBack back
  q <- mkFloats floats
  runBack p 1 2 3 4 5 6 7 8 (-9) 10 (-11) 250 (2 ^ 40) (-13) 0.5 >>= print
  runBack backPtr 1 2 3 4 5 6 7 8 (-9) 10 (-11) 250 (2 ^ 40) (-13) 0.5 >>= print
  runFloats q 1 2 3 4 5 6 7 8 9 10 11 12 >>= print
  runFloats floatsPtr 1 2 3 4 5 6 7 8 9 10 11 12 >>= print
  X.call_back (castFunPtr p) >>= print
  X.call_back (castFunPtr backPtr) >>= print
  X.call_floats (castFunPtr q) >>= print
  X.call_floats (castFunPtr floatsPtr) >>= print
