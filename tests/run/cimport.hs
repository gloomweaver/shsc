-- Names, types and calls of a C header.
import C "cimport.h" as X
import C "cimport.h" (Vec (..), vec_add, BLUE)
import C "string.h"
import Foreign
import Foreign.C.String

name :: X.Paint -> String
name X.RED = "red"
name X.GREEN = "green"
name BLUE = "blue"
name _ = "?"

plus :: Vec -> Vec -> Vec
plus a b = pureC (vec_add a b)

main :: IO ()
main = do
  print (X.WIDTH :: Int, X.BIG :: Word64, X.NEGATIVE :: Int, X.RATIO :: Double, X.half :: Int)
  putStrLn X.NAME
  print (map name [X.RED, X.GREEN, X.BLUE, X.UNNAMED], X.low + X.high :: Int)
  print (plus X.ORIGIN (Vec 10 20))
  let item = X.Item 65 True 41 (X.Vec 1.5 2.5) [1, 2] [[3, 4], [5]] X.RED nullPtr nullPtr
  i <- X.bump item
  print i
  print (X.item_count i, vec_x (X.item_at i))
  X.length "h\228llo" >>= print
  X.length' "x" >>= print
  withCString "pointer" X.length >>= print
  f <- X.mkCallback (\n _ -> pure (n * 2))
  X.apply f 20 >>= print
  X.call_ops (X.Ops f) 4 >>= print
  freeHaskellFunPtr f
  X.not True >>= print
  X.top >>= print
  X.sum 3 >>= print
  alloca (\p -> X.set p 9 >> peek p) >>= print
  alloca (\p -> poke (castPtr p) (2.5 :: Double) >> X.through p) >>= print
  h <- X.none
  print (h == nullPtr)
  X.small (-3) 5 >>= print
  X.is_null X.NOWHERE >>= print
  X.is_last X.LAST >>= print
  print (sizeOf (undefined :: X.Item), sizeOf (undefined :: X.Either), sizeOf (undefined :: X.Bits), alignment i)
  String.strlen "abc" >>= print
