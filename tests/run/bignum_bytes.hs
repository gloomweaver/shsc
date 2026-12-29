{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Large numbers from and to bytes, and the older names for them.
import Control.Monad
import Data.Word
import Foreign
import GHC.Exts
import GHC.Integer.GMP.Internals

roundTrip :: Integer -> IO ()
roundTrip n = allocaBytes 64 $ \p@(Ptr a) -> forM_ [False, True] $ \big -> do
  let b = if big then 1# else 0#
  c <- exportIntegerToAddr n a b
  bs <- peekArray (fromIntegral c) (p :: Ptr Word8)
  let !(W# c#) = c
  m <- importIntegerFromAddr a c# b
  print (c, bs, m == abs n)

main :: IO ()
main = do
  mapM_ roundTrip [0, 1, -1, 255, 256, 2 ^ (63 :: Int), 2 ^ (64 :: Int) - 1, -(2 ^ (64 :: Int)), 3 ^ (77 :: Int), 2 ^ (200 :: Int) + 5]
  let p = 2 ^ (127 :: Int) - 1
  print (powModInteger 3 (p - 1) p, powModInteger 7 1000 1000007, recipModInteger 3 p * 3 `mod` p, recipModInteger 4 8)
  print (W# (sizeInBaseInteger (3 ^ (77 :: Int)) 256#), W# (sizeInBaseInteger 1000 10#))
  case gcdExtInteger 240 46 of { (# g, s #) -> print (g, s) }
  print [case n of S# i -> show (I# i); Jp# b -> "+" ++ show (I# (sizeofBigNat# b)); Jn# b -> "-" ++ show (I# (sizeofBigNat# b)) | n <- [5, -7, 2 ^ (70 :: Int), -(2 ^ (130 :: Int))]]
  print (bigNatToInteger (timesBigNat (wordToBigNat 7##) (wordToBigNat2 1## 2##)))
