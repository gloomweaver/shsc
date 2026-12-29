{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

import GHC.Exts

look :: (Eq k) => k -> [(k, v)] -> (# (# #) | v #)
look _ [] = (# (# #) | #)
look k ((k', v) : r)
  | k == k' = (# | v #)
  | otherwise = look k r
{-# NOINLINE look #-}

f :: Int -> (# Int# | Double# | (# Char, Int# #) | Int #)
f 0 = (# 7# | | | #)
f 1 = (# | 2.5## | | #)
f 2 = (# | | (# 'c', 9# #) | #)
f n = (# | | | n * 2 #)
{-# NOINLINE f #-}

g :: Int -> String
g n = case f n of
  (# i | | | #) -> "int " ++ show (I# i)
  (# | d | | #) -> "double " ++ show (D# d)
  (# | | (# c, i #) | #) -> show (c, I# i)
  (# | | | x #) -> "last " ++ show x

data T = T (# Int | Bool #)

h :: T -> Int
h (T (# n | #)) = n
h (T (# | b #)) = if b then 1 else 0

main :: IO ()
main = do
  case look 2 [(1, "a"), (2, "b")] of { (# (# #) | #) -> putStrLn "none"; (# | v #) -> putStrLn v }
  case look 3 [(1, "a"), (2, "b")] of { (# _ | #) -> putStrLn "none"; (# | v #) -> putStrLn v }
  mapM_ (putStrLn . g) [0 .. 4]
  print (h (T (# 5 | #)), h (T (# | True #)))
  let go :: Int -> Int -> Int
      go 0 acc = acc
      go n acc = case f (n `mod` 4) of (# i | | | #) -> go (n - 1) (acc + I# i); (# | | (# _, i #) | #) -> go (n - 1) (acc + I# i); _ -> go (n - 1) acc
  print (go 1000000 0)
