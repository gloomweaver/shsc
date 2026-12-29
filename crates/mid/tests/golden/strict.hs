nfib :: Int -> Int
nfib n = if n < 2 then 1 else nfib (n - 1) + nfib (n - 2) + 1
mean :: [Double] -> Double
mean xs = go 0 0 xs where
  go s n [] = s / fromIntegral (n :: Int)
  go s n (y : ys) = go (s + y) (n + 1) ys
main = do
  print (nfib 27)
  print total
  print (mean [1, 2, 3])
-- Not strict: the second argument is only needed in one branch.
{-# NOINLINE lazy #-}
lazy :: Bool -> Int -> Int
lazy c n = if c then n else length (show c) + (if length (show c) > 3 then 0 else n * n)
collatz :: Int -> Int -> Int
collatz n acc | n == 1 = acc
              | even n = collatz (n `div` 2) (acc + 1)
              | otherwise = collatz (3 * n + 1) (acc + 1)
total = lazy True 3 + collatz 27 0 + lazy False 4 + collatz 5 1
