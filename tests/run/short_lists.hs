-- Also with -O.
-- Loops over lists that are written out in the program, and functions that got some
-- of their arguments before a loop.
module Main where

import Control.Monad (forM_, guard)
import Debug.Trace (trace)

data Rose = Rose Int [Rose]

-- Goes through the list, but may start over with a longer one.
bounce :: Int -> [Int] -> Int
bounce 0 xs = length xs
bounce n [] = bounce (n - 1) [n, n + 1]
bounce n (x : xs) = if even x then bounce n xs else bounce (n - 1) (x : n : xs)

-- Goes through two at once.
both :: [Int] -> [Int] -> [Int]
both (x : xs) (y : ys) = x * y : both xs ys
both _ _ = []

evens, odds :: [Int] -> Int
evens [] = 0
evens (x : xs) = x + odds xs
odds [] = 100
odds (_ : xs) = evens xs

total :: Rose -> Int
total (Rose n ts) = n + sum (map total ts)

divides :: Int -> Int -> Bool
divides n x = x `mod` n == 0

keep :: Int -> [Int] -> [Int]
keep n xs = let p = divides n in [x | x <- xs, p x, not (p (x + 1))]

pick :: [Int] -> [(Int, Int)]
pick s = do
  a <- return 3
  b <- s
  c <- [a, b]
  guard (c /= 2)
  return (b, c)

main :: IO ()
main = do
  n <- return (length "seven..")
  print (sum [n, n * 2, n * 3], product [fromIntegral n, 0.5, 4 :: Double])
  print (foldr (-) 1 [n, 2, 3], foldl (-) 1 [n, 2, 3], maximum [3, n, 5])
  print (take 5 (cycle [n, 1]), let xs = n : 2 : xs in take 5 (map (+ 1) xs))
  print (sum [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, n])
  print (bounce 4 [1, 2, 3], bounce 3 [], bounce n [n])
  print (both [n, 2] [3, 4, undefined], both [] undefined, evens [n, 1, 2], evens [n, 1])
  print (total (Rose 1 [Rose n [], Rose 3 [Rose 4 []]]))
  print (keep 3 [1 .. 20], pick [1, 2, n])
  -- What is not looked at is not evaluated, and the rest once and in order.
  print (length [undefined, error "no", n], fst (head [(n, undefined)]), or [n > 3, undefined])
  print (sum [trace "one" n, trace "two" (n + 1)])
  let shared = trace "once" (n * n)
  print (sum [shared, shared, shared], [x | Just x <- [Just n, Nothing, Just 4]])
  print (takeWhile (< n) [1, 5, n, undefined], [1, 2] ++ [n] ++ [], concat [[n], [], [8, 9]])
  forM_ [("a", n), ("b", 2)] $ \(s, k) -> putStrLn (s ++ show k)
  mapM_ print [Left n, Right 'x']
