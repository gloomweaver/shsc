-- Also with -O.
-- Calls in loops that give the same in each round are made once, and only if needed.
module Main where

import Control.Monad (forM_, when)
import Debug.Trace (trace)

expand :: String -> [String]
expand "" = trace "end" [""]
expand (c : cs) = [d : z | d <- [c, succ c], z <- expand cs]

weigh :: Int -> [Int] -> Int
weigh k xs = trace ("weigh " ++ show k) (foldr (\x n -> (n * 3 + x) `mod` 1009) k xs)
{-# NOINLINE weigh #-}

-- Not looked at for an empty list, once for others.
scale :: Int -> [Int] -> [Int] -> [Int]
scale k ws = go
  where
    go [] = []
    go (y : ys) = y * weigh k ws : go ys

-- Only the last round needs it.
final :: Int -> [Int] -> [Int] -> Int
final k ws = go 0
  where
    go n [] = n + weigh k ws
    go n (y : ys) = go (n + y) ys

-- Fails in a round that does not come.
careful :: [Int] -> [Int] -> [Int]
careful ws ys = [if y > 100 then boom ws else y | y <- ys]

boom :: [Int] -> Int
boom ws = if sum ws > 0 then error "boom" else 1
{-# NOINLINE boom #-}

nested :: [Int] -> [Int] -> [(Int, Int)]
nested as bs = [(a + b, c) | a <- as, b <- bs, let c = weigh a bs + weigh 7 as, even (b + c)]

poly :: (Show a) => a -> [b] -> [(String, b)]
poly a = foldr (\b r -> (concatMap show [a, a], b) : r) []

main :: IO ()
main = do
  n <- return (length "four")
  print (length (concat (expand (replicate n 'a'))))
  print (scale n [1, 2, n] [], scale n [1, 2, n] [5, 6, 7])
  print (final (n + 1) [n] [1, 2, 3])
  print (careful [n] [1, 2, n])
  print (nested [1, n] [2, 3, n])
  print (poly n "xyz", poly 'c' [1, n])
  forM_ [1 .. n] $ \i -> when (even i) (print (i, weigh 9 [n]))
