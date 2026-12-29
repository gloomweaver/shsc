-- Loops over lists that other loops make for them alone.
module Main where

import Control.Monad (forM_, when)
import Data.Char (toUpper)
import Data.IORef
import Data.List (foldl')
import Debug.Trace (trace)

data Tree = Leaf Int | Node Tree Tree

flatten :: Tree -> [Int]
flatten (Leaf n) = [n]
flatten (Node l r) = flatten l ++ flatten r

build :: Int -> Int -> Tree
build lo hi
  | lo == hi = Leaf lo
  | otherwise = Node (build lo mid) (build (mid + 1) hi)
  where mid = (lo + hi) `div` 2

count :: [a] -> Int
count [] = 0
count (_ : xs) = 1 + count xs

down :: Int -> [Int]
down 0 = []
down n = n : down (n - 1)

-- Skips some, stops early and has two ways to go on.
odd3 :: Int -> [Int]
odd3 n
  | n > 60 = [n, n + 1]
  | n `mod` 3 == 0 = odd3 (n + 1)
  | even n = n : odd3 (n + 3)
  | otherwise = n : n * 2 : odd3 (n + 1)

pick :: Int -> [a] -> [a]
pick n xs = if n <= 0 then [] else case xs of { [] -> []; y : ys -> y : pick (n - 2) ys }

data Any = forall a. (Show a) => Any a

shown :: [Any] -> String
shown as = concatMap (\(Any a) -> show a ++ map toUpper (show [a])) as

main :: IO ()
main = do
  print (sum (map (\x -> x * x) (filter even [1 .. 100])) :: Int)
  print (length [() | a <- [1 .. 50 :: Int], b <- [a .. 50], a + b == 50])
  print (sum (flatten (build 1 1000)))
  print (count (down 10), sum (odd3 1), foldr (\x k -> x - k) 0 (odd3 2))
  print (foldl' (flip (:)) [] (pick 9 (map (+ 1) (down 20))))
  -- Nothing beyond what is asked for is touched.
  print (take 3 (map (* 2) (1 : 2 : 3 : undefined)) :: [Int])
  print (any (> 3) (map (+ 1) (3 : error "too far")))
  print (foldr (\x r -> x < 5 && r) True (map (* 2) [1 :: Int ..]))
  print (zip [1 :: Int ..] (takeWhile (/= ' ') "loops and lists"))
  print (sum (take 10 (iterate (* 3) 1)) :: Integer)
  -- An element is computed once, however often it is used.
  print (foldr (\x r -> x + x + r) 0 (map (\x -> trace "once" (x + 1)) [1, 2 :: Int]))
  ref <- newIORef (0 :: Int)
  let act = forM_ (filter odd [1 .. 9]) $ \i -> modifyIORef' ref (+ i)
  act >> act
  readIORef ref >>= print
  forM_ (zip "abc" [n * n | n <- [1 :: Int ..], n /= 2]) $ \(c, n) -> when (c /= 'b') (print (c, n))
  putStrLn (shown [Any (1 :: Int), Any "x", Any (Just 'c')])
  putStrLn (unwords (map show (concat [[x, y] | x <- [1 .. 3 :: Int], let y = x * x, odd (x + y) || x > 1])))
  print [(x, y) | x <- "ab", y <- map fromEnum [False ..]]
