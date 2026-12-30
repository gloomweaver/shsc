{-# LANGUAGE Haskell2010 #-}

module Main where

import Data.Maybe

(nothing, k) = (Nothing, 3 :: Int)

(as, bs) = (1 : bs, 2 : as) :: ([Int], [Int])

loop :: Int -> ([Maybe a], Int)
loop n = (xs, m) where (xs, m) = if n == 0 then ([], 0) else let (ys, j) = loop (n - 1) in (Nothing : ys, j + 1)

main :: IO ()
main = do
  print (fromMaybe 'x' nothing, fromMaybe True nothing, k)
  print (take 3 as)
  let (e, f) = ([], id)
      (g, h) = (\x -> if False then h x else x, \y -> g y)
  print (length ('a' : e), sum (1 : e), f 'c', f 2)
  print (g 'a', h True)
  let (a, b) = (read "3", show a)
  print (a + 1, b)
  print (length (fst (loop 3)))
