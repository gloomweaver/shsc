{-# LANGUAGE LexicalNegation #-}
{-# LANGUAGE ViewPatterns #-}
module Main where

f :: Int -> Int
f x = x * 2

g :: Int -> Int -> Int
g -1 y = y
g x y = x - y

data P = P {px :: Int, py :: Int}

k :: P -> Int
k P {px = even -> True, py = y} = y
k P {px = negate -> n} = n

main :: IO ()
main = do
  print (f -3, f -(1 + 2), g -1 5, g 4 -2)
  let x = 7
  print (x - 1, x-1, -x `mod` 4, abs -x, [-x, -1])
  print (map (- 2) [5, 6], abs -(f x), k (P 2 9), k (P 3 9))
