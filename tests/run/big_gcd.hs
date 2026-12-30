-- Also with -O.
-- The greatest common divisor of large numbers, and fractions that need it.
module Main where

import Data.Int (Int8)
import Data.Ratio (denominator, numerator, (%))
import Numeric.Natural (Natural)

slow :: Integer -> Integer -> Integer
slow a 0 = a
slow a b = slow b (a `rem` b)

numbers :: [Integer]
numbers = take 60 (iterate step 12345678901) ++ [2 ^ k + d | k <- [62, 63, 64, 128, 192 :: Int], d <- [-1, 0, 1]]
  where
    step n = (n * 6364136223846793005 + 1442695040888963407) `mod` (2 ^ (300 :: Int) + 7)

fibs :: [Integer]
fibs = 0 : 1 : zipWith (+) fibs (tail fibs)

main :: IO ()
main = do
  print (and [gcd a b == slow a b | a <- numbers, b <- numbers])
  print (and [gcd (a * c) (b * c) == slow (a * c) (b * c) | a <- take 20 numbers, b <- take 20 numbers, c <- [3 ^ (90 :: Int), 2 ^ (200 :: Int)]])
  print (gcd (fibs !! 900) (fibs !! 1200) == fibs !! 300)
  print [gcd 0 (2 ^ (70 :: Int)), gcd (-(2 ^ (70 :: Int))) 0, gcd (-(6 ^ (40 :: Int))) (-(10 ^ (30 :: Int))), gcd 0 0, gcd (2 ^ (63 :: Int)) (2 ^ (62 :: Int))]
  print (lcm (10 ^ (20 :: Int)) (15 ^ (18 :: Int)) :: Integer)
  print (gcd (12 :: Int) (-18), gcd (minBound :: Int8) 96, gcd (2 ^ (80 :: Int) * 3) (6 ^ (30 :: Int)) :: Natural)
  let h = sum [1 % n | n <- [1 .. 300]] :: Rational
  print (numerator h `mod` 1000000007, denominator h `mod` 1000000007)
