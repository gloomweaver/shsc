{-# LANGUAGE ScopedTypeVariables #-}
-- Local functions that `-O` turns into functions at the top level, and ones
-- that have to stay where they are.
module Main where

import qualified Data.Map as M

-- Two functions that call each other and capture a string and a number.
scan :: String -> Int -> String -> Either String (Int, String)
scan end most = plain 0
  where
    plain :: Int -> String -> Either String (Int, String)
    plain n _ | n > most = Left ("too long" ++ end)
    plain n [] = Left end
    plain n (c : cs)
      | c == '"' = Right (n, cs)
      | c == '\\' = slash (n + 1) cs
      | otherwise = plain (n + 1) cs
    slash :: Int -> String -> Either String (Int, String)
    slash _ [] = Left (end ++ " after a slash")
    slash n (_ : cs) = plain (n + 1) cs
{-# NOINLINE scan #-}

-- One inside another; the inner one uses what the outer one captured.
nested :: Int -> Double -> [Int] -> [Double]
nested a d xs = outer xs
  where
    outer [] = [d]
    outer (y : ys) = inner y (y + a) : outer ys
      where
        inner :: Int -> Int -> Double
        inner i k
          | i > 40 = fromIntegral (k + y) * d
          | otherwise = 1 + inner (i * 2 + 1) (k - a)
{-# NOINLINE nested #-}

-- Used as a value too, so it stays an object.
value :: Int -> [Int] -> ([Int], Int)
value a xs = (map f xs, f (f a))
  where
    f 0 = a
    f n = if n > 100 then n - a else f (n * 3 + a)
{-# NOINLINE value #-}

-- With a type of its own and a class.
generic :: forall k v. (Ord k, Show v) => k -> v -> M.Map k v -> [k] -> String
generic k v m = go 0
  where
    go :: Int -> [k] -> String
    go n [] = show n ++ show v
    go n (x : xs)
      | x == k = show v ++ go (n + 1) xs
      | otherwise = maybe "-" show (M.lookup x m) ++ go n xs
{-# NOINLINE generic #-}

-- Too many variables for registers.
many :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
many a b c d e f g h = go h 0
  where
    go 0 s = s + a
    go n s = if even n then odd' (n - 1) (s + b * c) else go (n - 1) (s * d - e)
    odd' 0 s = s - f
    odd' n s = go (n - 1) (s + g `mod` (n + 1))
{-# NOINLINE many #-}

-- A thunk that holds the function.
later :: Int -> Int -> (Int, [Int])
later a b = (go a, [go (b + i) | i <- [1 .. 3]])
  where
    go n = if n > 1000 then a + b else go (n * 2 + b)
{-# NOINLINE later #-}

main :: IO ()
main = do
  print (scan "no end" 20 "abc\\\"def\" rest")
  print (scan "no end" 20 "abc\\")
  print (scan "no end" 20 "abc")
  print (scan "!" 3 "abcdefgh")
  print (nested 3 0.5 [1, 20, 50])
  print (value 7 [0, 5, 200])
  putStrLn (generic 'b' (Just True) (M.fromList [('a', Just False)]) "abcab")
  print (many 1 2 3 4 5 6 7 8, many 8 7 6 5 4 3 2 1)
  print (later 3 4)
