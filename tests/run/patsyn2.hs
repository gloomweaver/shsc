{-# LANGUAGE PatternSynonyms, ScopedTypeVariables, TypeApplications, TypeAbstractions, GADTs, ViewPatterns #-}
module Main where

import Data.List (sortBy)

data Some where
  Some :: forall a. (Show a, Num a) => a -> [a] -> Some

total :: Some -> String
total (Some @t x xs) = show (go (x : xs))
  where
    go :: [t] -> t
    go = foldr (+) 0

firsts :: [(Int, b)] -> [b]
firsts = \(ps :: [(Int, c)]) ->
  let second :: (Int, c) -> c
      second (_, y) = y
  in map second ps

names :: [a] -> Int
names (xs :: [e]) = length (twice xs)
  where
    twice :: [e] -> [e]
    twice ys = ys ++ ys

pattern MyJust x <- Just x where MyJust = Just

pattern Nil = [] :: [a]

pattern Pair' :: forall a b. a -> b -> (a, b)
pattern Pair' a b = (a, b)

both (Pair' @x @y a b) = (idx a, b)
  where
    idx :: x -> x
    idx z = z

main :: IO ()
main = do
  putStrLn (total (Some (1 :: Int) [2, 3]))
  putStrLn (total (Some 1.5 [2 :: Double]))
  print (firsts [(1, 'a'), (2, 'b')], names "abc")
  print (MyJust 'x', [x | MyJust x <- [Just 1, Nothing, Just (3 :: Int)]])
  print (case "" of { Nil -> True; _ -> False }, length (Nil :: [Int]))
  print (both ('a', True))
