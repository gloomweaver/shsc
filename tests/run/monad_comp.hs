{-# LANGUAGE MonadComprehensions #-}

module Main where

import Data.Maybe (mapMaybe)

half :: Int -> Maybe Int
half n = [n `div` 2 | even n]

both :: Maybe Int -> Maybe Int -> Maybe (Int, Int)
both a b = [(x, z) | x <- a, y <- b, let z = y * 10, x < y]

main :: IO ()
main = do
  print (mapMaybe half [1 .. 8], both (Just 1) (Just 2), both (Just 3) (Just 2))
  print [(x, y) | x <- "ab", y <- [1 :: Int, 2]]
  print =<< [length s | s <- pure "four"]
