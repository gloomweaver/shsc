module Main where

newtype N = N Int

instance Show N where
  show (N n) = "N" ++ show n

{-# NOINLINE one #-}
one :: N
one = N 1

{-# NOINLINE two #-}
two :: N
two = N 2

main :: IO ()
main = print [one, two]
