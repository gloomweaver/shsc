{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE GADTs #-}

module Main where

import Data.Typeable

data F

data T

data Or s a b where
  L :: a -> Or F a b
  R :: b -> Or T a b
  deriving (Typeable)

data N where
  N :: Int -> N
  deriving (Show, Eq)

main :: IO ()
main = print (N 3) >> print (typeOf (L 'a' :: Or F Char Int))
