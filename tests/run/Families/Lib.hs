{-# LANGUAGE TypeFamilies #-}

module Families.Lib where

data family Store a

class Stored a where
  put :: [a] -> Store a
  size :: Store a -> Int
