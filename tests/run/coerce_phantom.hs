{-# LANGUAGE NoPolyKinds #-}

module Main where

import Data.Coerce

data Tagged i a = End | Tagged a (Tagged i a) deriving (Show)

data Outer i = Outer Int (Tagged i Bool) deriving (Show)

newtype Age = Age Int deriving (Show)

retag :: Tagged i Int -> Tagged j Age
retag = coerce

swap :: Outer i -> Outer (Maybe i)
swap = coerce

main :: IO ()
main = print (retag (Tagged 1 (Tagged 2 End))) >> print (swap (Outer 3 (Tagged True End)))
