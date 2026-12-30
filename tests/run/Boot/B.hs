{-# LANGUAGE TypeFamilies #-}

module Boot.B (Elem, Forest (..), Box (..), Named (..), sizeB, limit, shown) where

import Boot.A

newtype Forest = Forest [Tree]

instance Show Forest where
  show (Forest l) = "forest of " ++ show (length l)

type family Elem a

type instance Elem Box = Int

newtype Box = Box {inner :: Int} deriving (Eq)

class Named a where name :: a -> String

instance Named Box where name (Box n) = "box " ++ show n

sizeB :: Forest -> Int
sizeB (Forest l) = sum (map sizeA l)

limit :: Int
limit = 41

shown :: (Show a) => a -> String
shown = show . Just
