{-# LANGUAGE TypeFamilies #-}

module Boot.B where

data Forest

instance Show Forest

newtype Box = Box {inner :: Int}

class Named a where name :: a -> String

instance Named Box

sizeB :: Forest -> Int
limit :: Int
shown :: (Show a) => a -> String

type family Elem a
