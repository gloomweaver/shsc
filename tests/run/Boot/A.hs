module Boot.A (Tree (..), sizeA, describe, firstOf) where

import {-# SOURCE #-} Boot.B

data Tree = Leaf | Node Forest

sizeA :: Tree -> Int
sizeA Leaf = 1
sizeA (Node f) = 1 + sizeB f

describe :: Forest -> String
describe f = show f ++ " " ++ shown (limit + 1) ++ " " ++ name (Box 3)

firstOf :: [Elem a] -> (a -> Elem a) -> a -> Elem a
firstOf (x : _) _ _ = x
firstOf [] f a = f a
