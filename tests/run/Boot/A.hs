module Boot.A (Tree (..), sizeA, describe) where

import {-# SOURCE #-} Boot.B

data Tree = Leaf | Node Forest

sizeA :: Tree -> Int
sizeA Leaf = 1
sizeA (Node f) = 1 + sizeB f

describe :: Forest -> String
describe f = show f ++ " " ++ shown (limit + 1) ++ " " ++ name (Box 3)
