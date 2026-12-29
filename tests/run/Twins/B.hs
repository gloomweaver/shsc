{-# LANGUAGE NoFieldSelectors, OverloadedRecordDot #-}
module Twins.B (b, Node (..)) where
import Twins.T
instance Pretty Shape where pretty (Shape n) = "b" ++ show n
data Node = Node {size :: Int, label :: String}
b :: String
b = pretty (Shape 2) ++ show (size (Node 3 "x"))
size :: Node -> Int
size n = n.size * 2
