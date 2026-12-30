module Boot.Chain.B (b) where
import {-# SOURCE #-} Boot.Chain.C (c)

b :: Int -> Int
b n = c (n * 2)
