module Boot.Chain.A (a) where
import {-# SOURCE #-} Boot.Chain.B (b)

a :: Int -> Int
a n = b (n + 1)
