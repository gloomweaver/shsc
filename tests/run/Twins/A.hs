module Twins.A (a) where

import Twins.T

instance Pretty Shape where pretty (Shape n) = "a" ++ show n

a :: String
a = pretty (Shape 1)
