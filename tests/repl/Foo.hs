module Foo where
import Data.List
data Shape = Circle { radius :: Double } | Square Double deriving (Show, Eq)
area :: Shape -> Double
area (Circle r) = 3 * r * r
area (Square s) = s * s
xs = [3,1,2] :: [Int]
