module Shapes (Shape(Circle, radius), area, module Data, (<+>), Box) where
import Prelude as Data (Maybe(..))
import Prelude
infixr 3 <+>
data Shape = Circle { radius :: Double } | Hidden
newtype Box = Box Int
area, secret :: Shape -> Double
area (Circle r) = r * r
area Hidden = 0
secret = area
(<+>) :: Int -> Int -> Int
(<+>) = (-)
