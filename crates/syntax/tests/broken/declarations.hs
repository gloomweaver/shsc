module Broken where
import Data.Map (Map
import
import qualified Data.Set as

data T = A Int | B { x ::

data = 3

class C a where
  m :: a ->
  n :: a

instance C Int where
  m = 
  n = 4

foo :: Int -> 
foo n = n

) stray

bar :: Int
bar = 1
baz :: 
