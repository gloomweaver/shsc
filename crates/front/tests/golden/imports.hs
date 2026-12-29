module Main where
import Shapes hiding (Box)
import qualified Shapes as S (area)
import Prelude hiding (lookup, Maybe)
lookup = S.area Circle { radius = 2 }
x = 10 <+> 5 <+> 2 :: Int
f m = case m of { Just n | n > 0, let k = n -> k; _ -> - 1 + 2 }
g (radius -> r) = if | r > 1 -> (`div` 2) | otherwise -> (subtract 1)
main = print (lookup, x)
