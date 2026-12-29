module Exprs (module Exprs, T(..), C(m, n), (+++)) where
import qualified Data.Map as M (Map, lookup)
import Data.List hiding (insert, (\\))
infixr 5 +++, `op`
(+++), op :: [a] -> [a] -> [a]
xs +++ ys = foldr (:) ys xs
(f `op` g) x = f (g x)
a = - x ^ 2 + (-1) - negate (- y)
b = (subtract 1, (+ 1), (1 +), (`op` 2), (x `op`), (,) 1, (,,), (- 1), (a !), ())
c = [1, 3 .. 9] ++ [1 ..] ++ ['a' .. 'z'] ++ [x | Just x <- ys, let z = x, z > 1]
d r = r { M.f = 1, g = 2 } + f T { h = 3 } T {}
e = \ ~(a, b) xs@(x : _) !z [p, 'c', "s"] -> if a then b else case x of { -1 -> x; 2.5 | a, Just q <- z -> 1 | otherwise -> 2 where { w = 1 } }
(p, q) | True = (1, 2)
Just v = Nothing
x ! y = x :: Int
f 0 (x :| y : zs) T { h = k, g } = do
  let a = 1
      b = 2
  z <- a
  if z
    then b
    else c
  return $ \case
    [] -> 1
g = let y = 1; z = 2 in y + z where { }
