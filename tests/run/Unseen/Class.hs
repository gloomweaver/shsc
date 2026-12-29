{-# LANGUAGE MultiParamTypeClasses #-}
module Unseen.Class where

class Uni a where
  un :: a -> [a]

class Uni b => Bi a b where
  bi :: a -> [b]

-- The type of `f' is inferred, for any type with `Uni'. That another module has an
-- instance for all types is not known here.
contexts :: Uni on => on -> [(on, Int)]
contexts x = (x, 0) : f (un x)
  where
    f xs = [(y, n + 1) | c <- xs, (y, n) <- contexts c]

every :: Bi f t => f -> [t]
every x = concatMap (map fst . contexts) (bi x)
