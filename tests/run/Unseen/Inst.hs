{-# LANGUAGE FlexibleInstances, MultiParamTypeClasses, UndecidableInstances #-}
module Unseen.Inst where

import Unseen.Class

class Small a where
  smaller :: a -> [a]

instance Small Int where
  smaller n = [n - 1 | n > 0]

instance Small a => Uni a where
  un = smaller

instance (Small a, Uni a) => Bi [a] a where
  bi = id
