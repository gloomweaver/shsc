{-# LANGUAGE PolyKinds, DataKinds, TypeFamilies, GADTs, RankNTypes #-}
module Kinds where

import Data.Kind

data Fix f = In (f (Fix f))
newtype Compose f g a = Compose (f (g a))
data Proxy a = Proxy
data HFix h a = HIn (h (HFix h) a)
data Tree f a = Leaf | Node a (Forest f a)
data Forest f a = Forest (f (Tree f a))
data Rec f l where
  Nil :: Rec f '[]
  Cons :: f x -> Rec f xs -> Rec f (x ': xs)
data Some c = forall a. (c a) => Some a
newtype Nat f g = Nat (forall x. f x -> g x)
type Pair f = f Int Bool
type Both c d a = (c a, d a)

class Trans t where
  lift :: (Monad m) => m a -> t m a
class (Trans t) => Under t where
  type Below t a
  under :: t Maybe (Below t a) -> a
class Cat c where
  ident :: c a a
  (.>) :: c a b -> c b d -> c a d
class Empty a
