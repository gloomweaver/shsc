{-# LANGUAGE DataKinds, TypeFamilies #-}
module KindErrors where

import Data.Kind (Type)

data Nat = Z | S Nat
data Vec (n :: Nat) a = Vec [a]
data T = T (Maybe Maybe)
type P f = f Int
type family F (a :: Type) :: Type
type instance F Maybe = Int
class C f where
  m :: f a -> f

instance Functor Int where
  fmap = undefined
instance Show Maybe where
  show _ = ""

a :: Maybe -> Int
a _ = 1

b :: Vec Int Int -> Int
b _ = 1

c :: Either Int
c = undefined

d :: a -> a Int
d = undefined

e = (Nothing :: Maybe)

-- These are right.
f :: P Maybe -> Vec 'Z Int -> Vec (S Z) Bool -> Int
f _ _ _ = 1
g :: (forall x. f x) -> P f
g x = x
