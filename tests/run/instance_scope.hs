{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-star-is-type #-}

-- Instances whose context names types of its own, dictionaries that need
-- themselves, and equalities that `f x $ y` has to see.
module Main where

import Data.Coerce (coerce)
import Data.Functor.Classes
import Data.Proxy

class Bits s where bits :: proxy s -> Int

data O

data I

instance Bits O where bits _ = 0

instance Bits I where bits _ = 1

data Two a b

data Box w

class Reifies s a | s -> a where reflect :: proxy s -> a

instance (Bits a, Bits b, w ~ Two a b) => Reifies (Box w) Int where
  reflect p = 2 * bits (first p) + bits (second p)
    where
      first :: (w ~ Two a b) => proxy (Box w) -> Proxy a
      first _ = Proxy
      second :: (w ~ Two a b) => proxy (Box w) -> Proxy b
      second _ = Proxy

withBit :: Int -> (forall (s :: *). (Bits s) => Proxy s -> r) -> r
withBit 0 k = k (Proxy :: Proxy O)
withBit _ k = k (Proxy :: Proxy I)

box :: Proxy a -> Proxy b -> Proxy (Box (Two a b))
box _ _ = Proxy

number :: Int -> Int -> Int
number a b = withBit a (\x -> withBit b (\y -> reflect $ box x y))

-- What `a` is follows from the constraint that is given and the one that is wanted.
class Means s a | s -> a

data X a

instance Means (X a) a

given :: forall a r. a -> (forall (s :: *). (Means s a) => Proxy s -> r) -> r
given _ k = k (Proxy :: Proxy (X a))

asked :: (Means s (Maybe b)) => Proxy s -> b -> Int
asked _ _ = 3

learned :: Int
learned = given (pure 'x') (\p -> asked p 'y')

-- `Eq (Fix p a)` needs `Eq (p (Fix p a) a)`, which needs `Eq (Fix p a)`.
newtype Fix p a = In (p (Fix p a) a)

deriving instance (Eq (p (Fix p a) a)) => Eq (Fix p a)

deriving instance (Show (p (Fix p a) a)) => Show (Fix p a)

data ListF r a = Nil | Cons a r deriving (Eq, Show)

same :: (Eq a, forall x y. (Eq x, Eq y) => Eq (p x y)) => Fix p a -> Fix p a -> Bool
same a b = a == b

list :: [a] -> Fix ListF a
list = foldr (\a r -> In (Cons a r)) (In Nil)

-- A newtype around a family.
type family Rep (f :: * -> *)

type instance Rep Maybe = Bool

newtype Wrapped (f :: * -> *) = Wrap (Rep f)

unwrap :: forall f a. (Wrapped f -> a) -> Rep f -> a
unwrap = coerce

turned :: Wrapped Maybe -> Bool
turned (Wrap b) = not b

class Both p where
  both :: ((p ~ (->)) => q (a -> b) r) -> q (p a b) r -> q (p a b) r

instance Both (->) where both f _ = f

each :: (Applicative f, Both p) => ((a -> f a) -> [a] -> f [a]) -> p a (f a) -> [a] -> f [a]
each t = both t $ \_ -> pure

main :: IO ()
main = do
  print [number a b | a <- [0, 1], b <- [0, 1]]
  print (same (list "abc") (list "abc"), same (list [1 :: Int, 2]) (list [1, 3]))
  print (list "ab")
  print (unwrap turned True, learned)
  print (each traverse (\x -> [x, x + 1]) [1 :: Int, 10])
