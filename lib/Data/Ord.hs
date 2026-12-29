{-# LANGUAGE NoImplicitPrelude #-}

module Data.Ord (Ord (..), Ordering (..), comparing, Down (..), clamp) where

import Shsc.Base

newtype Down a = Down {getDown :: a} deriving (Eq)

instance (Show a) => Show (Down a) where
  showsPrec d (Down x) = showParen (d >= 11) (showString "Down " . showsPrec 11 x)

instance (Ord a) => Ord (Down a) where
  compare (Down x) (Down y) = compare y x
  Down x < Down y = y < x
  Down x <= Down y = y <= x
  Down x > Down y = y > x
  Down x >= Down y = y >= x

instance Functor Down where fmap f (Down a) = Down (f a)

clamp :: (Ord a) => (a, a) -> a -> a
clamp (low, high) a = min high (max a low)
