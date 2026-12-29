{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | Comparing and ordering.
module Data.Ord (Ord (..), Ordering (..), comparing, Down (..), clamp) where

import Data.Bits (Bits, FiniteBits)
import Shsc.Base

-- | Turns the order around, for sorting from the largest to the smallest.
--
-- >>> sortOn Down [1, 3, 2]
-- [3,2,1]
newtype Down a = Down {getDown :: a} deriving newtype (Eq, Bits, FiniteBits, Floating, Fractional, Ix, Real, RealFloat, RealFrac)

instance (Show a) => Show (Down a) where
  showsPrec d (Down x) = showParen (d >= 11) (showString "Down " . showsPrec 11 x)

instance (Read a) => Read (Down a) where
  readsPrec d = readParen (d > 10) (\r -> [(Down x, t) | ("Down", s) <- lex r, (x, t) <- readsPrec 11 s])

instance (Ord a) => Ord (Down a) where
  compare (Down x) (Down y) = compare y x
  Down x < Down y = y < x
  Down x <= Down y = y <= x
  Down x > Down y = y > x
  Down x >= Down y = y >= x
  min (Down x) (Down y) = Down (max y x)
  max (Down x) (Down y) = Down (min y x)

instance (Bounded a) => Bounded (Down a) where
  minBound = Down maxBound
  maxBound = Down minBound

instance (Num a) => Num (Down a) where
  Down a + Down b = Down (a + b)
  Down a - Down b = Down (a - b)
  Down a * Down b = Down (a * b)
  negate (Down a) = Down (negate a)
  abs (Down a) = Down (abs a)
  signum (Down a) = Down (signum a)
  fromInteger n = Down (fromInteger n)

instance (Semigroup a) => Semigroup (Down a) where Down a <> Down b = Down (a <> b)

instance (Monoid a) => Monoid (Down a) where mempty = Down mempty

instance Functor Down where fmap f (Down a) = Down (f a)

instance Applicative Down where pure = Down; Down f <*> Down a = Down (f a)

instance Monad Down where Down a >>= k = k a

instance Foldable Down where foldr f z (Down a) = f a z

instance Traversable Down where traverse f (Down a) = Down <$> f a

-- | Moves a value into a range, given by its lowest and highest value.
--
-- >>> map (clamp (0, 10)) [-5, 5, 15]
-- [0,5,10]
clamp :: (Ord a) => (a, a) -> a -> a
clamp (low, high) a = min high (max a low)

instance (Enum a, Bounded a, Eq a) => Enum (Down a) where
  succ = fmap pred
  pred = fmap succ
  fromEnum (Down x) = -1 - fromEnum x
  toEnum n = Down (toEnum (-1 - n))
  enumFrom (Down x)
    | x == minBound = [Down x]
    | otherwise = map Down (enumFromThen x (pred x))
  enumFromThen (Down x) (Down y) = map Down (enumFromThen x y)
