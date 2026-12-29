{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | Pairs, and a tuple with one element.
module Data.Tuple (Solo (MkSolo, Solo), getSolo, fst, snd, curry, uncurry, swap) where

import Shsc.Base

-- | A tuple with one element. Unlike the element itself, it can be evaluated without
-- evaluating that.
data Solo a = MkSolo a deriving (Eq, Ord, Show, Read, Bounded, Functor, Foldable, Traversable)

pattern Solo :: a -> Solo a
pattern Solo x = MkSolo x

{-# COMPLETE Solo #-}

-- | The element.
getSolo :: Solo a -> a
getSolo (MkSolo a) = a

instance (Enum a) => Enum (Solo a) where
  succ = fmap succ
  pred = fmap pred
  toEnum = MkSolo . toEnum
  fromEnum = fromEnum . getSolo
  enumFrom (MkSolo a) = map MkSolo (enumFrom a)
  enumFromThen (MkSolo a) (MkSolo b) = map MkSolo (enumFromThen a b)
  enumFromTo (MkSolo a) (MkSolo b) = map MkSolo (enumFromTo a b)
  enumFromThenTo (MkSolo a) (MkSolo b) (MkSolo c) = map MkSolo (enumFromThenTo a b c)

instance (Ix a) => Ix (Solo a) where
  range (MkSolo a, MkSolo b) = map MkSolo (range (a, b))
  index (MkSolo a, MkSolo b) (MkSolo c) = index (a, b) c
  unsafeIndex (MkSolo a, MkSolo b) (MkSolo c) = unsafeIndex (a, b) c
  inRange (MkSolo a, MkSolo b) (MkSolo c) = inRange (a, b) c

instance (Semigroup a) => Semigroup (Solo a) where MkSolo a <> MkSolo b = MkSolo (a <> b)

instance (Monoid a) => Monoid (Solo a) where mempty = MkSolo mempty

instance Applicative Solo where pure = MkSolo; MkSolo f <*> MkSolo x = MkSolo (f x)

instance Monad Solo where MkSolo x >>= f = f x
