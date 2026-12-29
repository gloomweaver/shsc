{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Proofs that two types are the same.
module Data.Type.Equality ((:~:) (..), (:~~:) (..), sym, trans, castWith, gcastWith, apply, inner, outer, TestEquality (..), type (==), type (~), type (~~)) where

import Data.Type.Bool

infix 4 :~:, :~~:, ==

data a :~: b where Refl :: a :~: a

data a :~~: b where HRefl :: a :~~: a

sym :: (a :~: b) -> (b :~: a)
sym Refl = Refl

trans :: (a :~: b) -> (b :~: c) -> (a :~: c)
trans Refl Refl = Refl

castWith :: (a :~: b) -> a -> b
castWith Refl x = x

gcastWith :: (a :~: b) -> ((a ~ b) => r) -> r
gcastWith Refl x = x

apply :: (f :~: g) -> (a :~: b) -> (f a :~: g b)
apply Refl Refl = Refl

inner :: (f a :~: g b) -> (a :~: b)
inner Refl = Refl

outer :: (f a :~: g b) -> (f :~: g)
outer Refl = Refl

deriving instance Eq (a :~: b)

deriving instance Show (a :~: b)

deriving instance Ord (a :~: b)

deriving instance Eq (a :~~: b)

deriving instance Show (a :~~: b)

deriving instance Ord (a :~~: b)

instance (a ~ b) => Read (a :~: b) where readsPrec _ = readParen False (\r -> [(Refl, s) | ("Refl", s) <- lex r])

instance (a ~ b) => Enum (a :~: b) where
  toEnum 0 = Refl
  toEnum _ = errorWithoutStackTrace "Data.Type.Equality.toEnum: bad argument"
  fromEnum Refl = 0

instance (a ~ b) => Bounded (a :~: b) where
  minBound = Refl
  maxBound = Refl

class TestEquality f where testEquality :: f a -> f b -> Maybe (a :~: b)

instance TestEquality ((:~:) a) where testEquality Refl Refl = Just Refl

instance TestEquality ((:~~:) a) where testEquality HRefl HRefl = Just Refl

type family a == b where
  f a == g b = f == g && a == b
  a == a = 'True
  _ == _ = 'False
