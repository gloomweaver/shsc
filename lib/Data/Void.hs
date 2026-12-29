-- | A type without values.
module Data.Void (Void, absurd, vacuous) where

import Data.Ix
import Shsc.Base (Exception)

-- | A type without values, for a case that cannot happen.
data Void

instance Eq Void where _ == _ = True

instance Ord Void where compare _ _ = EQ

instance Show Void where showsPrec _ v = absurd v

instance Read Void where readsPrec _ _ = []

instance Semigroup Void where a <> _ = a

instance Ix Void where
  range _ = []
  index _ = absurd
  inRange _ = absurd
  rangeSize _ = 0

instance Exception Void

-- | Gives anything from a value that cannot exist.
absurd :: Void -> a
absurd a = a `seq` error "absurd"

vacuous :: (Functor f) => f Void -> f a
vacuous = fmap absurd
