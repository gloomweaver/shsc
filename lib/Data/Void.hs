module Data.Void (Void, absurd, vacuous) where

data Void

instance Eq Void where _ == _ = True

instance Ord Void where compare _ _ = EQ

instance Show Void where showsPrec _ v = absurd v

absurd :: Void -> a
absurd a = a `seq` error "absurd"

vacuous :: (Functor f) => f Void -> f a
vacuous = fmap absurd
