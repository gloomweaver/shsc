{-# LANGUAGE DerivingStrategies, GeneralizedNewtypeDeriving #-}

module Foreign.C.ConstPtr (ConstPtr (..)) where

import Foreign.Ptr
import Foreign.Storable

newtype ConstPtr a = ConstPtr {unConstPtr :: Ptr a} deriving newtype (Eq, Ord, Storable)

instance Show (ConstPtr a) where showsPrec d (ConstPtr p) = showParen (d > 10) (showString "ConstPtr " . showsPrec 11 p)
