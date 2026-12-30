{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE UndecidableInstances #-}

module Main where

import Data.Data
import Data.Functor.Compose qualified as R
import Data.Kind
import Data.Typeable

newtype Cp g p q = Cp {getC :: g (R.Compose p q)} deriving (Typeable)

deriving instance (Typeable k1, Typeable k, Typeable g, Typeable (p :: k -> Type), Typeable (q :: k1 -> k), Data (g (R.Compose p q))) => Data (Cp g p q)

main :: IO ()
main = print 1
