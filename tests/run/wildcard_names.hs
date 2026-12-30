{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE CUSKs #-}

module Main where

import Data.Kind
import Data.Proxy
import GHC.TypeLits

data family Param (n :: Nat) (a :: k) :: k

type family Ix (t :: k) (i :: Nat) :: k where
  Ix (t a) i = Ix t (i + 1) (Param i a)
  Ix t _ = t

data T = T

f :: Proxy (Ix T 0) -> Proxy T
f x = x

main :: IO ()
main = print 1
