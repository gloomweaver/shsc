{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FunctionalDependencies #-}

module Main where

import Data.Functor.Const
import Data.Kind
import Data.Proxy

newtype Row a = R [a]

class Fo (r :: Row k) (c :: k -> Constraint) where
  mm :: forall (p :: Type -> Type -> Type) (f :: Row k -> Type) (g :: Row k -> Type) (h :: k -> Type). (Show (p Int Int)) => Proxy (Proxy h, Proxy p) -> f r -> g r

class Un a

instance Un a

labels :: forall r c s. (Fo r c) => [s]
labels = getConst $ mm @_ @r @c @Const @(Const ()) @(Const [s]) @Proxy Proxy (Const ())

main :: IO ()
main = print 1
