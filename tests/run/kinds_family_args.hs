{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeAbstractions #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Main where

import Data.Kind

data A1 :: (k1 -> k2) -> Type

data A2 :: (k1 -> k2) -> Type

type F :: (k1 -> k2) -> Type
type family F @k1 @k2 :: (k1 -> k2) -> Type where
  F @k1 @(k2 -> k3) = A2
  F @k1 @k2 = A1

data P (a :: k) = P

q1 :: forall k1 k2 kr (f :: k1 -> k2 -> kr). P (F f) -> P (A2 f)
q1 y = y

q2 :: P (F Either) -> P (A2 Either)
q2 y = y

q3 :: P (F Maybe) -> P (A1 Maybe)
q3 y = y

type G :: (k1 -> k2) -> u
type family G @k1 @k2 @u :: (k1 -> k2) -> u where
  G @k1 @(k2 -> k3) @Type = A2
  G @k1 @k2 @Type = A1

q4 :: P (G Either :: Type) -> P (A2 Either)
q4 y = y

data family D2 :: (k1 -> k2) -> u

type H :: (k1 -> k2) -> u
type family H @k1 @k2 @u :: (k1 -> k2) -> u where
  H @k1 @(k2 -> k3) @u = D2
  H @k1 @k2 @Type = A1

q5 :: P (H Either :: Type) -> P (D2 Either :: Type)
q5 y = y

main :: IO ()
main = print 1
