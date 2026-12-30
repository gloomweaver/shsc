{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- Records like vinyl's: the class has a kind variable that counts as a type argument.
module Kinds.Record where

import Data.Functor.Identity
import Data.Kind
import Prelude

data Nat = Z | S Nat

data Rec :: (u -> Type) -> [u] -> Type where
  RNil :: Rec f '[]
  (:&) :: f r -> Rec f rs -> Rec f (r ': rs)

infixr 7 :&

type family RIndex (r :: k) (rs :: [k]) :: Nat where
  RIndex r (r ': rs) = 'Z
  RIndex r (s ': rs) = 'S (RIndex r rs)

class NatToInt (n :: Nat) where natToInt :: Int

instance NatToInt 'Z where natToInt = 0

instance (NatToInt n) => NatToInt ('S n) where natToInt = 1 + natToInt @n

newtype Const (a :: Type) (b :: k) = Const {getConst :: a}

instance Functor (Const a) where fmap _ (Const a) = Const a

class (i ~ RIndex r rs, NatToInt i) => RecElem (record :: (k -> Type) -> [k] -> Type) (r :: k) (r' :: k) (rs :: [k]) (rs' :: [k]) (i :: Nat) | r r' rs i -> rs' where
  type Ctx record (f :: k -> Type) :: Constraint
  type Ctx record f = ()
  lensC :: (Functor g, Ctx record f) => (f r -> g (f r')) -> record f rs -> g (record f rs')
  getC :: (Ctx record f, r ~ r') => record f rs -> f r
  putC :: (Ctx record f) => f r' -> record f rs -> record f rs'

instance RecElem Rec r r' (r ': rs) (r' ': rs) 'Z where
  lensC f (x :& xs) = fmap (:& xs) (f x)
  getC = getConst . lensC Const
  putC y = runIdentity . lensC @_ @_ @r (\_ -> Identity y)

instance (RIndex r (s ': rs) ~ 'S i, RecElem Rec r r' rs rs' i) => RecElem Rec r r' (s ': rs) (s ': rs') ('S i) where
  lensC f (x :& xs) = fmap (x :&) (lensC f xs)
  getC = getConst . lensC @_ @_ @r @r' Const
  putC y = runIdentity . lensC @_ @_ @r (\_ -> Identity y)
