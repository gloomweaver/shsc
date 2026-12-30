{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Main where

import Data.Kind

class Beamable (t :: (Type -> Type) -> Type)

class (Beamable (PK t)) => Table (t :: (Type -> Type) -> Type) where
  data PK t (c :: Type -> Type) :: Type
  pk :: t c -> PK t c

newtype QG ctx be s t = QG Int

data V

type QE = QG V

class SqlEq e a | a -> e where eq :: a -> a -> e Bool

class HE be a

type family Fulf (c :: Type -> Constraint) (t :: (Type -> Type) -> Type) :: Constraint

instance (HE be a) => SqlEq (QG ctx be s) (QG ctx be s a) where eq _ _ = QG 1

instance (Beamable tbl, Fulf (HE be) tbl) => SqlEq (QG ctx be s) (tbl (QG ctx be s)) where eq _ _ = QG 2

rel :: forall be rel s. (Table rel, Fulf (HE be) (PK rel)) => PK rel (QE be s) -> (rel (QE be s) -> QE be s Bool)
rel k = \r -> k `eq` pk r

main :: IO ()
main = case k1 (TK (QG 5)) of QG n -> print n

data T c = T (c Int)

instance Beamable T

instance Beamable (PK T)

instance Table T where data PK T c = TK (c Int); pk (T c) = TK c

type instance Fulf c T = ()

type instance Fulf c (PK T) = ()

k1 :: PK T (QE Int Int) -> QE Int Int Bool
k1 k = k `eq` k
