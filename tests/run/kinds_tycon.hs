{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeAbstractions #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Main where

import Data.Kind

type TyFun :: Type -> Type -> Type
data TyFun a b

type (~>) a b = TyFun a b -> Type

infixr 0 ~>

type family Sing :: k -> Type

type Apply :: (k1 ~> k2) -> k1 -> k2
type family Apply (f :: k1 ~> k2) (x :: k1) :: k2

type a @@ b = Apply a b

infixl 9 @@

type SLambda :: (k1 ~> k2) -> Type
newtype SLambda (f :: k1 ~> k2) = SLambda {applySing :: forall t. Sing t -> Sing (f @@ t)}

type instance Sing = SLambda

data SBool :: Bool -> Type where
  STrue :: SBool 'True
  SFalse :: SBool 'False

type instance Sing = SBool

type SingFunction1 (f :: a1 ~> b) = forall t. Sing t -> Sing (f @@ t)

singFun1 :: forall f. SingFunction1 f -> Sing f
singFun1 f = SLambda f

type SingFunction2 (f :: a1 ~> a2 ~> b) = forall t1 t2. Sing t1 -> Sing t2 -> Sing (f @@ t1 @@ t2)

singFun2 :: forall f. SingFunction2 f -> Sing f
singFun2 f = SLambda (\x -> singFun1 (f x))

type SingI :: forall {k}. k -> Constraint
class SingI a where sing :: Sing a

type TyCon :: (k1 -> k2) -> u
data family TyCon :: (k1 -> k2) -> u

type ApplyTyCon :: (k1 -> k2) -> (k1 ~> u)
type family ApplyTyCon @k1 @k2 @u :: (k1 -> k2) -> (k1 ~> u) where
  ApplyTyCon @k1 @(k2 -> k3) @u = ApplyTyConAux2
  ApplyTyCon @k1 @k2 @k2 = ApplyTyConAux1

type instance Apply @k1 @k3 (TyCon @k1 @k2 @(k1 ~> k3) f) x = ApplyTyCon f @@ x

data ApplyTyConAux1 :: (k1 -> k2) -> (k1 ~> k2)

data ApplyTyConAux2 :: (k1 -> k2 -> k3) -> (k1 ~> u)

type instance Apply (ApplyTyConAux1 f) x = f x

type instance Apply (ApplyTyConAux2 f) x = TyCon (f x)

type TyCon1 :: (k1 -> k2) -> (k1 ~> k2)
type TyCon1 @k1 @k2 = (TyCon :: (k1 -> k2) -> (k1 ~> k2))

type TyCon2 :: (k1 -> k2 -> k3) -> (k1 ~> k2 ~> k3)
type TyCon2 @k1 @k2 @k3 = (TyCon :: (k1 -> k2 -> k3) -> (k1 ~> k2 ~> k3))

withSingI :: forall n r. Sing n -> ((SingI n) => r) -> r
withSingI _ _ = undefined

instance
  forall k1 kr (f :: k1 -> kr).
  (forall a. (SingI a) => SingI (f a), (ApplyTyCon :: (k1 -> kr) -> (k1 ~> kr)) ~ ApplyTyConAux1) => SingI (TyCon1 f)
  where
  sing = singFun1 (`withSingI` sing)

instance
  forall k1 k2 kr (f :: k1 -> k2 -> kr).
  (forall a b. (SingI a, SingI b) => SingI (f a b), (ApplyTyCon :: (k2 -> kr) -> (k2 ~> kr)) ~ ApplyTyConAux1) => SingI (TyCon2 f)
  where
  sing = singFun1 (`withSingI` sing)

main :: IO ()
main = print 1
