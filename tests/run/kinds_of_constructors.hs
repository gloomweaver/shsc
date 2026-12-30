{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneKindSignatures #-}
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

type WrappedSing :: k -> Type
newtype WrappedSing :: forall k. k -> Type where
  WrapSing :: forall k (a :: k). {unwrapSing :: Sing a} -> WrappedSing a

type SWrappedSing :: forall k (a :: k). WrappedSing a -> Type
newtype SWrappedSing :: forall k (a :: k). WrappedSing a -> Type where
  SWrapSing :: forall k (a :: k) (ws :: WrappedSing a). {sUnwrapSing :: Sing a} -> SWrappedSing ws

type instance Sing @(WrappedSing a) = SWrappedSing

f1 :: forall k (a :: k) (s :: Sing a). (SingI a) => SWrappedSing ('WrapSing s)
f1 = SWrapSing sing

f2 :: forall a (s :: Sing a). (SingI a) => Sing ('WrapSing s)
f2 = SWrapSing sing

f3 :: forall k (a :: k) (s :: WrappedSing a). (SingI a) => SWrappedSing s
f3 = SWrapSing sing

instance forall a (s :: Sing a). (SingI a) => SingI ('WrapSing s) where
  sing = SWrapSing sing

main :: IO ()
main = print 1
