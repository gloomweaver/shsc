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
{-# LANGUAGE TypeFamilyDependencies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Main where

import Data.Kind
import Data.Type.Equality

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
class SingI (a :: k) where sing :: Sing a

instance SingI 'True where sing = STrue

class SingKind k where
  type Demote k = (r :: Type) | r -> k
  fromSing :: Sing (a :: k) -> Demote k

instance SingKind Bool where
  type Demote Bool = Bool
  fromSing STrue = True
  fromSing SFalse = False

demote :: forall {k} (a :: k). (SingKind k, SingI a) => Demote k
demote = fromSing (sing @a)

type WS :: k -> Type
newtype WS :: forall k. k -> Type where
  WS :: forall k (a :: k). {unWS :: Sing a} -> WS a

class S1 k where s1 :: forall (a :: k). Sing a -> Int

class S2 k where s2 :: Sing (a :: k) -> Int

class S3 k where s3 :: forall (a :: k). Proxy a -> Int

data Proxy (a :: k) = Proxy

class S4 k where s4 :: Proxy (a :: k) -> Int

t1 :: forall k (a :: k). (S1 k) => Sing a -> Int
t1 a = s1 a

t2 :: forall k (a :: k). (S2 k) => Sing a -> Int
t2 a = s2 a

t3 :: forall k (a :: k). (S3 k) => Proxy a -> Int
t3 a = s3 a

t4 :: forall k (a :: k). (S4 k) => Proxy a -> Int
t4 a = s4 a

main :: IO ()
main = print 1
