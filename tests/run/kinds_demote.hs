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

main :: IO ()
main = print (demote @'True)
