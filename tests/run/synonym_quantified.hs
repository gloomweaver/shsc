{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Main where

import Data.Coerce
import Data.Kind
import Data.Proxy
import GHC.Generics
import GHC.TypeLits

type G = Type -> Type

type TyFun a b = a -> b -> Type

type Pred = TyFun (Type -> Type) (Maybe Type)

class GL (pred :: Pred) (s :: Type -> Type) (t :: Type -> Type) a b | s pred -> a, t pred -> b where gl :: s x -> (a -> b) -> t x

data PS :: Nat -> (TyFun (Type -> Type) (Maybe Type))

type family CRep (a :: Type) :: G where
  CRep rep = Fst (Tr (Rep rep) 1)

type family Tr (a :: G) (n :: Nat) :: (G, Nat) where
  Tr U1 n = '(U1, n)

type family Fst (p :: (a, b)) :: a where
  Fst '(a, b) = a

type Cx i s t a b = (Generic s, GL (PS i) (CRep s) (CRep t) a b)

d :: forall i s t a b x. (Cx i s t a b) => CRep s x -> (a -> b) -> CRep t x
d = gl @(PS i)

main :: IO ()
main = print 1
