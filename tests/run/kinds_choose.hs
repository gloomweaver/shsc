{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Main where

import Data.Kind
import Data.Proxy
import qualified GHC.TypeLits as TL

type family Sing :: k -> Type

data TyFun :: Type -> Type -> Type

type a ~> b = TyFun a b -> Type

infixr 0 ~>

data SL (f :: a ~> b) = SL

data W :: forall k. k -> Type where
  W :: Proxy (a :: k) -> W a

data SW :: forall k (a :: k). W a -> Type where
  SW :: Proxy a -> SW ('W a)

data SB :: Bool -> Type where
  ST :: SB 'True
  SF :: SB 'False

type instance Sing @(a ~> b) = SL

type instance Sing @(W a) = SW

type instance Sing = SB

s :: Sing 'True -> String
s ST = "true"

type Exp a = a -> Type

type family Eval (e :: Exp a) :: a

data Compare :: a -> a -> Exp Ordering

type instance Eval (Compare a b) = TL.CmpSymbol a b

type instance Eval (Compare a b) = TL.CmpNat a b

type instance Eval (Compare (a :: ()) b) = 'EQ

type instance Eval (Compare (a :: Bool) a) = 'EQ

c :: Proxy (Eval (Compare 1 2)) -> Proxy 'LT
c = id

d :: Proxy (Eval (Compare "b" "a")) -> Proxy 'GT
d = id

e :: Proxy (Eval (Compare 'True 'True)) -> Proxy 'EQ
e = id

main :: IO ()
main = putStrLn (s ST)
