{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Main where

import Data.Kind
import Data.Proxy

type Exp a = a -> Type

type family Eval (e :: Exp a) :: a

data A

type family IfStuck (expr :: k) (b :: k1) (c :: Exp k1) :: k1 where
  IfStuck (_ A A A A A) b c = b
  IfStuck a b c = Eval c

data Show1 :: Type -> Exp Constraint

type instance Eval (Show1 a) = Show a

data Strat m f a = Strat

f :: forall m f a b. (IfStuck (Strat m f) (() :: Constraint) (Show1 b)) => Strat m f a -> b -> String
f _ _ = "f"

g :: forall m f. Strat m f Int -> String
g s = f s 'c'

main :: IO ()
main = putStrLn (g Strat)
