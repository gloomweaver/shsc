{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeFamilyDependencies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}

module Main where

import Data.Kind
import Data.Proxy
import GHC.TypeLits

type family Fst (a :: (k1, k2)) where
  Fst '(x, y) = x

type family Snd (a :: (k1, k2)) where
  Snd '(x, y) = y

type family Fld (t :: Type -> Type) (a :: k1) = (r :: k1) | r -> t a where
  Fld t '(s, x) = '(s, t x)
  Fld t x = t x

newtype E (t :: (Symbol, Type)) = Field (Snd t)

trav :: (KnownSymbol s, Functor f) => (a -> b) -> f (E '(s, a)) -> E '(s, f b)
trav f t = Field (fmap (f . (\(Field x) -> x)) t)

class (a ~ '(Fst a, Snd a), KnownSymbol (Fst a)) => KF a

instance (KnownSymbol s) => KF '(s, t)

hm :: (Functor f) => Proxy f -> (forall a. (KF a) => f (E a) -> E (Fld f a)) -> Int
hm _ _ = 1

k :: (Functor f) => Proxy f -> Int
k p = hm p (trav id)

main :: IO ()
main = print (hm (Proxy :: Proxy Maybe) (trav id))
