{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE UndecidableInstances #-}

module Main where

import Data.Coerce
import Data.Kind

data Effects = E1 | E2

class (e :: Effects) <: (es :: Effects)

instance e <: e

class OneWay a b where one :: a -> b

newtype D h = MkD Int

type role D representational

class Handle (h :: Effects -> Type) where impl :: D h

newtype Via h e = MkVia (h e)

instance (forall e es. (e <: es) => OneWay (h e) (h es)) => Handle (Via h) where impl = MkD 3

newtype Throw exn (e :: Effects) = MkE (exn -> Int)
  deriving (Handle) via Via (Throw exn)

instance (e <: es) => OneWay (Throw ex e) (Throw ex es) where one = coerce

num :: forall h. (Handle h) => Int
num = case impl @h of MkD n -> n

throw :: Throw ex e -> Int
throw (h :: Throw ex e) = num @(Throw ex)

main :: IO ()
main = print (throw (MkE id))
