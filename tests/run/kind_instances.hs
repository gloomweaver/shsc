{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (..))

-- Instances that only differ in how many arguments something takes, and of
-- which kind.
class Shape (a :: k) where
  shape :: Proxy a -> String

instance Shape (a :: Type) where
  shape _ = "type"

instance Shape (f :: Type -> Type) where
  shape _ = "type -> type"

instance Shape (f :: Type -> Type -> Type) where
  shape _ = "type -> type -> type"

instance Shape (f :: (Type -> Type) -> Type) where
  shape _ = "(type -> type) -> type"

instance Shape (f :: Bool -> Type) where
  shape _ = "bool -> type"

instance Shape (b :: Bool) where
  shape _ = "bool"

type Flag :: Bool -> Type
data Flag b = Flag

data Fix (f :: Type -> Type) = Fix

data Two :: Type -> Type -> Type where
  Two :: a -> b -> Two a b

-- Equations that only differ in kinds.
type family Count (a :: k) :: Type

type instance Count (a :: Type) = ()

type instance Count (a :: Type -> k) = Maybe (Count (a Int))

class Depth a where
  depth :: Int

instance Depth () where
  depth = 0

instance (Depth a) => Depth (Maybe a) where
  depth = 1 + depth @a

main :: IO ()
main = do
  putStrLn (shape (Proxy :: Proxy Int))
  putStrLn (shape (Proxy :: Proxy Maybe))
  putStrLn (shape (Proxy :: Proxy Two))
  putStrLn (shape (Proxy :: Proxy (Two Int)))
  putStrLn (shape (Proxy :: Proxy Fix))
  putStrLn (shape (Proxy :: Proxy Flag))
  putStrLn (shape (Proxy :: Proxy 'True))
  print (depth @(Count Int), depth @(Count Maybe), depth @(Count Two))
