{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Main where

import Data.Kind
import Data.Proxy
import GHC.TypeLits

type family Sing :: k -> Type

data SBool :: Bool -> Type where
  STrue :: SBool 'True
  SFalse :: SBool 'False

type instance Sing = SBool

data Sigma (s :: Type) where
  (:&:) :: Sing (fst :: s) -> Proxy t -> Sigma s

type FstSigma :: Sigma s -> s
type family FstSigma (sig :: Sigma s) :: s where
  FstSigma ((_ :: Sing fst) ':&: _) = fst

type family KindOf (a :: k) :: Type where
  KindOf (a :: k) = k

type family Name (k :: Type) :: Symbol where
  Name Type = "Type"
  Name Bool = "Bool"
  Name (Type -> Type) = "Type -> Type"

f :: SBool b -> Bool
f STrue = True
f SFalse = False

g :: forall b. Sing (b :: Bool) -> Bool
g = f

main :: IO ()
main = do
  print (g STrue, f SFalse)
  putStrLn (symbolVal (Proxy :: Proxy (Name (KindOf Int))))
  putStrLn (symbolVal (Proxy :: Proxy (Name (KindOf 'True))))
  putStrLn (symbolVal (Proxy :: Proxy (Name (KindOf Maybe))))
