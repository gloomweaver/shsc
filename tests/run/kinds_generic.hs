{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Main where

import Data.Kind
import Data.Proxy

data LoT k where
  LoT0 :: LoT Type
  (:&&:) :: k -> LoT ks -> LoT (k -> ks)

infixr 5 :&&:

type family (f :: k) :@@: (tys :: LoT k) :: Type where
  f :@@: _ = f
  f :@@: as = f (HeadLoT as) :@@: TailLoT as

type family HeadLoT (tys :: LoT (k -> k')) :: k where
  HeadLoT (a ':&&: _) = a

type family TailLoT (tys :: LoT (k -> k')) :: LoT k' where
  TailLoT (_ ':&&: as) = as

newtype F (x :: LoT k) = F Int

class GenericK (f :: k) where
  type RepK f :: LoT k -> Type
  toK :: RepK f x -> f :@@: x
  fromK :: f :@@: x -> RepK f x
  default fromK :: (Size (f :@@: x), RepK f x ~ F x) => f :@@: x -> RepK f x
  fromK x = F (size x)

fromRepK :: forall f x xs. (GenericK f, Sub (RepK f) x xs) => f x :@@: xs -> SubstRep (RepK f) x xs
fromRepK = subst . fromK @_ @f @(x ':&&: xs)

class Sub (f :: LoT (t -> k) -> Type) (x :: t) (xs :: LoT k) where
  type SubstRep f x :: LoT k -> Type
  subst :: f (x ':&&: xs) -> SubstRep f x xs

instance Sub F x xs where
  type SubstRep F x = F
  subst (F n) = F (n + 1)

class Size a where
  size :: a -> Int

instance Size (Maybe a) where
  size = length

instance GenericK Maybe where
  type RepK Maybe = F
  toK _ = Nothing

instance GenericK (Maybe a) where
  type RepK (Maybe a) = SubstRep (RepK Maybe) a
  toK _ = Nothing
  fromK = fromRepK

main :: IO ()
main =
  case fromK @_ @Maybe @(Int ':&&: 'LoT0) (Just 1) of F n -> print n
    >> case fromK @_ @(Maybe Int) @'LoT0 (Just 1) of F n -> print n
