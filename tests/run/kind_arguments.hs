{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilyDependencies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- Kinds as type arguments, and kinds of types that are found out later.
module Main where

import Data.Functor.Compose
import Data.Functor.Identity
import Data.Kind
import Data.Proxy
import Kinds.Record

-- `Kinds.Record` cannot see this one, though it is of its class.
newtype Same f ts = Same (Rec f ts)

instance (i ~ RIndex t ts, NatToInt i, RecElem Rec t t ts ts i) => RecElem Same t t ts ts i where
  lensC f (Same r) = fmap Same (lensC f r)
  getC (Same r) = getC r
  putC x (Same r) = Same (putC @_ @_ @t x r)

class Shape (a :: k) where shape :: Int -> String

instance Shape Int where shape n = "type " ++ show n

instance Shape Maybe where shape n = "function " ++ show n

instance Shape 'True where shape n = "true " ++ show n

class Size f (a :: k) where size :: Proxy (f a) -> Int -> String

instance Size Proxy Int where size _ n = "proxy of a type " ++ show n

instance Size Proxy Maybe where size _ n = "proxy of a function " ++ show n

first :: forall k (a :: k) b. (Shape a, Show b) => b -> String
first b = shape @k @a 1 ++ show b

implicit :: (Shape a) => Proxy (a :: k) -> Proxy b -> String
implicit (_ :: Proxy a) _ = shape @_ @a 2

class Plain a where plain :: a -> String

instance Plain Int where plain n = "plain " ++ show n

type family ApplyTo (t :: Type -> Type) (a :: k1) = (r :: k1) | r -> t a where
  ApplyTo t '(s, x) = '(s, t x)
  ApplyTo t x = t x

type family MapCon f xs where
  MapCon f '[] = '[]
  MapCon f (x ': xs) = ApplyTo f x ': MapCon f xs

traverseIn :: forall h f g rs. (forall a. f a -> g (ApplyTo h a)) -> Rec f rs -> Rec g (MapCon h rs)
traverseIn _ RNil = RNil
traverseIn f (x :& xs) = f x :& traverseIn f xs

sequenceIn :: forall f g (rs :: [Type]). (Traversable f, Applicative g) => Rec (Compose f g) rs -> Rec g (MapCon f rs)
sequenceIn = traverseIn @f (sequenceA . getCompose)

main :: IO ()
main = do
  putStrLn (shape @_ @Int 1)
  putStrLn (shape @(Type -> Type) @Maybe 2)
  putStrLn (shape @Bool @'True 3)
  putStrLn (size @_ @Proxy @Int Proxy 4)
  putStrLn (size @_ @Proxy @Maybe Proxy 5)
  putStrLn (first @Type @Int 'x')
  putStrLn (first @_ @Maybe @Bool True)
  putStrLn (implicit @Type @Int Proxy (Proxy :: Proxy Bool))
  putStrLn (plain @Int 7)
  case sequenceIn (Compose [Just 'a', Just 'b'] :& Compose [Just True, Nothing] :& RNil) of
    a :& b :& RNil -> print (a :: Maybe [Char], b :: Maybe [Bool])
  case putC @_ @_ @Bool (Identity 'x') (Identity 'a' :& Identity True :& RNil) of
    Identity a :& Identity b :& RNil -> print [a, b]
  case putC @_ @_ @Bool (Identity False) (Same (Identity 'a' :& Identity True :& RNil)) of
    Same (Identity a :& Identity b :& RNil) -> print (a, b)
