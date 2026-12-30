{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}

module Main where

import Data.Coerce
import Data.Functor.Compose
import Data.Kind

-- extensible
data Dict1 c where D :: (c) => Dict1 c

class (c (h x)) => I1 c h x

instance (c (h x)) => I1 c h x

newtype Cm f g x = Cm (f (g x))

data Dct c where Dct :: (c) => Dct c

newtype DI c h x = DI (Dct (I1 c h x))

zw :: (forall x. f x -> g x -> g x -> g x) -> f a -> g a -> g a -> g a
zw f = f

ap :: DI Semigroup h a -> h a -> h a -> h a
ap = zw (\(DI Dct) -> (<>))

-- generic-lens
data HL (l :: [Type]) where Nil :: HL '[]; (:>) :: a -> HL as -> HL (a ': as)

infixr 5 :>

class Appe as bs cs as' bs' cs' | as bs cs cs' -> as' bs', as' bs' cs cs' -> as bs, as bs -> cs, as' bs' -> cs' where
  appe :: Iso (HL as, HL bs) (HL as', HL bs') (HL cs) (HL cs')

data Exchange a b s t = Exchange (s -> a) (b -> t)

class Profunctor p where dimap :: (a -> b) -> (c -> d) -> p b c -> p a d

type Iso s t a b = forall p. (Profunctor p) => p a b -> p s t

iso :: (s -> a) -> (b -> t) -> Iso s t a b
iso f g = dimap f g

instance Appe '[] bs bs '[] bs' bs' where appe = iso snd (Nil,)

-- selective
class (Applicative f) => Sel f where sel :: f Int -> f Int

newtype CE f a = CE (f a) deriving newtype (Functor)

instance (Sel f) => Applicative (CE f) where pure = CE . pure; CE f <*> CE a = CE (sel (pure 1) *> (f <*> a))

newtype ET f a = ET (f a)
  deriving stock (Functor)
  deriving newtype (Monad)
  deriving (Applicative) via CE f

instance Sel Maybe where sel = id

main :: IO ()
main = print (ap (DI Dct) [1] [2]) >> case ET (Just 1) >>= \x -> ET (Just (x + 1)) of ET x -> print x
