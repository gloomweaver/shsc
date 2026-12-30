{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}

module Main where

import Data.Functor.Compose
import Data.Kind

data Dict c where Dict :: (c) => Dict c

class (c (h x)) => I1 c h x

instance (c (h x)) => I1 c h x

zw :: (forall x. f x -> h x -> h x -> h x) -> f a -> h a -> h a -> h a
zw f = f

ap :: Compose Dict (I1 Semigroup h) a -> h a -> h a -> h a
ap = zw (\(Compose Dict) -> (<>))

ap2 :: forall h a. Compose Dict (I1 Semigroup h) a -> h a -> h a -> h a
ap2 d x y = zw (\(Compose Dict) -> (<>)) (d :: Compose Dict (I1 Semigroup h) a) x y

with :: (Dict c -> r) -> Dict c -> r
with f = f

main :: IO ()
main = do
  print (ap (Compose Dict) [1] [2])
  print (ap2 (Compose Dict) [1] [2])
  putStrLn (f 'c' Dict)

f :: a -> Dict (Show a) -> String
f x d = with (\Dict -> show x) d
