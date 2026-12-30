{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE NoStarIsType #-}

module Main where

import Data.Coerce
import Data.Proxy
import GHC.TypeLits

newtype Wrap a = Wrap [a]

newtype All = All (forall a. a -> [a])

wrap :: (forall a. a -> Wrap a) -> All
wrap = coerce @(forall a. a -> Wrap a)

type family Zip2 (f :: a -> b -> c) (l :: [a]) (r :: [b]) :: [c] where
  Zip2 f '[] r = '[]
  Zip2 f l '[] = '[]
  Zip2 f (x ': xs) (y ': ys) = f x y ': Zip2 f xs ys

type family Sum (l :: [(Nat, Nat)]) :: Nat where
  Sum '[] = 0
  Sum ('(a, b) ': l) = a * b + Sum l

main :: IO ()
main = do
  case wrap (\a -> Wrap [a, a]) of { All f -> print (f 'x', f True) }
  print (natVal (Proxy :: Proxy (Sum (Zip2 '(,) '[1, 2, 3] '[4, 5, 6]))))
