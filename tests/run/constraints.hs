{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}

-- Constraints as types: variables, tuples, families, and quantified ones.
module Main where

import Data.Kind
import Data.Proxy
import Data.Type.Equality

data Some (c :: Type -> Constraint) = forall a. (c a) => Some a

data Dict (c :: Constraint) where Dict :: (c) => Dict c

f :: Some Show -> String
f (Some a) = show a

g :: Dict (Show a) -> a -> String
g Dict a = show a

withD :: Dict c -> ((c) => r) -> r
withD Dict r = r

snd' :: Dict (c, d) -> Dict d
snd' Dict = Dict

type family All (c :: k -> Constraint) (xs :: [k]) :: Constraint where
  All c '[] = ()
  All c (x ': xs) = (c x, All c xs)

data HList (xs :: [Type]) where
  HNil :: HList '[]
  (:&) :: x -> HList xs -> HList (x ': xs)

infixr 5 :&

showH :: (All Show xs) => HList xs -> [String]
showH HNil = []
showH (x :& xs) = show x : showH xs

mapH :: forall c xs r. (All c xs) => Proxy c -> (forall x. (c x) => x -> r) -> HList xs -> [r]
mapH _ _ HNil = []
mapH p k (x :& xs) = k x : mapH p k xs

class Container f where
  type Elem f a :: Constraint
  type Elem f a = ()
  empty :: f a
  insert :: (Elem f a) => a -> f a -> f a
  toL :: f a -> [a]

instance Container [] where
  empty = []
  insert = (:)
  toL = id

newtype OrdList a = OrdList [a]

instance Container OrdList where
  type Elem OrdList a = (Ord a, Show a)
  empty = OrdList []
  insert x (OrdList l) = OrdList (filter (< x) l ++ [read' (show x) x] ++ filter (>= x) l)
    where
      read' s y = if null s then x else y
  toL (OrdList l) = l

fill :: (Container f, Elem f a) => [a] -> f a
fill = foldr insert empty

newtype Fix f = Fix (f (Fix f))

instance (forall a. (Show a) => Show (f a)) => Show (Fix f) where
  showsPrec d (Fix x) = showParen (d > 10) (showString "Fix " . showsPrec 11 x)

data Rose f a = Rose a (f (Rose f a))

instance (Eq a, forall b. (Eq b) => Eq (f b)) => Eq (Rose f a) where
  Rose a as == Rose b bs = a == b && as == bs

class (forall m. (Monad m) => Monad (t m)) => Trans t where
  lift' :: (Monad m) => m a -> t m a

newtype St s m a = St {runSt :: s -> m (a, s)}

instance (Monad m) => Functor (St s m) where fmap k m = m >>= return . k

instance (Monad m) => Applicative (St s m) where pure a = St (\s -> return (a, s)); mf <*> mx = mf >>= \k -> fmap k mx

instance (Monad m) => Monad (St s m) where St m >>= k = St (\s -> m s >>= \(a, t) -> runSt (k a) t)

instance Trans (St s) where lift' m = St (\s -> m >>= \a -> return (a, s))

twice :: (Trans t, Monad m) => m a -> t m (a, a)
twice m = do a <- lift' m; b <- lift' m; pure (a, b)

type Both a = (Show a, a ~ Int)

h :: (Both a) => a -> String
h x = show (x + 1)

castD :: Dict (a ~ b) -> a -> b
castD Dict x = x

sameAs :: (a :~: b) -> Dict (a ~ b)
sameAs Refl = Dict

class (Show a, Num a) => SN a

instance (Show a, Num a) => SN a

sn :: Some SN -> String
sn (Some a) = show (a * 2)

main :: IO ()
main = do
  putStrLn (f (Some 3))
  putStrLn (g Dict 'x')
  putStrLn (withD (Dict :: Dict (Show Int, Eq Int)) (show (3 :: Int)))
  putStrLn (withD (snd' (Dict :: Dict (Eq Int, Show Bool))) (show True))
  print (showH (1 :& 'c' :& "s" :& HNil))
  print (mapH (Proxy :: Proxy Show) show (2.5 :& Just () :& HNil))
  print (toL (fill [3, 1, 2] :: [Int]), toL (fill [3, 1, 2] :: OrdList Int))
  print (Fix (Just (Fix (Just (Fix Nothing)))))
  print (Rose 1 [Rose 2 []] == Rose 1 [Rose 2 []], Rose 1 (Just (Rose 2 Nothing)) == Rose 1 Nothing)
  r <- runSt (twice (print "x" >> return 4)) 'q'
  print r
  putStrLn (h 41)
  print (castD (sameAs Refl) 'z', castD Dict True)
  putStrLn (sn (Some 2.5))
  print (Tree 1 [Tree 2 []] == Tree 1 [], Nest (Just (Tree 'a' [])))

data Tree a = Tree a [Tree a] deriving (Eq, Show)

newtype Nest f a = Nest (f (Tree a))

deriving instance (Show (f (Tree a))) => Show (Nest f a)
