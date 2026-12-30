{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Data.Functor.Identity

class Pf p where dimap :: (a -> b) -> (c -> d) -> p b c -> p a d

instance Pf (->) where dimap f g h = g . h . f

type Iso s t a b = forall p f. (Pf p, Functor f) => p a (f b) -> p s (f t)

type Iso' s a = Iso s s a a

class Wr s where
  type Un s
  wrapped' :: Iso' s (Un s)

newtype T t = T t deriving (Show)

instance Wr (T t) where
  type Un (T t) = t
  wrapped' = dimap (\(T t) -> t) (fmap T)

unw' :: (Wr s) => (Un s -> s) -> Iso' (Un s) s
unw' _ = undefined

type ASetter s t a b = (a -> Identity b) -> s -> Identity t

over :: ASetter s t a b -> (a -> b) -> s -> t
over l f = runIdentity . l (Identity . f)

class Q q where (.>>) :: Int -> q -> q

instance Q Int where (.>>) = (+)

instance (Q a) => Q (T a) where
  (.>>) n = over (unw' T) (n .>>)

main :: IO ()
main = print 1
