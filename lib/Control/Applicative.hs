{-# LANGUAGE NoImplicitPrelude #-}

module Control.Applicative (Applicative (..), Alternative (..), Const (..), ZipList (..), WrappedMonad (..), (<$>), (<$), (<**>), liftA, liftA3, optional, asum) where

import Data.Functor.Const
import Shsc.Base

newtype ZipList a = ZipList {getZipList :: [a]} deriving (Show, Eq, Ord)

instance Functor ZipList where fmap f (ZipList xs) = ZipList (map f xs)

instance Applicative ZipList where
  pure x = ZipList (repeat x)
  liftA2 f (ZipList xs) (ZipList ys) = ZipList (zipWith f xs ys)
  ZipList fs <*> ZipList xs = ZipList (zipWith id fs xs)

newtype WrappedMonad m a = WrapMonad {unwrapMonad :: m a}

instance (Monad m) => Functor (WrappedMonad m) where fmap f (WrapMonad v) = WrapMonad (liftM f v)

instance (Monad m) => Applicative (WrappedMonad m) where
  pure = WrapMonad . pure
  WrapMonad f <*> WrapMonad v = WrapMonad (f `ap` v)

optional :: (Alternative f) => f a -> f (Maybe a)
optional v = Just <$> v <|> pure Nothing
