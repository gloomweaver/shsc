{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Control.Applicative (Applicative (..), Alternative (..), Const (..), ZipList (..), WrappedMonad (..), WrappedArrow (..), Functor (..), (<$>), (<$), (<**>), liftA, liftA3, optional, asum) where

import Control.Arrow
import Data.Functor.Const
import Shsc.Base

newtype ZipList a = ZipList {getZipList :: [a]} deriving (Show, Eq, Ord, Read, Foldable)

instance Functor ZipList where fmap f (ZipList xs) = ZipList (map f xs)

instance Applicative ZipList where
  pure x = ZipList (repeat x)
  liftA2 f (ZipList xs) (ZipList ys) = ZipList (zipWith f xs ys)
  ZipList fs <*> ZipList xs = ZipList (zipWith id fs xs)

instance Traversable ZipList where traverse f (ZipList xs) = ZipList <$> traverse f xs

instance Alternative ZipList where
  empty = ZipList []
  ZipList xs <|> ZipList ys = ZipList (xs ++ drop (length xs) ys)

newtype WrappedMonad m a = WrapMonad {unwrapMonad :: m a}

instance (Monad m) => Functor (WrappedMonad m) where fmap f (WrapMonad v) = WrapMonad (liftM f v)

instance (Monad m) => Applicative (WrappedMonad m) where
  pure = WrapMonad . pure
  WrapMonad f <*> WrapMonad v = WrapMonad (f `ap` v)

instance (Monad m) => Monad (WrappedMonad m) where a >>= f = WrapMonad (unwrapMonad a >>= \x -> unwrapMonad (f x))

instance (MonadPlus m) => Alternative (WrappedMonad m) where
  empty = WrapMonad mzero
  WrapMonad u <|> WrapMonad v = WrapMonad (u `mplus` v)

newtype WrappedArrow a b c = WrapArrow {unwrapArrow :: a b c}

instance (Arrow a) => Functor (WrappedArrow a b) where fmap f (WrapArrow a) = WrapArrow (a >>> arr f)

instance (Arrow a) => Applicative (WrappedArrow a b) where
  pure x = WrapArrow (arr (const x))
  liftA2 f (WrapArrow u) (WrapArrow v) = WrapArrow (u &&& v >>> arr (uncurry f))

instance (ArrowZero a, ArrowPlus a) => Alternative (WrappedArrow a b) where
  empty = WrapArrow zeroArrow
  WrapArrow u <|> WrapArrow v = WrapArrow (u <+> v)

optional :: (Alternative f) => f a -> f (Maybe a)
optional v = Just <$> v <|> pure Nothing
