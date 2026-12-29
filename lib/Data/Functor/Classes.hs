-- | Eq, Ord and Show for types built with type constructors.
module Data.Functor.Classes (Eq1 (..), eq1, Ord1 (..), compare1, Show1 (..), showsPrec1, Eq2 (..), eq2, Ord2 (..), compare2, showsUnaryWith, showsBinaryWith) where

import Data.Functor.Const
import Data.Functor.Identity
import Data.List.NonEmpty (NonEmpty (..))
import Data.Ord (Down (..))
import Data.Proxy

class Eq1 f where liftEq :: (a -> b -> Bool) -> f a -> f b -> Bool

eq1 :: (Eq1 f, Eq a) => f a -> f a -> Bool
eq1 = liftEq (==)

class (Eq1 f) => Ord1 f where liftCompare :: (a -> b -> Ordering) -> f a -> f b -> Ordering

compare1 :: (Ord1 f, Ord a) => f a -> f a -> Ordering
compare1 = liftCompare compare

class Show1 f where
  liftShowsPrec :: (Int -> a -> ShowS) -> ([a] -> ShowS) -> Int -> f a -> ShowS
  liftShowList :: (Int -> a -> ShowS) -> ([a] -> ShowS) -> [f a] -> ShowS
  liftShowList sp sl = showListWith' (liftShowsPrec sp sl 0)

showsPrec1 :: (Show1 f, Show a) => Int -> f a -> ShowS
showsPrec1 = liftShowsPrec showsPrec showList

class Eq2 f where liftEq2 :: (a -> b -> Bool) -> (c -> d -> Bool) -> f a c -> f b d -> Bool

eq2 :: (Eq2 f, Eq a, Eq b) => f a b -> f a b -> Bool
eq2 = liftEq2 (==) (==)

class (Eq2 f) => Ord2 f where liftCompare2 :: (a -> b -> Ordering) -> (c -> d -> Ordering) -> f a c -> f b d -> Ordering

compare2 :: (Ord2 f, Ord a, Ord b) => f a b -> f a b -> Ordering
compare2 = liftCompare2 compare compare

showListWith' :: (a -> ShowS) -> [a] -> ShowS
showListWith' _ [] s = "[]" ++ s
showListWith' f (x : xs) s = '[' : f x (go xs)
  where
    go [] = ']' : s
    go (y : ys) = ',' : f y (go ys)

showsUnaryWith :: (Int -> a -> ShowS) -> String -> Int -> a -> ShowS
showsUnaryWith sp name d x = showParen (d > 10) (showString name . showChar ' ' . sp 11 x)

showsBinaryWith :: (Int -> a -> ShowS) -> (Int -> b -> ShowS) -> String -> Int -> a -> b -> ShowS
showsBinaryWith sp1 sp2 name d x y = showParen (d > 10) (showString name . showChar ' ' . sp1 11 x . showChar ' ' . sp2 11 y)

instance Eq1 Maybe where
  liftEq _ Nothing Nothing = True
  liftEq eq (Just a) (Just b) = eq a b
  liftEq _ _ _ = False

instance Ord1 Maybe where
  liftCompare _ Nothing Nothing = EQ
  liftCompare _ Nothing _ = LT
  liftCompare _ _ Nothing = GT
  liftCompare c (Just a) (Just b) = c a b

instance Show1 Maybe where
  liftShowsPrec _ _ _ Nothing = showString "Nothing"
  liftShowsPrec sp _ d (Just x) = showsUnaryWith sp "Just" d x

instance Eq1 [] where
  liftEq _ [] [] = True
  liftEq eq (x : xs) (y : ys) = eq x y && liftEq eq xs ys
  liftEq _ _ _ = False

instance Ord1 [] where
  liftCompare _ [] [] = EQ
  liftCompare _ [] _ = LT
  liftCompare _ _ [] = GT
  liftCompare c (x : xs) (y : ys) = c x y <> liftCompare c xs ys

instance Show1 [] where liftShowsPrec _ sl _ = sl

instance Eq1 NonEmpty where liftEq eq (a :| as) (b :| bs) = eq a b && liftEq eq as bs

instance Ord1 NonEmpty where liftCompare c (a :| as) (b :| bs) = c a b <> liftCompare c as bs

instance Show1 NonEmpty where
  liftShowsPrec sp sl d (a :| as) = showParen (d > 5) (sp 6 a . showString " :| " . sl as)

instance Eq1 Identity where liftEq eq (Identity a) (Identity b) = eq a b

instance Ord1 Identity where liftCompare c (Identity a) (Identity b) = c a b

instance Show1 Identity where liftShowsPrec sp _ d (Identity x) = showsUnaryWith sp "Identity" d x

instance Eq1 Down where liftEq eq (Down a) (Down b) = eq a b

instance Ord1 Down where
  liftCompare c (Down a) (Down b) = case c a b of LT -> GT; EQ -> EQ; GT -> LT

instance Eq1 Proxy where liftEq _ _ _ = True

instance Ord1 Proxy where liftCompare _ _ _ = EQ

instance Show1 Proxy where liftShowsPrec _ _ _ _ = showString "Proxy"

instance (Eq a) => Eq1 (Either a) where liftEq = liftEq2 (==)

instance (Ord a) => Ord1 (Either a) where liftCompare = liftCompare2 compare

instance (Show a) => Show1 (Either a) where
  liftShowsPrec _ _ d (Left x) = showsUnaryWith showsPrec "Left" d x
  liftShowsPrec sp _ d (Right x) = showsUnaryWith sp "Right" d x

instance Eq2 Either where
  liftEq2 e _ (Left a) (Left b) = e a b
  liftEq2 _ e (Right a) (Right b) = e a b
  liftEq2 _ _ _ _ = False

instance Ord2 Either where
  liftCompare2 c _ (Left a) (Left b) = c a b
  liftCompare2 _ _ (Left _) _ = LT
  liftCompare2 _ _ _ (Left _) = GT
  liftCompare2 _ c (Right a) (Right b) = c a b

instance (Eq a) => Eq1 ((,) a) where liftEq = liftEq2 (==)

instance (Ord a) => Ord1 ((,) a) where liftCompare = liftCompare2 compare

instance (Show a) => Show1 ((,) a) where
  liftShowsPrec sp _ _ (x, y) = showChar '(' . shows x . showChar ',' . sp 0 y . showChar ')'

instance Eq2 (,) where liftEq2 e f (a, b) (c, d) = e a c && f b d

instance Ord2 (,) where liftCompare2 e f (a, b) (c, d) = e a c <> f b d

instance (Eq a) => Eq1 (Const a) where liftEq _ (Const a) (Const b) = a == b

instance (Ord a) => Ord1 (Const a) where liftCompare _ (Const a) (Const b) = compare a b
