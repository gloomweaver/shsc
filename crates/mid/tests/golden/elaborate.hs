{-# LANGUAGE GADTs, RankNTypes, ScopedTypeVariables, TypeApplications, GeneralizedNewtypeDeriving #-}
module Main where

-- let polymorphism, dictionary passing, monomorphism restriction
pair = let i x = x in (i 'a', i True)
total = foldl (+) 0 [1.5, 2]
twice f = f . f
sumSq xs = sum [x * x | x <- xs]
plus = (+)

-- mutual recursion, one member with a signature
isEven, isOdd' :: Int -> Bool
isEven 0 = True
isEven n = isOdd' (n - 1)
isOdd' n = n /= 0 && isEven (n - 1)

-- polymorphic recursion
data Nested a = Flat a | Nest (Nested [a])
depth :: Nested a -> Int
depth (Flat _) = 0
depth (Nest n) = 1 + depth n

-- classes: superclass, default, constructor class, polymorphic method
class Show a => Pretty a where
  pretty :: a -> String
  pretty x = "<" ++ show x ++ ">"
  prettyL :: Show b => b -> [a] -> String
  prettyL b xs = show b ++ concatMap pretty xs
instance Pretty Int
instance (Pretty a, Pretty b) => Pretty (a, b) where
  pretty (a, b) = pretty a ++ pretty b
class Container f where
  empty :: f a
  insert :: a -> f a -> f a
instance Container [] where
  empty = []
  insert = (:)

-- existentials, rank 2, GADTs
data Showable = forall a. Show a => MkShowable a
showAll :: [Showable] -> [String]
showAll xs = [show x | MkShowable x <- xs]
applyAll :: (forall a. [a] -> Int) -> ([Int], String) -> Int
applyAll f (a, b) = f a + f b
data Expr a where
  IntE :: Int -> Expr Int
  BoolE :: Bool -> Expr Bool
  If :: Expr Bool -> Expr a -> Expr a -> Expr a
  Eq :: Eq b => Expr b -> Expr b -> Expr Bool
eval :: Expr a -> a
eval (IntE n) = n
eval (BoolE b) = b
eval (If c a b) = if eval c then eval a else eval b
eval (Eq a b) = eval a == eval b

-- scoped variables, type application, newtype deriving, inferred contexts
pairUp :: forall a b. (Show a, Show b) => a -> b -> String
pairUp a b = go a ++ go b
  where go :: Show c => c -> String
        go c = show (c, a')
        a' :: a
        a' = a
five = read @Int "5"
newtype Age = Age Int deriving (Eq, Ord, Show, Num)
data Rose f a = Rose a (f (Rose f a))
data P a b = P a [b] deriving (Eq, Show)

main = print (pretty (3 :: Int, 4 :: Int)) >> print (2 ^ 10 / 4)
