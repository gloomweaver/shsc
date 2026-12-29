{-# LANGUAGE GHC2024 #-}
{-# LANGUAGE DefaultSignatures, DerivingVia, FunctionalDependencies, DeriveAnyClass, UndecidableInstances #-}

-- Default signatures, functional dependencies, Coercible, deriving via and
-- constraint synonyms.
module Main (main) where

import Data.Coerce
import Data.Kind
import Data.Monoid

class Pretty a where
  pretty :: a -> String
  default pretty :: (Show a) => a -> String
  pretty x = "<" ++ show x ++ ">"
  prettyList :: [a] -> String
  prettyList = concatMap pretty

instance Pretty Int

instance Pretty Bool where
  pretty = show

data Colour = Red | Green
  deriving stock (Show)
  deriving anyclass (Pretty)

instance (Show a) => Pretty (Maybe a)

class Container f a | f -> a where
  empty :: f
  insert :: a -> f -> f
  toL :: f -> [a]

newtype Ints = Ints [Int]

instance Container Ints Int where
  empty = Ints []
  insert x (Ints l) = Ints (x : l)
  toL (Ints l) = l

class (Monad m) => MonadSt s m | m -> s where
  get' :: m s
  put' :: s -> m ()

newtype St s a = St {runSt :: s -> (a, s)}

instance Functor (St s) where
  fmap f (St g) = St (\s -> let (a, t) = g s in (f a, t))

instance Applicative (St s) where
  pure a = St (\s -> (a, s))
  St f <*> St g = St (\s -> let (h, t) = f s; (a, u) = g t in (h a, u))

instance Monad (St s) where
  St g >>= f = St (\s -> let (a, t) = g s in runSt (f a) t)

instance MonadSt s (St s) where
  get' = St (\s -> (s, s))
  put' s = St (const ((), s))

newtype Wrap m a = Wrap {unWrap :: m a}
  deriving newtype (Functor, Applicative, Monad)

instance (MonadSt s m) => MonadSt s (Wrap m) where
  get' = Wrap get'
  put' = Wrap . put'

tick :: (MonadSt Int m) => m Int
tick = do
  n <- get'
  put' (n + 1)
  pure n

-- The state's type comes from the dependency alone.
twice m = do
  a <- get'
  _ <- m
  b <- get'
  pure (a == b)

type Stringy a = (Show a, Read a)

type Both c a = (Stringy a, Ord a)

again :: (Both Int a) => a -> a -> a
again x y = read (show (max x y))

newtype Age = Age Int
  deriving stock (Show, Eq)
  deriving (Semigroup, Monoid) via (Sum Int)
  deriving newtype (Num, Ord)

newtype Score = Score Int deriving (Show)

deriving via (Max' Int) instance Semigroup Score

newtype Max' a = Max' a

instance (Ord a) => Semigroup (Max' a) where
  Max' a <> Max' b = Max' (max a b)

newtype Id' a = Id' a deriving (Show)

ages :: [Int] -> [Age]
ages = coerce

under :: (Coercible a b) => (b -> b) -> a -> a
under f = coerce f

main :: IO ()
main = do
  putStrLn (pretty (3 :: Int))
  putStrLn (prettyList [True, False])
  putStrLn (prettyList [Red, Green])
  putStrLn (pretty (Just 'x'))
  print (sum (toL (insert 1 (insert 2 (empty :: Ints)))))
  print (runSt (unWrap (tick >> tick >> tick)) 5)
  print (fst (runSt (twice tick) 1), fst (runSt (twice (pure ())) 'c'))
  print (again 3 (4 :: Int))
  print (mconcat (ages [1, 2, 3]) + 1)
  print (Score 3 <> Score 9 <> Score 5)
  print (coerce (Just [Sum (3 :: Int)]) :: Maybe [Int])
  print ((coerce :: (Int -> Sum Int) -> Sum Int -> Int) (Sum . (+ 1)) 4)
  print (under @Age @Int (* 2) (Age 21))
  print (coerce (Id' (Id' 'q')) :: Char)
