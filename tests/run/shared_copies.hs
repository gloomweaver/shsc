-- Also with -O.
{-# LANGUAGE GADTs, RankNTypes, ScopedTypeVariables #-}
-- Functions that call themselves at other types: copies for one instance are shared,
-- whatever the other types are, but not between instances.
module Main where

import Data.List (intercalate)

data P a where
  Pure :: a -> P a
  Item :: String -> (Int -> a) -> P a
  Ap :: P (b -> a) -> P b -> P a
  Alt :: P a -> P a -> P a

walk :: Monad m => (forall r. String -> (Int -> r) -> m r) -> P a -> m a
walk _ (Pure a) = return a
walk f (Item n k) = f n k
walk f (Ap g x) = do
  h <- walk f g
  y <- walk f x
  return (h y)
walk f (Alt a _) = walk f a

names :: P a -> [String]
names p = case p of
  Pure _ -> []
  Item n _ -> [n]
  Ap g x -> names g ++ names x
  Alt a b -> names a ++ names b

data Nest a = End | Nest a (Nest (a, a))

-- The instance changes with the type here, so there cannot be a copy for each.
render :: Show a => Nest a -> [String]
render End = []
render (Nest a r) = show a : render r

size :: Num n => (a -> n) -> Nest a -> n
size _ End = 0
size f (Nest a r) = f a + size (\(x, y) -> f x + f y) r

newtype Count a = Count (Int -> (a, Int))

instance Functor Count where
  fmap f (Count g) = Count (\n -> let (a, m) = g n in (f a, m))

instance Applicative Count where
  pure a = Count (\n -> (a, n))
  Count f <*> Count g = Count (\n -> let { (h, m) = f n; (a, k) = g m } in (h a, k))

instance Monad Count where
  Count g >>= f = Count (\n -> let { (a, m) = g n; Count h = f a } in h m)

data T = T Int Double String (Maybe Char) [Int] Bool deriving Show

whole :: P T
whole =
  Pure T `Ap` Item "a" (+ 1) `Ap` Item "b" fromIntegral `Ap` Item "c" show
    `Ap` Alt (Item "d" (\n -> if n > 2 then Just 'x' else Nothing)) (Pure Nothing)
    `Ap` Item "e" (\n -> [1 .. n])
    `Ap` Item "f" even

main :: IO ()
main = do
  print =<< walk (\n k -> putStrLn n >> return (k (length n))) whole
  print (walk (\n k -> if n == "z" then Nothing else Just (k 7)) whole)
  let Count f = walk (\_ k -> Count (\n -> (k n, n + 1))) whole
  print (f 0)
  putStrLn (intercalate "," (names whole))
  let nest = Nest 1 (Nest (2, 3) (Nest ((4, 5), (6, 7)) End))
  mapM_ putStrLn (render (nest :: Nest Int))
  print (size id nest :: Int, size fromIntegral (nest :: Nest Int) :: Double)
  print (size (const 1) (Nest 'a' (Nest ('b', 'c') End)) :: Integer)
