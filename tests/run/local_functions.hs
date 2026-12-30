{-# LANGUAGE RankNTypes #-}
-- Local functions that get the same function from every call, apart from what it captures: with
-- -O they get what it captures instead. Also calls that do not agree, and names that repeat.
module Main (main) where

import Data.IORef
import System.IO.Unsafe (unsafePerformIO)

newtype P a = P (String -> (String -> a -> [(a, String)]) -> [(a, String)])

runP :: P a -> String -> [(a, String)]
runP (P p) s = p s (\r a -> [(a, r)])

newtype Q a = Q { unQ :: forall r. String -> r -> (String -> a -> r) -> r }

instance Functor Q where
  fmap f (Q p) = Q (\s l k -> p s l (\r a -> k r (f a)))
instance Applicative Q where
  pure a = Q (\s _ k -> k s a)
  Q p <*> Q q = Q (\s l k -> p s l (\r f -> q r l (\t a -> k t (f a))))

-- Spaces first, with three ways on.
item :: Q Char
item = Q (\s l k -> case s of { [] -> l; (c : r) -> skip r (\t -> k t c) })
  where skip (' ' : r) k = skip r k
        skip r k = k r
{-# NOINLINE item #-}

tok :: Q a -> Q a
tok (Q p) = Q (\s l k -> p s l (\r a -> case r of
  [] -> k [] a
  (' ' : t) -> k t a
  _ -> k r a))

triple :: Q (Char, Char, Char)
triple = (,,) <$> tok item <*> tok item <*> tok item
{-# NOINLINE triple #-}

counter :: IORef Int
counter = unsafePerformIO (newIORef 0)
{-# NOINLINE counter #-}

costly :: Int -> Int
costly n = unsafePerformIO (modifyIORef counter (+ 1) >> return (n * n))
{-# NOINLINE costly #-}

-- Repeated names in another order, and one call that is different.
swapped :: Int -> Int -> Int -> Int
swapped a b n =
  let go f x = if x > 100 then f x 1 else f (x * 2) (f x 3) + f 1 x
      {-# NOINLINE go #-}
  in case n of
       0 -> go (\x y -> a * x + b * y - a) 5
       1 -> go (\x y -> b * x + a * y - b) 6
       2 -> go (\x y -> b * x + a * y - a) 7
       _ -> go (\x y -> n * x + n * y - n) 8
{-# NOINLINE swapped #-}

-- What is captured is computed once.
shared :: Int -> Bool -> Int
shared n b =
  let c = costly n
      go f = f 1 + f 2 + f 3
      {-# NOINLINE go #-}
  in if b then go (\x -> x + c) + go (\x -> x + n) else go (\x -> x + c)
{-# NOINLINE shared #-}

main :: IO ()
main = do
  mapM_ (\s -> print (unQ triple s Nothing (\r a -> Just (a, r)))) ["abc", "a b c d", "x  y", "", "pq  r  s"]
  print (runP (P (\s k -> k (drop 1 s) (take 1 s))) "hello")
  print [swapped 3 5 n | n <- [0 .. 4]]
  print (shared 7 True, shared 7 False)
  readIORef counter >>= print
