-- What an action makes is made each time that it runs, also if it depends on nothing.
module Main where

import Control.Monad.ST.Lazy
import Data.IORef
import Data.STRef
import Ref.Make
import System.IO.Unsafe (unsafePerformIO)

counts :: Int -> ST s [Int]
counts n = do
  r <- strictToLazyST make
  go r n
  where
    go _ 0 = return []
    go (Ref r) k = do
      x <- strictToLazyST (readSTRef r)
      strictToLazyST (writeSTRef r (x + 1))
      fmap (x :) (go (Ref r) (k - 1))
{-# NOINLINE counts #-}

first :: Int -> ST s Int
first n = do
  Ref r <- strictToLazyST make
  x <- strictToLazyST (readSTRef r)
  return (x + n)

-- Rounds of a loop, each with a reference of its own.
rounds :: Int -> [Int]
rounds 0 = []
rounds n = unsafePerformIO (do r <- newIORef 0; modifyIORef r (+ n); readIORef r) : rounds (n - 1)

main :: IO ()
main = do
  print (runST (counts 3))
  print (runST (counts 4))
  print (runST (first 1), runST (first 2))
  print (rounds 4)
