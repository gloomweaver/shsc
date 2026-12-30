{-# LANGUAGE MagicHash #-}
-- Functions that differ in names only share their code. Constants that are computed once,
-- functions that differ in what they refer to, and exports must stay what they are.
module Main where
import Data.IORef
import System.IO.Unsafe (unsafePerformIO)

counter1, counter2 :: IORef Int
counter1 = unsafePerformIO (newIORef 0)
{-# NOINLINE counter1 #-}
counter2 = unsafePerformIO (newIORef 0)
{-# NOINLINE counter2 #-}

next1, next2 :: IO Int
next1 = modifyIORef counter1 (+ 1) >> readIORef counter1
{-# NOINLINE next1 #-}
next2 = modifyIORef counter2 (+ 1) >> readIORef counter2
{-# NOINLINE next2 #-}

data A = A Int | B deriving Show
data C = C Int | D deriving Show
data E = F | E Int deriving Show

a :: A -> Int
a (A n) = n + 1
a B = 0
{-# NOINLINE a #-}
c :: C -> Int
c (C n) = n + 1
c D = 0
{-# NOINLINE c #-}
e :: E -> Int
e (E n) = n + 1
e F = 0
{-# NOINLINE e #-}

even1, odd1, even2, odd2, odd3 :: Int -> Bool
even1 0 = True
even1 n = odd1 (n - 1)
{-# NOINLINE even1 #-}
odd1 0 = False
odd1 n = even1 (n - 1)
{-# NOINLINE odd1 #-}
even2 0 = True
even2 n = odd2 (n - 1)
{-# NOINLINE even2 #-}
odd2 0 = False
odd2 n = even2 (n - 1)
{-# NOINLINE odd2 #-}
odd3 0 = True
odd3 n = even2 (n - 1)
{-# NOINLINE odd3 #-}

less, more :: Double -> Double -> Bool
less x y = x < y
{-# NOINLINE less #-}
more y x = x < y
{-# NOINLINE more #-}

word1, word2, word3 :: Bool -> String
word1 b = if b then "one" else "two"
{-# NOINLINE word1 #-}
word2 b = if b then "one" else "two"
{-# NOINLINE word2 #-}
word3 b = if b then "one" else "three"
{-# NOINLINE word3 #-}

main :: IO ()
main = do
  _ <- next1
  _ <- next1
  x <- next1
  y <- next2
  print (x, y)
  print (a (A 1), a B, c (C 2), c D, e (E 3), e F)
  print (A 1, C 1, E 1, B, D, F)
  print [f n | f <- [even1, odd1, even2, odd2, odd3], n <- [4, 5]]
  print (less 1 2, more 1 2)
  putStrLn (unwords [f b | f <- [word1, word2, word3], b <- [True, False]])
