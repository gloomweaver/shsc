{-# LANGUAGE RankNTypes #-}
-- Functions that are used once and move to where they are used: what they bind first must still
-- be computed once, also if there is a type parameter in between.
module Main (main) where

import Data.Array
import Data.IORef
import System.IO.Unsafe (unsafePerformIO)

newtype Step = Step (forall r. (Int -> IO r) -> Int -> IO r)

instance Semigroup Step where
  Step f <> Step g = Step (\k -> f (g k))

run :: Step -> Int -> IO Int
run (Step f) = f return

add :: Int -> Step
add c = Step (\k n -> if n > 100 then print n >> k 0 else k (n + c))
{-# NOINLINE add #-}

counter :: IORef Int
counter = unsafePerformIO (newIORef 0)
{-# NOINLINE counter #-}

costly :: Int -> Int
costly n = unsafePerformIO (modifyIORef counter (+ 1) >> return (sum [1 .. n]))
{-# NOINLINE costly #-}

-- The sum is needed at each step, and computed at the first.
adds :: Int -> Step
adds n = let c = costly n in Step (\k m -> k (m + c))
{-# NOINLINE adds #-}

both :: Int -> Step
both n = add 1 <> adds n <> add 2
{-# NOINLINE both #-}

inner :: Int -> Int -> Int
inner n = let f = let c = costly n in \x -> x + c in \y -> f (y * 2)
{-# NOINLINE inner #-}

-- Indexed by pairs.
grid :: Array (Int, Int) Int
grid = listArray ((0, 0), (9, 9)) [i * i | i <- [0 ..]]

main :: IO ()
main = do
  let s = both 4
  mapM (run s) [1, 2, 95, 200] >>= print
  readIORef counter >>= print
  print (map (inner 3) [1, 2, 3])
  readIORef counter >>= print
  print (sum [grid ! (i, j) - grid ! (j, i) * 2 | i <- [0 .. 9], j <- [i .. 9]])
