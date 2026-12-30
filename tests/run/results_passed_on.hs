{-# LANGUAGE UnboxedTuples #-}
module Main (main) where

import Data.IORef
import System.IO.Unsafe (unsafeInterleaveIO)

-- What an action returns is not looked at by passing it on.
{-# NOINLINE after #-}
after :: IORef Int -> IO a -> IO a
after r m = do
  x <- m
  modifyIORef r (+ 1)
  pure x

{-# NOINLINE pick #-}
pick :: Bool -> IORef Int -> IO a -> IO a
pick b r m = do
  x <- m
  if b then writeIORef r 10 >> pure x else pure x

{-# NOINLINE pair #-}
pair :: (Int -> (# a, Int #)) -> Int -> (# a, Int #)
pair f n = case f n of
  (# a, k #) -> if k > 3 then (# a, k #) else pair f (n + 1)

main :: IO ()
main = do
  r <- newIORef 0
  _ <- after r (pure (error "looked at" :: Int))
  _ <- pick True r (pure (error "looked at" :: Int))
  _ <- after r (pick False r (unsafeInterleaveIO (error "looked at" :: IO Int)))
  readIORef r >>= print
  case pair (\n -> (# error "looked at" :: Int, n #)) 0 of (# _, k #) -> print k
