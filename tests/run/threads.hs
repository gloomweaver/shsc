{-# OPTIONS_GHC -fno-omit-yields #-}
-- Threads, MVars, channels, asynchronous exceptions and transactions.
import Control.Concurrent
import Control.Exception
import Control.Monad
import GHC.Conc (atomically, newTVarIO, readTVar, writeTVar, retry, orElse, threadStatus, newTVar)
import System.IO.Unsafe
import System.Timeout
-- | Never ends and allocates nothing.
spin :: Int -> Int
spin n = if n == 0 then n else spin (if n > 100 then 1 else n + 1)

main :: IO ()
main = do
  -- ping pong
  a <- newEmptyMVar
  b <- newEmptyMVar
  _ <- forkIO (forM_ [1 .. 5 :: Int] (\i -> takeMVar a >>= \x -> putMVar b (x * i)))
  forM_ [10 .. 14] (\x -> putMVar a x >> takeMVar b >>= print)
  -- many threads, each doing real work so that the timer switches them
  done <- newEmptyMVar
  forM_ [1 .. 200 :: Int] (\i -> forkIO (evaluate (sum [1 .. i * 1000]) >>= putMVar done))
  fmap sum (replicateM 200 (takeMVar done)) >>= print
  -- a busy loop does not stop others
  t <- forkIO (evaluate (spin 1) >>= print)
  threadDelay 20000
  putStrLn "still here"
  killThread t
  yield
  threadStatus t >>= print
  -- channels
  c <- newChan
  _ <- forkIO (mapM_ (writeChan c) [1 .. 10 :: Int])
  xs <- getChanContents c
  print (take 10 xs)
  -- timeouts and masking
  timeout 10000 (threadDelay 10000000) >>= print
  timeout 1000000 (return 'x') >>= print
  r <- newEmptyMVar
  m <- newEmptyMVar
  t2 <- mask (\restore -> forkIO ((restore (putMVar m () >> threadDelay 10000000) `catch` \e -> print (e :: AsyncException)) >> getMaskingState >>= putMVar r))
  takeMVar m
  killThread t2
  takeMVar r >>= print
  mask_ getMaskingState >>= print
  (throwIO (userError "x") `catch` \e -> print (e :: IOException) >> getMaskingState >>= print)
  getMaskingState >>= print
  -- deadlock
  e <- newEmptyMVar :: IO (MVar ())
  r1 <- try (takeMVar e)
  print (r1 :: Either BlockedIndefinitelyOnMVar ())
  -- a thunk shared by two threads
  let shared = sum [1 .. 3000000 :: Int]
  _ <- forkIO (evaluate shared >> return ())
  yield
  print shared
  -- transactions
  v <- newTVarIO (0 :: Int)
  _ <- forkIO (forM_ [1 .. 5] (\i -> threadDelay 1000 >> atomically (readTVar v >>= writeTVar v . (+ i))))
  atomically (readTVar v >>= \x -> when (x < 15) retry)
  x <- atomically ((writeTVar v 100 >> retry) `orElse` readTVar v)
  print x
  r3 <- try (evaluate (let y = y + 1 :: Int in y))
  print (either (\ex -> show (ex :: NonTermination)) show r3)
