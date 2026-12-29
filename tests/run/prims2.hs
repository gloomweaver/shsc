{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- GHC's primitive operations: arrays, variables, exceptions, threads.
module Main (main) where

import Control.Exception
import GHC.Conc (ThreadId (..))
import GHC.Exts
import GHC.IO (IO (..))
import GHC.MVar (MVar (..))
import GHC.ST (ST (..), runST)

data A a = A (Array# a)

data S a = S (SmallArray# a)

listA :: A a -> [a]
listA (A a) = [case indexArray# a i of (# x #) -> x | I# i <- [0 .. I# (sizeofArray# a) - 1]]

listS :: S a -> [a]
listS (S a) = [case indexSmallArray# a i of (# x #) -> x | I# i <- [0 .. I# (sizeofSmallArray# a) - 1]]

fromA :: a -> [a] -> A a
fromA z xs = runST (ST (\s -> case newArray# n z s of
  (# t, m #) -> case go m 0# xs t of u -> case unsafeFreezeArray# m u of (# v, a #) -> (# v, A a #)))
  where
    !(I# n) = length xs
    go _ _ [] s = s
    go m i (y : ys) s = go m (i +# 1#) ys (writeArray# m i y s)

io_ :: (State# RealWorld -> State# RealWorld) -> IO ()
io_ f = IO (\s -> (# f s, () #))

main :: IO ()
main = do
  let a@(A a#) = fromA 'z' ['a' .. 'l']
  print (listA a)
  print (listA (A (cloneArray# a# 3# 4#)))
  print (listA (runST (ST (\s -> case thawArray# a# 0# 6# s of
    (# t, m #) -> case copyArray# a# 8# m 1# 3# t of
      u -> case copyMutableArray# m 0# m 2# 3# u of
        v -> case freezeArray# m 1# 5# v of (# w, r #) -> (# w, A r #)))))
  print (listS (runST (ST (\s -> case newSmallArray# 5# (0 :: Int) s of
    (# t, m #) -> case writeSmallArray# m 2# 7 t of
      u -> case shrinkSmallMutableArray# m 4# u of
        v -> case getSizeofSmallMutableArray# m v of
          (# w, n #) -> case writeSmallArray# m 0# (I# n) w of
            x -> case unsafeFreezeSmallArray# m x of (# y, r #) -> (# y, S r #)))))
  -- a comparison by address
  let !old = 5 :: Integer
  r <- IO (\s -> case newArray# 2# old s of
    (# t, m #) -> case readArray# m 0# t of
      (# t0, cur #) -> case casArray# m 0# cur 6 t0 of
        (# u, f1, x #) -> case casArray# m 0# cur 7 u of
          (# v, f2, y #) -> (# v, [(I# f1, x), (I# f2, y)] #))
  print r
  -- variables
  xs <- IO (\s -> case newMutVar# (1 :: Int) s of
    (# t, v #) -> case atomicModifyMutVar2# v (\x -> (x + 1, "r")) t of
      (# u, o, (_, w) #) -> case atomicModifyMutVar_# v (* 10) u of
        (# u1, o1, n1 #) -> case atomicSwapMutVar# v 99 u1 of
          (# u2, o2 #) -> case readMutVar# v u2 of
            (# u3, z #) -> (# u3, (o, w, [o1, n1, o2, z]) #))
  print xs
  -- exceptions
  c <- IO (catch# (raiseIO# (toException (userError "x"))) (\e s -> (# s, show (e :: SomeException) #)))
  putStrLn c
  d <- try (evaluate (I# (raise# (toException Overflow)))) :: IO (Either ArithException Int)
  print d
  m <- IO (\s -> case getMaskingState# s of
    (# t, i #) -> case maskAsyncExceptions# (\s1 -> case getMaskingState# s1 of (# t1, j #) -> (# t1, I# j #)) t of
      (# u, j #) -> case maskUninterruptible# (\s2 -> case getMaskingState# s2 of (# t2, k #) -> (# t2, I# k #)) u of
        (# v, k #) -> (# v, [I# i, j, k] #))
  print m
  -- threads
  e <- IO (\s -> case newMVar# s of
    (# t, v #) -> case fork# (IO (\s1 -> (# putMVar# v "from a thread" s1, () #)) `seq` (\s1 -> (# putMVar# v "from a thread" s1, () #))) t of
      (# u, _ #) -> case takeMVar# v u of
        (# w, x #) -> case tryTakeMVar# v w of
          (# w1, n, _ #) -> case tryPutMVar# v "again" w1 of
            (# w2, k #) -> case isEmptyMVar# v w2 of
              (# w3, q #) -> (# w3, (x, I# n, I# k, I# q) #))
  print e
  -- transactions
  f <- IO (\s -> case newTVar# (3 :: Int) s of
    (# t, v #) -> case atomically# (\s1 -> case readTVar# v s1 of (# t1, x #) -> (# writeTVar# v (x * 2) t1, x #)) t of
      (# u, x #) -> case atomically# (catchRetry# (\s2 -> case writeTVar# v 0 s2 of t2 -> retry# t2) (\s2 -> readTVar# v s2)) u of
        (# w, y #) -> (# w, (x, y) #))
  print f
  -- the rest
  g <- IO (\s -> case makeStablePtr# "stable" s of
    (# t, p #) -> case deRefStablePtr# p t of (# u, x #) -> (# u, x #))
  putStrLn g
  h <- IO (\s -> case makeStableName# old s of
    (# t, n1 #) -> case makeStableName# old t of
      (# u, n2 #) -> (# u, isTrue# (eqStableName# n1 n2) #))
  print h
  IO (\s -> keepAlive# old s (\t -> unIO' (print old) t))
  k <- IO (\s -> case mkWeakNoFinalizer# old "weak" s of
    (# t, w #) -> case deRefWeak# w t of
      (# u, n, x #) -> case finalizeWeak# w u of
        (# v, _, _ #) -> case deRefWeak# w v of (# w1, n2, _ #) -> (# w1, (I# n, x, I# n2) #))
  print k
  print (I# (runRW# (\s -> case newByteArray# 8# s of (# t, b #) -> case writeIntArray# b 0# 42# t of u -> case readIntArray# b 0# u of (# _, x #) -> x)))
  where
    unIO' (IO q) = q
