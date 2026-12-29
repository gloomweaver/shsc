{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | Threads, MVars and transactions.
module Shsc.Conc where

import Shsc.Base

foreign import prim "c:hs_fork" fork# :: (World# -> Ret# ()) -> World# -> Ret# Thread#

foreign import prim "c:hs_my_thread" myThread# :: World# -> Ret# Thread#

foreign import prim "c:hs_thread_id" threadId# :: Thread# -> Int#

foreign import prim "c:hs_thread_status" threadStatus# :: Thread# -> World# -> Ret# Int#

foreign import prim "c:hs_thread_died" threadDied# :: World# -> Ret# Int#

foreign import prim "c:hs_yield" yield# :: World# -> Ret# Int#

foreign import prim "c:hs_delay" delay# :: Int# -> World# -> Ret# Int#

foreign import prim "c:hs_throw_to" throwTo# :: Thread# -> SomeException -> World# -> Ret# Int#

foreign import prim "c:hs_new_mvar" newMVar# :: World# -> Ret# (MVar# a)

foreign import prim "c:hs_take_mvar" takeMVar# :: MVar# a -> World# -> Ret# a

foreign import prim "c:hs_read_mvar" readMVar# :: MVar# a -> World# -> Ret# a

foreign import prim "c:hs_put_mvar" putMVar# :: MVar# a -> a -> World# -> Ret# Int#

foreign import prim "c:hs_try_put_mvar" tryPutMVar# :: MVar# a -> a -> World# -> Ret# Int#

foreign import prim "c:hs_mvar_full" fullMVar# :: MVar# a -> World# -> Ret# Int#

foreign import prim "ptr_eq" sameMVar# :: MVar# a -> MVar# a -> Int#

foreign import prim "c:hs_stm_lock" stmLock# :: World# -> Ret# Int#

foreign import prim "c:hs_stm_unlock" stmUnlock# :: Int# -> Int# -> World# -> Ret# Int#

done# :: (World# -> Ret# Int#) -> IO ()
done# f = IO (\w -> case f w of Ret# _ -> Ret# ())

-- | A thread, for stopping it or asking how it is.
data ThreadId = ThreadId Thread#

threadNo :: ThreadId -> Int
threadNo (ThreadId t) = I# (threadId# t)

instance Eq ThreadId where a == b = threadNo a == threadNo b

instance Ord ThreadId where compare a b = compare (threadNo a) (threadNo b)

instance Show ThreadId where showsPrec d t = showParen (d >= 11) (showString "ThreadId " . showsPrec d (threadNo t))

-- | What a thread is waiting for.
data BlockReason = BlockedOnMVar | BlockedOnBlackHole | BlockedOnException | BlockedOnSTM | BlockedOnForeignCall | BlockedOnOther
  deriving (Eq, Ord, Show)

-- | How a thread is.
data ThreadStatus = ThreadRunning | ThreadFinished | ThreadBlocked BlockReason | ThreadDied
  deriving (Eq, Ord, Show)

-- | Starts a thread. An exception in it is printed and ends only that thread. The program
-- does not wait for it at the end.
--
-- >>> do { done <- newEmptyMVar; _ <- forkIO (putMVar done (6 * 7)); takeMVar done }
-- 42
forkIO :: IO () -> IO ThreadId
forkIO io = IO (\w -> case fork# (unIO (catchAny io childHandler)) w of Ret# t -> Ret# (ThreadId t))

childHandler :: SomeException -> IO ()
childHandler e = catchAny (real e) childHandler
  where
    real se
      | Just BlockedIndefinitelyOnMVar <- fromException se = return ()
      | Just BlockedIndefinitelyOnSTM <- fromException se = return ()
      | Just ThreadKilled <- fromException se = return ()
      | otherwise =
          done# threadDied# >> hFlush stdout >> getProgName >>= \p ->
            hPutStrLn stderr (p ++ ": " ++ displayException se) >> hFlush stderr

-- | Starts a thread that holds back exceptions from others, and gives it a way to allow them.
forkIOWithUnmask :: ((forall a. IO a -> IO a) -> IO ()) -> IO ThreadId
forkIOWithUnmask io = forkIO (io (withMask 0))

-- | Starts a thread, and runs the second action when it ends, with its result or exception.
forkFinally :: IO a -> (Either SomeException a -> IO ()) -> IO ThreadId
forkFinally action after = mask (\restore -> forkIO (try (restore action) >>= after))

-- | The thread this runs in.
myThreadId :: IO ThreadId
myThreadId = IO (\w -> case myThread# w of Ret# t -> Ret# (ThreadId t))

-- | Lets other threads run first.
yield :: IO ()
yield = done# yield#

-- | Waits this many microseconds, or a little longer. A second is 1000000.
threadDelay :: Int -> IO ()
threadDelay (I# n) = done# (delay# n)

-- | Throws an exception in another thread, and waits until it arrives there.
throwTo :: (Exception e) => ThreadId -> e -> IO ()
throwTo (ThreadId t) e = done# (throwTo# t (toException e))

-- | Stops a thread with the exception 'ThreadKilled'. Its handlers still run.
killThread :: ThreadId -> IO ()
killThread t = throwTo t ThreadKilled

-- | Is a thread running, waiting or done?
threadStatus :: ThreadId -> IO ThreadStatus
threadStatus (ThreadId t) =
  IO
    ( \w -> case threadStatus# t w of
        Ret# n ->
          Ret#
            ( case I# n of
                0 -> ThreadRunning
                1 -> ThreadFinished
                2 -> ThreadDied
                3 -> ThreadBlocked BlockedOnMVar
                4 -> ThreadBlocked BlockedOnBlackHole
                5 -> ThreadBlocked BlockedOnException
                _ -> ThreadBlocked BlockedOnSTM
            )
    )

-- | A place that is empty or holds a value. Taking from an empty one and putting into a full
-- one wait, so it can hand over results, or guard something that only one thread may use.
data MVar a = MVar (MVar# a)

instance Eq (MVar a) where MVar a == MVar b = isTrue# (sameMVar# a b)

-- | Makes an empty one.
newEmptyMVar :: IO (MVar a)
newEmptyMVar = IO (\w -> case newMVar# w of Ret# m -> Ret# (MVar m))

-- | Makes one that holds a value.
newMVar :: a -> IO (MVar a)
newMVar x = newEmptyMVar >>= \m -> putMVar m x >> return m

-- | Reads the value and leaves it in, and waits while there is none.
readMVar :: MVar a -> IO a
-- | Takes the value out, and waits while there is none. If no thread can ever put one in,
-- this throws 'BlockedIndefinitelyOnMVar'.
takeMVar :: MVar a -> IO a
takeMVar (MVar m) = IO (\w -> takeMVar# m w)
readMVar (MVar m) = IO (\w -> readMVar# m w)

-- | Puts a value in, and waits while there is one already. The value is not evaluated, so its
-- work may fall to the thread that takes it.
putMVar :: MVar a -> a -> IO ()
putMVar (MVar m) x = done# (putMVar# m x)

-- | Puts a value in if it is empty, and tells if it was.
tryPutMVar :: MVar a -> a -> IO Bool
tryPutMVar (MVar m) x = IO (\w -> case tryPutMVar# m x w of Ret# n -> Ret# (isTrue# n))

-- | Is it empty at this moment? By the time you use the answer it may no longer be true.
isEmptyMVar :: MVar a -> IO Bool
isEmptyMVar (MVar m) = IO (\w -> case fullMVar# m w of Ret# n -> Ret# (not (isTrue# n)))

-- | Reads the value, if there is one now.
tryReadMVar :: MVar a -> IO (Maybe a)
-- | Takes the value out, if there is one now.
tryTakeMVar :: MVar a -> IO (Maybe a)
tryTakeMVar (MVar m) =
  IO
    ( \w -> case fullMVar# m w of
        Ret# 0# -> Ret# Nothing
        _ -> case takeMVar# m w of Ret# x -> Ret# (Just x)
    )
tryReadMVar (MVar m) =
  IO
    ( \w -> case fullMVar# m w of
        Ret# 0# -> Ret# Nothing
        _ -> case readMVar# m w of Ret# x -> Ret# (Just x)
    )

-- | Replaces the value and gives the old one.
swapMVar :: MVar a -> a -> IO a
swapMVar m new = mask_ (takeMVar m >>= \old -> putMVar m new >> return old)

-- | Like 'withMVar', holding back exceptions from other threads.
withMVarMasked :: MVar a -> (a -> IO b) -> IO b
-- | Uses the value and puts it back in any case.
withMVar :: MVar a -> (a -> IO b) -> IO b
withMVar m io = mask (\restore -> takeMVar m >>= \a -> (restore (io a) `onException` putMVar m a) >>= \b -> putMVar m a >> return b)
withMVarMasked m io = mask_ (takeMVar m >>= \a -> (io a `onException` putMVar m a) >>= \b -> putMVar m a >> return b)

-- | Like 'modifyMVar_', holding back exceptions from other threads.
modifyMVarMasked_ :: MVar a -> (a -> IO a) -> IO ()
-- | Changes the value. After an exception the old one is put back. While this runs, others
-- that want the value wait.
--
-- >>> do { v <- newMVar 1; modifyMVar_ v (pure . (+ 1)); readMVar v }
-- 2
modifyMVar_ :: MVar a -> (a -> IO a) -> IO ()
modifyMVar_ m io = mask (\restore -> takeMVar m >>= \a -> (restore (io a) `onException` putMVar m a) >>= putMVar m)
modifyMVarMasked_ m io = mask_ (takeMVar m >>= \a -> (io a `onException` putMVar m a) >>= putMVar m)

-- | Like 'modifyMVar', holding back exceptions from other threads.
modifyMVarMasked :: MVar a -> (a -> IO (a, b)) -> IO b
-- | Changes the value and gives a result.
modifyMVar :: MVar a -> (a -> IO (a, b)) -> IO b
modifyMVar m io =
  mask
    ( \restore ->
        takeMVar m >>= \a ->
          (restore (io a >>= evaluate) `onException` putMVar m a) >>= \(a', b) -> putMVar m a' >> return b
    )
modifyMVarMasked m io = mask_ (takeMVar m >>= \a -> ((io a >>= evaluate) `onException` putMVar m a) >>= \(a', b) -> putMVar m a' >> return b)

-- | Transactions run one at a time and keep a log that undoes their writes.
newtype STM a = STM (World# -> Ret# a)

unSTM :: STM a -> IO a
unSTM (STM m) = IO m

-- | An action as a part of a transaction, which cannot undo it.
unsafeIOToSTM :: IO a -> STM a
unsafeIOToSTM (IO m) = STM m

-- | A variable for transactions.
data TVar a = TVar (MutVar# a)

instance Eq (TVar a) where TVar a == TVar b = isTrue# (sameMutVar# a b)

instance Functor STM where fmap f m = unsafeIOToSTM (fmap f (unSTM m))

instance Applicative STM where
  pure x = unsafeIOToSTM (return x)
  f <*> x = unsafeIOToSTM (unSTM f <*> unSTM x)

instance Monad STM where m >>= k = unsafeIOToSTM (unSTM m >>= \x -> unSTM (k x))

instance Alternative STM where
  empty = retry
  (<|>) = orElse

instance MonadPlus STM

data Retry = Retry

instance Show Retry where showsPrec _ _ = showString "retry"

instance Exception Retry

stmLog :: IORef [IO ()]
stmLog = unsafePerformIO (newIORef [])
{-# NOINLINE stmLog #-}

unlockSTM :: Bool -> Bool -> IO ()
unlockSTM changed wait = done# (stmUnlock# (flag changed) (flag wait))
  where
    flag b = case b of True -> 1#; False -> 0#

rollback :: IO ()
rollback = readIORef stmLog >>= \l -> writeIORef stmLog [] >> sequence_ l

-- | Runs a transaction: other threads see all of its changes or none.
atomically :: STM a -> IO a
atomically m =
  mask
    ( \restore ->
        let go =
              done# stmLock# >> writeIORef stmLog [] >> try (restore (unSTM m)) >>= \r -> case r of
                Right x -> readIORef stmLog >>= \l -> unlockSTM (not (null l)) False >> return x
                Left e ->
                  rollback >> case fromException e of
                    Just Retry -> unlockSTM False True >> go
                    Nothing -> unlockSTM False False >> throwIO e
         in go
    )

-- | Runs a part of a transaction; undoes only that part when it fails.
nested :: IO a -> (SomeException -> IO a) -> IO a
nested m h =
  readIORef stmLog >>= \outer ->
    writeIORef stmLog []
      >> try m
      >>= \r -> case r of
        Right x -> modifyIORef stmLog (++ outer) >> return x
        Left e -> rollback >> writeIORef stmLog outer >> h e

-- | Gives up on the transaction and tries again once something it has read was changed.
retry :: STM a
retry = unsafeIOToSTM (throwIO Retry)

-- | Runs the second one if the first gives up with 'retry'.
orElse :: STM a -> STM a -> STM a
orElse a b =
  unsafeIOToSTM
    ( nested
        (unSTM a)
        ( \e -> case fromException e of
            Just Retry -> unSTM b
            Nothing -> throwIO e
        )
    )

-- | Throws an exception in a transaction, which undoes its changes.
throwSTM :: (Exception e) => e -> STM a
throwSTM e = unsafeIOToSTM (throwIO e)

-- | Handles an exception in a transaction. The changes of the first part are undone.
catchSTM :: (Exception e) => STM a -> (e -> STM a) -> STM a
catchSTM a h =
  unsafeIOToSTM
    ( nested
        (unSTM a)
        ( \e -> case (fromException e, fromException e) of
            (Just Retry, _) -> throwIO e
            (_, Just x) -> unSTM (h x)
            _ -> throwIO e
        )
    )

-- | Makes a variable in a transaction.
newTVar :: a -> STM (TVar a)
newTVar x = unsafeIOToSTM (newTVarIO x)

-- | Makes a variable outside of a transaction.
newTVarIO :: a -> IO (TVar a)
newTVarIO x = IO (\w -> case newMutVar# x w of Ret# r -> Ret# (TVar r))

-- | The value of a variable.
readTVar :: TVar a -> STM a
readTVar (TVar r) = STM (readMutVar# r)

-- | The value of a variable, outside of a transaction.
readTVarIO :: TVar a -> IO a
readTVarIO v = atomically (readTVar v)

-- | Gives a variable a new value.
writeTVar :: TVar a -> a -> STM ()
writeTVar (TVar v) x = unsafeIOToSTM (readIORef r >>= \old -> modifyIORef stmLog (writeIORef r old :) >> writeIORef r x)
  where
    r = IORef (STRef v)

instance (Semigroup a) => Semigroup (STM a) where (<>) = liftA2 (<>)

instance (Monoid a) => Monoid (STM a) where mempty = pure mempty
