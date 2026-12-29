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

data ThreadId = ThreadId Thread#

threadNo :: ThreadId -> Int
threadNo (ThreadId t) = I# (threadId# t)

instance Eq ThreadId where a == b = threadNo a == threadNo b

instance Ord ThreadId where compare a b = compare (threadNo a) (threadNo b)

instance Show ThreadId where showsPrec d t = showParen (d >= 11) (showString "ThreadId " . showsPrec d (threadNo t))

data BlockReason = BlockedOnMVar | BlockedOnBlackHole | BlockedOnException | BlockedOnSTM | BlockedOnForeignCall | BlockedOnOther
  deriving (Eq, Ord, Show)

data ThreadStatus = ThreadRunning | ThreadFinished | ThreadBlocked BlockReason | ThreadDied
  deriving (Eq, Ord, Show)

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

forkIOWithUnmask :: ((forall a. IO a -> IO a) -> IO ()) -> IO ThreadId
forkIOWithUnmask io = forkIO (io (withMask 0))

forkFinally :: IO a -> (Either SomeException a -> IO ()) -> IO ThreadId
forkFinally action after = mask (\restore -> forkIO (try (restore action) >>= after))

myThreadId :: IO ThreadId
myThreadId = IO (\w -> case myThread# w of Ret# t -> Ret# (ThreadId t))

yield :: IO ()
yield = done# yield#

threadDelay :: Int -> IO ()
threadDelay (I# n) = done# (delay# n)

throwTo :: (Exception e) => ThreadId -> e -> IO ()
throwTo (ThreadId t) e = done# (throwTo# t (toException e))

killThread :: ThreadId -> IO ()
killThread t = throwTo t ThreadKilled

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

data MVar a = MVar (MVar# a)

instance Eq (MVar a) where MVar a == MVar b = isTrue# (sameMVar# a b)

newEmptyMVar :: IO (MVar a)
newEmptyMVar = IO (\w -> case newMVar# w of Ret# m -> Ret# (MVar m))

newMVar :: a -> IO (MVar a)
newMVar x = newEmptyMVar >>= \m -> putMVar m x >> return m

takeMVar, readMVar :: MVar a -> IO a
takeMVar (MVar m) = IO (\w -> takeMVar# m w)
readMVar (MVar m) = IO (\w -> readMVar# m w)

putMVar :: MVar a -> a -> IO ()
putMVar (MVar m) x = done# (putMVar# m x)

tryPutMVar :: MVar a -> a -> IO Bool
tryPutMVar (MVar m) x = IO (\w -> case tryPutMVar# m x w of Ret# n -> Ret# (isTrue# n))

isEmptyMVar :: MVar a -> IO Bool
isEmptyMVar (MVar m) = IO (\w -> case fullMVar# m w of Ret# n -> Ret# (not (isTrue# n)))

tryTakeMVar, tryReadMVar :: MVar a -> IO (Maybe a)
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

swapMVar :: MVar a -> a -> IO a
swapMVar m new = mask_ (takeMVar m >>= \old -> putMVar m new >> return old)

withMVar, withMVarMasked :: MVar a -> (a -> IO b) -> IO b
withMVar m io = mask (\restore -> takeMVar m >>= \a -> (restore (io a) `onException` putMVar m a) >>= \b -> putMVar m a >> return b)
withMVarMasked m io = mask_ (takeMVar m >>= \a -> (io a `onException` putMVar m a) >>= \b -> putMVar m a >> return b)

modifyMVar_, modifyMVarMasked_ :: MVar a -> (a -> IO a) -> IO ()
modifyMVar_ m io = mask (\restore -> takeMVar m >>= \a -> (restore (io a) `onException` putMVar m a) >>= putMVar m)
modifyMVarMasked_ m io = mask_ (takeMVar m >>= \a -> (io a `onException` putMVar m a) >>= putMVar m)

modifyMVar, modifyMVarMasked :: MVar a -> (a -> IO (a, b)) -> IO b
modifyMVar m io =
  mask
    ( \restore ->
        takeMVar m >>= \a ->
          (restore (io a >>= evaluate) `onException` putMVar m a) >>= \(a', b) -> putMVar m a' >> return b
    )
modifyMVarMasked m io = mask_ (takeMVar m >>= \a -> ((io a >>= evaluate) `onException` putMVar m a) >>= \(a', b) -> putMVar m a' >> return b)

-- | Transactions run one at a time and keep a log that undoes their writes.
newtype STM a = STM (IO a)

unSTM :: STM a -> IO a
unSTM (STM m) = m

data TVar a = TVar (IORef a)

instance Eq (TVar a) where TVar a == TVar b = a == b

instance Functor STM where fmap f (STM m) = STM (fmap f m)

instance Applicative STM where
  pure x = STM (return x)
  STM f <*> STM x = STM (f <*> x)

instance Monad STM where STM m >>= k = STM (m >>= \x -> unSTM (k x))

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

atomically :: STM a -> IO a
atomically (STM m) =
  mask
    ( \restore ->
        let go =
              done# stmLock# >> writeIORef stmLog [] >> try (restore m) >>= \r -> case r of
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

retry :: STM a
retry = STM (throwIO Retry)

orElse :: STM a -> STM a -> STM a
orElse (STM a) (STM b) =
  STM
    ( nested
        a
        ( \e -> case fromException e of
            Just Retry -> b
            Nothing -> throwIO e
        )
    )

throwSTM :: (Exception e) => e -> STM a
throwSTM e = STM (throwIO e)

catchSTM :: (Exception e) => STM a -> (e -> STM a) -> STM a
catchSTM (STM a) h =
  STM
    ( nested
        a
        ( \e -> case (fromException e, fromException e) of
            (Just Retry, _) -> throwIO e
            (_, Just x) -> unSTM (h x)
            _ -> throwIO e
        )
    )

unsafeIOToSTM :: IO a -> STM a
unsafeIOToSTM = STM

newTVar :: a -> STM (TVar a)
newTVar x = STM (newTVarIO x)

newTVarIO :: a -> IO (TVar a)
newTVarIO x = fmap TVar (newIORef x)

readTVar :: TVar a -> STM a
readTVar (TVar r) = STM (readIORef r)

readTVarIO :: TVar a -> IO a
readTVarIO v = atomically (readTVar v)

writeTVar :: TVar a -> a -> STM ()
writeTVar (TVar r) x = STM (readIORef r >>= \old -> modifyIORef stmLog (writeIORef r old :) >> writeIORef r x)

instance (Semigroup a) => Semigroup (STM a) where (<>) = liftA2 (<>)

instance (Monoid a) => Monoid (STM a) where mempty = pure mempty
