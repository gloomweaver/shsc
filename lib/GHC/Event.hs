-- | Callbacks for files and times. Each registration is a light thread that waits.
module GHC.Event (EventManager, TimerManager, getSystemEventManager, getSystemTimerManager, new, Event, evtRead, evtWrite, IOCallback, FdKey (keyFd), Lifetime (..), registerFd, unregisterFd, unregisterFd_, closeFd, TimeoutCallback, TimeoutKey, registerTimeout, updateTimeout, unregisterTimeout) where

import Control.Concurrent
import Control.Monad
import Data.Bits
import Data.IORef
import Data.List (intercalate, partition)
import GHC.Event.Unique
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Types (Fd (..))

foreign import ccall safe "hs_wait_fd" waitFd :: Int -> Int -> IO ()

foreign import ccall safe "hs_fd_closed" fdClosed :: Int -> IO ()

data EventManager = EventManager UniqueSource (IORef [Registered])

-- | A registration, and whether it is still wanted.
data Registered = Registered FdKey (IORef Bool)

data TimerManager = TimerManager

-- | What to wait for: `evtRead`, `evtWrite` or both.
newtype Event = Event Int deriving (Eq)

instance Show Event where
  show e = "[" ++ intercalate "," [n | (x, n) <- [(evtRead, "evtRead"), (evtWrite, "evtWrite"), (evtClose, "evtClose")], e `eventIs` x] ++ "]"

instance Semigroup Event where
  Event a <> Event b = Event (a .|. b)

instance Monoid Event where
  mempty = Event 0

-- | Whether the two have something in common.
eventIs :: Event -> Event -> Bool
eventIs (Event a) (Event b) = a .&. b /= 0

evtRead, evtWrite :: Event
evtRead = Event 1
evtWrite = Event 4

-- | The file was closed. Nothing waits for that here.
evtClose :: Event
evtClose = Event 8

-- | Whether a registration ends after its first event.
data Lifetime = OneShot | MultiShot deriving (Show, Eq)

instance Semigroup Lifetime where
  OneShot <> a = a
  MultiShot <> _ = MultiShot

instance Monoid Lifetime where
  mempty = OneShot

type IOCallback = FdKey -> Event -> IO ()

-- | A registration: its file and its number.
data FdKey = FdKey {keyFd :: Fd, keyUnique :: Unique} deriving (Eq, Show)

manager :: EventManager
manager = unsafePerformIO new
{-# NOINLINE manager #-}

new :: IO EventManager
new = EventManager <$> newSource <*> newIORef []

getSystemEventManager :: IO (Maybe EventManager)
getSystemEventManager = return (Just manager)

getSystemTimerManager :: IO TimerManager
getSystemTimerManager = return TimerManager

-- | Calls the function when the file is ready, in another thread.
registerFd :: EventManager -> IOCallback -> Fd -> Event -> Lifetime -> IO FdKey
registerFd (EventManager source all') call fd@(Fd n) events life = do
  live <- newIORef True
  key <- FdKey fd <$> newUnique source
  let watch e@(Event bits) = forkIO (loop e bits)
      loop e bits = do
        waitFd (fromIntegral n) bits
        go <- if life == OneShot then atomicModifyIORef' live (\l -> (False, l)) else readIORef live
        when go $ do
          when (life == OneShot) (void (forget all' key))
          call key e
          again <- readIORef live
          when again (yield >> loop e bits)
  atomicModifyIORef' all' (\l -> (Registered key live : l, ()))
  mapM_ watch [e | e <- [evtRead, evtWrite], events `eventIs` e]
  return key

forget :: IORef [Registered] -> FdKey -> IO [Registered]
forget all' k = atomicModifyIORef' all' (\l -> let (mine, rest) = partition (\(Registered x _) -> x == k) l in (rest, mine))

-- | Ends a registration. A callback that is running goes on.
unregisterFd :: EventManager -> FdKey -> IO ()
unregisterFd m k = void (unregisterFd_ m k)

unregisterFd_ :: EventManager -> FdKey -> IO Bool
unregisterFd_ (EventManager _ all') k = do
  mine <- forget all' k
  mapM_ (\(Registered _ live) -> writeIORef live False) mine
  -- Those that wait find out when they look at the file again.
  unless (null mine) (fdClosed (fromIntegral (keyFd k)))
  return False

-- | Closes a file and tells those that wait for it.
closeFd :: EventManager -> (Fd -> IO ()) -> Fd -> IO ()
closeFd m@(EventManager _ all') close fd@(Fd n) = do
  ks <- filter ((== fd) . keyFd) . map (\(Registered k _) -> k) <$> readIORef all'
  mapM_ (unregisterFd_ m) ks
  close fd
  fdClosed (fromIntegral n)

type TimeoutCallback = IO ()

-- | The thread that sleeps, until it is over, and what it does then.
data TimeoutKey = TimeoutKey (MVar (Maybe ThreadId)) TimeoutCallback

instance Eq TimeoutKey where
  TimeoutKey a _ == TimeoutKey b _ = a == b

-- | Runs an action after so many microseconds, in another thread.
registerTimeout :: TimerManager -> Int -> TimeoutCallback -> IO TimeoutKey
registerTimeout _ us call = do
  state <- newEmptyMVar
  forkIO (sleeper state us call) >>= putMVar state . Just
  return (TimeoutKey state call)

sleeper :: MVar (Maybe ThreadId) -> Int -> TimeoutCallback -> IO ()
sleeper state us call = do
  threadDelay (max 0 us)
  me <- myThreadId
  mine <- modifyMVar state (\s -> return (if s == Just me then (Nothing, True) else (s, False)))
  when mine call

-- | Ends it so many microseconds from now instead.
updateTimeout :: TimerManager -> TimeoutKey -> Int -> IO ()
updateTimeout _ (TimeoutKey state call) us = modifyMVar_ state $ \s -> case s of
  Nothing -> return Nothing
  Just t -> killThread t >> fmap Just (forkIO (sleeper state us call))

unregisterTimeout :: TimerManager -> TimeoutKey -> IO ()
unregisterTimeout _ (TimeoutKey state _) = modifyMVar_ state (\s -> mapM_ killThread s >> return Nothing)
