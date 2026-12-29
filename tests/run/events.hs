{-# OPTIONS_GHC -threaded #-}

-- | Callbacks for files and times.
import Control.Concurrent
import Control.Monad
import Foreign
import GHC.Event
import System.IO
import System.Posix.Internals (c_close, c_pipe, c_read, c_write)
import System.Posix.Types

main :: IO ()
main = do
  Just m <- getSystemEventManager
  t <- getSystemTimerManager
  print (evtRead, evtWrite, evtRead <> evtWrite, mempty :: Event, [OneShot <> MultiShot, mempty])
  fds <- mallocArray 2
  _ <- c_pipe fds
  [r, w] <- peekArray 2 fds
  got <- newEmptyMVar
  k <- registerFd m (\_ e -> allocaBytes 1 (\p -> c_read r p 1 >> peek p) >>= \b -> putMVar got (e, b :: Word8)) (Fd r) evtRead MultiShot
  forM_ [65, 66, 67] $ \b -> with (b :: Word8) (\p -> c_write w p 1) >> takeMVar got >>= print
  unregisterFd m k
  _ <- registerFd m (\key e -> print (keyFd key == Fd w, e) >> putMVar got (e, 0)) (Fd w) evtWrite OneShot
  _ <- takeMVar got
  -- Times: one that fires, one that is stopped, one that is moved. They are far apart, as
  -- the machine may be busy.
  done <- newEmptyMVar
  _ <- registerTimeout t 800000 (putMVar done "second")
  a <- registerTimeout t 400000 (putMVar done "never")
  b <- registerTimeout t 5000000 (putMVar done "first")
  unregisterTimeout t a
  updateTimeout t b 5000
  takeMVar done >>= putStrLn
  takeMVar done >>= putStrLn
  unregisterTimeout t b
