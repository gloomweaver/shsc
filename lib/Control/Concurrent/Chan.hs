-- | Channels: queues between threads, without a limit.
module Control.Concurrent.Chan (Chan, newChan, writeChan, readChan, dupChan, getChanContents, writeList2Chan) where

import Control.Exception (mask_)
import Shsc.Conc
import System.IO.Unsafe (unsafeInterleaveIO)

-- | A queue that threads write to and read from. It has no limit, so a slow reader lets it
-- grow.
data Chan a = Chan (MVar (Stream a)) (MVar (Stream a))

instance Eq (Chan a) where Chan a _ == Chan b _ = a == b

type Stream a = MVar (Item a)

data Item a = Item a (Stream a)

-- | Makes an empty channel.
newChan :: IO (Chan a)
newChan = do
  hole <- newEmptyMVar
  r <- newMVar hole
  w <- newMVar hole
  return (Chan r w)

-- | Adds a value at the end. It never waits.
writeChan :: Chan a -> a -> IO ()
writeChan (Chan _ w) val = do
  new <- newEmptyMVar
  mask_ (takeMVar w >>= \old -> putMVar old (Item val new) >> putMVar w new)

-- | Takes the first value, and waits while there is none.
--
-- >>> do { c <- newChan; _ <- forkIO (writeList2Chan c [1, 2]); a <- readChan c; b <- readChan c; pure (a + b) }
-- 3
readChan :: Chan a -> IO a
readChan (Chan r _) = modifyMVar r (\end -> readMVar end >>= \(Item v new) -> return (new, v))

-- | Makes a second channel that gets everything written to the first from now on.
dupChan :: Chan a -> IO (Chan a)
dupChan (Chan _ w) = readMVar w >>= newMVar >>= \r -> return (Chan r w)

-- | Everything that will come out of the channel, as an endless list that is read as needed.
getChanContents :: Chan a -> IO [a]
getChanContents ch = unsafeInterleaveIO (readChan ch >>= \x -> getChanContents ch >>= \xs -> return (x : xs))

-- | Adds all elements of a list.
writeList2Chan :: Chan a -> [a] -> IO ()
writeList2Chan ch = mapM_ (writeChan ch)
