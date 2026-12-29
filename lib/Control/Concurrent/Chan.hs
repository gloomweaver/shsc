module Control.Concurrent.Chan (Chan, newChan, writeChan, readChan, dupChan, getChanContents, writeList2Chan) where

import Control.Exception (mask_)
import Shsc.Conc
import System.IO.Unsafe (unsafeInterleaveIO)

data Chan a = Chan (MVar (Stream a)) (MVar (Stream a))

instance Eq (Chan a) where Chan a _ == Chan b _ = a == b

type Stream a = MVar (Item a)

data Item a = Item a (Stream a)

newChan :: IO (Chan a)
newChan = do
  hole <- newEmptyMVar
  r <- newMVar hole
  w <- newMVar hole
  return (Chan r w)

writeChan :: Chan a -> a -> IO ()
writeChan (Chan _ w) val = do
  new <- newEmptyMVar
  mask_ (takeMVar w >>= \old -> putMVar old (Item val new) >> putMVar w new)

readChan :: Chan a -> IO a
readChan (Chan r _) = modifyMVar r (\end -> readMVar end >>= \(Item v new) -> return (new, v))

dupChan :: Chan a -> IO (Chan a)
dupChan (Chan _ w) = readMVar w >>= newMVar >>= \r -> return (Chan r w)

getChanContents :: Chan a -> IO [a]
getChanContents ch = unsafeInterleaveIO (readChan ch >>= \x -> getChanContents ch >>= \xs -> return (x : xs))

writeList2Chan :: Chan a -> [a] -> IO ()
writeList2Chan ch = mapM_ (writeChan ch)
