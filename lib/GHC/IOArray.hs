{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE NoImplicitPrelude #-}

module GHC.IOArray (IOArray (..), newIOArray, readIOArray, writeIOArray, unsafeReadIOArray, unsafeWriteIOArray, boundsIOArray) where

import GHC.Arr
import Shsc.Array (IOArray (..))
import Shsc.Base

newIOArray :: (Ix i) => (i, i) -> e -> IO (IOArray i e)
newIOArray b x = fmap IOArray (unsafeSTToIO (newSTArray b x))

readIOArray :: (Ix i) => IOArray i e -> i -> IO e
readIOArray (IOArray a) i = unsafeSTToIO (readSTArray a i)

writeIOArray :: (Ix i) => IOArray i e -> i -> e -> IO ()
writeIOArray (IOArray a) i x = unsafeSTToIO (writeSTArray a i x)

unsafeReadIOArray :: IOArray i e -> Int -> IO e
unsafeReadIOArray (IOArray a) i = unsafeSTToIO (unsafeReadSTArray a i)

unsafeWriteIOArray :: IOArray i e -> Int -> e -> IO ()
unsafeWriteIOArray (IOArray a) i x = unsafeSTToIO (unsafeWriteSTArray a i x)

boundsIOArray :: IOArray i e -> (i, i)
boundsIOArray (IOArray a) = boundsSTArray a
