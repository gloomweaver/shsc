-- | Memory that is freed together.
module Foreign.Marshal.Pool (Pool, newPool, freePool, withPool, pooledMalloc, pooledMallocBytes, pooledCalloc, pooledCallocBytes, pooledRealloc, pooledReallocBytes, pooledMallocArray, pooledMallocArray0, pooledCallocArray, pooledCallocArray0, pooledReallocArray, pooledReallocArray0, pooledNew, pooledNewArray, pooledNewArray0) where

import Control.Exception (bracket)
import Data.IORef
import Data.List (delete)
import Shsc.Foreign

newtype Pool = Pool (IORef [Ptr ()])

newPool :: IO Pool
newPool = fmap Pool (newIORef [])

freePool :: Pool -> IO ()
freePool (Pool r) = readIORef r >>= mapM_ free

withPool :: (Pool -> IO b) -> IO b
withPool = bracket newPool freePool

keep :: Pool -> IO (Ptr a) -> IO (Ptr a)
keep (Pool r) m = m >>= \p -> modifyIORef r (castPtr p :) >> return p

pooledMalloc, pooledCalloc :: (Storable a) => Pool -> IO (Ptr a)
pooledMalloc p = keep p malloc
pooledCalloc p = keep p calloc

pooledMallocBytes, pooledCallocBytes :: Pool -> Int -> IO (Ptr a)
pooledMallocBytes p n = keep p (mallocBytes n)
pooledCallocBytes p n = keep p (callocBytes n)

pooledRealloc :: (Storable a) => Pool -> Ptr a -> IO (Ptr a)
pooledRealloc p q = moved p q (realloc q)

pooledReallocBytes :: Pool -> Ptr a -> Int -> IO (Ptr a)
pooledReallocBytes p q n = moved p q (reallocBytes q n)

moved :: Pool -> Ptr a -> IO (Ptr a) -> IO (Ptr a)
moved pool@(Pool r) q m = keep pool m >>= \new -> modifyIORef r (\l -> take 1 l ++ delete (castPtr q) (drop 1 l)) >> return new

pooledMallocArray, pooledMallocArray0, pooledCallocArray, pooledCallocArray0 :: (Storable a) => Pool -> Int -> IO (Ptr a)
pooledMallocArray p n = keep p (mallocArray n)
pooledMallocArray0 p n = keep p (mallocArray0 n)
pooledCallocArray p n = keep p (callocArray n)
pooledCallocArray0 p n = keep p (callocArray0 n)

pooledReallocArray, pooledReallocArray0 :: (Storable a) => Pool -> Ptr a -> Int -> IO (Ptr a)
pooledReallocArray p q n = moved p q (reallocArray q n)
pooledReallocArray0 p q n = moved p q (reallocArray0 q n)

pooledNew :: (Storable a) => Pool -> a -> IO (Ptr a)
pooledNew p x = keep p (new x)

pooledNewArray :: (Storable a) => Pool -> [a] -> IO (Ptr a)
pooledNewArray p xs = keep p (newArray xs)

pooledNewArray0 :: (Storable a) => Pool -> a -> [a] -> IO (Ptr a)
pooledNewArray0 p e xs = keep p (newArray0 e xs)
