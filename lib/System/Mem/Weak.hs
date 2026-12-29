-- | Weak pointers that keep what they point to alive until `finalize`.
module System.Mem.Weak (Weak, mkWeak, deRefWeak, finalize, mkWeakPtr, addFinalizer, mkWeakPair) where

import Shsc.Base (IORef, atomicModifyIORef, newIORef, readIORef)

newtype Weak v = Weak (IORef (Maybe (v, IO ())))

mkWeak :: k -> v -> Maybe (IO ()) -> IO (Weak v)
mkWeak _ v f = fmap Weak (newIORef (Just (v, maybe (return ()) id f)))

deRefWeak :: Weak v -> IO (Maybe v)
deRefWeak (Weak r) = fmap (fmap fst) (readIORef r)

finalize :: Weak v -> IO ()
finalize (Weak r) = atomicModifyIORef r (\m -> (Nothing, m)) >>= maybe (return ()) snd

mkWeakPtr :: k -> Maybe (IO ()) -> IO (Weak k)
mkWeakPtr k f = mkWeak k k f

addFinalizer :: key -> IO () -> IO ()
addFinalizer key f = mkWeakPtr key (Just f) >> return ()

mkWeakPair :: k -> v -> Maybe (IO ()) -> IO (Weak (k, v))
mkWeakPair k v f = mkWeak k (k, v) f
