-- | Weak pointers that keep what they point to alive until `finalize`.
module System.Mem.Weak (Weak, mkWeak, deRefWeak, finalize, mkWeakPtr, addFinalizer, mkWeakPair, setFinalizerExceptionHandler, getFinalizerExceptionHandler, printToHandleFinalizerExceptionHandler) where

import GHC.Weak

mkWeakPtr :: k -> Maybe (IO ()) -> IO (Weak k)
mkWeakPtr k f = mkWeak k k f

addFinalizer :: key -> IO () -> IO ()
addFinalizer key f = mkWeakPtr key (Just f) >> return ()

mkWeakPair :: k -> v -> Maybe (IO ()) -> IO (Weak (k, v))
mkWeakPair k v f = mkWeak k (k, v) f
