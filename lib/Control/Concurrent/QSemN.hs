-- | Like "Control.Concurrent.QSem", with several units at once.
module Control.Concurrent.QSemN (QSemN, newQSemN, waitQSemN, signalQSemN) where

import Control.Monad (when)
import Shsc.Conc

-- | Free units and, oldest first, what others wait for.
newtype QSemN = QSemN (MVar (Int, [(Int, MVar ())]))

-- | Makes one with this many units.
newQSemN :: Int -> IO QSemN
newQSemN n
  | n < 0 = ioError (userError "newQSemN: Initial quantity must be non-negative")
  | otherwise = fmap QSemN (newMVar (n, []))

-- | Gives this many units back.
signalQSemN :: QSemN -> Int -> IO ()
-- | Takes this many units, and waits until there are enough.
waitQSemN :: QSemN -> Int -> IO ()
waitQSemN (QSemN m) k = do
  b <- newEmptyMVar
  wait <- modifyMVar m (\(n, q) -> return (if null q && n >= k then ((n - k, q), False) else ((n, q ++ [(k, b)]), True)))
  when wait (takeMVar b)
signalQSemN (QSemN m) k = modifyMVar_ m (\(n, q) -> go (n + k) q)
  where
    go n ((j, b) : q) | n >= j = putMVar b () >> go (n - j) q
    go n q = return (n, q)
