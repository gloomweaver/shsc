{-# LANGUAGE NoImplicitPrelude #-}

-- | Messages from pure code, for looking for errors. They appear when a value is evaluated,
-- which may be in an unexpected order, once, or never.
module Debug.Trace (trace, traceStack, putTraceMsg, flushEventLog, traceShow, traceShowId, traceId, traceM, traceShowM, traceIO, traceWith, traceShowWith, traceEvent, traceEventIO, traceEventWith, traceMarker, traceMarkerIO) where

import Shsc.Base

-- | Writes a message to 'stderr'.
traceIO :: String -> IO ()
traceIO = hPutStrLn stderr

-- | Writes a message when the value is evaluated.
--
-- >>> let half n = trace ("half " ++ show n) (n `div` 2)
-- >>> half 10
-- half 10
-- 5
trace :: String -> a -> a
trace s x = case unsafePerformIO (traceIO s) of () -> x

-- | Writes a text and gives it back.
traceId :: String -> String
traceId a = trace a a

-- | Like 'trace', for a value to 'show'.
traceShow :: (Show a) => a -> b -> b
traceShow = trace . show

-- | Writes a value as 'show' gives it, and gives it back.
traceShowId :: (Show a) => a -> a
traceShowId a = trace (show a) a

-- | Writes a message as a step of a @do@ block, in any monad.
traceM :: (Applicative f) => String -> f ()
traceM s = trace s (pure ())

-- | Like 'traceM', for a value to 'show'.
traceShowM :: (Show a, Applicative f) => a -> f ()
traceShowM = traceM . show

-- | Writes a message made from the value, and gives the value back.
traceWith :: (a -> String) -> a -> a
traceWith f a = trace (f a) a

-- | Like 'traceWith', for something to 'show'.
traceShowWith :: (Show b) => (a -> b) -> a -> a
traceShowWith f = traceWith (show . f)

-- There is no event log; the messages are only evaluated.
traceEventIO, traceMarkerIO :: String -> IO ()
traceEventIO s = listFoldl' (\_ c -> c `seq` ()) () s `seq` return ()
traceMarkerIO = traceEventIO

traceEvent, traceMarker :: String -> a -> a
traceEvent s x = case unsafePerformIO (traceEventIO s) of () -> x
traceMarker = traceEvent

traceEventWith :: (a -> String) -> a -> a
traceEventWith f a = traceEvent (f a) a

putTraceMsg :: String -> IO ()
putTraceMsg = traceIO

-- | Like 'trace'. The call stack is not known.
traceStack :: String -> a -> a
traceStack = trace

flushEventLog :: IO ()
flushEventLog = return ()
