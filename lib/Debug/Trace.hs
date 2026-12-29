{-# LANGUAGE NoImplicitPrelude #-}

module Debug.Trace (trace, traceStack, putTraceMsg, flushEventLog, traceShow, traceShowId, traceId, traceM, traceShowM, traceIO, traceWith, traceShowWith, traceEvent, traceEventIO, traceEventWith, traceMarker, traceMarkerIO) where

import Shsc.Base

traceIO :: String -> IO ()
traceIO = hPutStrLn stderr

trace :: String -> a -> a
trace s x = case unsafePerformIO (traceIO s) of () -> x

traceId :: String -> String
traceId a = trace a a

traceShow :: (Show a) => a -> b -> b
traceShow = trace . show

traceShowId :: (Show a) => a -> a
traceShowId a = trace (show a) a

traceM :: (Applicative f) => String -> f ()
traceM s = trace s (pure ())

traceShowM :: (Show a, Applicative f) => a -> f ()
traceShowM = traceM . show

traceWith :: (a -> String) -> a -> a
traceWith f a = trace (f a) a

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

traceStack :: String -> a -> a
traceStack = trace

flushEventLog :: IO ()
flushEventLog = return ()
