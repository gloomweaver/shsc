{-# LANGUAGE NoImplicitPrelude #-}
module Debug.Trace (trace, traceShow, traceShowId, traceId, traceM, traceShowM, traceIO) where
import Ghs.Base

traceIO :: String -> IO ()
traceIO = hPutStrLn stderr
trace :: String -> a -> a
trace s x = case unsafePerformIO (traceIO s) of () -> x
traceId :: String -> String
traceId a = trace a a
traceShow :: Show a => a -> b -> b
traceShow = trace . show
traceShowId :: Show a => a -> a
traceShowId a = trace (show a) a
traceM :: Applicative f => String -> f ()
traceM s = trace s (pure ())
traceShowM :: (Show a, Applicative f) => a -> f ()
traceShowM = traceM . show
