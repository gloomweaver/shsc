{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | What the interactive prompt wraps around its input.
module Shsc.Interactive where

import Shsc.Base
import System.IO (hPutStrLn, hPutStr, hFlush, stdout, stderr, print, putStrLn)

foreign import ccall "hs_repl_failed" replFailed# :: World# -> Ret# Int#

-- | Holds the results of a statement, which may be undefined themselves.
data Results a = Results a

-- | Runs the action when its value is first needed, and never again.
run :: IO a -> Results a
run (IO m) = case m world# of Ret# a -> Results a

after :: Results a -> IO b -> IO b
after r io = IO (\w -> case r of Results _ -> unIO io w)

-- | Takes the place of `runMainIO`.
start :: IO a -> IO ()
start m = set 0 (toException NonTermination) >> set 1 (toException BlockedIndefinitelyOnMVar)
    >> set 2 (toException BlockedIndefinitelyOnSTM) >> set 4 (toException UserInterrupt)
    >> catchAny (m >> flush) failed
  where
    set (I# i) e = IO (\w -> case setException# i e w of Ret# _ -> Ret# ())
    flush = quiet (hFlush stdout) >> quiet (hFlush stderr)
    quiet a = catchAny a (\_ -> return ())
    failed e = IO (\w -> case replFailed# w of Ret# _ -> Ret# ()) >> flush >> report e >> flush
    report e = catchAny (case fromException e of
      Just UserInterrupt -> hPutStrLn stderr "Interrupted."
      _ -> hPutStr stderr "*** Exception: " >> hPutStrLn stderr (displayException e)) report

-- | A statement whose result is not shown.
only :: IO a -> IO ()
only m = m >> return ()

give :: a -> IO a
give = return

display :: Show a => a -> IO ()
display = print
