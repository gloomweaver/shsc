-- | What runs around @main@.
module GHC.TopHandler (runMainIO, runIO, runIOFastExit, runNonIO, topHandler, topHandlerFastExit, reportStackOverflow, reportError, flushStdHandles) where

import Control.Exception
import GHC.Conc (reportError)
import System.Exit
import System.IO

runMainIO, runIO, runIOFastExit :: IO a -> IO a
runMainIO m = (m <* flushStdHandles) `catch` topHandler
runIO m = m `catch` topHandler
runIOFastExit = runIO

runNonIO :: a -> IO a
runNonIO a = runIO (evaluate a)

-- | Shows an exception and ends the program with the code that belongs to it.
topHandler, topHandlerFastExit :: SomeException -> IO a
topHandler e = do
  flushStdHandles
  case fromException e of
    Just c -> leave c
    Nothing -> reportError e >> leave (ExitFailure 1)
  where
    leave c = c_exit (case c of ExitSuccess -> 0; ExitFailure n -> n) >> ioError (userError "exit")
topHandlerFastExit = topHandler

foreign import ccall safe "exit" c_exit :: Int -> IO ()

reportStackOverflow :: IO ()
reportStackOverflow = hPutStrLn stderr "stack overflow"

flushStdHandles :: IO ()
flushStdHandles = quiet (hFlush stdout) >> quiet (hFlush stderr)
  where
    quiet m = m `catch` \e -> let _ = e :: SomeException in return ()
