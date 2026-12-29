import Control.Concurrent
import Control.Exception
import Control.Exception.Backtrace
import GHC.Conc (getUncaughtExceptionHandler, setUncaughtExceptionHandler)

main :: IO ()
main = do
  setBacktraceMechanismState HasCallStackBacktrace False
  getBacktraceMechanismState HasCallStackBacktrace >>= print
  done <- newEmptyMVar
  old <- getUncaughtExceptionHandler
  setUncaughtExceptionHandler (\e -> putStrLn ("handled: " ++ takeWhile (/= '\n') (displayException e)) >> putMVar done ())
  _ <- forkIO (throwIO (userError "in a thread"))
  takeMVar done
  setUncaughtExceptionHandler old
