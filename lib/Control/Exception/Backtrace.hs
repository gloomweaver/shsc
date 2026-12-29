-- | How the origin of exceptions is found. Here exceptions carry no backtraces: the
-- settings are kept, and nothing is collected.
module Control.Exception.Backtrace
  ( BacktraceMechanism (..),
    getBacktraceMechanismState,
    setBacktraceMechanismState,
    Backtraces,
    displayBacktraces,
    collectBacktraces,
  )
where

import Data.IORef
import System.IO.Unsafe (unsafePerformIO)

-- | Ways to find out where an exception came from.
data BacktraceMechanism
  = -- | The stack of cost centres of a profile.
    CostCentreBacktrace
  | -- | The calls that 'GHC.Stack.HasCallStack' shows.
    HasCallStackBacktrace
  | -- | The machine's stack.
    ExecutionBacktrace
  | -- | GHC's info tables.
    IPEBacktrace
  deriving (Eq, Show)

{-# NOINLINE enabled #-}
enabled :: IORef [BacktraceMechanism]
enabled = unsafePerformIO (newIORef [HasCallStackBacktrace])

-- | Whether a mechanism is on.
getBacktraceMechanismState :: BacktraceMechanism -> IO Bool
getBacktraceMechanismState m = elem m <$> readIORef enabled

-- | Turns a mechanism on or off.
setBacktraceMechanismState :: BacktraceMechanism -> Bool -> IO ()
setBacktraceMechanismState m on =
  modifyIORef' enabled (\l -> if on then m : filter (/= m) l else filter (/= m) l)

-- | What was found out about an exception.
data Backtraces = Backtraces

displayBacktraces :: Backtraces -> String
displayBacktraces _ = ""

collectBacktraces :: IO Backtraces
collectBacktraces = pure Backtraces
