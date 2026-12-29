module GHC.Environment (getFullArgs) where

import System.Environment (getArgs)

-- | All arguments. None are taken by the runtime.
getFullArgs :: IO [String]
getFullArgs = getArgs
