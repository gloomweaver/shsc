-- | The stack of the running program, which shsc does not keep.
module GHC.ExecutionStack (Location (..), SrcLoc (..), getStackTrace, showStackTrace) where

import GHC.ExecutionStack.Internal

getStackTrace :: IO (Maybe [Location])
getStackTrace = return Nothing

showStackTrace :: IO (Maybe String)
showStackTrace = return Nothing
