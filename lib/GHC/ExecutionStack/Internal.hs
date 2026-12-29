module GHC.ExecutionStack.Internal (Location (..), SrcLoc (..), StackTrace, stackFrames, stackDepth, collectStackTrace, showStackFrames, invalidateDebugCache) where

-- | A place in a source file.
data SrcLoc = SrcLoc {sourceFile :: String, sourceLine :: Int, sourceColumn :: Int}

-- | A place in a program.
data Location = Location {objectName :: String, functionName :: String, srcLoc :: Maybe SrcLoc}

data StackTrace = StackTrace

stackFrames :: StackTrace -> Maybe [Location]
stackFrames _ = Nothing

stackDepth :: StackTrace -> Int
stackDepth _ = 0

collectStackTrace :: IO (Maybe StackTrace)
collectStackTrace = return Nothing

invalidateDebugCache :: IO ()
invalidateDebugCache = return ()

showStackFrames :: [Location] -> ShowS
showStackFrames frames = showString "Stack trace:\n" . foldr (.) id (map one frames)
  where
    one l = showString "    " . showString (functionName l) . maybe id place (srcLoc l) . showString " in " . showString (objectName l) . showString "\n"
    place s = showString " (" . showString (sourceFile s) . showString ":" . shows (sourceLine s) . showString "." . shows (sourceColumn s) . showString ")"
