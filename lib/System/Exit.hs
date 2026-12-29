{-# LANGUAGE NoImplicitPrelude #-}

-- | Ending the program.
module System.Exit (ExitCode (..), exitWith, exitFailure, exitSuccess, die) where

import Shsc.Base

-- | Writes a message to 'stderr' and ends the program with the code 1.
die :: String -> IO a
die err = hPutStrLn stderr err >> exitFailure
