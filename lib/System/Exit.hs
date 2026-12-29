{-# LANGUAGE NoImplicitPrelude #-}
module System.Exit (ExitCode(..), exitWith, exitFailure, exitSuccess, die) where
import Shc.Base

die :: String -> IO a
die err = hPutStrLn stderr err >> exitFailure
