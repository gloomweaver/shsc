{-# LANGUAGE NoImplicitPrelude #-}

module System.Environment (getArgs, getProgName, withArgs) where

import Shsc.Base

withArgs :: [String] -> IO a -> IO a
withArgs _ io = io
