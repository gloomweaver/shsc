{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE NoImplicitPrelude #-}

module GHC.Exception (module GHC.Exception.Type, throw, ErrorCall (.., ErrorCallWithLocation), errorCallException, errorCallWithCallStackException, CallStack, fromCallSiteList, getCallStack, prettyCallStack, prettyCallStackLines, showCCSStack, SrcLoc (..), prettySrcLoc) where

import Control.Exception (ErrorCall (ErrorCallWithLocation))
import GHC.Exception.Type
import GHC.Stack (CallStack, SrcLoc (..), fromCallSiteList, getCallStack, prettyCallStack, prettySrcLoc)
import Shsc.Base

errorCallException :: String -> SomeException
errorCallException s = toException (ErrorCall s)

errorCallWithCallStackException :: String -> CallStack -> SomeException
errorCallWithCallStackException s _ = errorCallException s

prettyCallStackLines :: CallStack -> [String]
prettyCallStackLines = lines . prettyCallStack

showCCSStack :: [String] -> [String]
showCCSStack [] = []
showCCSStack stk = "CallStack (from -prof):" : map ("  " ++) (reverse stk)
