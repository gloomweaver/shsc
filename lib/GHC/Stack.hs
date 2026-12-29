module GHC.Stack (errorWithStackTrace, currentCallStack, whoCreated, HasCallStack, CallStack, emptyCallStack, freezeCallStack, fromCallSiteList, getCallStack, popCallStack, prettyCallStack, prettySrcLoc, pushCallStack, withFrozenCallStack, callStack, SrcLoc (..), CostCentreStack, CostCentre, getCurrentCCS, getCCSOf, clearCCS, ccsCC, ccsParent, ccLabel, ccModule, ccSrcSpan, ccsToStrings, renderStack) where

import Data.List (intercalate)
import GHC.Stack.CCS
import GHC.Stack.Types

errorWithStackTrace :: String -> a
errorWithStackTrace = error

callStack :: CallStack
callStack = emptyCallStack

popCallStack :: CallStack -> CallStack
popCallStack stk = case stk of
  EmptyCallStack -> EmptyCallStack
  PushCallStack _ _ stk' -> stk'
  FreezeCallStack _ -> stk

withFrozenCallStack :: a -> a
withFrozenCallStack do_this = do_this

prettySrcLoc :: SrcLoc -> String
prettySrcLoc (SrcLoc p m f l c _ _) = foldr (++) "" [f, ":", show l, ":", show c, " in ", p, ":", m]

prettyCallStack :: CallStack -> String
prettyCallStack = intercalate "\n" . lines'
  where
    lines' stk = case getCallStack stk of
      [] -> []
      stk' -> "CallStack (from HasCallStack):" : map (("  " ++) . site) stk'
    site (f, loc) = f ++ ", called at " ++ prettySrcLoc loc
