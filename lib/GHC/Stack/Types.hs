{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | Call stacks. Calls are not recorded: every stack is empty.
module GHC.Stack.Types (CallStack (..), HasCallStack, emptyCallStack, freezeCallStack, fromCallSiteList, getCallStack, pushCallStack, SrcLoc (..)) where

import Data.Kind (Constraint)
import Shsc.Base

type HasCallStack = (() :: Constraint)

data CallStack
  = EmptyCallStack
  | PushCallStack String SrcLoc CallStack
  | FreezeCallStack CallStack

data SrcLoc = SrcLoc
  { srcLocPackage :: String,
    srcLocModule :: String,
    srcLocFile :: String,
    srcLocStartLine :: Int,
    srcLocStartCol :: Int,
    srcLocEndLine :: Int,
    srcLocEndCol :: Int
  }
  deriving (Eq, Show)

-- | For @?callStack@, which @HasCallStack@ allows without saying so here.
instance IP "callStack" CallStack where ip = EmptyCallStack

instance Show CallStack where showsPrec _ = shows . getCallStack

getCallStack :: CallStack -> [(String, SrcLoc)]
getCallStack stk = case stk of
  EmptyCallStack -> []
  PushCallStack fn loc more -> (fn, loc) : getCallStack more
  FreezeCallStack more -> getCallStack more

fromCallSiteList :: [(String, SrcLoc)] -> CallStack
fromCallSiteList ((fn, loc) : cs) = PushCallStack fn loc (fromCallSiteList cs)
fromCallSiteList [] = EmptyCallStack

pushCallStack :: (String, SrcLoc) -> CallStack -> CallStack
pushCallStack (fn, loc) stk = case stk of
  FreezeCallStack _ -> stk
  _ -> PushCallStack fn loc stk

emptyCallStack :: CallStack
emptyCallStack = EmptyCallStack

freezeCallStack :: CallStack -> CallStack
freezeCallStack = FreezeCallStack
