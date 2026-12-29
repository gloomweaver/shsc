{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE NoImplicitPrelude #-}

module GHC.IO.Exception
  ( BlockedIndefinitelyOnMVar (..),
    blockedIndefinitelyOnMVar,
    BlockedIndefinitelyOnSTM (..),
    blockedIndefinitelyOnSTM,
    Deadlock (..),
    AllocationLimitExceeded (..),
    allocationLimitExceeded,
    AssertionFailed (..),
    CompactionFailed (..),
    cannotCompactFunction,
    cannotCompactPinned,
    cannotCompactMutable,
    SomeAsyncException (..),
    asyncExceptionToException,
    asyncExceptionFromException,
    AsyncException (..),
    stackOverflow,
    heapOverflow,
    ArrayException (..),
    ExitCode (..),
    FixIOException (..),
    ioException,
    ioError,
    IOError,
    IOException (IOError, ioe_handle, ioe_type, ioe_location, ioe_description, ioe_errno, ioe_filename),
    IOErrorType (..),
    userError,
    assertError,
    unsupportedOperation,
    untangle,
  )
where

import Control.Exception.Base
import Foreign.C.Types (CInt)
import Shsc.Base hiding (IOException (..))
import qualified Shsc.Base as B

-- | The error number has another type inside.
pattern IOError :: Maybe Handle -> IOErrorType -> String -> String -> Maybe CInt -> Maybe FilePath -> IOException
pattern IOError {ioe_handle, ioe_type, ioe_location, ioe_description, ioe_errno, ioe_filename} <-
  (split -> (ioe_handle, ioe_type, ioe_location, ioe_description, ioe_errno, ioe_filename))
  where
    IOError h t l d n f = B.IOError h t l d (fmap fromIntegral n) f

{-# COMPLETE IOError #-}

split :: IOException -> (Maybe Handle, IOErrorType, String, String, Maybe CInt, Maybe FilePath)
split (B.IOError h t l d n f) = (h, t, l, d, fmap fromIntegral n, f)

blockedIndefinitelyOnMVar, blockedIndefinitelyOnSTM, allocationLimitExceeded, stackOverflow, heapOverflow, cannotCompactFunction, cannotCompactPinned, cannotCompactMutable :: SomeException
blockedIndefinitelyOnMVar = toException BlockedIndefinitelyOnMVar
blockedIndefinitelyOnSTM = toException BlockedIndefinitelyOnSTM
allocationLimitExceeded = toException AllocationLimitExceeded
stackOverflow = toException StackOverflow
heapOverflow = toException HeapOverflow
cannotCompactFunction = toException (CompactionFailed "cannot compact functions")
cannotCompactPinned = toException (CompactionFailed "cannot compact pinned objects")
cannotCompactMutable = toException (CompactionFailed "cannot compact mutable objects")

ioException :: IOException -> IO a
ioException = throwIO

assertError :: Bool -> a -> a
assertError = assert

unsupportedOperation :: IOError
unsupportedOperation = B.IOError Nothing UnsupportedOperation "" "Operation is not supported" Nothing Nothing

untangle :: Addr# -> String -> String
untangle coded message = loc ++ ": " ++ message ++ (case rest of '|' : d -> " " ++ d; _ -> "") ++ "\n"
  where
    (loc, rest) = span (/= '|') (unpackCStringUtf8# coded)
