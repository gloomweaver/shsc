{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | Throwing and catching exceptions, and cleaning up after them.
module Control.Exception
  ( SomeException (..),
    Exception (..),
    IOException,
    ArithException (..),
    ArrayException (..),
    AssertionFailed (..),
    AsyncException (..),
    NonTermination (..),
    ErrorCall (.., ErrorCallWithLocation),
    RecUpdError (..),
    CompactionFailed (..),
    ExceptionWithContext (..),
    someExceptionContext,
    addExceptionContext,
    annotateIO,
    PatternMatchFail (..),
    RecSelError (..),
    RecConError (..),
    NoMethodError (..),
    TypeError (..),
    BlockedIndefinitelyOnMVar (..),
    BlockedIndefinitelyOnSTM (..),
    Deadlock (..),
    NestedAtomically (..),
    AllocationLimitExceeded (..),
    SomeAsyncException (..),
    asyncExceptionToException,
    asyncExceptionFromException,
    MaskingState (..),
    getMaskingState,
    interruptible,
    allowInterrupt,
    throwTo,
    throw,
    throwIO,
    ioError,
    catch,
    catches,
    Handler (..),
    catchJust,
    handle,
    handleJust,
    try,
    tryJust,
    evaluate,
    mapException,
    mask,
    mask_,
    uninterruptibleMask,
    uninterruptibleMask_,
    assert,
    bracket,
    bracket_,
    bracketOnError,
    finally,
    onException,
  )
where

import Control.Exception.Context
import Shsc.Base
import Shsc.Conc (throwTo)

data ArrayException = IndexOutOfBounds String | UndefinedElement String deriving (Eq, Ord)

instance Show ArrayException where
  showsPrec _ (IndexOutOfBounds s) = showString "array index out of range" . extra s
  showsPrec _ (UndefinedElement s) = showString "undefined array element" . extra s

extra :: String -> ShowS
extra s = if null s then id else showString ": " . showString s

instance Exception ArrayException

newtype AssertionFailed = AssertionFailed String

instance Show AssertionFailed where showsPrec _ (AssertionFailed e) = showString e

instance Exception AssertionFailed

data Deadlock = Deadlock

instance Show Deadlock where showsPrec _ _ = showString "<<deadlock>>"

instance Exception Deadlock

newtype TypeError = TypeError String

instance Show TypeError where showsPrec _ (TypeError e) = showString e

instance Exception TypeError

-- | What to do for one type of exception, for 'catches'.
data Handler a = forall e. (Exception e) => Handler (e -> IO a)

instance Functor Handler where fmap f (Handler h) = Handler (fmap f . h)

-- | Runs an action, with a handler for each of several types of exceptions. The first one
-- that fits is used.
catches :: IO a -> [Handler a] -> IO a
catches io handlers = io `catch` \e -> foldr (tryHandler e) (throwIO e) handlers
  where
    tryHandler :: SomeException -> Handler a -> IO a -> IO a
    tryHandler e (Handler h) res = case fromException e of
      Just e' -> h e'
      Nothing -> res

-- | Catches only the exceptions that the function selects.
catchJust :: (Exception e) => (e -> Maybe b) -> IO a -> (b -> IO a) -> IO a
catchJust p a h =
  catch
    a
    ( \e -> case p e of
        Nothing -> throwIO e
        Just b -> h b
    )

-- | 'catchJust' with the handler before the action.
handleJust :: (Exception e) => (e -> Maybe b) -> (b -> IO a) -> IO a -> IO a
handleJust p = flip (catchJust p)

-- | Like 'try', only for the exceptions that the function selects.
tryJust :: (Exception e) => (e -> Maybe b) -> IO a -> IO (Either b a)
tryJust p a =
  try a >>= \r -> case r of
    Right v -> return (Right v)
    Left e -> case p e of
      Nothing -> throwIO e
      Just b -> return (Left b)

-- | Changes the exceptions that evaluating a value throws.
mapException :: (Exception e1, Exception e2) => (e1 -> e2) -> a -> a
mapException f v = unsafePerformIO (catch (evaluate v) (\x -> throwIO (f x)))

-- | Like 'bracket', but the release happens only after an exception.
bracketOnError :: IO a -> (a -> IO b) -> (a -> IO c) -> IO c
bracketOnError before after thing = mask (\restore -> before >>= \a -> restore (thing a) `onException` after a)

-- | Fails if the condition does not hold, otherwise gives the value.
assert :: Bool -> a -> a
assert True x = x
assert False _ = throw (AssertionFailed "Assertion failed")

data NestedAtomically = NestedAtomically

instance Show NestedAtomically where showsPrec _ _ = showString "Control.Concurrent.STM.atomically was nested"

instance Exception NestedAtomically

data AllocationLimitExceeded = AllocationLimitExceeded

instance Show AllocationLimitExceeded where showsPrec _ _ = showString "allocation limit exceeded"

instance Exception AllocationLimitExceeded

-- | Allows exceptions from other threads while the action waits, also inside of 'mask'.
interruptible :: IO a -> IO a
interruptible act =
  getMaskingState >>= \st -> case st of
    Unmasked -> act
    MaskedInterruptible -> withMask 0 act
    MaskedUninterruptible -> act

-- | Lets an exception from another thread that is waiting arrive now, also inside of 'mask'.
allowInterrupt :: IO ()
allowInterrupt = interruptible (return ())

-- | The location is not kept.
pattern ErrorCallWithLocation :: String -> String -> ErrorCall
pattern ErrorCallWithLocation err loc <- ((\(ErrorCall e) -> (e, "")) -> (err, loc)) where ErrorCallWithLocation err _ = ErrorCall err

{-# COMPLETE ErrorCallWithLocation #-}

newtype RecUpdError = RecUpdError String

instance Show RecUpdError where showsPrec _ (RecUpdError e) = showString e

instance Exception RecUpdError

newtype CompactionFailed = CompactionFailed String

instance Show CompactionFailed where showsPrec _ (CompactionFailed why) = showString ("compaction failed: " ++ why)

instance Exception CompactionFailed

-- Exceptions carry no context of their own yet: what is added is dropped.
data ExceptionWithContext a = ExceptionWithContext ExceptionContext a

instance (Show a) => Show (ExceptionWithContext a) where
  showsPrec _ (ExceptionWithContext _ e) = showString "ExceptionWithContext _ " . showsPrec 11 e

instance (Exception a) => Exception (ExceptionWithContext a) where
  toException (ExceptionWithContext _ e) = toException e
  fromException se = fmap (ExceptionWithContext emptyExceptionContext) (fromException se)
  displayException (ExceptionWithContext _ e) = displayException e

someExceptionContext :: SomeException -> ExceptionContext
someExceptionContext _ = emptyExceptionContext

addExceptionContext :: (ExceptionAnnotation a) => a -> SomeException -> SomeException
addExceptionContext _ e = e

annotateIO :: (ExceptionAnnotation e) => e -> IO a -> IO a
annotateIO _ io = io
