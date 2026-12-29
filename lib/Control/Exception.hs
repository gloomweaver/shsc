{-# LANGUAGE NoImplicitPrelude #-}
module Control.Exception
  ( SomeException(..), Exception(..), IOException, ArithException(..), ArrayException(..), AssertionFailed(..)
  , AsyncException(..), NonTermination(..), ErrorCall(..), PatternMatchFail(..), RecSelError(..), RecConError(..)
  , NoMethodError(..), TypeError(..), BlockedIndefinitelyOnMVar(..), Deadlock(..)
  , throw, throwIO, ioError, catch, catches, Handler(..), catchJust, handle, handleJust, try, tryJust
  , evaluate, mapException, mask, mask_, uninterruptibleMask, uninterruptibleMask_, assert
  , bracket, bracket_, bracketOnError, finally, onException
  ) where
import Hs2.Base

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
data NonTermination = NonTermination
instance Show NonTermination where showsPrec _ _ = showString "<<loop>>"
instance Exception NonTermination
data BlockedIndefinitelyOnMVar = BlockedIndefinitelyOnMVar
instance Show BlockedIndefinitelyOnMVar where showsPrec _ _ = showString "thread blocked indefinitely in an MVar operation"
instance Exception BlockedIndefinitelyOnMVar
data Deadlock = Deadlock
instance Show Deadlock where showsPrec _ _ = showString "<<deadlock>>"
instance Exception Deadlock
newtype TypeError = TypeError String
instance Show TypeError where showsPrec _ (TypeError e) = showString e
instance Exception TypeError

data Handler a = forall e. Exception e => Handler (e -> IO a)
instance Functor Handler where fmap f (Handler h) = Handler (fmap f . h)
catches :: IO a -> [Handler a] -> IO a
catches io handlers = io `catch` \e -> foldr (tryHandler e) (throwIO e) handlers
  where tryHandler :: SomeException -> Handler a -> IO a -> IO a
        tryHandler e (Handler h) res = case fromException e of
          Just e' -> h e'
          Nothing -> res
catchJust :: Exception e => (e -> Maybe b) -> IO a -> (b -> IO a) -> IO a
catchJust p a h = catch a (\e -> case p e of
  Nothing -> throwIO e
  Just b -> h b)
handleJust :: Exception e => (e -> Maybe b) -> (b -> IO a) -> IO a -> IO a
handleJust p = flip (catchJust p)
tryJust :: Exception e => (e -> Maybe b) -> IO a -> IO (Either b a)
tryJust p a = try a >>= \r -> case r of
  Right v -> return (Right v)
  Left e -> case p e of
    Nothing -> throwIO e
    Just b -> return (Left b)
mapException :: (Exception e1, Exception e2) => (e1 -> e2) -> a -> a
mapException f v = unsafePerformIO (catch (evaluate v) (\x -> throwIO (f x)))
bracketOnError :: IO a -> (a -> IO b) -> (a -> IO c) -> IO c
bracketOnError before after thing = before >>= \a -> thing a `onException` after a
mask, uninterruptibleMask :: ((forall a. IO a -> IO a) -> IO b) -> IO b
mask f = f id
uninterruptibleMask f = f id
mask_, uninterruptibleMask_ :: IO a -> IO a
mask_ a = a
uninterruptibleMask_ a = a
assert :: Bool -> a -> a
assert True x = x
assert False _ = throw (AssertionFailed "Assertion failed")
