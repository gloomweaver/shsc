{-# LANGUAGE NoImplicitPrelude #-}

module Control.Monad.Fix (MonadFix (..), fix) where

import Shsc.Base

class (Monad m) => MonadFix m where
  mfix :: (a -> m a) -> m a

instance MonadFix Maybe where
  mfix f = let a = f (unJust a) in a
    where
      unJust (Just x) = x
      unJust Nothing = errorWithoutStackTrace "mfix Maybe: Nothing"

instance MonadFix [] where
  mfix f = case fix (f . head) of
    [] -> []
    (x : _) -> x : mfix (tail . f)

instance MonadFix IO where
  mfix k =
    newIORef (errorWithoutStackTrace "cyclic evaluation in fixIO") >>= \r ->
      unsafeInterleaveIO (readIORef r) >>= \ans -> k ans >>= \res -> writeIORef r res >> return res

instance MonadFix ((->) r) where mfix f = \r -> let a = f a r in a

instance MonadFix (Either e) where
  mfix f = let a = f (unRight a) in a
    where
      unRight (Right x) = x
      unRight _ = errorWithoutStackTrace "mfix Either: Left"

instance MonadFix (ST s) where mfix k = unsafeIOToST (mfix (\x -> unsafeSTToIO (k x)))
