{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE NoImplicitPrelude #-}

module GHC.IO
  ( IO (..),
    unIO,
    liftIO,
    mplusIO,
    unsafePerformIO,
    unsafeInterleaveIO,
    unsafeDupablePerformIO,
    unsafeDupableInterleaveIO,
    noDuplicate,
    stToIO,
    ioToST,
    unsafeIOToST,
    unsafeSTToIO,
    FilePath,
    catch,
    catchException,
    catchAny,
    throwIO,
    mask,
    mask_,
    uninterruptibleMask,
    uninterruptibleMask_,
    getMaskingState,
    interruptible,
    unsafeUnmask,
    MaskingState (..),
    onException,
    bracket,
    finally,
    evaluate,
    mkUserError,
  )
where

import Control.Exception (interruptible)
import Control.Monad.ST (stToIO)
import GHC.IO.Unsafe
import GHC.Prim (RealWorld, State#)
import GHC.ST (STret (..))
import qualified Shsc.Base as B
import Shsc.Std hiding (catchAny)

liftIO :: IO a -> State# RealWorld -> STret RealWorld a
liftIO (IO m) = \s -> case m s of (# t, r #) -> STret t r

ioToST :: IO a -> ST RealWorld a
ioToST = unsafeIOToST

mplusIO :: IO a -> IO a -> IO a
mplusIO m n = m `catch` \e -> (e :: IOError) `seq` n

catchException :: (Exception e) => IO a -> (e -> IO a) -> IO a
catchException = catch

catchAny :: IO a -> (forall e. (Exception e) => e -> IO a) -> IO a
catchAny io h = B.catchAny io (\(SomeException e) -> h e)

unsafeUnmask :: IO a -> IO a
unsafeUnmask = withMask 0

mkUserError :: [Char] -> SomeException
mkUserError str = toException (userError str)
