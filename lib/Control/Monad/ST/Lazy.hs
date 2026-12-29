{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RankNTypes #-}

-- | State threads that run only as far as their results are needed.
module Control.Monad.ST.Lazy (ST, stToIO, RealWorld, runST, fixST, strictToLazyST, lazyToStrictST, unsafeInterleaveST, unsafeIOToST) where

import Control.Monad.Fix
import Control.Monad.ST (RealWorld)
import qualified Control.Monad.ST as S
import qualified Control.Monad.ST.Unsafe as U
import Shsc.Array (MArray (..), STArray, STUArray, Unboxed)
import System.IO.Unsafe

-- | The state's value stands for all effects before it.
data Done = Done

data Step a = Step a

newtype ST s a = ST (Done -> (a, Done))

instance Functor (ST s) where fmap f (ST m) = ST (\s -> let (a, t) = m s in (f a, t))

instance Applicative (ST s) where
  pure a = ST (\s -> (a, s))
  mf <*> mx = mf >>= \f -> fmap f mx

instance Monad (ST s) where
  ST m >>= k = ST (\s -> let (a, t) = m s; ST n = k a in n t)

instance MonadFix (ST s) where mfix = fixST

instance MArray (STArray s) e (ST s) where
  getBounds = strictToLazyST . getBounds
  getNumElements = strictToLazyST . getNumElements
  newArray b x = strictToLazyST (newArray b x)
  unsafeRead a i = strictToLazyST (unsafeRead a i)
  unsafeWrite a i x = strictToLazyST (unsafeWrite a i x)

instance (Unboxed e) => MArray (STUArray s) e (ST s) where
  getBounds = strictToLazyST . getBounds
  getNumElements = strictToLazyST . getNumElements
  newArray b x = strictToLazyST (newArray b x)
  unsafeRead a i = strictToLazyST (unsafeRead a i)
  unsafeWrite a i x = strictToLazyST (unsafeWrite a i x)

runST :: (forall s. ST s a) -> a
runST m = case m of ST f -> fst (f Done)

fixST :: (a -> ST s a) -> ST s a
fixST f = ST (\s -> let ST m = f a; r@(a, _) = m s in r)

unsafeIOToST :: IO a -> ST s a
unsafeIOToST m =
  ST
    ( \s ->
        let r = unsafePerformIO (case s of Done -> fmap Step m)
         in (case r of Step a -> a, case r of Step _ -> Done)
    )

strictToLazyST :: S.ST s a -> ST s a
strictToLazyST m = unsafeIOToST (U.unsafeSTToIO m)

lazyToStrictST :: ST s a -> S.ST s a
lazyToStrictST (ST m) = case m Done of (a, Done) -> return a

unsafeInterleaveST :: ST s a -> ST s a
unsafeInterleaveST (ST m) = ST (\s -> (fst (m s), s))

stToIO :: ST RealWorld a -> IO a
stToIO = S.stToIO . lazyToStrictST
