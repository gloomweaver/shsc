{-# LANGUAGE NoImplicitPrelude #-}

-- | Functions for monads: loops, conditions and combinations.
module Control.Monad
  ( Functor (..),
    Monad (..),
    MonadFail (..),
    MonadPlus (..),
    mapM_,
    forM,
    forM_,
    sequence_,
    (=<<),
    (>=>),
    (<=<),
    forever,
    void,
    join,
    msum,
    mplus,
    mfilter,
    filterM,
    mapAndUnzipM,
    zipWithM,
    zipWithM_,
    foldM,
    foldM_,
    replicateM,
    replicateM_,
    guard,
    when,
    unless,
    liftM,
    liftM2,
    liftM3,
    liftM4,
    liftM5,
    Traversable (mapM, sequence),
    ap,
    (<$!>),
    (<$>),
  )
where

import Shsc.Base

infixl 4 <$!>

-- | Like '(<$>)', but evaluates the result.
(<$!>) :: (Monad m) => (a -> b) -> m a -> m b
f <$!> m = m >>= \x -> let z = f x in z `seq` return z

-- | Like 'liftM2' for four values.
liftM4 :: (Monad m) => (a1 -> a2 -> a3 -> a4 -> r) -> m a1 -> m a2 -> m a3 -> m a4 -> m r
liftM4 f m1 m2 m3 m4 = liftM3 f m1 m2 m3 `ap` m4

-- | Like 'liftM2' for five values.
liftM5 :: (Monad m) => (a1 -> a2 -> a3 -> a4 -> a5 -> r) -> m a1 -> m a2 -> m a3 -> m a4 -> m a5 -> m r
liftM5 f m1 m2 m3 m4 m5 = liftM4 f m1 m2 m3 m4 `ap` m5
