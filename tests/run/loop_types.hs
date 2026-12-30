{-# LANGUAGE RankNTypes #-}

-- A loop over a list whose elements are functions of a type, written out where the
-- list is: `sequence` in a newtype of `forall m. ...`.
module Main where

class (Monad m) => Qu m where fresh :: m Int

instance Qu IO where fresh = return 7

newtype Q a = Q {unQ :: forall m. (Qu m) => m a}

instance Functor Q where fmap f (Q m) = Q (fmap f m)

instance Applicative Q where pure x = Q (pure x); Q f <*> Q x = Q (f <*> x)

instance Monad Q where Q m >>= k = Q (m >>= \x -> unQ (k x))

instance Qu Q where fresh = Q fresh

a1, a2 :: (Qu m) => Int -> m Int
a1 n = do x <- fresh; return (n + x)
a2 n = do x <- fresh; return (n * x)
{-# NOINLINE a1 #-}
{-# NOINLINE a2 #-}

main :: IO ()
main = do
  ds <- unQ (do x <- fresh; sequence [a1 x, a2 x])
  print ds
