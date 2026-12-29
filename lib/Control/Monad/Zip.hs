module Control.Monad.Zip (MonadZip (..)) where

import Control.Monad (ap, liftM, liftM2)
import Data.Functor.Identity
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Monoid
import Data.Proxy
import Data.Tree (Tree (..))

class (Monad m) => MonadZip m where
  {-# MINIMAL mzip | mzipWith #-}
  mzip :: m a -> m b -> m (a, b)
  mzip = mzipWith (,)
  mzipWith :: (a -> b -> c) -> m a -> m b -> m c
  mzipWith f ma mb = liftM (uncurry f) (mzip ma mb)
  munzip :: m (a, b) -> (m a, m b)
  munzip mab = (liftM fst mab, liftM snd mab)

instance MonadZip [] where
  mzip = zip
  mzipWith = zipWith
  munzip = unzip

instance MonadZip NonEmpty where
  mzip = NE.zip
  mzipWith = NE.zipWith
  munzip = NE.unzip

instance MonadZip Identity where
  mzipWith = liftM2
  munzip (Identity (a, b)) = (Identity a, Identity b)

instance MonadZip Dual where mzipWith = liftM2

instance MonadZip Sum where mzipWith = liftM2

instance MonadZip Product where mzipWith = liftM2

instance MonadZip Maybe where mzipWith = liftM2

instance MonadZip First where mzipWith = liftM2

instance MonadZip Last where mzipWith = liftM2

instance (MonadZip f) => MonadZip (Alt f) where mzipWith f (Alt ma) (Alt mb) = Alt (mzipWith f ma mb)

instance MonadZip Proxy where mzipWith _ _ _ = Proxy

instance MonadZip Tree where
  mzipWith f (Node a as) (Node b bs) = Node (f a b) (mzipWith (mzipWith f) as bs)
  munzip t = (fmap fst t, fmap snd t)
