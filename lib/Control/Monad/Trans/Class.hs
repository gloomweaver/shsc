-- | Monads on top of other monads.
module Control.Monad.Trans.Class (MonadTrans (..)) where

-- | Types that add something to a monad, such as 'StateT'. 'lift' takes an action of the
-- monad below.
class MonadTrans t where lift :: (Monad m) => m a -> t m a
