-- | How an interactive prompt runs actions of other monads.
module GHC.GHCi (GHCiSandboxIO (..), NoIO (..)) where

-- | Monads whose actions a prompt can turn into `IO`.
class (Monad m) => GHCiSandboxIO m where
  ghciStepIO :: m a -> IO a

instance GHCiSandboxIO IO where ghciStepIO = id

-- | `IO` without a way to run it.
newtype NoIO a = NoIO {noio :: IO a}

instance Functor NoIO where fmap f (NoIO m) = NoIO (fmap f m)

instance Applicative NoIO where
  pure = NoIO . pure
  NoIO f <*> NoIO x = NoIO (f <*> x)

instance Monad NoIO where NoIO m >>= k = NoIO (m >>= noio . k)

instance GHCiSandboxIO NoIO where ghciStepIO = noio
