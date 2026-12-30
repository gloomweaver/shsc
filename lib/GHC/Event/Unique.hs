-- | Numbers that differ, for registrations of events.
module GHC.Event.Unique (UniqueSource, newSource, newUnique, Unique (..)) where

import Data.IORef

-- | Where numbers come from.
newtype UniqueSource = US (IORef Int)

-- | A number that no other registration has.
newtype Unique = Unique {asInt :: Int} deriving (Eq, Ord)

instance Show Unique where show = show . asInt

newSource :: IO UniqueSource
newSource = fmap US (newIORef 0)

newUnique :: UniqueSource -> IO Unique
newUnique (US r) = atomicModifyIORef' r (\n -> (n + 1, Unique (n + 1)))
