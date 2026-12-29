{-# LANGUAGE ExistentialQuantification #-}

-- | Pointers to values that other processes of the same program can find. The @static@
-- form that makes them is not supported yet, so there are none.
module GHC.StaticPtr (StaticPtr, deRefStaticPtr, StaticKey, staticKey, unsafeLookupStaticPtr, StaticPtrInfo (..), staticPtrInfo, staticPtrKeys, IsStatic (..)) where

import Data.Typeable (Typeable)
import GHC.Fingerprint (Fingerprint)

data StaticPtr a = StaticPtr StaticKey StaticPtrInfo a

type StaticKey = Fingerprint

deRefStaticPtr :: StaticPtr a -> a
deRefStaticPtr (StaticPtr _ _ a) = a

staticKey :: StaticPtr a -> StaticKey
staticKey (StaticPtr k _ _) = k

unsafeLookupStaticPtr :: StaticKey -> IO (Maybe (StaticPtr a))
unsafeLookupStaticPtr _ = return Nothing

class IsStatic p where
  fromStaticPtr :: (Typeable a) => StaticPtr a -> p a

instance IsStatic StaticPtr where
  fromStaticPtr = id

-- | Where a pointer comes from.
data StaticPtrInfo = StaticPtrInfo {spInfoUnitId :: String, spInfoModuleName :: String, spInfoSrcLoc :: (Int, Int)}
  deriving (Show)

staticPtrInfo :: StaticPtr a -> StaticPtrInfo
staticPtrInfo (StaticPtr _ i _) = i

staticPtrKeys :: IO [StaticKey]
staticPtrKeys = return []
