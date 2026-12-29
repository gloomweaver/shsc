{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}

-- | The runtime numbers the objects that were asked about. The name keeps the
-- object alive.
module GHC.StableName (StableName (..), makeStableName, hashStableName, eqStableName) where

import GHC.Prim
import Shsc.Std

data StableName a = StableName (StableName# a)

makeStableName :: a -> IO (StableName a)
makeStableName x = IO (\s -> case makeStableName# x s of (# t, n #) -> (# t, StableName n #))

hashStableName :: StableName a -> Int
hashStableName (StableName n) = I# (stableNameToInt# n)

eqStableName :: StableName a -> StableName b -> Bool
eqStableName (StableName a) (StableName b) = isTrue# (eqStableName# a b)

instance Eq (StableName a) where (==) = eqStableName
