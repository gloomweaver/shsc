{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | The runtime numbers the objects that were asked about. The name keeps the
-- object alive.
module System.Mem.StableName (StableName, makeStableName, hashStableName, eqStableName) where

import Shsc.Base

foreign import prim "c:hs_stable_name" stable# :: a -> World# -> Ret# Int#

data StableName a = StableName Int# a

makeStableName :: a -> IO (StableName a)
makeStableName x = IO (\w -> case stable# x w of Ret# n -> Ret# (StableName n x))

hashStableName :: StableName a -> Int
hashStableName (StableName n _) = I# n

eqStableName :: StableName a -> StableName b -> Bool
eqStableName (StableName a _) (StableName b _) = isTrue# (a ==# b)

instance Eq (StableName a) where (==) = eqStableName
