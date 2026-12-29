{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
-- | Objects never move, so an address does as a name. The name keeps the
-- object alive.
module System.Mem.StableName (StableName, makeStableName, hashStableName, eqStableName) where
import Shsc.Base

foreign import prim "c:hs_address" address# :: a -> World# -> Ret# Int#
data StableName a = StableName Int# a
makeStableName :: a -> IO (StableName a)
makeStableName x = IO (\w -> case address# x w of Ret# n -> Ret# (StableName n x))
hashStableName :: StableName a -> Int
hashStableName (StableName n _) = I# n
eqStableName :: StableName a -> StableName b -> Bool
eqStableName (StableName a _) (StableName b _) = isTrue# (a ==# b)
instance Eq (StableName a) where (==) = eqStableName
