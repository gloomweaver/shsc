{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | `Shsc.Base` without the primitives that have another type in GHC. For
-- modules that also import `GHC.Prim`.
module Shsc.Std (module Shsc.Base) where

import Shsc.Base hiding (MVar#, MutVar#, StableName#, catch#, clz#, compareInt#, ctz#, divInt#, indexArray#, modInt#, newArray#, newMutVar#, popCnt#, readArray#, readMutVar#, sameMutVar#, sizeofArray#, writeArray#, writeMutVar#)
