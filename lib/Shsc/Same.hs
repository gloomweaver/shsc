{-# LANGUAGE MagicHash #-}

-- | Proofs from comparing type representations.
module Shsc.Same (same#, hsame#) where

import Data.Type.Equality
import Shsc.Base (unsafeCoerce#)

-- Not inlined, as nothing in the types says that this is true.
same# :: a :~: b
same# = unsafeCoerce# Refl
{-# NOINLINE same# #-}

hsame# :: a :~~: b
hsame# = unsafeCoerce# HRefl
{-# NOINLINE hsame# #-}
