{-# LANGUAGE GADTs #-}
{-# LANGUAGE MagicHash #-}

module Unsafe.Coerce (unsafeCoerce, unsafeCoerceUnlifted, unsafeCoerceAddr, unsafeEqualityProof, UnsafeEquality (..), unsafeCoerce#) where

import Shsc.Base (unsafeCoerce#)

unsafeCoerce, unsafeCoerceUnlifted, unsafeCoerceAddr :: a -> b
unsafeCoerce x = unsafeCoerce# x
unsafeCoerceUnlifted x = unsafeCoerce# x
unsafeCoerceAddr x = unsafeCoerce# x

data UnsafeEquality a b where UnsafeRefl :: UnsafeEquality a a

unsafeEqualityProof :: forall a b. UnsafeEquality a b
unsafeEqualityProof = unsafeCoerce# (UnsafeRefl :: UnsafeEquality a a)
