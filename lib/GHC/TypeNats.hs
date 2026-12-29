{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoStarIsType #-}

-- | Numbers in types, as naturals.
module GHC.TypeNats (Natural, Nat, KnownNat (natSing), natVal, natVal', SomeNat (..), someNatVal, sameNat, decideNat, SNat, pattern SNat, fromSNat, withSomeSNat, withKnownNat, type (<=), type (<=?), type (+), type (*), type (^), type (-), CmpNat, cmpNat, Div, Mod, Log2, OrderingI (..)) where

import Data.Type.Ord
import GHC.Prim (Proxy#)
import GHC.TypeLits.Internal
import Numeric.Natural.Type (Natural)
import Shsc.Base

natVal :: forall n proxy. (KnownNat n) => proxy n -> Natural
natVal = natVal#

natVal' :: forall n. (KnownNat n) => Proxy# n -> Natural
natVal' = natVal'#

someNatVal :: Natural -> SomeNat
someNatVal = someNatVal#

fromSNat :: SNat n -> Natural
fromSNat = fromSNat#

withSomeSNat :: forall r. Natural -> (forall n. SNat n -> r) -> r
withSomeSNat = withSomeSNat#
