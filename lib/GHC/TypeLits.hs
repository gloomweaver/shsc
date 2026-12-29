{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoStarIsType #-}

-- | Numbers, strings and characters in types.
module GHC.TypeLits (Natural, Nat, Symbol, KnownNat (natSing), natVal, natVal', KnownSymbol (symbolSing), symbolVal, symbolVal', KnownChar (charSing), charVal, charVal', SomeNat (..), SomeSymbol (..), SomeChar (..), someNatVal, someSymbolVal, someCharVal, sameNat, sameSymbol, sameChar, decideNat, decideSymbol, decideChar, OrderingI (..), cmpNat, cmpSymbol, cmpChar, SNat, SSymbol, SChar, pattern SNat, pattern SSymbol, pattern SChar, fromSNat, fromSSymbol, fromSChar, withSomeSNat, withSomeSSymbol, withSomeSChar, withKnownNat, withKnownSymbol, withKnownChar, type (<=), type (<=?), type (+), type (*), type (^), type (-), Div, Mod, Log2, AppendSymbol, CmpNat, CmpSymbol, CmpChar, ConsSymbol, UnconsSymbol, CharToNat, NatToChar, TypeError, ErrorMessage (..)) where

import Data.Type.Ord
import GHC.Prim (Proxy#)
import GHC.TypeError
import GHC.TypeLits.Internal
import Numeric.Natural.Type (Natural)
import Shsc.Base

natVal :: forall n proxy. (KnownNat n) => proxy n -> Integer
natVal p = toInteger (natVal# p)

natVal' :: forall n. (KnownNat n) => Proxy# n -> Integer
natVal' p = toInteger (natVal'# p)

someNatVal :: Integer -> Maybe SomeNat
someNatVal n = if n >= 0 then Just (someNatVal# (fromInteger n)) else Nothing

fromSNat :: SNat n -> Integer
fromSNat s = toInteger (fromSNat# s)

withSomeSNat :: forall r. Integer -> (forall n. Maybe (SNat n) -> r) -> r
withSomeSNat n k = if n >= 0 then withSomeSNat# (fromInteger n) (\s -> k (Just s)) else k Nothing
