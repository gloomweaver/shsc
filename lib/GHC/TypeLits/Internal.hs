{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE ViewPatterns #-}

-- | What "GHC.TypeLits" and "GHC.TypeNats" share.
module GHC.TypeLits.Internal where

import Data.Type.Coercion (Coercion (..), TestCoercion (..))
import Data.Type.Equality
import Data.Type.Ord
import Data.Void (Void)
import GHC.Prim (Proxy#)
import Numeric.Natural.Type (Natural)
import Shsc.Base
import Unsafe.Coerce (unsafeCoerce)

type Nat = Natural

type CmpNat (a :: Nat) (b :: Nat) = Compare a b

type CmpSymbol (a :: Symbol) (b :: Symbol) = Compare a b

type CmpChar (a :: Char) (b :: Char) = Compare a b

type family UnconsSymbol s where
  UnconsSymbol "" = 'Nothing
  UnconsSymbol s = 'Just '(HeadChar# s, TailSymbol# s)

fromSNat# :: SNat n -> Natural
fromSNat# (UnsafeSNat n) = n

fromSSymbol :: SSymbol s -> String
fromSSymbol (UnsafeSSymbol s) = s

fromSChar :: SChar c -> Char
fromSChar (UnsafeSChar c) = c

natVal# :: forall n proxy. (KnownNat n) => proxy n -> Natural
natVal# _ = fromSNat# (natSing @n)

symbolVal :: forall n proxy. (KnownSymbol n) => proxy n -> String
symbolVal _ = fromSSymbol (symbolSing @n)

charVal :: forall n proxy. (KnownChar n) => proxy n -> Char
charVal _ = fromSChar (charSing @n)

natVal'# :: forall n. (KnownNat n) => Proxy# n -> Natural
natVal'# _ = fromSNat# (natSing @n)

symbolVal' :: forall n. (KnownSymbol n) => Proxy# n -> String
symbolVal' _ = fromSSymbol (symbolSing @n)

charVal' :: forall n. (KnownChar n) => Proxy# n -> Char
charVal' _ = fromSChar (charSing @n)

withKnownNat :: forall n r. SNat n -> ((KnownNat n) => r) -> r
withKnownNat = withDict @(KnownNat n)

withKnownSymbol :: forall n r. SSymbol n -> ((KnownSymbol n) => r) -> r
withKnownSymbol = withDict @(KnownSymbol n)

withKnownChar :: forall n r. SChar n -> ((KnownChar n) => r) -> r
withKnownChar = withDict @(KnownChar n)

data KnownNatInstance n where KnownNatInstance :: (KnownNat n) => KnownNatInstance n

data KnownSymbolInstance n where KnownSymbolInstance :: (KnownSymbol n) => KnownSymbolInstance n

data KnownCharInstance n where KnownCharInstance :: (KnownChar n) => KnownCharInstance n

knownNatInstance :: SNat n -> KnownNatInstance n
knownNatInstance s = withKnownNat s KnownNatInstance

pattern SNat :: forall n. () => (KnownNat n) => SNat n
pattern SNat <- (knownNatInstance -> KnownNatInstance) where SNat = natSing

{-# COMPLETE SNat #-}

knownSymbolInstance :: SSymbol n -> KnownSymbolInstance n
knownSymbolInstance s = withKnownSymbol s KnownSymbolInstance

pattern SSymbol :: forall n. () => (KnownSymbol n) => SSymbol n
pattern SSymbol <- (knownSymbolInstance -> KnownSymbolInstance) where SSymbol = symbolSing

{-# COMPLETE SSymbol #-}

knownCharInstance :: SChar n -> KnownCharInstance n
knownCharInstance s = withKnownChar s KnownCharInstance

pattern SChar :: forall n. () => (KnownChar n) => SChar n
pattern SChar <- (knownCharInstance -> KnownCharInstance) where SChar = charSing

{-# COMPLETE SChar #-}

withSomeSNat# :: forall r. Natural -> (forall n. SNat n -> r) -> r
withSomeSNat# n k = k (UnsafeSNat n)

withSomeSSymbol :: forall r. String -> (forall n. SSymbol n -> r) -> r
withSomeSSymbol n k = k (UnsafeSSymbol n)

withSomeSChar :: forall r. Char -> (forall n. SChar n -> r) -> r
withSomeSChar n k = k (UnsafeSChar n)

data SomeNat = forall n. (KnownNat n) => SomeNat (Proxy n)

data SomeSymbol = forall n. (KnownSymbol n) => SomeSymbol (Proxy n)

data SomeChar = forall n. (KnownChar n) => SomeChar (Proxy n)

someNatVal# :: Natural -> SomeNat
someNatVal# n = withSomeSNat# n (\(s :: SNat n) -> withKnownNat s (SomeNat (Proxy :: Proxy n)))

someSymbolVal :: String -> SomeSymbol
someSymbolVal n = withSomeSSymbol n (\(s :: SSymbol n) -> withKnownSymbol s (SomeSymbol (Proxy :: Proxy n)))

someCharVal :: Char -> SomeChar
someCharVal n = withSomeSChar n (\(s :: SChar n) -> withKnownChar s (SomeChar (Proxy :: Proxy n)))

instance Eq SomeNat where SomeNat a == SomeNat b = natVal# a == natVal# b

instance Ord SomeNat where compare (SomeNat a) (SomeNat b) = compare (natVal# a) (natVal# b)

instance Show SomeNat where showsPrec p (SomeNat a) = showsPrec p (natVal# a)

instance Read SomeNat where readsPrec p s = [(someNatVal# a, r) | (a, r) <- readsPrec p s]

instance Eq SomeSymbol where SomeSymbol a == SomeSymbol b = symbolVal a == symbolVal b

instance Ord SomeSymbol where compare (SomeSymbol a) (SomeSymbol b) = compare (symbolVal a) (symbolVal b)

instance Show SomeSymbol where showsPrec p (SomeSymbol a) = showsPrec p (symbolVal a)

instance Read SomeSymbol where readsPrec p s = [(someSymbolVal a, r) | (a, r) <- readsPrec p s]

instance Eq SomeChar where SomeChar a == SomeChar b = charVal a == charVal b

instance Ord SomeChar where compare (SomeChar a) (SomeChar b) = compare (charVal a) (charVal b)

instance Show SomeChar where showsPrec p (SomeChar a) = showsPrec p (charVal a)

instance Read SomeChar where readsPrec p s = [(someCharVal a, r) | (a, r) <- readsPrec p s]

same# :: (Eq k) => k -> k -> Maybe (a :~: b)
same# a b = if a == b then Just (unsafeCoerce Refl) else Nothing

cmp# :: (Ord k) => k -> k -> OrderingI a b
cmp# a b = case compare a b of
  LT -> unsafeCoerce (LTI :: OrderingI 0 1)
  EQ -> unsafeCoerce (EQI :: OrderingI 0 0)
  GT -> unsafeCoerce (GTI :: OrderingI 1 0)

sameNat :: forall a b proxy1 proxy2. (KnownNat a, KnownNat b) => proxy1 a -> proxy2 b -> Maybe (a :~: b)
sameNat a b = same# (natVal# a) (natVal# b)

sameSymbol :: forall a b proxy1 proxy2. (KnownSymbol a, KnownSymbol b) => proxy1 a -> proxy2 b -> Maybe (a :~: b)
sameSymbol a b = same# (symbolVal a) (symbolVal b)

sameChar :: forall a b proxy1 proxy2. (KnownChar a, KnownChar b) => proxy1 a -> proxy2 b -> Maybe (a :~: b)
sameChar a b = same# (charVal a) (charVal b)

cmpNat :: forall a b proxy1 proxy2. (KnownNat a, KnownNat b) => proxy1 a -> proxy2 b -> OrderingI a b
cmpNat a b = cmp# (natVal# a) (natVal# b)

cmpSymbol :: forall a b proxy1 proxy2. (KnownSymbol a, KnownSymbol b) => proxy1 a -> proxy2 b -> OrderingI a b
cmpSymbol a b = cmp# (symbolVal a) (symbolVal b)

cmpChar :: forall a b proxy1 proxy2. (KnownChar a, KnownChar b) => proxy1 a -> proxy2 b -> OrderingI a b
cmpChar a b = cmp# (charVal a) (charVal b)

instance Eq (SNat n) where _ == _ = True

instance Ord (SNat n) where compare _ _ = EQ

instance Show (SNat n) where showsPrec d (UnsafeSNat n) = showParen (d > 10) (showString "SNat @" . showsPrec 11 n)

instance Eq (SSymbol n) where _ == _ = True

instance Ord (SSymbol n) where compare _ _ = EQ

instance Show (SSymbol n) where showsPrec d (UnsafeSSymbol n) = showParen (d > 10) (showString "SSymbol @" . showsPrec 11 n)

instance Eq (SChar n) where _ == _ = True

instance Ord (SChar n) where compare _ _ = EQ

instance Show (SChar n) where showsPrec d (UnsafeSChar n) = showParen (d > 10) (showString "SChar @" . showsPrec 11 n)

instance TestEquality SNat where testEquality (UnsafeSNat a) (UnsafeSNat b) = same# a b

instance TestEquality SSymbol where testEquality (UnsafeSSymbol a) (UnsafeSSymbol b) = same# a b

instance TestEquality SChar where testEquality (UnsafeSChar a) (UnsafeSChar b) = same# a b

instance TestCoercion SNat where testCoercion a b = fmap (\Refl -> Coercion) (testEquality a b)

instance TestCoercion SSymbol where testCoercion a b = fmap (\Refl -> Coercion) (testEquality a b)

instance TestCoercion SChar where testCoercion a b = fmap (\Refl -> Coercion) (testEquality a b)

-- | Whether two are the same, with a proof either way.
decideNat :: forall a b proxy1 proxy2. (KnownNat a, KnownNat b) => proxy1 a -> proxy2 b -> Either ((a :~: b) -> Void) (a :~: b)
decideNat a b = case sameNat a b of
  Just r -> Right r
  Nothing -> Left (\r -> case r of Refl -> errorWithoutStackTrace "decideNat: impossible")

-- | Whether two are the same, with a proof either way.
decideSymbol :: forall a b proxy1 proxy2. (KnownSymbol a, KnownSymbol b) => proxy1 a -> proxy2 b -> Either ((a :~: b) -> Void) (a :~: b)
decideSymbol a b = case sameSymbol a b of
  Just r -> Right r
  Nothing -> Left (\r -> case r of Refl -> errorWithoutStackTrace "decideSymbol: impossible")

-- | Whether two are the same, with a proof either way.
decideChar :: forall a b proxy1 proxy2. (KnownChar a, KnownChar b) => proxy1 a -> proxy2 b -> Either ((a :~: b) -> Void) (a :~: b)
decideChar a b = case sameChar a b of
  Just r -> Right r
  Nothing -> Left (\r -> case r of Refl -> errorWithoutStackTrace "decideChar: impossible")
