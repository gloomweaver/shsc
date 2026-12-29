{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Data types as sums and products of their fields. The compiler derives
-- `Generic` and `Generic1`.
module GHC.Generics
  ( V1,
    U1 (..),
    Par1 (..),
    Rec1 (..),
    K1 (..),
    M1 (..),
    (:+:) (..),
    (:*:) (..),
    (:.:) (..),
    URec (..),
    UAddr,
    UChar,
    UDouble,
    UFloat,
    UInt,
    UWord,
    Rec0,
    R,
    D1,
    C1,
    S1,
    D,
    C,
    S,
    Datatype (..),
    Constructor (..),
    Selector (..),
    Fixity (..),
    FixityI (..),
    Associativity (..),
    prec,
    SourceUnpackedness (..),
    SourceStrictness (..),
    DecidedStrictness (..),
    Meta (..),
    Generic (..),
    Generic1 (..),
    Generically (..),
    Generically1 (..),
  )
where

import Control.Applicative
import Control.Monad
import Control.Monad.Fix (MonadFix (..))
import Control.Monad.Zip (MonadZip (..))
import Data.Complex (Complex (..))
import Data.Functor.Classes
import Data.Functor.Compose (Compose (..))
import Data.Functor.Const (Const (..))
import Data.Functor.Identity (Identity (..))
import qualified Data.Functor.Product as F
import qualified Data.Functor.Sum as F
import Data.Ix (Ix)
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Monoid
import Data.Ord (Down (..))
import Data.Proxy (Proxy (..))
import qualified Data.Semigroup as S
import Data.Version (Version (..))
import Data.Void (Void)
import Foreign.Ptr (Ptr)
import GHC.Prim
import GHC.TypeLits
import System.Exit (ExitCode (..))

infixr 5 :+:

infixr 6 :*:

infixr 7 :.:

-- | A type without constructors.
data V1 p deriving (Eq, Ord, Show, Read)

-- | A constructor without fields.
data U1 p = U1

-- | The last parameter of a type, in `Rep1`.
newtype Par1 p = Par1 {unPar1 :: p} deriving (Eq, Ord, Show, Read)

-- | A field that applies `f` to the last parameter, in `Rep1`.
newtype Rec1 f p = Rec1 {unRec1 :: f p}

-- | A field of type `c`.
newtype K1 i c p = K1 {unK1 :: c} deriving (Eq, Ord, Show, Read)

-- | A part with a name and other facts, which `c` holds.
newtype M1 i (c :: Meta) f p = M1 {unM1 :: f p}

-- | A choice between constructors.
data (:+:) f g p = L1 (f p) | R1 (g p)

-- | Fields next to each other.
data (:*:) f g p = f p :*: g p

-- | A field where the last parameter is inside of two types.
newtype (:.:) f g p = Comp1 {unComp1 :: f (g p)}

deriving instance (Eq (f p)) => Eq (Rec1 f p)

deriving instance (Ord (f p)) => Ord (Rec1 f p)

deriving instance (Show (f p)) => Show (Rec1 f p)

deriving instance (Read (f p)) => Read (Rec1 f p)

deriving instance (Eq (f p)) => Eq (M1 i c f p)

deriving instance (Ord (f p)) => Ord (M1 i c f p)

deriving instance (Show (f p)) => Show (M1 i c f p)

deriving instance (Read (f p)) => Read (M1 i c f p)

deriving instance (Eq (f p), Eq (g p)) => Eq ((:+:) f g p)

deriving instance (Ord (f p), Ord (g p)) => Ord ((:+:) f g p)

deriving instance (Show (f p), Show (g p)) => Show ((:+:) f g p)

deriving instance (Read (f p), Read (g p)) => Read ((:+:) f g p)

deriving instance (Eq (f p), Eq (g p)) => Eq ((:*:) f g p)

deriving instance (Ord (f p), Ord (g p)) => Ord ((:*:) f g p)

deriving instance (Show (f p), Show (g p)) => Show ((:*:) f g p)

deriving instance (Read (f p), Read (g p)) => Read ((:*:) f g p)

deriving instance (Eq (f (g p))) => Eq ((:.:) f g p)

deriving instance (Ord (f (g p))) => Ord ((:.:) f g p)

deriving instance (Show (f (g p))) => Show ((:.:) f g p)

deriving instance (Read (f (g p))) => Read ((:.:) f g p)

instance Eq (U1 p) where _ == _ = True

instance Ord (U1 p) where compare _ _ = EQ

deriving instance Show (U1 p)

instance Read (U1 p) where readsPrec d s = [(U1, r) | ("U1", r) <- lex s] ++ if False then readsPrec d s else []

-- Functors.

deriving instance Functor V1

deriving instance Foldable V1

deriving instance Traversable V1

instance Functor U1 where fmap _ _ = U1

instance Foldable U1 where foldr _ z _ = z

instance Traversable U1 where traverse _ _ = pure U1

instance Applicative U1 where
  pure _ = U1
  _ <*> _ = U1
  liftA2 _ _ _ = U1

instance Alternative U1 where
  empty = U1
  _ <|> _ = U1

instance Monad U1 where _ >>= _ = U1

instance MonadPlus U1

instance MonadZip U1 where mzipWith _ _ _ = U1

deriving instance Functor Par1

deriving instance Foldable Par1

deriving instance Traversable Par1

instance Applicative Par1 where
  pure = Par1
  Par1 f <*> Par1 x = Par1 (f x)

instance Monad Par1 where Par1 x >>= f = f x

instance MonadFix Par1 where mfix f = let x = f (unPar1 x) in x

instance MonadZip Par1 where mzipWith f (Par1 a) (Par1 b) = Par1 (f a b)

deriving instance (Functor f) => Functor (Rec1 f)

deriving instance (Foldable f) => Foldable (Rec1 f)

deriving instance (Traversable f) => Traversable (Rec1 f)

instance (Applicative f) => Applicative (Rec1 f) where
  pure = Rec1 . pure
  Rec1 f <*> Rec1 x = Rec1 (f <*> x)

instance (Alternative f) => Alternative (Rec1 f) where
  empty = Rec1 empty
  Rec1 a <|> Rec1 b = Rec1 (a <|> b)

instance (Monad f) => Monad (Rec1 f) where Rec1 x >>= f = Rec1 (x >>= \a -> unRec1 (f a))

instance (MonadPlus f) => MonadPlus (Rec1 f)

instance (MonadFix f) => MonadFix (Rec1 f) where mfix f = Rec1 (mfix (unRec1 . f))

instance (MonadZip f) => MonadZip (Rec1 f) where mzipWith f (Rec1 a) (Rec1 b) = Rec1 (mzipWith f a b)

deriving instance Functor (K1 i c)

deriving instance Foldable (K1 i c)

deriving instance Traversable (K1 i c)

instance (Monoid c) => Applicative (K1 i c) where
  pure _ = K1 mempty
  K1 a <*> K1 b = K1 (a <> b)

deriving instance (Functor f) => Functor (M1 i c f)

deriving instance (Foldable f) => Foldable (M1 i c f)

deriving instance (Traversable f) => Traversable (M1 i c f)

instance (Applicative f) => Applicative (M1 i c f) where
  pure = M1 . pure
  M1 f <*> M1 x = M1 (f <*> x)

instance (Alternative f) => Alternative (M1 i c f) where
  empty = M1 empty
  M1 a <|> M1 b = M1 (a <|> b)

instance (Monad f) => Monad (M1 i c f) where M1 x >>= f = M1 (x >>= \a -> unM1 (f a))

instance (MonadPlus f) => MonadPlus (M1 i c f)

instance (MonadFix f) => MonadFix (M1 i c f) where mfix f = M1 (mfix (unM1 . f))

instance (MonadZip f) => MonadZip (M1 i c f) where mzipWith f (M1 a) (M1 b) = M1 (mzipWith f a b)

deriving instance (Functor f, Functor g) => Functor (f :+: g)

deriving instance (Foldable f, Foldable g) => Foldable (f :+: g)

deriving instance (Traversable f, Traversable g) => Traversable (f :+: g)

deriving instance (Functor f, Functor g) => Functor (f :*: g)

deriving instance (Foldable f, Foldable g) => Foldable (f :*: g)

deriving instance (Traversable f, Traversable g) => Traversable (f :*: g)

instance (Applicative f, Applicative g) => Applicative (f :*: g) where
  pure a = pure a :*: pure a
  (f :*: g) <*> (x :*: y) = (f <*> x) :*: (g <*> y)

instance (Alternative f, Alternative g) => Alternative (f :*: g) where
  empty = empty :*: empty
  (a :*: b) <|> (c :*: d) = (a <|> c) :*: (b <|> d)

instance (Monad f, Monad g) => Monad (f :*: g) where
  (m :*: n) >>= f = (m >>= \a -> l (f a)) :*: (n >>= \a -> r (f a))
    where
      l (a :*: _) = a
      r (_ :*: b) = b

instance (MonadPlus f, MonadPlus g) => MonadPlus (f :*: g)

instance (MonadFix f, MonadFix g) => MonadFix (f :*: g) where
  mfix f = mfix (l . f) :*: mfix (r . f)
    where
      l (a :*: _) = a
      r (_ :*: b) = b

instance (MonadZip f, MonadZip g) => MonadZip (f :*: g) where
  mzipWith f (a :*: b) (c :*: d) = mzipWith f a c :*: mzipWith f b d

instance (Functor f, Functor g) => Functor (f :.: g) where fmap f (Comp1 x) = Comp1 (fmap (fmap f) x)

instance (Foldable f, Foldable g) => Foldable (f :.: g) where foldr f z (Comp1 x) = foldr (\a b -> foldr f b a) z x

instance (Traversable f, Traversable g) => Traversable (f :.: g) where traverse f (Comp1 x) = fmap Comp1 (traverse (traverse f) x)

instance (Applicative f, Applicative g) => Applicative (f :.: g) where
  pure = Comp1 . pure . pure
  Comp1 f <*> Comp1 x = Comp1 (liftA2 (<*>) f x)

instance (Alternative f, Applicative g) => Alternative (f :.: g) where
  empty = Comp1 empty
  Comp1 a <|> Comp1 b = Comp1 (a <|> b)

-- Semigroups.

instance Semigroup (V1 p) where a <> _ = a

instance Semigroup (U1 p) where _ <> _ = U1

instance Monoid (U1 p) where mempty = U1

instance (Semigroup p) => Semigroup (Par1 p) where Par1 a <> Par1 b = Par1 (a <> b)

instance (Monoid p) => Monoid (Par1 p) where mempty = Par1 mempty

instance (Semigroup (f p)) => Semigroup (Rec1 f p) where Rec1 a <> Rec1 b = Rec1 (a <> b)

instance (Monoid (f p)) => Monoid (Rec1 f p) where mempty = Rec1 mempty

instance (Semigroup c) => Semigroup (K1 i c p) where K1 a <> K1 b = K1 (a <> b)

instance (Monoid c) => Monoid (K1 i c p) where mempty = K1 mempty

instance (Semigroup (f p)) => Semigroup (M1 i c f p) where M1 a <> M1 b = M1 (a <> b)

instance (Monoid (f p)) => Monoid (M1 i c f p) where mempty = M1 mempty

instance (Semigroup (f p), Semigroup (g p)) => Semigroup ((:*:) f g p) where (a :*: b) <> (c :*: d) = (a <> c) :*: (b <> d)

instance (Monoid (f p), Monoid (g p)) => Monoid ((:*:) f g p) where mempty = mempty :*: mempty

instance (Semigroup (f (g p))) => Semigroup ((:.:) f g p) where Comp1 a <> Comp1 b = Comp1 (a <> b)

instance (Monoid (f (g p))) => Monoid ((:.:) f g p) where mempty = Comp1 mempty

-- Lifted classes.

instance Eq1 U1 where liftEq _ _ _ = True

instance Ord1 U1 where liftCompare _ _ _ = EQ

instance Eq1 V1 where liftEq _ _ _ = True

instance Ord1 V1 where liftCompare _ _ _ = EQ

instance Eq1 Par1 where liftEq f (Par1 a) (Par1 b) = f a b

instance Ord1 Par1 where liftCompare f (Par1 a) (Par1 b) = f a b

instance (Eq1 f) => Eq1 (Rec1 f) where liftEq f (Rec1 a) (Rec1 b) = liftEq f a b

instance (Ord1 f) => Ord1 (Rec1 f) where liftCompare f (Rec1 a) (Rec1 b) = liftCompare f a b

instance (Eq c) => Eq1 (K1 i c) where liftEq _ (K1 a) (K1 b) = a == b

instance (Ord c) => Ord1 (K1 i c) where liftCompare _ (K1 a) (K1 b) = compare a b

instance (Eq1 f) => Eq1 (M1 i c f) where liftEq f (M1 a) (M1 b) = liftEq f a b

instance (Ord1 f) => Ord1 (M1 i c f) where liftCompare f (M1 a) (M1 b) = liftCompare f a b

instance (Eq1 f, Eq1 g) => Eq1 (f :+: g) where
  liftEq f (L1 a) (L1 b) = liftEq f a b
  liftEq f (R1 a) (R1 b) = liftEq f a b
  liftEq _ _ _ = False

instance (Ord1 f, Ord1 g) => Ord1 (f :+: g) where
  liftCompare f (L1 a) (L1 b) = liftCompare f a b
  liftCompare _ (L1 _) (R1 _) = LT
  liftCompare _ (R1 _) (L1 _) = GT
  liftCompare f (R1 a) (R1 b) = liftCompare f a b

instance (Eq1 f, Eq1 g) => Eq1 (f :*: g) where liftEq f (a :*: b) (c :*: d) = liftEq f a c && liftEq f b d

instance (Ord1 f, Ord1 g) => Ord1 (f :*: g) where liftCompare f (a :*: b) (c :*: d) = liftCompare f a c <> liftCompare f b d

instance (Eq1 f, Eq1 g) => Eq1 (f :.: g) where liftEq f (Comp1 a) (Comp1 b) = liftEq (liftEq f) a b

instance (Ord1 f, Ord1 g) => Ord1 (f :.: g) where liftCompare f (Comp1 a) (Comp1 b) = liftCompare (liftCompare f) a b

-- Fields without a box.

-- | Fields of the unboxed types.
data family URec a p

data instance URec (Ptr ()) p = UAddr {uAddr# :: Addr#}

data instance URec Char p = UChar {uChar# :: Char#}

data instance URec Double p = UDouble {uDouble# :: Double#}

data instance URec Float p = UFloat {uFloat# :: Float#}

data instance URec Int p = UInt {uInt# :: Int#}

data instance URec Word p = UWord {uWord# :: Word#}

type UAddr = URec (Ptr ())

type UChar = URec Char

type UDouble = URec Double

type UFloat = URec Float

type UInt = URec Int

type UWord = URec Word

-- Names of what a representation comes from.

data R

data D

data C

data S

type Rec0 = K1 R

type D1 = M1 D

type C1 = M1 C

type S1 = M1 S

-- | How a constructor is written: `Infix` has its associativity and precedence.
data Fixity = Prefix | Infix Associativity Int deriving (Eq, Show, Ord, Read)

-- | `Fixity` as it is in types.
data FixityI = PrefixI | InfixI Associativity Nat

-- | To which side an operator groups.
data Associativity = LeftAssociative | RightAssociative | NotAssociative deriving (Eq, Show, Ord, Read, Enum, Bounded, Ix)

-- | The precedence of a constructor; 10 for one that is not an operator.
prec :: Fixity -> Int
prec Prefix = 10
prec (Infix _ n) = n

-- | The `UNPACK` pragma of a field.
data SourceUnpackedness = NoSourceUnpackedness | SourceNoUnpack | SourceUnpack deriving (Eq, Show, Ord, Read, Enum, Bounded, Ix)

-- | The strictness that is written on a field.
data SourceStrictness = NoSourceStrictness | SourceLazy | SourceStrict deriving (Eq, Show, Ord, Read, Enum, Bounded, Ix)

-- | The strictness that a field really has.
data DecidedStrictness = DecidedLazy | DecidedStrict | DecidedUnpack deriving (Eq, Show, Ord, Read, Enum, Bounded, Ix)

-- | The facts about a type, a constructor or a field.
data Meta
  = MetaData Symbol Symbol Symbol Bool
  | MetaCons Symbol FixityI Bool
  | MetaSel (Maybe Symbol) SourceUnpackedness SourceStrictness DecidedStrictness

-- | Facts about a type, by way of the `D1` around it.
class Datatype d where
  -- | The name of the type.
  datatypeName :: t d (f :: k' -> Type) (a :: k') -> [Char]

  -- | The module that defines it.
  moduleName :: t d (f :: k' -> Type) (a :: k') -> [Char]

  -- | The package of that module.
  packageName :: t d (f :: k' -> Type) (a :: k') -> [Char]

  -- | Whether it is a newtype.
  isNewtype :: t d (f :: k' -> Type) (a :: k') -> Bool
  isNewtype _ = False

-- | Facts about a constructor, by way of the `C1` around it.
class Constructor c where
  -- | The name of the constructor.
  conName :: t c (f :: k' -> Type) (a :: k') -> [Char]

  -- | Whether it is an operator.
  conFixity :: t c (f :: k' -> Type) (a :: k') -> Fixity
  conFixity _ = Prefix

  -- | Whether its fields have names.
  conIsRecord :: t c (f :: k' -> Type) (a :: k') -> Bool
  conIsRecord _ = False

-- | Facts about a field, by way of the `S1` around it.
class Selector s where
  -- | The name of the field, or an empty string.
  selName :: t s (f :: k' -> Type) (a :: k') -> [Char]

  -- | The pragma that it has.
  selSourceUnpackedness :: t s (f :: k' -> Type) (a :: k') -> SourceUnpackedness

  -- | The strictness that is written.
  selSourceStrictness :: t s (f :: k' -> Type) (a :: k') -> SourceStrictness

  -- | The strictness that it has.
  selDecidedStrictness :: t s (f :: k' -> Type) (a :: k') -> DecidedStrictness

instance (KnownSymbol n, KnownSymbol m, KnownSymbol p, Known nt Bool) => Datatype ('MetaData n m p nt) where
  datatypeName _ = symbolVal (Proxy :: Proxy n)
  moduleName _ = symbolVal (Proxy :: Proxy m)
  packageName _ = symbolVal (Proxy :: Proxy p)
  isNewtype _ = known (Proxy :: Proxy nt)

instance (KnownSymbol n, Known f Fixity, Known r Bool) => Constructor ('MetaCons n f r) where
  conName _ = symbolVal (Proxy :: Proxy n)
  conFixity _ = known (Proxy :: Proxy f)
  conIsRecord _ = known (Proxy :: Proxy r)

instance (Known mn String, Known su SourceUnpackedness, Known ss SourceStrictness, Known ds DecidedStrictness) => Selector ('MetaSel mn su ss ds) where
  selName _ = known (Proxy :: Proxy mn)
  selSourceUnpackedness _ = known (Proxy :: Proxy su)
  selSourceStrictness _ = known (Proxy :: Proxy ss)
  selDecidedStrictness _ = known (Proxy :: Proxy ds)

-- | The value of a promoted constructor.
class Known a t where known :: Proxy a -> t

instance Known 'True Bool where known _ = True

instance Known 'False Bool where known _ = False

instance Known 'Nothing String where known _ = ""

instance (KnownSymbol s) => Known ('Just s) String where known _ = symbolVal (Proxy :: Proxy s)

instance Known 'PrefixI Fixity where known _ = Prefix

instance (Known a Associativity, KnownNat n) => Known ('InfixI a n) Fixity where
  known _ = Infix (known (Proxy :: Proxy a)) (fromInteger (natVal (Proxy :: Proxy n)))

instance Known 'LeftAssociative Associativity where known _ = LeftAssociative

instance Known 'RightAssociative Associativity where known _ = RightAssociative

instance Known 'NotAssociative Associativity where known _ = NotAssociative

instance Known 'NoSourceUnpackedness SourceUnpackedness where known _ = NoSourceUnpackedness

instance Known 'SourceNoUnpack SourceUnpackedness where known _ = SourceNoUnpack

instance Known 'SourceUnpack SourceUnpackedness where known _ = SourceUnpack

instance Known 'NoSourceStrictness SourceStrictness where known _ = NoSourceStrictness

instance Known 'SourceLazy SourceStrictness where known _ = SourceLazy

instance Known 'SourceStrict SourceStrictness where known _ = SourceStrict

instance Known 'DecidedLazy DecidedStrictness where known _ = DecidedLazy

instance Known 'DecidedStrict DecidedStrictness where known _ = DecidedStrict

instance Known 'DecidedUnpack DecidedStrictness where known _ = DecidedUnpack

-- | Types with a representation as sums and products. Use `deriving (Generic)`.
class Generic a where
  type Rep a :: Type -> Type

  -- | A value as its representation.
  from :: a -> Rep a x

  -- | The value that a representation stands for.
  to :: Rep a x -> a

-- | Like `Generic`, for a type constructor: the representation shows where the
-- last parameter is.
class Generic1 (f :: k -> Type) where
  type Rep1 f :: k -> Type

  -- | A value as its representation.
  from1 :: f a -> Rep1 f a

  -- | The value that a representation stands for.
  to1 :: Rep1 f a -> f a

-- | For `deriving via`: instances by way of the representation.
newtype Generically a = Generically a

instance (Generic a, Semigroup (Rep a ())) => Semigroup (Generically a) where
  Generically a <> Generically b = Generically (to (from a <> from b :: Rep a ()))

instance (Generic a, Monoid (Rep a ())) => Monoid (Generically a) where
  mempty = Generically (to (mempty :: Rep a ()))

-- | Like `Generically`, for classes over type constructors.
newtype Generically1 f a = Generically1 (f a)

instance (Generic1 f, Eq (Rep1 f a)) => Eq (Generically1 f a) where Generically1 x == Generically1 y = from1 x == from1 y

instance (Generic1 f, Ord (Rep1 f a)) => Ord (Generically1 f a) where Generically1 x `compare` Generically1 y = from1 x `compare` from1 y

instance (Generic1 f, Eq1 (Rep1 f)) => Eq1 (Generically1 f) where liftEq f (Generically1 a) (Generically1 b) = liftEq f (from1 a) (from1 b)

instance (Generic1 f, Ord1 (Rep1 f)) => Ord1 (Generically1 f) where liftCompare f (Generically1 a) (Generically1 b) = liftCompare f (from1 a) (from1 b)

instance (Generic1 f, Functor (Rep1 f)) => Functor (Generically1 f) where fmap f (Generically1 a) = Generically1 (to1 (fmap f (from1 a)))

instance (Generic1 f, Applicative (Rep1 f)) => Applicative (Generically1 f) where
  pure a = Generically1 (to1 (pure a))
  Generically1 f <*> Generically1 x = Generically1 (to1 (from1 f <*> from1 x))

instance (Generic1 f, Alternative (Rep1 f)) => Alternative (Generically1 f) where
  empty = Generically1 (to1 empty)
  Generically1 a <|> Generically1 b = Generically1 (to1 (from1 a <|> from1 b))

-- Types of the other modules of base.

deriving instance Generic Bool

deriving instance Generic Ordering

deriving instance Generic Void

deriving instance Generic Version

deriving instance Generic ExitCode

deriving instance Generic All

deriving instance Generic Any

deriving instance Generic Fixity

deriving instance Generic Associativity

deriving instance Generic SourceUnpackedness

deriving instance Generic SourceStrictness

deriving instance Generic DecidedStrictness

deriving instance Generic (Maybe a)

deriving instance Generic1 Maybe

deriving instance Generic (NonEmpty a)

deriving instance Generic1 NonEmpty

deriving instance Generic (Complex a)

deriving instance Generic1 Complex

deriving instance Generic (Down a)

deriving instance Generic1 Down

deriving instance Generic (Proxy a)

deriving instance Generic1 Proxy

deriving instance Generic (Identity a)

deriving instance Generic1 Identity

deriving instance Generic (Dual a)

deriving instance Generic1 Dual

deriving instance Generic (First a)

deriving instance Generic1 First

deriving instance Generic (Last a)

deriving instance Generic1 Last

deriving instance Generic (Product a)

deriving instance Generic1 Product

deriving instance Generic (Sum a)

deriving instance Generic1 Sum

deriving instance Generic (S.First a)

deriving instance Generic1 S.First

deriving instance Generic (S.Last a)

deriving instance Generic1 S.Last

deriving instance Generic (S.Max a)

deriving instance Generic1 S.Max

deriving instance Generic (S.Min a)

deriving instance Generic1 S.Min

deriving instance Generic (S.WrappedMonoid a)

deriving instance Generic1 S.WrappedMonoid

deriving instance Generic (ZipList a)

deriving instance Generic1 ZipList

deriving instance Generic (Par1 a)

deriving instance Generic1 Par1

deriving instance Generic (U1 a)

deriving instance Generic1 U1

deriving instance Generic (V1 a)

deriving instance Generic1 V1

deriving instance Generic (Endo a)

deriving instance Generic (Either a b)

deriving instance Generic1 (Either a)

deriving instance Generic (S.Arg a b)

deriving instance Generic1 (S.Arg a)

deriving instance Generic (Const a b)

deriving instance Generic1 (Const a)

deriving instance Generic (Alt f a)

deriving instance Generic1 (Alt f)

deriving instance Generic (Ap f a)

deriving instance Generic1 (Ap f)

deriving instance Generic (Rec1 f a)

deriving instance Generic1 (Rec1 f)

deriving instance Generic (F.Product f g a)

deriving instance Generic1 (F.Product f g)

deriving instance Generic (F.Sum f g a)

deriving instance Generic1 (F.Sum f g)

deriving instance Generic ((:+:) f g a)

deriving instance Generic1 ((:+:) f g)

deriving instance Generic ((:*:) f g a)

deriving instance Generic1 ((:*:) f g)

deriving instance Generic (Compose f g a)

deriving instance (Functor f) => Generic1 (Compose f g)

deriving instance Generic ((:.:) f g a)

deriving instance (Functor f) => Generic1 ((:.:) f g)

deriving instance Generic (WrappedMonad m a)

deriving instance Generic1 (WrappedMonad m)

deriving instance Generic (WrappedArrow a b c)

deriving instance Generic1 (WrappedArrow a b)

deriving instance Generic (K1 i c p)

deriving instance Generic1 (K1 i c)

deriving instance Generic (M1 i c f p)

deriving instance Generic1 (M1 i c f)

instance Generic [a] where
  type Rep [a] = D1 ('MetaData "List" "GHC.Types" "ghc-prim" 'False) (C1 ('MetaCons "[]" 'PrefixI 'False) U1 :+: C1 ('MetaCons ":" ('InfixI 'RightAssociative 5) 'False) (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 [a])))
  from x = M1 (case x of [] -> L1 (M1 U1); a : b -> R1 (M1 (M1 (K1 a) :*: M1 (K1 b))))
  to (M1 x) = case x of L1 (M1 U1) -> []; R1 (M1 (M1 (K1 a) :*: M1 (K1 b))) -> a : b

instance Generic1 [] where
  type Rep1 [] = D1 ('MetaData "List" "GHC.Types" "ghc-prim" 'False) (C1 ('MetaCons "[]" 'PrefixI 'False) U1 :+: C1 ('MetaCons ":" ('InfixI 'RightAssociative 5) 'False) (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Par1) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec1 [])))
  from1 x = M1 (case x of [] -> L1 (M1 U1); a : b -> R1 (M1 (M1 (Par1 a) :*: M1 (Rec1 b))))
  to1 (M1 x) = case x of L1 (M1 U1) -> []; R1 (M1 (M1 (Par1 a) :*: M1 (Rec1 b))) -> a : b

instance Generic () where
  type Rep () = D1 ('MetaData "Unit" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "()" 'PrefixI 'False) U1)
  from () = M1 (M1 U1)
  to (M1 (M1 U1)) = ()

instance Generic (a, b) where
  type Rep (a, b) = D1 ('MetaData "Tuple2" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,)" 'PrefixI 'False) (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b)))
  from (a, b) = M1 (M1 (M1 (K1 a) :*: M1 (K1 b)))
  to (M1 (M1 (M1 (K1 a) :*: M1 (K1 b)))) = (a, b)

instance Generic1 ((,) a) where
  type Rep1 ((,) a) = D1 ('MetaData "Tuple2" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,)" 'PrefixI 'False) (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Par1)))
  from1 (a, b) = M1 (M1 (M1 (K1 a) :*: M1 (Par1 b)))
  to1 (M1 (M1 (M1 (K1 a) :*: M1 (Par1 b)))) = (a, b)

instance Generic (a, b, c) where
  type Rep (a, b, c) = D1 ('MetaData "Tuple3" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,)" 'PrefixI 'False) (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c))))
  from (a, b, c) = M1 (M1 (M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))))
  to (M1 (M1 (M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))))) = (a, b, c)

instance Generic1 ((,,) a b) where
  type Rep1 ((,,) a b) = D1 ('MetaData "Tuple3" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,)" 'PrefixI 'False) (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Par1))))
  from1 (a, b, c) = M1 (M1 (M1 (K1 a) :*: (M1 (K1 b) :*: M1 (Par1 c))))
  to1 (M1 (M1 (M1 (K1 a) :*: (M1 (K1 b) :*: M1 (Par1 c))))) = (a, b, c)

instance Generic (a, b, c, d) where
  type Rep (a, b, c, d) = D1 ('MetaData "Tuple4" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,)" 'PrefixI 'False) ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d))))
  from (a, b, c, d) = M1 (M1 ((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: M1 (K1 d))))
  to (M1 (M1 ((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: M1 (K1 d))))) = (a, b, c, d)

instance Generic1 ((,,,) a b c) where
  type Rep1 ((,,,) a b c) = D1 ('MetaData "Tuple4" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,)" 'PrefixI 'False) ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Par1))))
  from1 (a, b, c, d) = M1 (M1 ((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: M1 (Par1 d))))
  to1 (M1 (M1 ((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: M1 (Par1 d))))) = (a, b, c, d)

instance Generic (a, b, c, d, e) where
  type Rep (a, b, c, d, e) = D1 ('MetaData "Tuple5" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,)" 'PrefixI 'False) ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e)))))
  from (a, b, c, d, e) = M1 (M1 ((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: (M1 (K1 d) :*: M1 (K1 e)))))
  to (M1 (M1 ((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: (M1 (K1 d) :*: M1 (K1 e)))))) = (a, b, c, d, e)

instance Generic1 ((,,,,) a b c d) where
  type Rep1 ((,,,,) a b c d) = D1 ('MetaData "Tuple5" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,)" 'PrefixI 'False) ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Par1)))))
  from1 (a, b, c, d, e) = M1 (M1 ((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: (M1 (K1 d) :*: M1 (Par1 e)))))
  to1 (M1 (M1 ((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: (M1 (K1 d) :*: M1 (Par1 e)))))) = (a, b, c, d, e)

instance Generic (a, b, c, d, e, f) where
  type Rep (a, b, c, d, e, f) = D1 ('MetaData "Tuple6" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,)" 'PrefixI 'False) ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c))) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 f)))))
  from (a, b, c, d, e, f) = M1 (M1 ((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: (M1 (K1 d) :*: (M1 (K1 e) :*: M1 (K1 f)))))
  to (M1 (M1 ((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: (M1 (K1 d) :*: (M1 (K1 e) :*: M1 (K1 f)))))) = (a, b, c, d, e, f)

instance Generic1 ((,,,,,) a b c d e) where
  type Rep1 ((,,,,,) a b c d e) = D1 ('MetaData "Tuple6" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,)" 'PrefixI 'False) ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c))) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Par1)))))
  from1 (a, b, c, d, e, f) = M1 (M1 ((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: (M1 (K1 d) :*: (M1 (K1 e) :*: M1 (Par1 f)))))
  to1 (M1 (M1 ((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: (M1 (K1 d) :*: (M1 (K1 e) :*: M1 (Par1 f)))))) = (a, b, c, d, e, f)

instance Generic (a, b, c, d, e, f, g) where
  type Rep (a, b, c, d, e, f, g) = D1 ('MetaData "Tuple7" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,,)" 'PrefixI 'False) ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 f) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 g)))))
  from (a, b, c, d, e, f, g) = M1 (M1 ((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: ((M1 (K1 d) :*: M1 (K1 e)) :*: (M1 (K1 f) :*: M1 (K1 g)))))
  to (M1 (M1 ((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: ((M1 (K1 d) :*: M1 (K1 e)) :*: (M1 (K1 f) :*: M1 (K1 g)))))) = (a, b, c, d, e, f, g)

instance Generic1 ((,,,,,,) a b c d e f) where
  type Rep1 ((,,,,,,) a b c d e f) = D1 ('MetaData "Tuple7" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,,)" 'PrefixI 'False) ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 f) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Par1)))))
  from1 (a, b, c, d, e, f, g) = M1 (M1 ((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: ((M1 (K1 d) :*: M1 (K1 e)) :*: (M1 (K1 f) :*: M1 (Par1 g)))))
  to1 (M1 (M1 ((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: ((M1 (K1 d) :*: M1 (K1 e)) :*: (M1 (K1 f) :*: M1 (Par1 g)))))) = (a, b, c, d, e, f, g)

instance Generic (a, b, c, d, e, f, g, h) where
  type Rep (a, b, c, d, e, f, g, h) = D1 ('MetaData "Tuple8" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,,,)" 'PrefixI 'False) (((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 f)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 g) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 h)))))
  from (a, b, c, d, e, f, g, h) = M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: M1 (K1 d))) :*: ((M1 (K1 e) :*: M1 (K1 f)) :*: (M1 (K1 g) :*: M1 (K1 h)))))
  to (M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: M1 (K1 d))) :*: ((M1 (K1 e) :*: M1 (K1 f)) :*: (M1 (K1 g) :*: M1 (K1 h)))))) = (a, b, c, d, e, f, g, h)

instance Generic1 ((,,,,,,,) a b c d e f g) where
  type Rep1 ((,,,,,,,) a b c d e f g) = D1 ('MetaData "Tuple8" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,,,)" 'PrefixI 'False) (((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 f)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 g) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Par1)))))
  from1 (a, b, c, d, e, f, g, h) = M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: M1 (K1 d))) :*: ((M1 (K1 e) :*: M1 (K1 f)) :*: (M1 (K1 g) :*: M1 (Par1 h)))))
  to1 (M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: M1 (K1 d))) :*: ((M1 (K1 e) :*: M1 (K1 f)) :*: (M1 (K1 g) :*: M1 (Par1 h)))))) = (a, b, c, d, e, f, g, h)

instance Generic (a, b, c, d, e, f, g, h, i) where
  type Rep (a, b, c, d, e, f, g, h, i) = D1 ('MetaData "Tuple9" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,,,,)" 'PrefixI 'False) (((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 f)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 g) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 h) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 i))))))
  from (a, b, c, d, e, f, g, h, i) = M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: M1 (K1 d))) :*: ((M1 (K1 e) :*: M1 (K1 f)) :*: (M1 (K1 g) :*: (M1 (K1 h) :*: M1 (K1 i))))))
  to (M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: M1 (K1 d))) :*: ((M1 (K1 e) :*: M1 (K1 f)) :*: (M1 (K1 g) :*: (M1 (K1 h) :*: M1 (K1 i))))))) = (a, b, c, d, e, f, g, h, i)

instance Generic1 ((,,,,,,,,) a b c d e f g h) where
  type Rep1 ((,,,,,,,,) a b c d e f g h) = D1 ('MetaData "Tuple9" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,,,,)" 'PrefixI 'False) (((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 f)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 g) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 h) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Par1))))))
  from1 (a, b, c, d, e, f, g, h, i) = M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: M1 (K1 d))) :*: ((M1 (K1 e) :*: M1 (K1 f)) :*: (M1 (K1 g) :*: (M1 (K1 h) :*: M1 (Par1 i))))))
  to1 (M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: M1 (K1 d))) :*: ((M1 (K1 e) :*: M1 (K1 f)) :*: (M1 (K1 g) :*: (M1 (K1 h) :*: M1 (Par1 i))))))) = (a, b, c, d, e, f, g, h, i)

instance Generic (a, b, c, d, e, f, g, h, i, j) where
  type Rep (a, b, c, d, e, f, g, h, i, j) = D1 ('MetaData "Tuple10" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,,,,,)" 'PrefixI 'False) (((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e)))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 f) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 g)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 h) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 i) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 j))))))
  from (a, b, c, d, e, f, g, h, i, j) = M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: (M1 (K1 d) :*: M1 (K1 e)))) :*: ((M1 (K1 f) :*: M1 (K1 g)) :*: (M1 (K1 h) :*: (M1 (K1 i) :*: M1 (K1 j))))))
  to (M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: (M1 (K1 d) :*: M1 (K1 e)))) :*: ((M1 (K1 f) :*: M1 (K1 g)) :*: (M1 (K1 h) :*: (M1 (K1 i) :*: M1 (K1 j))))))) = (a, b, c, d, e, f, g, h, i, j)

instance Generic1 ((,,,,,,,,,) a b c d e f g h i) where
  type Rep1 ((,,,,,,,,,) a b c d e f g h i) = D1 ('MetaData "Tuple10" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,,,,,)" 'PrefixI 'False) (((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e)))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 f) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 g)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 h) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 i) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Par1))))))
  from1 (a, b, c, d, e, f, g, h, i, j) = M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: (M1 (K1 d) :*: M1 (K1 e)))) :*: ((M1 (K1 f) :*: M1 (K1 g)) :*: (M1 (K1 h) :*: (M1 (K1 i) :*: M1 (Par1 j))))))
  to1 (M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: (M1 (K1 d) :*: M1 (K1 e)))) :*: ((M1 (K1 f) :*: M1 (K1 g)) :*: (M1 (K1 h) :*: (M1 (K1 i) :*: M1 (Par1 j))))))) = (a, b, c, d, e, f, g, h, i, j)

instance Generic (a, b, c, d, e, f, g, h, i, j, k) where
  type Rep (a, b, c, d, e, f, g, h, i, j, k) = D1 ('MetaData "Tuple11" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,,,,,,)" 'PrefixI 'False) (((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e)))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 f) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 g) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 h))) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 i) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 j) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 k))))))
  from (a, b, c, d, e, f, g, h, i, j, k) = M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: (M1 (K1 d) :*: M1 (K1 e)))) :*: ((M1 (K1 f) :*: (M1 (K1 g) :*: M1 (K1 h))) :*: (M1 (K1 i) :*: (M1 (K1 j) :*: M1 (K1 k))))))
  to (M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: (M1 (K1 d) :*: M1 (K1 e)))) :*: ((M1 (K1 f) :*: (M1 (K1 g) :*: M1 (K1 h))) :*: (M1 (K1 i) :*: (M1 (K1 j) :*: M1 (K1 k))))))) = (a, b, c, d, e, f, g, h, i, j, k)

instance Generic1 ((,,,,,,,,,,) a b c d e f g h i j) where
  type Rep1 ((,,,,,,,,,,) a b c d e f g h i j) = D1 ('MetaData "Tuple11" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,,,,,,)" 'PrefixI 'False) (((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e)))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 f) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 g) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 h))) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 i) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 j) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Par1))))))
  from1 (a, b, c, d, e, f, g, h, i, j, k) = M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: (M1 (K1 d) :*: M1 (K1 e)))) :*: ((M1 (K1 f) :*: (M1 (K1 g) :*: M1 (K1 h))) :*: (M1 (K1 i) :*: (M1 (K1 j) :*: M1 (Par1 k))))))
  to1 (M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: (M1 (K1 d) :*: M1 (K1 e)))) :*: ((M1 (K1 f) :*: (M1 (K1 g) :*: M1 (K1 h))) :*: (M1 (K1 i) :*: (M1 (K1 j) :*: M1 (Par1 k))))))) = (a, b, c, d, e, f, g, h, i, j, k)

instance Generic (a, b, c, d, e, f, g, h, i, j, k, l) where
  type Rep (a, b, c, d, e, f, g, h, i, j, k, l) = D1 ('MetaData "Tuple12" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,,,,,,,)" 'PrefixI 'False) (((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c))) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 f)))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 g) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 h) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 i))) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 j) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 k) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 l))))))
  from (a, b, c, d, e, f, g, h, i, j, k, l) = M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: (M1 (K1 d) :*: (M1 (K1 e) :*: M1 (K1 f)))) :*: ((M1 (K1 g) :*: (M1 (K1 h) :*: M1 (K1 i))) :*: (M1 (K1 j) :*: (M1 (K1 k) :*: M1 (K1 l))))))
  to (M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: (M1 (K1 d) :*: (M1 (K1 e) :*: M1 (K1 f)))) :*: ((M1 (K1 g) :*: (M1 (K1 h) :*: M1 (K1 i))) :*: (M1 (K1 j) :*: (M1 (K1 k) :*: M1 (K1 l))))))) = (a, b, c, d, e, f, g, h, i, j, k, l)

instance Generic1 ((,,,,,,,,,,,) a b c d e f g h i j k) where
  type Rep1 ((,,,,,,,,,,,) a b c d e f g h i j k) = D1 ('MetaData "Tuple12" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,,,,,,,)" 'PrefixI 'False) (((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c))) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 f)))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 g) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 h) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 i))) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 j) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 k) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Par1))))))
  from1 (a, b, c, d, e, f, g, h, i, j, k, l) = M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: (M1 (K1 d) :*: (M1 (K1 e) :*: M1 (K1 f)))) :*: ((M1 (K1 g) :*: (M1 (K1 h) :*: M1 (K1 i))) :*: (M1 (K1 j) :*: (M1 (K1 k) :*: M1 (Par1 l))))))
  to1 (M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: (M1 (K1 d) :*: (M1 (K1 e) :*: M1 (K1 f)))) :*: ((M1 (K1 g) :*: (M1 (K1 h) :*: M1 (K1 i))) :*: (M1 (K1 j) :*: (M1 (K1 k) :*: M1 (Par1 l))))))) = (a, b, c, d, e, f, g, h, i, j, k, l)

instance Generic (a, b, c, d, e, f, g, h, i, j, k, l, m) where
  type Rep (a, b, c, d, e, f, g, h, i, j, k, l, m) = D1 ('MetaData "Tuple13" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,,,,,,,,)" 'PrefixI 'False) (((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c))) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 f)))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 g) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 h) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 i))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 j) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 k)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 l) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 m))))))
  from (a, b, c, d, e, f, g, h, i, j, k, l, m) = M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: (M1 (K1 d) :*: (M1 (K1 e) :*: M1 (K1 f)))) :*: ((M1 (K1 g) :*: (M1 (K1 h) :*: M1 (K1 i))) :*: ((M1 (K1 j) :*: M1 (K1 k)) :*: (M1 (K1 l) :*: M1 (K1 m))))))
  to (M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: (M1 (K1 d) :*: (M1 (K1 e) :*: M1 (K1 f)))) :*: ((M1 (K1 g) :*: (M1 (K1 h) :*: M1 (K1 i))) :*: ((M1 (K1 j) :*: M1 (K1 k)) :*: (M1 (K1 l) :*: M1 (K1 m))))))) = (a, b, c, d, e, f, g, h, i, j, k, l, m)

instance Generic1 ((,,,,,,,,,,,,) a b c d e f g h i j k l) where
  type Rep1 ((,,,,,,,,,,,,) a b c d e f g h i j k l) = D1 ('MetaData "Tuple13" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,,,,,,,,)" 'PrefixI 'False) (((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c))) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 f)))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 g) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 h) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 i))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 j) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 k)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 l) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Par1))))))
  from1 (a, b, c, d, e, f, g, h, i, j, k, l, m) = M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: (M1 (K1 d) :*: (M1 (K1 e) :*: M1 (K1 f)))) :*: ((M1 (K1 g) :*: (M1 (K1 h) :*: M1 (K1 i))) :*: ((M1 (K1 j) :*: M1 (K1 k)) :*: (M1 (K1 l) :*: M1 (Par1 m))))))
  to1 (M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: (M1 (K1 d) :*: (M1 (K1 e) :*: M1 (K1 f)))) :*: ((M1 (K1 g) :*: (M1 (K1 h) :*: M1 (K1 i))) :*: ((M1 (K1 j) :*: M1 (K1 k)) :*: (M1 (K1 l) :*: M1 (Par1 m))))))) = (a, b, c, d, e, f, g, h, i, j, k, l, m)

instance Generic (a, b, c, d, e, f, g, h, i, j, k, l, m, n) where
  type Rep (a, b, c, d, e, f, g, h, i, j, k, l, m, n) = D1 ('MetaData "Tuple14" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,,,,,,,,,)" 'PrefixI 'False) (((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 f) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 g)))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 h) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 i) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 j))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 k) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 l)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 m) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 n))))))
  from (a, b, c, d, e, f, g, h, i, j, k, l, m, n) = M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: ((M1 (K1 d) :*: M1 (K1 e)) :*: (M1 (K1 f) :*: M1 (K1 g)))) :*: ((M1 (K1 h) :*: (M1 (K1 i) :*: M1 (K1 j))) :*: ((M1 (K1 k) :*: M1 (K1 l)) :*: (M1 (K1 m) :*: M1 (K1 n))))))
  to (M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: ((M1 (K1 d) :*: M1 (K1 e)) :*: (M1 (K1 f) :*: M1 (K1 g)))) :*: ((M1 (K1 h) :*: (M1 (K1 i) :*: M1 (K1 j))) :*: ((M1 (K1 k) :*: M1 (K1 l)) :*: (M1 (K1 m) :*: M1 (K1 n))))))) = (a, b, c, d, e, f, g, h, i, j, k, l, m, n)

instance Generic1 ((,,,,,,,,,,,,,) a b c d e f g h i j k l m) where
  type Rep1 ((,,,,,,,,,,,,,) a b c d e f g h i j k l m) = D1 ('MetaData "Tuple14" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,,,,,,,,,)" 'PrefixI 'False) (((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 f) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 g)))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 h) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 i) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 j))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 k) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 l)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 m) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Par1))))))
  from1 (a, b, c, d, e, f, g, h, i, j, k, l, m, n) = M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: ((M1 (K1 d) :*: M1 (K1 e)) :*: (M1 (K1 f) :*: M1 (K1 g)))) :*: ((M1 (K1 h) :*: (M1 (K1 i) :*: M1 (K1 j))) :*: ((M1 (K1 k) :*: M1 (K1 l)) :*: (M1 (K1 m) :*: M1 (Par1 n))))))
  to1 (M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: ((M1 (K1 d) :*: M1 (K1 e)) :*: (M1 (K1 f) :*: M1 (K1 g)))) :*: ((M1 (K1 h) :*: (M1 (K1 i) :*: M1 (K1 j))) :*: ((M1 (K1 k) :*: M1 (K1 l)) :*: (M1 (K1 m) :*: M1 (Par1 n))))))) = (a, b, c, d, e, f, g, h, i, j, k, l, m, n)

instance Generic (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) where
  type Rep (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) = D1 ('MetaData "Tuple15" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,,,,,,,,,,)" 'PrefixI 'False) (((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 f) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 g)))) :*: (((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 h) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 i)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 j) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 k))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 l) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 m)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 n) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 o))))))
  from (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) = M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: ((M1 (K1 d) :*: M1 (K1 e)) :*: (M1 (K1 f) :*: M1 (K1 g)))) :*: (((M1 (K1 h) :*: M1 (K1 i)) :*: (M1 (K1 j) :*: M1 (K1 k))) :*: ((M1 (K1 l) :*: M1 (K1 m)) :*: (M1 (K1 n) :*: M1 (K1 o))))))
  to (M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: ((M1 (K1 d) :*: M1 (K1 e)) :*: (M1 (K1 f) :*: M1 (K1 g)))) :*: (((M1 (K1 h) :*: M1 (K1 i)) :*: (M1 (K1 j) :*: M1 (K1 k))) :*: ((M1 (K1 l) :*: M1 (K1 m)) :*: (M1 (K1 n) :*: M1 (K1 o))))))) = (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o)

instance Generic1 ((,,,,,,,,,,,,,,) a b c d e f g h i j k l m n) where
  type Rep1 ((,,,,,,,,,,,,,,) a b c d e f g h i j k l m n) = D1 ('MetaData "Tuple15" "GHC.Tuple" "ghc-prim" 'False) (C1 ('MetaCons "(,,,,,,,,,,,,,,)" 'PrefixI 'False) (((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 a) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 b) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 c))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 d) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 e)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 f) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 g)))) :*: (((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 h) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 i)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 j) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 k))) :*: ((S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 l) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 m)) :*: (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Rec0 n) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy) (Par1))))))
  from1 (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) = M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: ((M1 (K1 d) :*: M1 (K1 e)) :*: (M1 (K1 f) :*: M1 (K1 g)))) :*: (((M1 (K1 h) :*: M1 (K1 i)) :*: (M1 (K1 j) :*: M1 (K1 k))) :*: ((M1 (K1 l) :*: M1 (K1 m)) :*: (M1 (K1 n) :*: M1 (Par1 o))))))
  to1 (M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: ((M1 (K1 d) :*: M1 (K1 e)) :*: (M1 (K1 f) :*: M1 (K1 g)))) :*: (((M1 (K1 h) :*: M1 (K1 i)) :*: (M1 (K1 j) :*: M1 (K1 k))) :*: ((M1 (K1 l) :*: M1 (K1 m)) :*: (M1 (K1 n) :*: M1 (Par1 o))))))) = (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o)
