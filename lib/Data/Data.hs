{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeOperators #-}

-- | Generic programming over the immediate children of a value, whatever
-- their types. The compiler derives `Data`.
module Data.Data
  ( module Data.Typeable,
    Data (..),
    DataType,
    mkDataType,
    mkIntType,
    mkFloatType,
    mkCharType,
    mkNoRepType,
    dataTypeName,
    DataRep (..),
    dataTypeRep,
    repConstr,
    isAlgType,
    dataTypeConstrs,
    indexConstr,
    maxConstrIndex,
    isNorepType,
    Constr,
    ConIndex,
    Fixity (..),
    mkConstr,
    mkConstrTag,
    mkIntegralConstr,
    mkRealConstr,
    mkCharConstr,
    constrType,
    ConstrRep (..),
    constrRep,
    constrFields,
    constrFixity,
    constrIndex,
    showConstr,
    readConstr,
    tyconUQname,
    tyconModule,
    fromConstr,
    fromConstrB,
    fromConstrM,
  )
where

import Control.Monad
import Data.Complex (Complex (..))
import Data.Fixed (Fixed (..))
import Data.Functor.Compose (Compose (..))
import Data.Functor.Const (Const (..))
import Data.Functor.Identity (Identity (..))
import qualified Data.Functor.Product as F
import qualified Data.Functor.Sum as F
import Data.Int
import Data.List (findIndex)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Monoid
import Data.Ord (Down (..))
import Data.Ratio
import qualified Data.Semigroup as S
import Data.Typeable
import Data.Version (Version (..))
import Data.Void (Void)
import Data.Word
import Foreign.ForeignPtr (ForeignPtr)
import Foreign.Ptr (Ptr)
import Numeric.Natural (Natural)
import Shsc.Annotation (SpecConstrAnnotation (..))

-- | Types whose values can be taken apart and built again child by child.
-- A definition needs at least `gunfold`, `toConstr` and `dataTypeOf`, and
-- `gfoldl` when there are children.
class (Typeable a) => Data a where
  -- | Folds over the constructor applied to its children, from the left.
  gfoldl :: (forall d b. (Data d) => c (d -> b) -> d -> c b) -> (forall g. g -> c g) -> a -> c a
  gfoldl _ z = z

  -- | Builds a value with the given constructor.
  gunfold :: (forall b r. (Data b) => c (b -> r) -> c r) -> (forall r. r -> c r) -> Constr -> c a

  -- | The constructor of a value.
  toConstr :: a -> Constr

  -- | The type of a value, which is not looked at.
  dataTypeOf :: a -> DataType

  -- | For types of the form `t d`.
  dataCast1 :: (Typeable t) => (forall d. (Data d) => c (t d)) -> Maybe (c a)
  dataCast1 _ = Nothing

  -- | For types of the form `t d e`.
  dataCast2 :: (Typeable t) => (forall d e. (Data d, Data e) => c (t d e)) -> Maybe (c a)
  dataCast2 _ = Nothing

  -- | Changes every child.
  gmapT :: (forall b. (Data b) => b -> b) -> a -> a
  gmapT f x = runIdentity (gfoldl (\(Identity c) y -> Identity (c (f y))) Identity x)

  -- | Results for the children, combined from the left.
  gmapQl :: forall r r'. (r -> r' -> r) -> r -> (forall d. (Data d) => d -> r') -> a -> r
  gmapQl o r f x = getConst (gfoldl (\c y -> Const (getConst c `o` f y)) (\_ -> Const r) x)

  -- | Results for the children, combined from the right.
  gmapQr :: forall r r'. (r' -> r -> r) -> r -> (forall d. (Data d) => d -> r') -> a -> r
  gmapQr o r0 f x0 = unQr (gfoldl (\(Qr c) x -> Qr (\r -> c (f x `o` r))) (\_ -> Qr id) x0) r0

  -- | Results for the children as a list.
  gmapQ :: (forall d. (Data d) => d -> u) -> a -> [u]
  gmapQ f = gmapQr (:) [] f

  -- | The result for one child, counted from 0.
  gmapQi :: forall u. Int -> (forall d. (Data d) => d -> u) -> a -> u
  gmapQi i f x = case gfoldl (\(Qi n q) a -> Qi (n + 1) (if i == n then Just (f a) else q)) (\_ -> Qi 0 Nothing) x of
    Qi _ (Just q) -> q
    _ -> errorWithoutStackTrace "Data.Data.gmapQi: no such child"

  -- | Changes every child in a monad.
  gmapM :: forall m. (Monad m) => (forall d. (Data d) => d -> m d) -> a -> m a
  gmapM f = gfoldl (\c x -> c >>= \c' -> f x >>= \x' -> return (c' x')) return

  -- | Changes every child for which that works, and at least one.
  gmapMp :: forall m. (MonadPlus m) => (forall d. (Data d) => d -> m d) -> a -> m a
  gmapMp f x = unMp (gfoldl k (\g -> Mp (return (g, False))) x) >>= \(x', b) -> if b then return x' else mzero
    where
      k :: (Data d) => Mp m (d -> b) -> d -> Mp m b
      k (Mp c) y = Mp (c >>= \(h, b) -> (f y >>= \y' -> return (h y', True)) `mplus` return (h y, b))

  -- | Changes the first child for which that works.
  gmapMo :: forall m. (MonadPlus m) => (forall d. (Data d) => d -> m d) -> a -> m a
  gmapMo f x = unMp (gfoldl k (\g -> Mp (return (g, False))) x) >>= \(x', b) -> if b then return x' else mzero
    where
      k :: (Data d) => Mp m (d -> b) -> d -> Mp m b
      k (Mp c) y = Mp (c >>= \(h, b) -> if b then return (h y, b) else (f y >>= \y' -> return (h y', True)) `mplus` return (h y, b))

newtype Qr r a = Qr {unQr :: r -> r}

data Qi q a = Qi Int (Maybe q)

newtype Mp m x = Mp {unMp :: m (x, Bool)}

-- | A value with undefined children.
fromConstr :: (Data a) => Constr -> a
fromConstr = fromConstrB (errorWithoutStackTrace "Data.Data.fromConstr")

-- | A value with the given children.
fromConstrB :: (Data a) => (forall d. (Data d) => d) -> Constr -> a
fromConstrB f c = runIdentity (gunfold (\(Identity g) -> Identity (g f)) Identity c)

-- | A value with children from a monad.
fromConstrM :: forall m a. (Monad m, Data a) => (forall d. (Data d) => m d) -> Constr -> m a
fromConstrM f = gunfold (\c -> c >>= \g -> f >>= \x -> return (g x)) return

-- | What `Data` knows about a type: its name and constructors.
data DataType = DataType {tycon :: String, datarep :: DataRep} deriving (Show)

-- | A constructor. Two are equal when their positions or literals are.
data Constr = Constr {conrep :: ConstrRep, constring :: String, confields :: [String], confixity :: Fixity, datatype :: DataType}

instance Show Constr where show = constring

instance Eq Constr where c == c' = constrRep c == constrRep c'

-- | The constructors of a type, or which kind of literals it has.
data DataRep = AlgRep [Constr] | IntRep | FloatRep | CharRep | NoRep deriving (Eq, Show)

-- | A constructor by position, or a literal.
data ConstrRep = AlgConstr ConIndex | IntConstr Integer | FloatConstr Rational | CharConstr Char deriving (Eq, Show)

-- | Position of a constructor, from 1.
type ConIndex = Int

-- | How a constructor was declared.
data Fixity = Prefix | Infix deriving (Eq, Show)

-- | The name of a type with its module.
dataTypeName :: DataType -> String
dataTypeName = tycon

-- | The representation of a type.
dataTypeRep :: DataType -> DataRep
dataTypeRep = datarep

-- | The type of a constructor.
constrType :: Constr -> DataType
constrType = datatype

-- | The representation of a constructor.
constrRep :: Constr -> ConstrRep
constrRep = conrep

-- | The constructor of a type that has the given representation.
repConstr :: DataType -> ConstrRep -> Constr
repConstr dt cr = case (dataTypeRep dt, cr) of
  (AlgRep cs, AlgConstr i) -> cs !! (i - 1)
  (IntRep, IntConstr i) -> mkIntegralConstr dt i
  (FloatRep, FloatConstr f) -> mkRealConstr dt f
  (CharRep, CharConstr c) -> mkCharConstr dt c
  _ -> errorWithoutStackTrace "Data.Data.repConstr: The given ConstrRep does not fit to the given DataType."

-- | A type with constructors.
mkDataType :: String -> [Constr] -> DataType
mkDataType str cs = DataType {tycon = str, datarep = AlgRep cs}

-- | A constructor of a type; its position is looked up by name.
mkConstr :: DataType -> String -> [String] -> Fixity -> Constr
mkConstr dt str fields fix = Constr {conrep = AlgConstr idx, constring = str, confields = fields, confixity = fix, datatype = dt}
  where
    idx = case findIndex (\c -> showConstr c == str) (dataTypeConstrs dt) of
      Just i -> i + 1
      Nothing -> errorWithoutStackTrace ("Data.Data.mkConstr: couldn't find constructor " ++ str)

-- | A constructor of a type at the given position.
mkConstrTag :: DataType -> String -> Int -> [String] -> Fixity -> Constr
mkConstrTag dt str idx fields fix = Constr {conrep = AlgConstr idx, constring = str, confields = fields, confixity = fix, datatype = dt}

-- | The constructors of a type.
dataTypeConstrs :: DataType -> [Constr]
dataTypeConstrs dt = case datarep dt of
  AlgRep cons -> cons
  _ -> errorWithoutStackTrace ("Data.Data.dataTypeConstrs is not supported for " ++ dataTypeName dt ++ ", as it is not an algebraic data type.")

-- | The names of a constructor's fields.
constrFields :: Constr -> [String]
constrFields = confields

-- | Whether a constructor was declared infix.
constrFixity :: Constr -> Fixity
constrFixity = confixity

-- | The constructor as text; operators have parentheses.
showConstr :: Constr -> String
showConstr = constring

-- | Finds a constructor, or reads a literal.
readConstr :: DataType -> String -> Maybe Constr
readConstr dt str = case dataTypeRep dt of
  AlgRep cons -> case filter ((== str) . showConstr) cons of
    [] -> Nothing
    c : _ -> Just c
  IntRep -> mkReadCon (\i -> mkPrimCon dt str (IntConstr i))
  FloatRep -> mkReadCon (\f -> mkPrimCon dt str (FloatConstr (toRational (f :: Double))))
  CharRep -> mkReadCon (\c -> mkPrimCon dt str (CharConstr c))
  NoRep -> Nothing
  where
    mkReadCon :: (Read t) => (t -> Constr) -> Maybe Constr
    mkReadCon f = case reads str of
      [(t, "")] -> Just (f t)
      _ -> Nothing

-- | Whether a type has constructors.
isAlgType :: DataType -> Bool
isAlgType dt = case datarep dt of
  AlgRep _ -> True
  _ -> False

-- | The constructor at a position, from 1.
indexConstr :: DataType -> ConIndex -> Constr
indexConstr dt idx = case datarep dt of
  AlgRep cs -> cs !! (idx - 1)
  _ -> errorWithoutStackTrace ("Data.Data.indexConstr is not supported for " ++ dataTypeName dt ++ ", as it is not an algebraic data type.")

-- | The position of a constructor, from 1.
constrIndex :: Constr -> ConIndex
constrIndex con = case constrRep con of
  AlgConstr idx -> idx
  _ -> errorWithoutStackTrace ("Data.Data.constrIndex is not supported for " ++ dataTypeName (constrType con) ++ ", as it is not an algebraic data type.")

-- | How many constructors a type has.
maxConstrIndex :: DataType -> ConIndex
maxConstrIndex dt = case dataTypeRep dt of
  AlgRep cs -> length cs
  _ -> errorWithoutStackTrace ("Data.Data.maxConstrIndex is not supported for " ++ dataTypeName dt ++ ", as it is not an algebraic data type.")

-- | Types whose values are integers, fractions or characters.
mkIntType, mkFloatType, mkCharType :: String -> DataType
mkIntType = mkPrimType IntRep
mkFloatType = mkPrimType FloatRep
mkCharType = mkPrimType CharRep

mkPrimType :: DataRep -> String -> DataType
mkPrimType dr str = DataType {tycon = str, datarep = dr}

mkPrimCon :: DataType -> String -> ConstrRep -> Constr
mkPrimCon dt str cr =
  Constr
    { datatype = dt,
      conrep = cr,
      constring = str,
      confields = errorWithoutStackTrace "Data.Data.constrFields",
      confixity = errorWithoutStackTrace "Data.Data.constrFixity"
    }

-- | An integer as a constructor.
mkIntegralConstr :: (Integral a, Show a) => DataType -> a -> Constr
mkIntegralConstr dt i = case datarep dt of
  IntRep -> mkPrimCon dt (show i) (IntConstr (toInteger i))
  _ -> errorWithoutStackTrace ("Data.Data.mkIntegralConstr is not supported for " ++ dataTypeName dt ++ ", as it is not an Integral data type.")

-- | A fraction as a constructor.
mkRealConstr :: (Real a, Show a) => DataType -> a -> Constr
mkRealConstr dt f = case datarep dt of
  FloatRep -> mkPrimCon dt (show f) (FloatConstr (toRational f))
  _ -> errorWithoutStackTrace ("Data.Data.mkRealConstr is not supported for " ++ dataTypeName dt ++ ", as it is not a Real data type.")

-- | A character as a constructor.
mkCharConstr :: DataType -> Char -> Constr
mkCharConstr dt c = case datarep dt of
  CharRep -> mkPrimCon dt (show c) (CharConstr c)
  _ -> errorWithoutStackTrace ("Data.Data.mkCharConstr is not supported for " ++ dataTypeName dt ++ ", as it is not an Char data type.")

-- | A type that does not show how it is made.
mkNoRepType :: String -> DataType
mkNoRepType str = DataType {tycon = str, datarep = NoRep}

-- | Whether a type hides its representation.
isNorepType :: DataType -> Bool
isNorepType dt = case datarep dt of
  NoRep -> True
  _ -> False

-- | A name without its module.
tyconUQname :: String -> String
tyconUQname x = case dropWhile (/= '.') x of
  [] -> x
  _ : x' -> tyconUQname x'

-- | The module of a qualified name.
tyconModule :: String -> String
tyconModule x = case break (== '.') x of
  (_, "") -> ""
  (a, _ : b) -> case tyconModule b of
    "" -> a
    m -> a ++ '.' : m

noUnfold :: String -> a
noUnfold t = errorWithoutStackTrace ("Data.Data.gunfold: no constructors of " ++ t)

instance Data Char where
  toConstr x = mkCharConstr charType x
  gunfold _ z c = case constrRep c of
    CharConstr x -> z x
    _ -> errorWithoutStackTrace ("Data.Data.gunfold: Constructor " ++ show c ++ " is not of type Char.")
  dataTypeOf _ = charType

charType :: DataType
charType = mkCharType "Prelude.Char"

realUnfold :: (Fractional a) => String -> (a -> c a) -> Constr -> c a
realUnfold t z c = case constrRep c of
  FloatConstr x -> z (realToFrac x)
  _ -> errorWithoutStackTrace ("Data.Data.gunfold: Constructor " ++ show c ++ " is not of type " ++ t ++ ".")

intUnfold :: (Num a) => String -> (a -> c a) -> Constr -> c a
intUnfold t z c = case constrRep c of
  IntConstr x -> z (fromIntegral x)
  _ -> errorWithoutStackTrace ("Data.Data.gunfold: Constructor " ++ show c ++ " is not of type " ++ t ++ ".")

instance Data Double where
  toConstr x = mkRealConstr (mkFloatType "Prelude.Double") x
  gunfold _ z c = realUnfold "Double" z c
  dataTypeOf _ = mkFloatType "Prelude.Double"

instance Data Float where
  toConstr x = mkRealConstr (mkFloatType "Prelude.Float") x
  gunfold _ z c = realUnfold "Float" z c
  dataTypeOf _ = mkFloatType "Prelude.Float"

instance Data Int where
  toConstr x = mkIntegralConstr (mkIntType "Prelude.Int") x
  gunfold _ z c = intUnfold "Int" z c
  dataTypeOf _ = mkIntType "Prelude.Int"

instance Data Integer where
  toConstr x = mkIntegralConstr (mkIntType "Prelude.Integer") x
  gunfold _ z c = intUnfold "Integer" z c
  dataTypeOf _ = mkIntType "Prelude.Integer"

instance Data Natural where
  toConstr x = mkIntegralConstr (mkIntType "Numeric.Natural.Natural") x
  gunfold _ z c = intUnfold "Natural" z c
  dataTypeOf _ = mkIntType "Numeric.Natural.Natural"

instance Data Word where
  toConstr x = mkIntegralConstr (mkIntType "Data.Word.Word") x
  gunfold _ z c = intUnfold "Word" z c
  dataTypeOf _ = mkIntType "Data.Word.Word"

instance Data Int8 where
  toConstr x = mkIntegralConstr (mkIntType "Data.Int.Int8") x
  gunfold _ z c = intUnfold "Int8" z c
  dataTypeOf _ = mkIntType "Data.Int.Int8"

instance Data Int16 where
  toConstr x = mkIntegralConstr (mkIntType "Data.Int.Int16") x
  gunfold _ z c = intUnfold "Int16" z c
  dataTypeOf _ = mkIntType "Data.Int.Int16"

instance Data Int32 where
  toConstr x = mkIntegralConstr (mkIntType "Data.Int.Int32") x
  gunfold _ z c = intUnfold "Int32" z c
  dataTypeOf _ = mkIntType "Data.Int.Int32"

instance Data Int64 where
  toConstr x = mkIntegralConstr (mkIntType "Data.Int.Int64") x
  gunfold _ z c = intUnfold "Int64" z c
  dataTypeOf _ = mkIntType "Data.Int.Int64"

instance Data Word8 where
  toConstr x = mkIntegralConstr (mkIntType "Data.Word.Word8") x
  gunfold _ z c = intUnfold "Word8" z c
  dataTypeOf _ = mkIntType "Data.Word.Word8"

instance Data Word16 where
  toConstr x = mkIntegralConstr (mkIntType "Data.Word.Word16") x
  gunfold _ z c = intUnfold "Word16" z c
  dataTypeOf _ = mkIntType "Data.Word.Word16"

instance Data Word32 where
  toConstr x = mkIntegralConstr (mkIntType "Data.Word.Word32") x
  gunfold _ z c = intUnfold "Word32" z c
  dataTypeOf _ = mkIntType "Data.Word.Word32"

instance Data Word64 where
  toConstr x = mkIntegralConstr (mkIntType "Data.Word.Word64") x
  gunfold _ z c = intUnfold "Word64" z c
  dataTypeOf _ = mkIntType "Data.Word.Word64"

instance (Data a, Integral a) => Data (Ratio a) where
  gfoldl k z x = k (k (z (%)) (numerator x)) (denominator x)
  toConstr _ = ratioConstr
  gunfold k z c | constrIndex c == 1 = k (k (z (%)))
  gunfold _ _ _ = noUnfold "Ratio"
  dataTypeOf _ = ratioType

ratioConstr :: Constr
ratioConstr = mkConstrTag ratioType ":%" 1 [] Infix

ratioType :: DataType
ratioType = mkDataType "GHC.Real.Ratio" [ratioConstr]

instance (Data a) => Data [a] where
  gfoldl _ z [] = z []
  gfoldl f z (x : xs) = z (:) `f` x `f` xs
  toConstr [] = nilConstr
  toConstr (_ : _) = consConstr
  gunfold k z c = case constrIndex c of
    1 -> z []
    2 -> k (k (z (:)))
    _ -> noUnfold "List"
  dataTypeOf _ = listType
  dataCast1 f = gcast1 f

nilConstr, consConstr :: Constr
nilConstr = mkConstrTag listType "[]" 1 [] Prefix
consConstr = mkConstrTag listType "(:)" 2 [] Infix

listType :: DataType
listType = mkDataType "Prelude.[]" [nilConstr, consConstr]

instance (Data a, Typeable a) => Data (Ptr a) where
  toConstr _ = errorWithoutStackTrace "Data.Data.toConstr(Ptr)"
  gunfold _ _ = noUnfold "Ptr"
  dataTypeOf _ = mkNoRepType "GHC.Ptr.Ptr"
  dataCast1 x = gcast1 x

instance (Data a, Typeable a) => Data (ForeignPtr a) where
  toConstr _ = errorWithoutStackTrace "Data.Data.toConstr(ForeignPtr)"
  gunfold _ _ = noUnfold "ForeignPtr"
  dataTypeOf _ = mkNoRepType "GHC.ForeignPtr.ForeignPtr"
  dataCast1 x = gcast1 x

instance Data () where
  gfoldl _ z () = z ()
  toConstr _ = unitConstr
  gunfold _ z c | constrIndex c == 1 = z ()
  gunfold _ _ _ = noUnfold "Unit"
  dataTypeOf _ = unitType

unitConstr :: Constr
unitConstr = mkConstrTag unitType "()" 1 [] Prefix

unitType :: DataType
unitType = mkDataType "GHC.Tuple.Unit" [unitConstr]

instance (Data a, Data b) => Data (a, b) where
  gfoldl k z (a, b) = k (k (z (,)) a) b
  toConstr _ = tuple2Constr
  gunfold k z c | constrIndex c == 1 = k (k (z (,)))
  gunfold _ _ _ = noUnfold "Tuple2"
  dataTypeOf _ = tuple2Type
  dataCast2 f = gcast2 f

tuple2Constr :: Constr
tuple2Constr = mkConstrTag tuple2Type "(,)" 1 [] Prefix

tuple2Type :: DataType
tuple2Type = mkDataType "GHC.Tuple.Tuple2" [tuple2Constr]

instance (Data a, Data b, Data c) => Data (a, b, c) where
  gfoldl k z (a, b, c) = k (k (k (z (,,)) a) b) c
  toConstr _ = tuple3Constr
  gunfold k z c | constrIndex c == 1 = k (k (k (z (,,))))
  gunfold _ _ _ = noUnfold "Tuple3"
  dataTypeOf _ = tuple3Type

tuple3Constr :: Constr
tuple3Constr = mkConstrTag tuple3Type "(,,)" 1 [] Prefix

tuple3Type :: DataType
tuple3Type = mkDataType "GHC.Tuple.Tuple3" [tuple3Constr]

instance (Data a, Data b, Data c, Data d) => Data (a, b, c, d) where
  gfoldl k z (a, b, c, d) = k (k (k (k (z (,,,)) a) b) c) d
  toConstr _ = tuple4Constr
  gunfold k z c | constrIndex c == 1 = k (k (k (k (z (,,,)))))
  gunfold _ _ _ = noUnfold "Tuple4"
  dataTypeOf _ = tuple4Type

tuple4Constr :: Constr
tuple4Constr = mkConstrTag tuple4Type "(,,,)" 1 [] Prefix

tuple4Type :: DataType
tuple4Type = mkDataType "GHC.Tuple.Tuple4" [tuple4Constr]

instance (Data a, Data b, Data c, Data d, Data e) => Data (a, b, c, d, e) where
  gfoldl k z (a, b, c, d, e) = k (k (k (k (k (z (,,,,)) a) b) c) d) e
  toConstr _ = tuple5Constr
  gunfold k z c | constrIndex c == 1 = k (k (k (k (k (z (,,,,))))))
  gunfold _ _ _ = noUnfold "Tuple5"
  dataTypeOf _ = tuple5Type

tuple5Constr :: Constr
tuple5Constr = mkConstrTag tuple5Type "(,,,,)" 1 [] Prefix

tuple5Type :: DataType
tuple5Type = mkDataType "GHC.Tuple.Tuple5" [tuple5Constr]

instance (Data a, Data b, Data c, Data d, Data e, Data f) => Data (a, b, c, d, e, f) where
  gfoldl k z (a, b, c, d, e, f) = k (k (k (k (k (k (z (,,,,,)) a) b) c) d) e) f
  toConstr _ = tuple6Constr
  gunfold k z c | constrIndex c == 1 = k (k (k (k (k (k (z (,,,,,)))))))
  gunfold _ _ _ = noUnfold "Tuple6"
  dataTypeOf _ = tuple6Type

tuple6Constr :: Constr
tuple6Constr = mkConstrTag tuple6Type "(,,,,,)" 1 [] Prefix

tuple6Type :: DataType
tuple6Type = mkDataType "GHC.Tuple.Tuple6" [tuple6Constr]

instance (Data a, Data b, Data c, Data d, Data e, Data f, Data g) => Data (a, b, c, d, e, f, g) where
  gfoldl k z (a, b, c, d, e, f, g) = k (k (k (k (k (k (k (z (,,,,,,)) a) b) c) d) e) f) g
  toConstr _ = tuple7Constr
  gunfold k z c | constrIndex c == 1 = k (k (k (k (k (k (k (z (,,,,,,))))))))
  gunfold _ _ _ = noUnfold "Tuple7"
  dataTypeOf _ = tuple7Type

tuple7Constr :: Constr
tuple7Constr = mkConstrTag tuple7Type "(,,,,,,)" 1 [] Prefix

tuple7Type :: DataType
tuple7Type = mkDataType "GHC.Tuple.Tuple7" [tuple7Constr]

deriving instance Data Bool

deriving instance Data Ordering

deriving instance Data Void

deriving instance Data Version

deriving instance Data SpecConstrAnnotation

deriving instance Data All

deriving instance Data Any

deriving instance (Data a) => Data (Maybe a)

deriving instance (Data a) => Data (NonEmpty a)

deriving instance (Data a) => Data (Complex a)

deriving instance (Data a) => Data (Down a)

deriving instance (Data a) => Data (Identity a)

instance (Typeable a) => Data (Fixed a) where
  gfoldl k z (MkFixed a) = k (z MkFixed) a
  gunfold k z _ = k (z MkFixed)
  dataTypeOf _ = tyFixed
  toConstr _ = conMkFixed

tyFixed :: DataType
tyFixed = mkDataType "Fixed" [conMkFixed]

conMkFixed :: Constr
conMkFixed = mkConstr tyFixed "MkFixed" [] Prefix

deriving instance (Data a) => Data (Dual a)

deriving instance (Data a) => Data (First a)

deriving instance (Data a) => Data (Last a)

deriving instance (Data a) => Data (Product a)

deriving instance (Data a) => Data (Sum a)

deriving instance (Data a) => Data (S.First a)

deriving instance (Data a) => Data (S.Last a)

deriving instance (Data a) => Data (S.Max a)

deriving instance (Data a) => Data (S.Min a)

deriving instance (Data a) => Data (S.WrappedMonoid a)

deriving instance (Data a) => Data (Proxy a)

deriving instance (Data a, Data b) => Data (Either a b)

deriving instance (Data a, Data b) => Data (S.Arg a b)

deriving instance (Data a, Data b) => Data (Const a b)

deriving instance (Data (f a), Data a, Typeable f) => Data (Alt f a)

deriving instance (Data (f a), Data a, Typeable f) => Data (Ap f a)

deriving instance (Typeable a, Typeable f, Typeable g, Data (f a), Data (g a)) => Data (F.Product f g a)

deriving instance (Typeable a, Typeable f, Typeable g, Data (f a), Data (g a)) => Data (F.Sum f g a)

deriving instance (Typeable a, Typeable f, Typeable g, Data (f (g a))) => Data (Compose f g a)

deriving instance (a ~ b, Data a) => Data (a :~: b)
