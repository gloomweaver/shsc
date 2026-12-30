{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | The types that GHC knows. Those that say how a value is represented are
-- names only: kinds are not checked.
module GHC.Types
  ( Bool (..),
    Char (..),
    Int (..),
    Word (..),
    Float (..),
    Double (..),
    Ordering (..),
    IO (..),
    List,
    isTrue#,
    SPEC (..),
    Symbol,
    Any,
    type (~),
    type (~~),
    Coercible,
    Type,
    UnliftedType,
    LiftedRep,
    UnliftedRep,
    Constraint,
    RuntimeRep (..),
    Levity (..),
    VecCount (..),
    VecElem (..),
    ZeroBitRep,
    ZeroBitType,
    Void#,
    Multiplicity (..),
    MultMul,
    Total,
    DictBox (..),
    WordBox (..),
    IntBox (..),
    FloatBox (..),
    DoubleBox (..),
    Module (..),
    TrName (..),
    KindBndr,
    TypeLitSort (..),
    TyCon (TyCon),
    KindRep (.., KindRepTypeLit),
    TYPE,
    CONSTRAINT,
  )
where

import Data.Kind (Constraint, Type)
import GHC.Prim
import Shsc.Base (SomeTypeRep (MkRep), mkRep, unpackCString#)
import Shsc.Std
import Shsc.TyCon

type List = []

data SPEC = SPEC | SPEC2

data RuntimeRep
  = VecRep VecCount VecElem
  | TupleRep [RuntimeRep]
  | SumRep [RuntimeRep]
  | BoxedRep Levity
  | IntRep
  | Int8Rep
  | Int16Rep
  | Int32Rep
  | Int64Rep
  | WordRep
  | Word8Rep
  | Word16Rep
  | Word32Rep
  | Word64Rep
  | AddrRep
  | FloatRep
  | DoubleRep

data Levity = Lifted | Unlifted deriving (Eq, Show, Enum, Bounded)

data VecCount = Vec2 | Vec4 | Vec8 | Vec16 | Vec32 | Vec64 deriving (Enum, Bounded)

data VecElem = Int8ElemRep | Int16ElemRep | Int32ElemRep | Int64ElemRep | Word8ElemRep | Word16ElemRep | Word32ElemRep | Word64ElemRep | FloatElemRep | DoubleElemRep deriving (Enum, Bounded)

type LiftedRep = 'BoxedRep 'Lifted

type UnliftedRep = 'BoxedRep 'Unlifted

type ZeroBitRep = 'TupleRep '[]

type ZeroBitType = TYPE ZeroBitRep

type UnliftedType = TYPE UnliftedRep

type Void# = (# #)

data Multiplicity = One | Many

type family MultMul (m :: Multiplicity) (n :: Multiplicity) :: Multiplicity where
  MultMul 'One n = n
  MultMul m 'One = m
  MultMul 'Many n = 'Many
  MultMul m 'Many = 'Many

type family Any :: k where

class Total a

data DictBox c = (c) => MkDictBox

data WordBox = MkWordBox Word#

data IntBox = MkIntBox Int#

data FloatBox = MkFloatBox Float#

data DoubleBox = MkDoubleBox Double#

data Module = Module TrName TrName

data TrName = TrNameS Addr# | TrNameD [Char]

type KindBndr = Int

data TypeLitSort = TypeLitSymbol | TypeLitNat | TypeLitChar

-- | A kind as data.
data KindRep
  = KindRepTyConApp TyCon [KindRep]
  | KindRepVar KindBndr
  | KindRepApp KindRep KindRep
  | KindRepFun KindRep KindRep
  | KindRepTYPE RuntimeRep
  | KindRepTypeLitS TypeLitSort Addr#
  | KindRepTypeLitD TypeLitSort [Char]

pattern KindRepTypeLit :: TypeLitSort -> [Char] -> KindRep
pattern KindRepTypeLit s t <- (typeLit -> Just (s, t)) where KindRepTypeLit s t = KindRepTypeLitD s t

typeLit :: KindRep -> Maybe (TypeLitSort, [Char])
typeLit k = case k of
  KindRepTypeLitS s t -> Just (s, unpackCString# t)
  KindRepTypeLitD s t -> Just (s, t)
  _ -> Nothing

{-# COMPLETE KindRepTyConApp, KindRepVar, KindRepApp, KindRepFun, KindRepTYPE, KindRepTypeLit #-}

-- | The parts of a type constructor. Its kind and the number of kind variables are not kept.
pattern TyCon :: Word64# -> Word64# -> Module -> TrName -> Int# -> KindRep -> TyCon
pattern TyCon a b m n k r <- (tyConData -> TyConData a b m n k r)

{-# COMPLETE TyCon #-}

data TyConData = TyConData Word64# Word64# Module TrName Int# KindRep

tyConData :: TyCon -> TyConData
tyConData (MkTyCon s) = case mkRep s [] of
  MkRep _ _ a b -> TyConData (word a) (word b) (Module (TrNameD "main") (TrNameD m)) (TrNameD n) 0# (KindRepTypeLitD TypeLitSymbol "unknown")
  where
    (m, n) = tyConParts s
    word i = int64ToWord64# (intToInt64# i)
