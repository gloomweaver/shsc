{-# LANGUAGE PatternSynonyms #-}

-- | Making type representations by hand, and their fingerprints. Nothing
-- checks that a representation made here is the one of its type.
module Type.Reflection.Unsafe (TypeRep, mkTrApp, mkTrCon, typeRepFingerprint, someTypeRepFingerprint, TyCon, mkTyCon, tyConFingerprint, tyConKindArgs, tyConKindRep, KindRep (.., KindRepTypeLit), TypeLitSort (..)) where

import Data.Typeable (TyCon, tyConFingerprint)
import qualified Data.Typeable as T
import GHC.Fingerprint (Fingerprint)
import GHC.Types (RuntimeRep)
import Shsc.Base (SomeTypeRep)
import qualified Shsc.Base as B
import Shsc.Reflection

-- | A type applied to another.
mkTrApp :: TypeRep a -> TypeRep b -> TypeRep (a b)
mkTrApp (Rep (B.MkRep s as)) (Rep b) = Rep (B.MkRep s (as ++ [b]))

-- | A type constructor. The kinds of its kind variables are not kept.
mkTrCon :: TyCon -> [SomeTypeRep] -> TypeRep a
mkTrCon c _ = Rep (B.MkRep (T.tyConKey c) [])

typeRepFingerprint :: TypeRep a -> Fingerprint
typeRepFingerprint (Rep r) = T.typeRepFingerprint r

someTypeRepFingerprint :: SomeTypeRep -> Fingerprint
someTypeRepFingerprint = T.typeRepFingerprint

-- | From package, module and name; the number of kind variables and the kind
-- are not kept.
mkTyCon :: String -> String -> String -> Int -> KindRep -> TyCon
mkTyCon _ m n _ _ = T.keyTyCon (m ++ '|' : n)

tyConKindArgs :: TyCon -> Int
tyConKindArgs _ = 0

tyConKindRep :: TyCon -> KindRep
tyConKindRep _ = KindRepTypeLitD TypeLitSymbol "unknown"

-- | A kind as data.
data KindRep
  = KindRepTyConApp TyCon [KindRep]
  | KindRepVar Int
  | KindRepApp KindRep KindRep
  | KindRepFun KindRep KindRep
  | KindRepTYPE RuntimeRep
  | KindRepTypeLitD TypeLitSort String

pattern KindRepTypeLit :: TypeLitSort -> String -> KindRep
pattern KindRepTypeLit s t = KindRepTypeLitD s t

{-# COMPLETE KindRepTyConApp, KindRepVar, KindRepApp, KindRepFun, KindRepTYPE, KindRepTypeLit #-}

data TypeLitSort = TypeLitSymbol | TypeLitNat | TypeLitChar
