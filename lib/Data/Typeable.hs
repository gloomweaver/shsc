{-# LANGUAGE MagicHash #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Data.Typeable (Typeable, typeOf, typeRep, (:~:) (..), (:~~:) (..), cast, eqT, heqT, decT, hdecT, gcast, gcast1, gcast2, TypeRep, typeRepFingerprint, rnfTypeRep, showsTypeRep, mkFunTy, funResultTy, splitTyConApp, typeRepArgs, typeRepTyCon, TyCon, tyConKey, keyTyCon, tyConPackage, tyConModule, tyConName, rnfTyCon, tyConFingerprint, trLiftedRep, typeOf1, typeOf2, typeOf3, typeOf4, typeOf5, typeOf6, typeOf7, Proxy (..)) where

import Data.Type.Equality
import Data.Void (Void)
import GHC.Fingerprint
import Shsc.Base
import Shsc.Same

eqT :: forall a b. (Typeable a, Typeable b) => Maybe (a :~: b)
eqT
  | typeRep (Proxy :: Proxy a) == typeRep (Proxy :: Proxy b) = Just same#
  | otherwise = Nothing

heqT :: forall a b. (Typeable a, Typeable b) => Maybe (a :~~: b)
heqT
  | typeRep (Proxy :: Proxy a) == typeRep (Proxy :: Proxy b) = Just hsame#
  | otherwise = Nothing

decT :: (Typeable a, Typeable b) => Either ((a :~: b) -> Void) (a :~: b)
decT = case eqT of
  Just r -> Right r
  Nothing -> Left (\Refl -> errorWithoutStackTrace "Data.Typeable.decT: the types are the same")

hdecT :: (Typeable a, Typeable b) => Either ((a :~~: b) -> Void) (a :~~: b)
hdecT = case heqT of
  Just r -> Right r
  Nothing -> Left (\HRefl -> errorWithoutStackTrace "Data.Typeable.hdecT: the types are the same")

gcast :: forall a b c. (Typeable a, Typeable b) => c a -> Maybe (c b)
gcast x = fmap (\Refl -> x) (eqT :: Maybe (a :~: b))

gcast1 :: forall c t t' a. (Typeable t, Typeable t') => c (t a) -> Maybe (c (t' a))
gcast1 x = fmap (\Refl -> x) (eqT :: Maybe (t :~: t'))

gcast2 :: forall c t t' a b. (Typeable t, Typeable t') => c (t a b) -> Maybe (c (t' a b))
gcast2 x = fmap (\Refl -> x) (eqT :: Maybe (t :~: t'))

-- | A type constructor: its module and name.
newtype TyCon = TyCon String deriving (Eq, Ord)

instance Show TyCon where showsPrec _ = showString . tyConName

-- | Module and name with a bar between them.
tyConKey :: TyCon -> String
tyConKey (TyCon s) = s

keyTyCon :: String -> TyCon
keyTyCon = TyCon

tyConPackage, tyConModule, tyConName :: TyCon -> String
tyConPackage _ = "main"
tyConModule (TyCon s) = fst (tyConParts s)
tyConName (TyCon s) = snd (tyConParts s)

tyConParts :: String -> (String, String)
tyConParts s = case s of
  -- Text in a type stands for itself.
  '"' : _ -> ("", s)
  '\'' : _ -> ("", s)
  _ -> case break (== '|') s of (m, _ : n) -> (m, n); _ -> ("", s)

rnfString :: String -> ()
rnfString = foldr seq ()

rnfTyCon :: TyCon -> ()
rnfTyCon (TyCon s) = rnfString s

tyConFingerprint :: TyCon -> Fingerprint
tyConFingerprint (TyCon s) = fingerprintString s

typeRepFingerprint :: TypeRep -> Fingerprint
typeRepFingerprint (MkRep _ _ a b) = Fingerprint (fromIntegral (I# a)) (fromIntegral (I# b))

rnfTypeRep :: TypeRep -> ()
rnfTypeRep (MkRep s as _ _) = rnfString s `seq` foldr (seq . rnfTypeRep) () as

showsTypeRep :: TypeRep -> ShowS
showsTypeRep = shows

mkFunTy :: TypeRep -> TypeRep -> TypeRep
mkFunTy a b = case typeRep (Proxy :: Proxy (->)) of MkRep f _ _ _ -> mkRep f [a, b]

funResultTy :: TypeRep -> TypeRep -> Maybe TypeRep
funResultTy (MkRep f [a, b] _ _) x | TyCon f == typeRepTyCon (typeRep (Proxy :: Proxy (->))) && a == x = Just b
funResultTy _ _ = Nothing

splitTyConApp :: TypeRep -> (TyCon, [TypeRep])
splitTyConApp (MkRep s as _ _) = (TyCon s, as)

typeRepArgs :: TypeRep -> [TypeRep]
typeRepArgs (MkRep _ as _ _) = as

typeRepTyCon :: TypeRep -> TyCon
typeRepTyCon (MkRep s _ _ _) = TyCon s

trLiftedRep :: TypeRep
trLiftedRep = mkRep "GHC.Types|LiftedRep" []

typeOf1 :: forall t a. (Typeable t) => t a -> TypeRep
typeOf1 _ = typeRep (Proxy :: Proxy t)

typeOf2 :: forall t a b. (Typeable t) => t a b -> TypeRep
typeOf2 _ = typeRep (Proxy :: Proxy t)

typeOf3 :: forall t a b c. (Typeable t) => t a b c -> TypeRep
typeOf3 _ = typeRep (Proxy :: Proxy t)

typeOf4 :: forall t a b c d. (Typeable t) => t a b c d -> TypeRep
typeOf4 _ = typeRep (Proxy :: Proxy t)

typeOf5 :: forall t a b c d e. (Typeable t) => t a b c d e -> TypeRep
typeOf5 _ = typeRep (Proxy :: Proxy t)

typeOf6 :: forall t a b c d e f. (Typeable t) => t a b c d e f -> TypeRep
typeOf6 _ = typeRep (Proxy :: Proxy t)

typeOf7 :: forall t a b c d e f g. (Typeable t) => t a b c d e f g -> TypeRep
typeOf7 _ = typeRep (Proxy :: Proxy t)
