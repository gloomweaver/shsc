{-# LANGUAGE GADTs #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE ViewPatterns #-}

-- | Type representations that know their type.
module Type.Reflection (Typeable, typeRep, typeOf, withTypeable, (:~:) (..), (:~~:) (..), TypeRep, pattern TypeRep, pattern App, pattern Con, pattern Con', pattern Fun, typeRepTyCon, rnfTypeRep, eqTypeRep, decTypeRep, splitApps, SomeTypeRep (SomeTypeRep), someTypeRep, someTypeRepTyCon, rnfSomeTypeRep, TyCon, tyConPackage, tyConModule, tyConName, rnfTyCon, Module, moduleName, modulePackage, rnfModule) where

import Data.Type.Equality
import Data.Typeable (Proxy (..), TyCon, Typeable, rnfTyCon, tyConModule, tyConName, tyConPackage)
import qualified Data.Typeable as T
import Data.Void (Void)
import Shsc.Base (SomeTypeRep, typeRep#, unsafeCoerce#)
import qualified Shsc.Base as B
import Shsc.Same (hsame#)

newtype TypeRep a = Rep B.TypeRep

instance Eq (TypeRep a) where _ == _ = True

instance Ord (TypeRep a) where compare _ _ = EQ

instance Show (TypeRep a) where showsPrec d (Rep r) = showsPrec d r

instance TestEquality TypeRep where
  testEquality a b = case eqTypeRep a b of
    Just HRefl -> Just Refl
    Nothing -> Nothing

typeRep :: forall a. (Typeable a) => TypeRep a
typeRep = Rep (T.typeRep (Proxy :: Proxy a))

typeOf :: (Typeable a) => a -> TypeRep a
typeOf _ = typeRep

-- | What a `Typeable' dictionary looks like at run time.
data Dict a = Dict (Proxy a -> B.TypeRep)

newtype Use a r = Use ((Typeable a) => r)

withTypeable :: forall a r. TypeRep a -> ((Typeable a) => r) -> r
withTypeable (Rep r) k = (unsafeCoerce# (Use k :: Use a r) :: Dict a -> r) (Dict (\_ -> r))

data Known a where Known :: (Typeable a) => Known a

known :: TypeRep a -> Known a
known r = withTypeable r Known

pattern TypeRep :: forall a. () => (Typeable a) => TypeRep a
pattern TypeRep <- (known -> Known) where TypeRep = typeRep

data IsApp t where IsApp :: TypeRep f -> TypeRep x -> IsApp (f x)

data NoApp t = NoApp | YesApp (IsApp t)

isApp :: TypeRep t -> NoApp t
isApp (Rep (B.MkRep s as)) = case as of
  [] -> NoApp
  _ -> YesApp (unsafeCoerce# (IsApp (Rep (B.MkRep s (init as))) (Rep (last as))))

pattern App :: forall t. () => forall a b. (t ~ a b) => TypeRep a -> TypeRep b -> TypeRep t
pattern App f x <- (isApp -> YesApp (IsApp f x)) where App (Rep (B.MkRep s as)) (Rep x) = Rep (B.MkRep s (as ++ [x]))

data IsFun t where IsFun :: TypeRep a -> TypeRep b -> IsFun (a -> b)

isFun :: TypeRep t -> Maybe (IsFun t)
isFun (Rep r) = case T.splitTyConApp r of
  (c, [a, b]) | c == T.typeRepTyCon (T.typeRep (Proxy :: Proxy (->))) -> Just (unsafeCoerce# (IsFun (Rep a) (Rep b)))
  _ -> Nothing

pattern Fun :: forall fun. () => forall arg res. (fun ~ (arg -> res)) => TypeRep arg -> TypeRep res -> TypeRep fun
pattern Fun a b <- (isFun -> Just (IsFun a b)) where Fun (Rep a) (Rep b) = Rep (T.mkFunTy a b)

isCon :: TypeRep a -> Maybe TyCon
isCon (Rep r) = case T.splitTyConApp r of
  (c, []) -> Just c
  _ -> Nothing

pattern Con :: forall a. TyCon -> TypeRep a
pattern Con c <- (isCon -> Just c)

pattern Con' :: forall a. TyCon -> [SomeTypeRep] -> TypeRep a
pattern Con' c ks <- (fmap (\c -> (c, [])) . isCon -> Just (c, ks))

{-# COMPLETE Fun, App, Con #-}

{-# COMPLETE Fun, App, Con' #-}

typeRepTyCon :: TypeRep a -> TyCon
typeRepTyCon (Rep r) = T.typeRepTyCon r

rnfTypeRep :: TypeRep a -> ()
rnfTypeRep (Rep r) = T.rnfTypeRep r

eqTypeRep :: TypeRep a -> TypeRep b -> Maybe (a :~~: b)
eqTypeRep (Rep a) (Rep b)
  | a == b = Just (hsame#)
  | otherwise = Nothing

decTypeRep :: TypeRep a -> TypeRep b -> Either ((a :~~: b) -> Void) (a :~~: b)
decTypeRep a b = case eqTypeRep a b of
  Just r -> Right r
  Nothing -> Left (\HRefl -> errorWithoutStackTrace "Type.Reflection.decTypeRep: the types are the same")

splitApps :: TypeRep a -> (TyCon, [SomeTypeRep])
splitApps (Rep r) = case T.splitTyConApp r of (c, as) -> (c, map (\a -> SomeTypeRep (Rep a)) as)

-- | A representation with its type hidden, which is all that is stored.
pattern SomeTypeRep :: forall. () => forall a. TypeRep a -> SomeTypeRep
pattern SomeTypeRep r <- (Hidden . Rep -> Hidden r) where SomeTypeRep (Rep r) = r

{-# COMPLETE SomeTypeRep #-}

data Hidden where Hidden :: TypeRep a -> Hidden

someTypeRep :: forall proxy a. (Typeable a) => proxy a -> SomeTypeRep
someTypeRep _ = SomeTypeRep (typeRep :: TypeRep a)

someTypeRepTyCon :: SomeTypeRep -> TyCon
someTypeRepTyCon = T.typeRepTyCon

rnfSomeTypeRep :: SomeTypeRep -> ()
rnfSomeTypeRep = T.rnfTypeRep

data Module = Module String String deriving (Eq)

instance Show Module where showsPrec _ (Module _ m) = showString m

rnfModule :: Module -> ()
rnfModule (Module p m) = foldr seq (foldr seq () m) p

moduleName, modulePackage :: Module -> String
moduleName (Module _ m) = m
modulePackage (Module p _) = p
