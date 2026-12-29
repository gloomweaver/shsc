{-# LANGUAGE PatternSynonyms #-}

-- | Type representations that know their type.
module Type.Reflection (Typeable, typeRep, typeOf, withTypeable, (:~:) (..), (:~~:) (..), TypeRep, pattern TypeRep, pattern App, pattern Con, pattern Con', pattern Fun, typeRepTyCon, typeRepKind, rnfTypeRep, eqTypeRep, decTypeRep, splitApps, SomeTypeRep (SomeTypeRep), someTypeRep, someTypeRepTyCon, rnfSomeTypeRep, TyCon, tyConPackage, tyConModule, tyConName, rnfTyCon, Module, moduleName, modulePackage, rnfModule) where

import Data.Type.Equality
import Data.Typeable (TyCon, Typeable, rnfTyCon, tyConModule, tyConName, tyConPackage)
import Shsc.Base (SomeTypeRep)
import Shsc.Reflection
