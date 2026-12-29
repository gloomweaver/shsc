{-# LANGUAGE GADTs #-}

-- | Values that carry their type.
module Data.Dynamic (Dynamic (..), toDyn, fromDyn, fromDynamic, dynTypeRep, dynApply, dynApp, Typeable) where

import Control.Exception (Exception)
import qualified Data.Typeable as T
import Type.Reflection

data Dynamic where Dynamic :: TypeRep a -> a -> Dynamic

instance Show Dynamic where showsPrec _ (Dynamic t _) = showString "<<" . showsPrec 0 t . showString ">>"

instance Exception Dynamic

toDyn :: (Typeable a) => a -> Dynamic
toDyn v = Dynamic typeRep v

fromDynamic :: forall a. (Typeable a) => Dynamic -> Maybe a
fromDynamic (Dynamic t v)
  | Just HRefl <- t `eqTypeRep` rep = Just v
  | otherwise = Nothing
  where
    rep = typeRep :: TypeRep a

fromDyn :: (Typeable a) => Dynamic -> a -> a
fromDyn d def = maybe def id (fromDynamic d)

dynApply :: Dynamic -> Dynamic -> Maybe Dynamic
dynApply (Dynamic (Fun ta tr) f) (Dynamic ta' x)
  | Just HRefl <- ta `eqTypeRep` ta' = Just (Dynamic tr (f x))
dynApply _ _ = Nothing

dynApp :: Dynamic -> Dynamic -> Dynamic
dynApp f x = case dynApply f x of
  Just r -> r
  Nothing -> errorWithoutStackTrace ("Type error in dynamic application.\n" ++ "Can't apply function " ++ show f ++ " to argument " ++ show x)

dynTypeRep :: Dynamic -> SomeTypeRep
dynTypeRep (Dynamic t _) = SomeTypeRep t
