{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- Patterns on type representations, whose equalities are about kinds.
module Main (main, apply) where

import Data.Kind (Type)
import Type.Reflection

apply :: SomeTypeRep -> SomeTypeRep -> Maybe SomeTypeRep
apply a b = do
  SomeTypeRep f <- Just a
  SomeTypeRep x <- Just b
  case typeRepKind f of
    Fun arg res -> case arg `eqTypeRep` typeRepKind x of
      Just HRefl -> case typeRepKind res `eqTypeRep` (typeRep :: TypeRep Type) of
        Just HRefl -> return (SomeTypeRep x)
        _ -> Nothing
      _ -> Nothing
    _ -> Nothing

result :: TypeRep a -> Maybe String
result a = case a of
  Fun _ res -> case res `eqTypeRep` (typeRep :: TypeRep Int) of
    Just HRefl -> Just "Int"
    _ -> Just (show res)
  _ -> Nothing

main :: IO ()
main = do
  print (result (typeRep :: TypeRep (Bool -> Int)), result (typeRep :: TypeRep (Bool -> Char)), result (typeRep :: TypeRep Int))
