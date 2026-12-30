-- | Type constructors as values.
module Shsc.TyCon where

import Shsc.Std

-- | A type constructor: its module and name.
newtype TyCon = MkTyCon String deriving (Eq, Ord)

instance Show TyCon where showsPrec _ = showString . tyConName

-- | The name of a type constructor.
tyConName :: TyCon -> String
tyConName (MkTyCon s) = snd (tyConParts s)

-- | Module and name.
tyConParts :: String -> (String, String)
tyConParts s = case s of
  -- Text in a type stands for itself.
  '"' : _ -> ("", s)
  '\'' : _ -> ("", s)
  _ -> case break (== '|') s of (m, _ : n) -> (m, n); _ -> ("", s)
