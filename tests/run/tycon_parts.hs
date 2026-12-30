{-# LANGUAGE MagicHash #-}

module Main where

import Data.Typeable (Proxy (..), tyConFingerprint, tyConName, typeRep, typeRepTyCon)
import GHC.CString (unpackCString#)
import GHC.Types (KindRep (..), Module (..), TrName (..), TyCon (..))
import Type.Reflection.Unsafe (tyConKindRep)

nm :: TrName -> String
nm (TrNameD s) = s
nm (TrNameS s) = unpackCString# s

f :: TyCon -> String
f (TyCon _ _ (Module _ m) n _ _) = (if null (nm m) then "" else "with a module: ") ++ nm n

main :: IO ()
main = putStrLn (f (typeRepTyCon (typeRep (Proxy :: Proxy (Maybe Int)))))
