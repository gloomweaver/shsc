{-# LANGUAGE DataKinds, KindSignatures, DeriveDataTypeable, ConstraintKinds, MonoLocalBinds, GADTs, ScopedTypeVariables, RankNTypes #-}
import Data.Data
import Data.Kind

data Kinds = File | Dir Type
data Pkg
newtype Path (from :: Type) (to :: Kinds) = Path String deriving (Show, Eq, Data)
data Info = Info (Path Pkg 'File) [Path Pkg ('Dir Pkg)] deriving (Show, Eq, Data)

data Dict c = c => Dict

-- With MonoLocalBinds `all'' has a general type: what it uses has a signature or is as general.
several :: Show a => a -> [Bool] -> (String, String)
several a0 bs = one a0
  where
    one :: Show b => b -> (String, String)
    one b = (all' [b], all' bs)
      where
        all' [] = "none"
        all' (x : xs) = each x ++ concatMap each xs
        each x = '<' : fst' (show x, ()) ++ ">"
        fst' (p, _) = p

main :: IO ()
main = do
  let i = Info (Path "a") [Path "b"]
  print (gmapQ toConstr i, typeOf i)
  print (several 'x' [True, False])
  print (typeRep (Proxy :: Proxy (Dict (Show Int))))
