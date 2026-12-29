{-# LANGUAGE DataKinds, KindSignatures, PolyKinds, TypeFamilies, TypeOperators, ScopedTypeVariables, UndecidableInstances, FlexibleInstances #-}
import Data.Kind
import Data.Proxy
import GHC.TypeLits

data (path :: k) :> (a :: Type)
infixr 4 :>
data Capture (s :: Symbol) (a :: Type)
data Get

class Route a where
  type Fun a :: Type
  route :: Proxy a -> String

instance Route Get where
  type Fun Get = Int
  route _ = "get"
-- These three differ only in the kind of what is on the left.
instance (KnownSymbol s, Route a) => Route (s :> a) where
  type Fun (s :> a) = Fun a
  route _ = symbolVal (Proxy :: Proxy s) ++ "/" ++ route (Proxy :: Proxy a)
instance (KnownNat n, Route a) => Route ((n :: Nat) :> a) where
  type Fun (n :> a) = Fun a
  route _ = show (natVal (Proxy :: Proxy n)) ++ "/" ++ route (Proxy :: Proxy a)
instance Route a => Route ((c :: Type -> Type) :> a) where
  type Fun (c :> a) = [Fun a]
  route _ = "*/" ++ route (Proxy :: Proxy a)
instance (KnownSymbol s, Route a) => Route (Capture s t :> a) where
  type Fun (Capture s t :> a) = t -> Fun a
  route _ = ":" ++ symbolVal (Proxy :: Proxy s) ++ "/" ++ route (Proxy :: Proxy a)

type API = "users" :> 5 :> Capture "id" Bool :> Maybe :> Get

f :: Fun API
f True = [1, 2]
f False = []

main :: IO ()
main = do
  putStrLn (route (Proxy :: Proxy API))
  print (f True, f False)
