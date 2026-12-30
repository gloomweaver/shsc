{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- The kinds of variables in an instance's context say nothing new about its families.
module Main where

import Data.Kind
import Data.Proxy
import GHC.TypeLits

data Stream (method :: k1) (status :: Nat) (framing :: Type) (ctype :: Type) (a :: Type)

data Hd (l :: [Type]) a

class MR (c :: k) x

class FR framing where fr :: Proxy framing -> Int

class RM a where rm :: Proxy a -> Int

class TS chunk a | a -> chunk

class HasServer api context where
  type ServerT api (m :: Type -> Type) :: Type
  hoist :: Proxy api -> Proxy context -> (forall x. m x -> n x) -> ServerT api m -> ServerT api n

instance {-# OVERLAPPABLE #-} (MR ctype chunk, RM method, KnownNat status, FR framing, TS chunk a) => HasServer (Stream method status framing ctype a) context where
  type ServerT (Stream method status framing ctype a) m = m a
  hoist _ _ nt s = nt s

instance {-# OVERLAPPING #-} (MR ctype chunk, RM method, KnownNat status, FR framing, TS chunk a) => HasServer (Stream method status framing ctype (Hd h a)) context where
  type ServerT (Stream method status framing ctype (Hd h a)) m = m (Hd h a)
  hoist _ _ nt s = nt s

instance MR Int Int

instance FR () where fr _ = 1

instance RM 'True where rm _ = 2

instance TS Int ()

main :: IO ()
main = hoist (Proxy :: Proxy (Stream 'True 200 () Int ())) (Proxy :: Proxy ()) id (print 1)
