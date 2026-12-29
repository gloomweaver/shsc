{-# LANGUAGE DefaultSignatures, DeriveAnyClass, DeriveGeneric, DerivingStrategies, FlexibleContexts, StandaloneDeriving, TypeOperators #-}

-- An instance without a body by `deriving', for types without a declaration here.
import GHC.Generics

class Count a where
  count :: a -> Int
  default count :: (Generic a, GCount (Rep a)) => a -> Int
  count = gcount . from

class GCount f where
  gcount :: f p -> Int

instance GCount U1 where
  gcount _ = 0

instance (Count a) => GCount (K1 i a) where
  gcount (K1 a) = count a

instance (GCount f) => GCount (M1 i c f) where
  gcount (M1 a) = gcount a

instance (GCount f, GCount g) => GCount (f :*: g) where
  gcount (a :*: b) = gcount a + gcount b

instance Count Int where
  count = id

deriving instance Count ()

deriving instance (Count a, Count b) => Count (a, b)

deriving anyclass instance (Count a, Count b, Count c) => Count (a, b, c)

main :: IO ()
main = print (count (), count (1 :: Int, (2 :: Int, ())), count (1 :: Int, 2 :: Int, (3 :: Int, 4 :: Int)))
