{-# LANGUAGE DataKinds, TypeFamilies, TypeFamilyDependencies, UndecidableInstances, StandaloneKindSignatures, TypeApplications, ScopedTypeVariables, AllowAmbiguousTypes, PolyKinds, FlexibleContexts, NoStarIsType #-}
import Data.Kind
import Data.Proxy
import GHC.TypeLits hiding (natVal)
import GHC.TypeNats (natVal)

type Code :: Symbol -> Nat
type family Code c = n | n -> c where
  Code "A" = 00012
  Code "B" = Old 7
  Code "C" = 3

type Old a = a

type Known :: Symbol -> Constraint
type family Known con where
  Known con = KnownOr (TypeError ('Text "no code for " ':<>: 'Text con)) (Code con)

type KnownOr :: Constraint -> Nat -> Constraint
type KnownOr err n = (Assert err n, KnownNat n)

type Assert :: Constraint -> k -> Constraint
type family Assert err n where
  Assert _ Dummy = Dummy
  Assert _ n = ()

data family Dummy :: k

code :: forall c. (Known c, KnownSymbol c) => String
code = symbolVal (Proxy :: Proxy c) ++ show (natVal (Proxy :: Proxy (Code c)))

main :: IO ()
main = putStrLn (code @"A") >> putStrLn (code @"B")
