{-# LANGUAGE DataKinds, KindSignatures, DeriveDataTypeable, StandaloneDeriving, ScopedTypeVariables, TypeApplications, FlexibleInstances, FlexibleContexts, UndecidableInstances, TypeFamilies #-}
import Data.Data
import Data.Typeable
import GHC.TypeLits

data Token (tok :: Symbol) = No | Token Int deriving (Show)
deriving instance KnownSymbol tok => Data (Token tok)

data Pass = Core | Stg
type family Ext (p :: Pass)
type instance Ext 'Core = Int
type instance Ext 'Stg = Bool
data Tick p = Tick (Ext p) | None
deriving instance Data (Tick 'Core)
deriving instance Data (Tick 'Stg)

t :: forall tok. KnownSymbol tok => Proxy tok -> TypeRep
t p = typeRep p

main :: IO ()
main = do
  print (toConstr (Token 3 :: Token "->"), typeOf (No :: Token "x"))
  print (typeOf (Tick 1 :: Tick 'Core), gmapQ toConstr (Tick True :: Tick 'Stg))
  print (t (Proxy :: Proxy "abc"))
