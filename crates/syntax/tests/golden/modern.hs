{-# LANGUAGE GHC2024, TypeFamilies, UnboxedTuples, MagicHash, PatternSynonyms #-}
module Modern (pattern P, T (.., Q), type (+), T2 (P, C)) where

import Data.Kind (Type)
import Data.Seq (Seq (.., Empty), pattern Nil)

infixr 5 :+:, `Has`

data (f :+: g) a = L (f a) | R (g a)
data a :*: b = a :*: b

class k `Has` v where
  type Key k :: Type
  type Key k = Int
  type family Val k
  data Store k
  default look :: (Show k, k ~ v) => k -> v
  look, find :: k -> v

instance Has [a] a where
  type Key [a] = a
  newtype Store [a] = S a deriving Show
  look (x : _) = x

type T :: forall k. (k -> Type) -> k -> Type
type family F a b where
  F Int '[] = 'True
  F (a :+: b) (x ': xs) = '[a, b, x]
  F _ [a, b] = "text"

type family Open (a :: Type) = r | r -> a
type instance Open Int = Bool
data family D a :: Type -> Type
data instance D Int a where
  DI :: a -> D Int a
newtype instance D Char a = DC {unDC :: a}

type role T nominal _
type G = '(Int, 3) :*: "x" + 'P.Just 2
type H = forall {k} (a :: k). Proxy @k a -> a %1 -> (# Int, a #)

f :: forall a b. a ~ b => (a, 'A') -> 'B
f (# s, x# #) = case g s of (# #) -> (# s, 'a', x# #)
g = \cases
  0 (Just x) | x > 1 -> 'x'
             | True -> 'y'
  _ _ -> z' '\''

newtype Age = Age Int
  deriving stock (Show, Eq)
  deriving (Num, Ord) via Int
deriving via (Sum Int) instance Semigroup Age

pattern P :: Int -> T
pattern P x <- (f -> x) where
  P x = g x
pattern x :> y = (x, y)
pattern Q {a, b} = (a, b)

foreign import ccall interruptible "f" cf :: Int -> IO ()
pattern' = pattern 1
