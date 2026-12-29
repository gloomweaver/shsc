{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE NoStarIsType #-}

-- Numbers, strings and characters in types.
module Main where

import Data.Kind (Type)
import Data.Proxy
import Data.Type.Equality
import Data.Type.Ord (Compare, Max, Min)
import Data.Typeable
import GHC.TypeLits
import qualified GHC.TypeNats as N

newtype Mod' (n :: Nat) = Mod' Integer deriving (Eq)

instance (KnownNat n) => Show (Mod' n) where
  show m@(Mod' x) = show x ++ " mod " ++ show (natVal m)

instance (KnownNat n) => Num (Mod' n) where
  Mod' a + Mod' b = fromInteger (a + b)
  Mod' a * Mod' b = fromInteger (a * b)
  negate (Mod' a) = fromInteger (negate a)
  abs = id
  signum = id
  fromInteger x = r where r = Mod' (x `mod` natVal r)

data Vec (n :: Nat) a where
  Nil :: Vec 0 a
  (:>) :: a -> Vec n a -> Vec (n + 1) a

infixr 5 :>

toList :: Vec n a -> [a]
toList Nil = []
toList (x :> xs) = x : toList xs

vlen :: forall n a. (KnownNat n) => Vec n a -> Integer
vlen _ = natVal (Proxy @n)

newtype Field (s :: Symbol) a = Field a

instance (KnownSymbol s, Show a) => Show (Field s a) where
  show (Field a) = symbolVal (Proxy @s) ++ "=" ++ show a

n :: forall k. (KnownNat k) => Integer
n = natVal (Proxy @k)

s :: forall k. (KnownSymbol k) => String
s = symbolVal (Proxy @k)

class Describe (o :: Ordering) where describe :: String

instance Describe 'LT where describe = "LT"

instance Describe 'EQ where describe = "EQ"

instance Describe 'GT where describe = "GT"

atMost :: forall n. (KnownNat n, n <= 10) => Integer
atMost = natVal (Proxy @n)

type family Sum (xs :: [Nat]) :: Nat where
  Sum '[] = 0
  Sum (x ': xs) = x + Sum xs

type family Head' (m :: Maybe (Char, Symbol)) :: Char where
  Head' ('Just '(c, s)) = c
  Head' 'Nothing = '-'

type family IsZero (n :: Nat) :: Type where
  IsZero 0 = Bool
  IsZero n = Int

double :: forall n. (KnownNat n) => Proxy n -> Integer
double p = case N.someNatVal (2 * N.natVal p) of SomeNat q -> natVal q

main :: IO ()
main = do
  print (3 * 5 + 4 :: Mod' 7)
  let v = 'a' :> 'b' :> 'c' :> Nil
  print (toList v, vlen v)
  print (Field 3 :: Field "width" Int)
  print (n @(2 + 3), n @(7 - 2), n @(6 * 7), n @(2 ^ 70), n @(Div 17 5), n @(17 `Mod` 5), n @(Log2 1000))
  putStrLn (s @(AppendSymbol "foo" "bar"))
  putStrLn (s @(ConsSymbol 'x' "yz\"\1234"))
  print (charVal (Proxy @'q'), charVal (Proxy @(Head' (UnconsSymbol "hello"))), charVal (Proxy @(Head' (UnconsSymbol ""))))
  print (n @(CharToNat 'A'), charVal (Proxy @(NatToChar 98)))
  putStrLn (describe @(CmpNat 3 4) ++ describe @(CmpSymbol "b" "b") ++ describe @(CmpChar 'z' 'b') ++ describe @(Compare 9 1))
  print (atMost @10, n @(Max 3 8), n @(Min 3 8), n @(Sum '[1, 2, 3, 4]))
  print (True :: IsZero 0, 3 :: IsZero 4)
  print (double (Proxy @21))
  case someSymbolVal "dynamic" of { SomeSymbol p -> putStrLn (symbolVal p) }
  case someNatVal (-1) of
    Nothing -> putStrLn "negative"
    Just x -> print x
  print (someNatVal 12, someSymbolVal "hi", someCharVal 'c')
  print (sameNat (Proxy @3) (Proxy @(1 + 2)), sameNat (Proxy @3) (Proxy @4))
  case sameSymbol (Proxy @"a") (Proxy @"a") of
    Just Refl -> putStrLn "same"
    Nothing -> putStrLn "different"
  case cmpNat (Proxy @3) (Proxy @4) of
    LTI -> putStrLn "less"
    EQI -> putStrLn "equal"
    GTI -> putStrLn "greater"
  print (natSing @5, symbolSing @"x", charSing @'y', Just (natSing @5))
  print (withSomeSNat 9 (maybe 0 fromSNat))
  print (N.withSomeSNat 77 (\(sn :: SNat k) -> withKnownNat sn (natVal (Proxy @k))))
  print (N.withSomeSNat 78 (\sn -> case sn of SNat -> natVal sn))
  print (typeRep (Proxy @(Field "abc" Int)), typeRep (Proxy @(Mod' 12)), typeRep (Proxy @'c'))
