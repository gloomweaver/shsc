{-# LANGUAGE DataKinds, TypeData, TypeFamilies, TypeOperators, UndecidableInstances, HexFloatLiterals, QualifiedDo, NumericUnderscores, NPlusKPatterns #-}
{-# LANGUAGE ConstraintKinds, FlexibleContexts, DisambiguateRecordFields #-}
{-# OPTIONS_GHC -XRecursiveDo -XMagicHash #-}
module Main where

import qualified Data.Functor.Identity as I
import Data.Kind (Constraint, Type)
import Data.Proxy
import GHC.Exts (Int (I#), (+#))
import GHC.TypeLits
import qualified Prelude as P
import Prelude

-- `type data`: the constructors are only types.
type data Door = Opened | Closed

type data Nested a b = a :& b | Alone

data Gate (d :: Door) where
  O :: Gate Opened
  C :: Int -> Gate Closed

data Values = Opened | Closed' deriving (Show)

key :: Gate Closed -> Int
key (C n) = n

newtype Tagged (t :: Nested Type Type) = Tagged Int

tagged :: Tagged (Int :& Bool) -> Int
tagged (Tagged n) = n

-- `%` as an operator.
infixr 5 %

type family (e :: Type) % (l :: [Nat]) :: [Nat] where
  e % l = 1 ': l

type family Sum (l :: [Nat]) :: Nat where
  Sum '[] = 0
  Sum (x ': xs) = x + Sum xs

-- `~` among other operators.
infixr 3 &&&

type family (a :: Constraint) &&& (b :: Constraint) :: Constraint where
  a &&& b = (a, b)

both :: (a ~ Int &&& Show b) => a -> b -> String
both n b = show (n + 1) ++ show b

fact :: Int -> Int
fact 0 = 1
fact (n + 1) = (n + 1) * fact n

data Rec = Rec {not :: Int, id :: Bool} deriving (Show)

change :: Rec -> Rec
change r = r {not = 7}

loop :: IO [Int]
loop = mdo
  let short = take 5 xs
  xs <- pure (1 : map (* 2) short)
  pure xs

main :: IO ()
main = do
  print (key (C 3), Opened, tagged (Tagged 4))
  print (natVal (Proxy :: Proxy (Sum (Int % Bool % '[5, 6]))))
  putStrLn (both 1 'x')
  print (map fact [0 .. 5])
  print [0x1.8p3, 0x1.8p0 `seq'` 0xF.FF, 0x10p-4, 0x0.1p-1022, 0x_ff_ffp1 :: Double]
  print (change (Rec {not = 1, id = True}))
  loop >>= print
  print (I# (3# +# 4#))
  print $ P.do
    x <- [1, 2 :: Int]
    y <- "ab"
    P.return (x, y)
  print (fmap P.not (1 :: Int, 'c', True), (,,) "a" "b" succ <*> ("c", "d", 1 :: Int))
  where
    seq' _ b = b
