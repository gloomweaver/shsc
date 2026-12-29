{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

-- Generic and Generic1: representations, metadata, functions by default.
module Main where

import GHC.Exts (Int (..), Int#)
import GHC.Generics

data Tree a = Leaf | Node {left :: Tree a, value :: a, right :: !(Tree a)} deriving (Show, Eq, Functor, Generic, Generic1)

data Op = Int :+ Int | Op `Then` Op | Neg Op | Halt Bool Char deriving (Show, Generic, Encode)

infixr 5 :+

infixl 3 `Then`

newtype Age = Age {years :: Int} deriving (Show, Generic)

data Empty deriving (Generic)

data Raw = Raw Int# deriving (Generic)

data Rose f a = Rose a (f [a]) (Maybe Int) (Int -> a) deriving (Generic, Generic1)

data P = P [Int] String
  deriving (Show, Generic)
  deriving (Semigroup, Monoid) via (Generically P)

-- A printer that also shows the names.
class Describe f where describe :: f p -> String

instance Describe V1 where describe _ = "V"

instance Describe U1 where describe _ = "U"

instance (Describe f, Describe g) => Describe (f :+: g) where
  describe (L1 x) = "L" ++ describe x
  describe (R1 x) = "R" ++ describe x

instance (Describe f, Describe g) => Describe (f :*: g) where describe (a :*: b) = "(" ++ describe a ++ "*" ++ describe b ++ ")"

instance (Show c) => Describe (K1 i c) where describe (K1 x) = show x

instance (Datatype d, Describe f) => Describe (D1 d f) where
  describe m@(M1 x) = datatypeName m ++ "/" ++ moduleName m ++ "/" ++ show (isNewtype m) ++ " " ++ describe x

instance (Constructor c, Describe f) => Describe (C1 c f) where
  describe m@(M1 x) = conName m ++ "<" ++ show (conFixity m) ++ "," ++ show (conIsRecord m) ++ ">" ++ describe x

instance (Selector s, Describe f) => Describe (S1 s f) where
  describe m@(M1 x) = selName m ++ show (selSourceStrictness m, selSourceUnpackedness m, selDecidedStrictness m) ++ "=" ++ describe x

-- Encoding with a default.
class Encode a where
  encode :: a -> [Int]
  default encode :: (Generic a, GEncode (Rep a)) => a -> [Int]
  encode = gencode . from

class GEncode f where gencode :: f p -> [Int]

instance GEncode U1 where gencode _ = []

instance (GEncode f, GEncode g) => GEncode (f :+: g) where
  gencode (L1 x) = 0 : gencode x
  gencode (R1 x) = 1 : gencode x

instance (GEncode f, GEncode g) => GEncode (f :*: g) where gencode (a :*: b) = gencode a ++ gencode b

instance (Encode c) => GEncode (K1 i c) where gencode (K1 x) = encode x

instance (GEncode f) => GEncode (M1 i c f) where gencode (M1 x) = gencode x

instance Encode Int where encode n = [n]

instance Encode Bool

instance Encode Char where encode c = [fromEnum c]

instance (Encode a) => Encode [a]

instance (Encode a, Encode b) => Encode (a, b)

instance (Encode a) => Encode (Maybe a)

gmap :: (Generic1 f, Functor (Rep1 f)) => (a -> b) -> f a -> f b
gmap f = to1 . fmap f . from1

main :: IO ()
main = do
  let t = Node Leaf 'x' (Node Leaf 'y' Leaf)
  putStrLn (describe (from t))
  print (to (from t) == t)
  mapM_ (putStrLn . describe . from) [1 :+ 2, Neg (3 :+ 4), Halt True 'c', (1 :+ 2) `Then` Halt False 'd']
  putStrLn (describe (from (Age 3)))
  print (encode [(1 :: Int, Just 'a'), (2, Nothing)], encode (Then (1 :+ 2) (Halt True 'c')))
  print (gmap succ t)
  case gmap (+ 1) (Rose 1 (Just [2, 3]) (Just 4) (* 2)) of { Rose a b c f -> print (a, b, c, f 10) }
  case to (from (Raw 5#)) of { Raw n -> print (I# n) }
  print (P [1] "a" <> P [2] "b" <> mempty)
  print (from (1 :: Int, 'c', "s"))
  putStrLn (describe (from "ab"))
  putStrLn (describe (from (True, LT)))
  print (packageName (from Leaf'))

data L = Leaf' deriving (Generic)
