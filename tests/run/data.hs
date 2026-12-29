{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- Data.Data: constructors, children, generic traversals.
module Main where

import Data.Complex
import Data.Data
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe
import Data.Ratio
import Data.Word

data T a = L | a :* T a | N {x :: Int, y :: a} | a `In` Bool deriving (Show, Eq, Data)

infixr 5 :*

data Expr = Num Int | Add Expr Expr | Neg Expr | Call String [Expr] deriving (Show, Eq, Data)

data Phantom a = Phantom deriving (Show, Data)

data Nest a = Nest (Maybe [a]) (Either a (T a)) deriving (Show, Data)

everywhere :: (forall a. (Data a) => a -> a) -> (forall a. (Data a) => a -> a)
everywhere f x = f (gmapT (everywhere f) x)

everything :: (r -> r -> r) -> (forall a. (Data a) => a -> r) -> (forall a. (Data a) => a -> r)
everything k f x = foldl k (f x) (gmapQ (everything k f) x)

mkT :: (Typeable a, Typeable b) => (b -> b) -> a -> a
mkT f = fromMaybe id (cast f)

mkQ :: (Typeable a, Typeable b) => r -> (b -> r) -> a -> r
mkQ r q a = maybe r q (cast a)

newtype Q r a = Q {unQ :: a -> r}

ext1Q :: (Data d, Typeable t) => (d -> q) -> (forall e. (Data e) => t e -> q) -> d -> q
ext1Q def ext = maybe def unQ (dataCast1 (Q ext))

info :: (Data a) => a -> IO ()
info v = do
  let (d, c) = (dataTypeOf v, toConstr v)
  putStrLn (dataTypeName d ++ " " ++ show (dataTypeRep d) ++ " " ++ show c ++ " " ++ show (constrRep c))
  if isAlgType d then print (constrFields c, constrFixity c, constrIndex c, maxConstrIndex d, gmapQ toConstr v) else return ()

main :: IO ()
main = do
  info (Just 'a')
  info [1 :: Int]
  info (1 :: Int, 'c')
  info 'c'
  info (3 :: Int)
  info (2.5 :: Double)
  info (3 :: Word8)
  info ()
  info True
  info (Left 1 :: Either Int Int)
  info (N 1 'c')
  info ('c' :* L)
  info ('c' `In` True)
  info (1 :| [2 :: Int])
  info (2 % 3 :: Rational)
  info (12345678901234567890 :: Integer)
  info (1 :+ 2 :: Complex Double)
  info (Phantom :: Phantom Int)
  info (Nest (Just "ab") (Right ('x' :* L)))
  let e = Add (Num 1) (Call "f" [Neg (Num 2), Num 3])
  print (everywhere (mkT ((+ 1) :: Int -> Int)) e)
  print (everywhere (mkT (\t -> case t of Neg (Num n) -> Num (negate n); _ -> t)) e)
  print (everything (++) (mkQ [] (\t -> case t of Num n -> [n]; _ -> [])) e)
  print (gmapQi 1 (show . toConstr) e, gmapQl (+) 0 (const (1 :: Int)) e)
  print (fromConstr (indexConstr (dataTypeOf (undefined :: T Int)) 1) :: T Int)
  print (fromConstrB (fromConstr (toConstr (7 :: Int))) (toConstr (N 1 (1 :: Int))) :: T Int)
  print (readConstr (dataTypeOf e) "Neg", readConstr (dataTypeOf 'c') "'x'", readConstr (dataTypeOf (1 :: Int)) "42", readConstr (dataTypeOf e) "Foo")
  print (map ((const "other" `ext1Q` listOf :: [Int] -> String)) [[1, 2], []])
  print (gmapM (\d -> if isJust (cast d :: Maybe Int) then Nothing else Just d) (Num 1))
  print (gmapMo (mkMo (\n -> if n > (0 :: Int) then Just (n * 2) else Nothing)) (0 :: Int, 5 :: Int), gmapMp (mkMo (\n -> Just (n + 1 :: Int))) (1 :: Int, 'c', 2 :: Int))
  print (toConstr (N 1 'c') == toConstr (N 2 'd'), toConstr L' == toConstr L')
  print (typeOf (N 1 'c'), tyconUQname "A.B.C", tyconModule "A.B.C")

data L' = L' deriving (Data)

listOf :: [e] -> String
listOf l = "list of " ++ show (length l)

mkMo :: (Typeable a, Typeable b) => (b -> Maybe b) -> a -> Maybe a
mkMo f a = case cast a of
  Nothing -> Nothing
  Just b -> f b >>= cast
