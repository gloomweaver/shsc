{-# LANGUAGE GHC2024 #-}
{-# LANGUAGE TypeFamilies #-}

-- Data families: top-level, associated, newtypes, GADT style, deriving.
module Main (main) where

import Data.Kind (Type)

data family XList a

data instance XList Char = XCons !Char !(XList Char) | XNil

newtype instance XList () = XUnits Int deriving (Show, Eq)

xlen :: XList Char -> Int
xlen XNil = 0
xlen (XCons _ r) = 1 + xlen r

class Unbox a where
  data Vec a :: Type
  data MVec s a
  pack :: [a] -> Vec a
  unpack :: Vec a -> [a]

instance Unbox Bool where
  data Vec Bool = VB Int Integer deriving (Show)
  data MVec s Bool = MVB s
  pack l = VB (length l) (foldr (\b n -> 2 * n + (if b then 1 else 0)) 0 l)
  unpack (VB n b) = take n (go b) where go k = odd k : go (k `div` 2)

instance (Unbox a, Unbox b) => Unbox (a, b) where
  newtype Vec (a, b) = VP (Vec a, Vec b)
  data MVec s (a, b) = MVP (MVec s a) (MVec s b)
  pack l = VP (pack (map fst l), pack (map snd l))
  unpack (VP (a, b)) = zip (unpack a) (unpack b)

instance Unbox Int where
  newtype Vec Int = VI {ints :: [Int]}
  data MVec s Int = MVI
  pack = VI
  unpack = ints

vmap :: (Unbox a, Unbox b) => (a -> b) -> Vec a -> Vec b
vmap f = pack . map f . unpack

data family Wrap (f :: Type -> Type) :: Type -> Type

data instance Wrap Maybe a where
  Full :: a -> Wrap Maybe a
  Empty :: Wrap Maybe a

newtype instance Wrap [] a = WL [a] deriving (Show, Functor)

instance Functor (Wrap Maybe) where
  fmap f (Full a) = Full (f a)
  fmap _ Empty = Empty

deriving instance (Show a) => Show (Wrap Maybe a)

-- The argument is known from the family's type alone.
same :: Vec a -> Vec a -> [Vec a]
same a b = [a, b]

main :: IO ()
main = do
  print (xlen (XCons 'a' (XCons 'b' XNil)))
  print (XUnits 3, XUnits 3 == XUnits 4)
  print (pack [True, False, True])
  print (unpack (pack [(1 :: Int, True), (2, False)]))
  print (ints (vmap fromEnum (pack [True, False])))
  print (fmap (+ 1) (Full 1), fmap not (WL [True]))
  print (map unpack (same (pack [1 :: Int]) (VI [2, 3])))
