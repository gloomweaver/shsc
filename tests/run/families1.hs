{-# LANGUAGE GHC2024 #-}
{-# LANGUAGE TypeFamilies, UndecidableInstances, FunctionalDependencies, AllowAmbiguousTypes, TypeFamilyDependencies #-}

-- Type families: open, closed, associated, with defaults, and equalities.
module Main (main) where

import Data.Kind (Type)
import Data.Map qualified as M

type family Elem c

type instance Elem [e] = e

class Collection c where
  toL :: c -> [Elem c]
  fromL :: [Elem c] -> c

instance Collection [a] where
  toL = id
  fromL = id

newtype Rev a = Rev [a] deriving (Show)

type instance Elem (Rev a) = a

instance Collection (Rev a) where
  toL (Rev l) = reverse l
  fromL = Rev . reverse

convert :: (Collection c, Collection d, Elem c ~ Elem d) => c -> d
convert = fromL . toL

total :: (Collection c, Elem c ~ Int) => c -> Int
total = sum . toL

biggest :: (Collection c, Ord (Elem c)) => c -> Elem c
biggest = maximum . toL

-- Inferred, with a stuck family in the type.
firstOf c = head (toL c)

data Nat = Z | S Nat

data Vec n a where
  Nil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a

infixr 5 :>

type family (a :: Nat) + (b :: Nat) :: Nat where
  Z + b = b
  S a + b = S (a + b)

append :: Vec n a -> Vec m a -> Vec (n + m) a
append Nil ys = ys
append (x :> xs) ys = x :> append xs ys

vlist :: Vec n a -> [a]
vlist Nil = []
vlist (x :> xs) = x : vlist xs

type family If c a b where
  If 'True a b = a
  If 'False a b = b

type family Same a b where
  Same a a = 'True
  Same a b = 'False

pick1 :: If (Same Int Int) Char Bool
pick1 = 'y'

pick2 :: If (Same Int [Int]) Char Bool
pick2 = True

class Store (k :: Type) where
  type Map k :: Type -> Type
  type Key k
  type Key k = k
  none :: Map k v
  put :: Key k -> v -> Map k v -> Map k v
  get :: Key k -> Map k v -> Maybe v

instance Store Int where
  type Map Int = M.Map Int
  none = M.empty
  put = M.insert
  get = M.lookup

instance Store Bool where
  type Map Bool = Pair
  none = Pair Nothing Nothing
  put False v (Pair _ t) = Pair (Just v) t
  put True v (Pair f _) = Pair f (Just v)
  get False (Pair f _) = f
  get True (Pair _ t) = t

data Pair v = Pair (Maybe v) (Maybe v)

type family Fun (as :: [Type]) r where
  Fun '[] r = r
  Fun (a : as) r = a -> Fun as r

add3 :: Fun '[Int, Int, Int] Int
add3 a b c = a + b + c

class (Monad m, Monoid (Log m)) => Logs m where
  type Log m
  say :: Log m -> m ()

newtype W w a = W (a, w)

instance Functor (W w) where fmap f (W (a, w)) = W (f a, w)

instance (Monoid w) => Applicative (W w) where
  pure a = W (a, mempty)
  W (f, u) <*> W (a, v) = W (f a, u <> v)

instance (Monoid w) => Monad (W w) where
  W (a, u) >>= f = let W (b, v) = f a in W (b, u <> v)

instance (Monoid w) => Logs (W w) where
  type Log (W w) = w
  say w = W ((), w)

twice :: (Logs m) => Log m -> m Int
twice l = do
  say l
  say (l <> l)
  pure 2

data Showable a where
  I :: Int -> Showable Int
  L :: Showable a -> Showable [a]

type family Arg a where
  Arg [a] = a
  Arg a = a

under :: Showable a -> Arg a -> Arg a
under (I n) k = n + k
under (L (I _)) k = k * 2
under (L (L _)) k = k

class Shape s where
  type Dim s = d | d -> s
  area :: Dim s -> s -> Int

data Sq = Sq

newtype SqDim = SqDim Int

instance Shape Sq where
  type Dim Sq = SqDim
  area (SqDim n) Sq = n * n

main :: IO ()
main = do
  print (convert [1 :: Int, 2, 3] :: Rev Int)
  print (total (Rev [4, 5]), biggest "hello", firstOf (Rev "abc"))
  print (vlist (append (1 :> 2 :> Nil) (3 :> Nil) :: Vec (S (S (S Z))) Int))
  print (pick1, pick2)
  print (get @Int 3 (put @Int 3 'c' (none @Int)), get @Bool True (put @Bool True "t" (none @Bool)))
  print (add3 1 2 3)
  let W r = twice "ab" in print r
  print (under (I 3) 4, under (L (I 1)) 21)
  print (area (SqDim 5) Sq)
