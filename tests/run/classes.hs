-- Classes, polymorphic recursion, records, deriving, higher kinds.
module Main where
import Prelude
data Tree a = Leaf | Node (Tree a) a (Tree a) deriving (Show, Eq, Ord)
instance Functor Tree where
  fmap _ Leaf = Leaf
  fmap f (Node l x r) = Node (fmap f l) (f x) (fmap f r)
instance Foldable Tree where
  foldr _ z Leaf = z
  foldr f z (Node l x r) = foldr f (f x (foldr f z r)) l
insert :: Ord a => a -> Tree a -> Tree a
insert x Leaf = Node Leaf x Leaf
insert x t@(Node l y r) = case compare x y of
  LT -> Node (insert x l) y r
  GT -> Node l y (insert x r)
  EQ -> t
data Nested a = Flat a | Nest (Nested [a])
depth :: Show a => Nested a -> String
depth (Flat a) = show a
depth (Nest n) = 'N' : depth n
newtype State s a = State { runState :: s -> (a, s) }
instance Functor (State s) where fmap f (State g) = State (\s -> let (a, s') = g s in (f a, s'))
instance Applicative (State s) where
  pure a = State (\s -> (a, s))
  State f <*> State g = State (\s -> let (h, s1) = f s; (a, s2) = g s1 in (h a, s2))
instance Monad (State s) where
  State g >>= f = State (\s -> let (a, s1) = g s in runState (f a) s1)
tick :: State Int Int
tick = State (\n -> (n, n + 1))
data Color = Red | Green | Blue deriving (Show, Read, Eq, Ord, Enum, Bounded)
data P = P { px :: Int, py :: Maybe Double } deriving (Show, Read, Eq, Ord)
data Op = Int :+: Int | Neg { arg :: Op } deriving (Show, Eq)
infixl 6 :+:
class Shape a where
  area :: a -> Double
  name :: a -> String
  name _ = "shape"
  describe :: a -> String
  describe x = name x ++ " of area " ++ show (area x)
data Sq = Sq Double
data Ci = Ci Double
instance Shape Sq where { area (Sq x) = x * x; name _ = "square" }
instance Shape Ci where area (Ci r) = pi * r * r
main :: IO ()
main = do
  let t = foldr insert Leaf [5, 2, 8, 1, 9, 3 :: Int]
  print t
  print (sum t, product t, length t, maximum t, elem 8 t)
  print (fmap (* 2) t == t, compare t (fmap (+ 1) t))
  putStrLn (depth (Nest (Nest (Flat [[1, 2], [3 :: Int]]))))
  print (fst (runState (mapM (const tick) "hello") 10))
  print [minBound .. maxBound :: Color]
  print (read "[Red,Blue]" :: [Color])
  print (read " P { px = -3 , py = Just 2.5 }" :: P)
  print (P { px = 1, py = Nothing } < P 1 (Just 0))
  print (Neg (3 :+: (-4)))
  putStrLn (describe (Sq 3)) >> putStrLn (describe (Ci 1))
  print (sequence [Just 1, Just 2, Nothing :: Maybe Int], traverse (\x -> [x, x * 10]) [1, 2 :: Int])
  print (words "a  b c", unwords ["x", "y"], lines "p\nq", zip3 [1 :: Int ..] "ab" [True, False])
  mapM_ print ([minBound, maxBound] :: [Int])
