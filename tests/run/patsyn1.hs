{-# LANGUAGE PatternSynonyms, ViewPatterns, GADTs, ScopedTypeVariables, RankNTypes, RecordWildCards, NamedFieldPuns #-}
module Main where

import qualified Data.Map as M
import Data.Maybe (isJust)

-- both ways, without signatures
pattern Zero = 0
pattern Pair x y = (x, y)
pattern Head x <- x : _
pattern x :> y = (x, y)
infixr 5 :>

data Expr = Lit Int | Bin Char Expr Expr deriving (Show, Eq)

pattern Add :: Expr -> Expr -> Expr
pattern Add a b = Bin '+' a b
pattern Mul a b = Bin '*' a b
{-# COMPLETE Lit, Add, Mul #-}

eval :: Expr -> Int
eval (Lit n) = n
eval (Add a b) = eval a + eval b
eval (Mul a b) = eval a * eval b
eval _ = error "eval"

simp :: Expr -> Expr
simp (Add (Lit Zero) e) = simp e
simp (Mul (Lit 1) e) = simp e
simp (Bin o a b) = Bin o (simp a) (simp b)
simp e = e

-- explicitly in both directions
pattern Even :: Int -> Int
pattern Even h <- (halve -> Just h)
  where
    Even h = 2 * h

halve :: Int -> Maybe Int
halve n | even n = Just (n `div` 2)
        | otherwise = Nothing

pattern StrictJust :: a -> Maybe a
pattern StrictJust a <- Just !a where
  StrictJust !a = Just a

pattern Neg :: (Num a, Ord a) => a -> a
pattern Neg n <- (neg -> Just n) where
  Neg n | n > 0 = negate n
        | otherwise = n

neg :: (Num a, Ord a) => a -> Maybe a
neg x = if x < 0 then Just (negate x) else Nothing

-- records
pattern Point :: a -> b -> (a, b)
pattern Point { px, py } = (px, py)

-- a context of the pattern, and types that it brings
data Showable where
  MkShowable :: Show a => a -> Showable

pattern Sh :: () => Show a => a -> Showable
pattern Sh x = MkShowable x

data T a where
  TInt :: Int -> T Int
  TBool :: Bool -> T Bool

pattern I :: () => (a ~ Int) => Int -> T a
pattern I n = TInt n

unT :: T a -> a
unT (I n) = n + 1
unT (TBool b) = not b

pattern Known :: (Ord k, Show v) => String -> M.Map k v
pattern Known s <- (show . M.elems -> s)

infixl 6 `Plus`
pattern a `Plus` b = Add a b

-- one in terms of another
pattern Nested n <- (depth -> n)
depth :: Expr -> Int
depth (Bin _ a b) = 1 + max (depth a) (depth b)
depth _ = 0
pattern Nested2 a b <- Bin _ (Nested a) (Nested b)

count :: [Int] -> Int
count xs = length [() | Even _ <- xs]

main :: IO ()
main = do
  print (eval (Add (Lit 2) (Mul (Lit 3) (Lit 4))))
  print (simp (Add (Lit 0) (Mul (Lit 1) (Lit 7))))
  print (map (\x -> case x of { Even h -> h; n -> -n }) [1 .. 6], Even 21)
  print (Neg 3 :: Int, Neg 2.5 :: Double, [n | Neg n <- [1, -2, 3, -4 :: Integer]])
  let p = Point { px = 1 :: Int, py = "y" }
  print (px p, py p, p { px = 'c' }, p { py = () })
  let Point { py = q } = p
      f Point { .. } = (py, px)
  print (q, f p)
  print (case "abc" of { Head c -> c; _ -> '?' }, case "" of { Head c -> c; _ -> '?' })
  print [case s of Sh x -> show x | s <- [Sh 'x', Sh [1, 2 :: Int], Sh (Just True)]]
  print (unT (I 4), unT (TBool True))
  putStrLn (case M.fromList [(1 :: Int, 'a'), (2, 'b')] of Known s -> s)
  print (1 :> 'a' :> "z", case 1 :> 2 :> 3 of a :> b :> c -> a + b + c)
  print (Lit 1 `Plus` Lit 2 `Plus` Lit 3)
  print [(a, b) | Nested2 a b <- [Lit 1 `Plus` Lit 2 `Plus` Lit 3]]
  print (Zero :: Int, Zero :: Double, isJust (StrictJust 'x'), count [1 .. 9])
  print (case Just 'q' of { StrictJust c -> c; _ -> ' ' }, map (Pair 'k') [Zero, 1 :: Int])
