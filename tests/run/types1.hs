{-# LANGUAGE GHC2024 #-}
{-# LANGUAGE UnboxedTuples, TypeOperators #-}

-- Syntax of types and terms that is only shorthand for what exists already.
module Main (main, pair, type (:*:) (..)) where

infixr 5 :+:
infixr 6 :*:

data (f :+: g) a = L (f a) | R (g a)

data a :*: b = a :*: b deriving (Show, Eq)

data Nat = Z | S Nat

data Vec (n :: Nat) a where
  Nil :: Vec 'Z a
  (:>) :: a -> Vec n a -> Vec ('S n) a

infixr 5 :>

toList :: Vec n a -> [a]
toList Nil = []
toList (x :> xs) = x : toList xs

vhead :: Vec (S n) a -> a
vhead (x :> _) = x

data Tagged (s :: k) a = Tagged a

label :: Tagged "name" Int -> Int
label (Tagged n) = n

three :: Tagged 3 a -> Tagged '[Int, Bool] a
three (Tagged a) = Tagged a

class k `Convert` v where
  convert :: k -> v

instance Int `Convert` String where
  convert = show

nested :: Int :*: Bool :*: Char
nested = 1 :*: True :*: 'c'

both :: (Show a, (Eq a, Ord a)) => a -> a -> String
both a b = show (max a b) ++ show (a == b)

divide :: Int -> Int -> (# Int, Int #)
divide a b = (# a `div` b, a `mod` b #)

none :: Int -> (# #)
none _ = (# #)

pair :: Int -> Int
pair n = case divide n 7 of (# q, r #) -> case none q of (# #) -> q * 100 + r

pick :: Int -> Maybe Int -> String
pick = \cases
  0 _ -> "zero"
  _ (Just n) | n > 5 -> "big"
             | n > 3 -> "middle"
  n m -> show n ++ show m

main :: IO ()
main = do
  print (toList (1 :> 2 :> 3 :> Nil))
  print (vhead ('a' :> Nil))
  print (label (Tagged 4))
  case three (Tagged 'q') of Tagged c -> print c
  putStrLn (convert (5 :: Int))
  print nested
  putStrLn (both 'a' 'b')
  print (pair 100)
  mapM_ (putStrLn . uncurry pick) [(0, Nothing), (1, Just 9), (1, Just 4), (2, Just 1)]
  case R (Just 'x') :: ([] :+: Maybe) Char of
    L l -> print l
    R r -> print r
