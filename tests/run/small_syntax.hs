{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LiberalTypeSynonyms #-}
{-# LANGUAGE PostfixOperators #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main ((~~), main) where

import qualified Data.Char as Char

(~~) :: Int -> Int -> [Int]
a ~~ b = [a .. b]

-- A synonym as the argument of another.
type Walk t = forall a b. (a -> b) -> t a -> t b

type Both x a = (x, Maybe a)

type Tag a = Both String a

walk :: Walk Tag
walk f (s, m) = (s, fmap f m)

walk' :: Walk (Both Int)
walk' f (n, m) = (n + 1, fmap f m)

(!) :: Int -> Integer
(!) n = product [1 .. fromIntegral n]

check :: forall a. (Show a) => Bool -> a -> Int -> String
check up x n = shown x ++ pick 'q'
  where
    shown :: a -> String
    !shown = (if up then map Char.toUpper else id) . show
    pick :: Char -> String
    !pick = replicate n

data P = P {px :: Int, py :: Int} deriving (Show)

count :: Int -> IO Int
count n = do
  let m = n * 2

  {-# SCC "adding" #-} if m > 3
    then pure (m + 1)
    else pure m

main :: IO ()
main = do
  print (2 ~~ 5)
  print (walk (+ 1) ("a", Just 1), walk' not (1, Just True))
  print (5 !)
  putStrLn (check True (Just 'x') 2)
  mapM count [1, 2] >>= print
