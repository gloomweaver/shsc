{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE TypeFamilies #-}

-- List syntax for other types.
module Main where

import Data.Array.Byte (ByteArray)
import Data.List.NonEmpty (NonEmpty)
import GHC.IsList (IsList (..))

newtype Bag = Bag [Int] deriving (Show, Eq)

instance IsList Bag where
  type Item Bag = Int
  fromList = Bag . reverse
  fromListN n l = Bag (n : l)
  toList (Bag l) = l

f :: Bag -> String
f [] = "empty"
f [_, x] = "two, " ++ show x
f [1, _, _] = "starts with one"
f _ = "other"

main :: IO ()
main = do
  print ([1, 2, 3] :: Bag, [1 .. 4] :: Bag, [5, 3 .. 0] :: Bag)
  print (map f [Bag [], Bag [1, 7], [9, 9], Bag [1, 2, 3]])
  let a = [1, 2, 255] :: ByteArray
  print (a, a <> [7], mconcat [a, a], a < [1, 2], compare a [1, 3, 0], a == [1, 2, 255], mempty :: ByteArray)
  print (['a', 'b'] :: NonEmpty Char, length ("xy" :: String), sum ([1, 2] :: [Int]))
