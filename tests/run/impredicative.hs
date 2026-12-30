{-# LANGUAGE ImpredicativeTypes #-}

-- Types with quantifiers inside of other types.
module Main where

type Id = forall a. a -> a

ids :: [Id]
ids = [id, \x -> x]

auto :: Id -> Id
auto = id

self :: Id -> Id
self x = (x :: Id -> Id) x

both :: Id -> (Int, Char)
both f = (f 1, f 'x')

named :: Maybe (forall a. (Show a) => a -> String)
named = Just (\x -> show x ++ "!")

use :: Maybe (forall a. (Show a) => a -> String) -> [String]
use (Just f) = [f 'c', f True]
use Nothing = []

revapp :: a -> (a -> b) -> b
revapp x f = f x

main :: IO ()
main = do
  print (head ids 'c', head ids True, length (tail ids))
  print (map both ids)
  print (both (auto id), both (self id))
  print (use named, use Nothing)
  print (revapp id both, both $ head ids)
  print (map (\(f :: Id) -> f 'z') (id : ids))
