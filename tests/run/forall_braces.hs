{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Main where

import Data.Typeable

f :: forall {a} b. (Show a, Read b, Show b) => a -> String -> String
f x s = show x ++ show (read s :: b)

g :: forall {a}. (Show a) => a -> forall {b} c. (Show b, Typeable c) => b -> Proxy c -> String
g x y p = show x ++ show y ++ show (typeRep p)

main :: IO ()
main = do
  putStrLn (f @Int 'x' "12")
  putStrLn (f @[Bool] () "[True]")
  putStrLn (g 'x' @Int 'y' Proxy)
