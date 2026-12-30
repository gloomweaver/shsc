{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeApplications #-}

module Main where

bind :: (Functor f) => f a -> (f (Maybe a, Maybe s), Int)
bind x = (fmap (\a -> (Just a, Nothing)) x, 3)

use :: (Functor f) => (forall s. (Show s) => f (Maybe a, Maybe s) -> Int) -> f a -> Int
use f as = f @Int vs + f @Bool vs + b
  where
    (vs, b) = bind as

main :: IO ()
main = print (use length "abc")
