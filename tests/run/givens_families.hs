{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Data.Kind

data Dict c where Dict :: (c) => Dict c

class HasDict c e | e -> c where evidence :: e -> Dict c

instance HasDict a (Dict a) where evidence = id

infixl 1 \\

(\\) :: (HasDict c e) => ((c) => r) -> e -> r
r \\ e = case evidence e of Dict -> r

type family F a

class U a where u :: a -> Int

h1 :: forall a. Dict (U (F a))
h1 = undefined

h2 :: forall a. Dict (F a ~ Maybe a)
h2 = undefined

f1, f2, f3 :: forall a. F a -> Int
f1 x = u x \\ h1 @a
f2 x = u x \\ h2 @a \\ h1 @a
f3 x = u x \\ h1 @a \\ h2 @a

main :: IO ()
main = print 1
