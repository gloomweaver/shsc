{-# LANGUAGE FunctionalDependencies, DefaultSignatures, DerivingVia #-}
module Main where
import Data.Coerce
class C a b | a -> b where c :: a -> b
instance C Int Bool where c = even
a = c (1 :: Int) + (2 :: Int)
instance C Int Char where c _ = 'x'
b = coerce (1 :: Int) :: Bool
class P a where { p :: a -> String; default p :: Show a => a -> String; p = show }
data T = T
instance P T
newtype A = A Int deriving Show via Bool
f :: Coercible a b => [a] -> [b]
f = coerce
g :: [a] -> [b]
g = coerce
main = return ()
