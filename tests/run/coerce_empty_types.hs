module Main where

import Data.Coerce (coerce)
import Data.Kind (Type)

data E (p :: Type)

data F (p :: Type) = F Int

v :: E p -> E q
v = coerce

w :: F p -> F q
w = coerce

main :: IO ()
main = case w (F 3 :: F Char) of F n -> print n
