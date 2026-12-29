{-# LANGUAGE DataKinds, DuplicateRecordFields, MagicHash, OverloadedLabels, PatternSynonyms #-}
module Main where

import GHC.OverloadedLabels (IsLabel (..))
import GHC.TypeLits (KnownSymbol, symbolVal)
import Data.Proxy

newtype L = L String deriving (Show)

instance (KnownSymbol s) => IsLabel s L where
  fromLabel = L (symbolVal (Proxy :: Proxy s))

-- Pattern synonyms whose fields have the same names.
pattern One {x} = [x]

pattern Two {x, y} = (x, y)

e :: ([Int], Int)
e = Two {x = One {x = 0}, y = 1}

f :: ([Int], Int) -> ([Int], Int)
f t@(Two {x = One {x = n}, y = m}) = t {x = [n + m], y = m - n}
f t = t

both :: L -> L -> String
both (L a) (L b) = a ++ "," ++ b

main :: IO ()
main = do
  print (f e)
  print [#a, #number17, #do, #Foo, #3, #"199.4", #17a23b, #f'a', #'a', #', #"\"", #привет :: L]
  putStrLn (both #hello#world)
  putStrLn (both #"hello"#"world")
