{-# LANGUAGE DataKinds #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE TypeFamilies #-}

-- Types as ordinary arguments.
module Main where

import Data.Kind (Type)
import Data.Proxy
import Data.Typeable
import Foreign.Storable
import GHC.TypeLits

idv :: forall a -> a -> a
idv t x = x :: t

sizeOfVis :: forall a -> (Storable a) => Int
sizeOfVis (type t) = sizeOf (undefined :: t)

symbolValVis :: forall s -> (KnownSymbol s) => String
symbolValVis s = symbolVal (Proxy :: Proxy s)

(++.) :: String -> forall (s :: Symbol) -> (KnownSymbol s) => String
s1 ++. s2 = s1 ++ symbolValVis s2

infixr 5 ++.

withSymbol :: String -> (forall s -> (KnownSymbol s) => r) -> r
withSymbol str k = case someSymbolVal str of SomeSymbol (Proxy :: Proxy s) -> k s

name :: forall a -> (Typeable a) => String
name t = show (typeRep (Proxy @t))

class Named a where
  called :: forall b -> (Typeable b, a ~ b) => Int -> String

instance Named Bool where
  called b n = name b ++ show n

both :: forall a b -> (Read a, Show a, Read b, Show b) => String -> (a, b)
both a b s = (read s :: a, read s :: b)

main :: IO ()
main = do
  print (idv Int 42, idv Double 42, idv (type [Int]) [1, 2], idv (Maybe _) (Just 'x'))
  print (idv (type (Int -> Int)) (+ 1) 2)
  print (sizeOfVis Int, sizeOfVis (type Char), sizeOfVis Bool)
  putStrLn (symbolValVis "hello" ++. " world")
  putStrLn (withSymbol "abc" $ \s -> symbolValVis s ++ show (length (symbolValVis s)))
  putStrLn (name (Either Int String) ++ name Maybe)
  putStrLn (called Bool 3)
  print (both Int Double "12")
  print (natVal (Proxy @3) + symbolLength "four")
  where
    symbolLength :: forall s -> (KnownSymbol s) => Integer
    symbolLength s = toInteger (length (symbolVal (Proxy @s)))
