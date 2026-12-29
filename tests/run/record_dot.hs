{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Fields as @r.x@, labels as @#x@, and the class `HasField`.
import Data.List (sortOn)
import GHC.OverloadedLabels
import GHC.Records
import GHC.TypeLits
import Data.Proxy

data Point = Point {x :: Int, y :: Int} deriving (Show)

data Line a = Line {from, to :: Point, tag :: a} | Dot {from :: Point, tag :: a} deriving (Show)

newtype Box a = Box {inside :: a}

data Person = Person {name :: String, age :: Int, home :: Box Point}

data Pet = Pet {name :: String, owner :: Person}

-- | A field that is computed.
instance HasField "norm" Point Int where
  getField p = abs p.x + abs p.y

sumX :: (HasField "x" r Int) => [r] -> Int
sumX rs = sum (map (.x) rs)

newtype Label = Label String deriving (Show)

instance (KnownSymbol s) => IsLabel s Label where
  fromLabel = Label (symbolVal (Proxy :: Proxy s))

instance (IsLabel s Label) => IsLabel s (Int -> (Label, Int)) where
  fromLabel n = (fromLabel @s, n)

main :: IO ()
main = do
  let p = Point 3 (-4)
      l = Line {from = p, to = Point 1 2, tag = "t"}
      ann = Person {name = "Ann", age = 40, home = Box p}
      pet = Pet {name = "Rex", owner = ann}
  print (p.x, p.y, p.norm, l.to.x + 1, l.tag, (Dot p 'c').tag)
  putStrLn (pet.name ++ " of " ++ pet.owner.name)
  print pet.owner.home.inside.norm
  print (map (.from.y) [l, l {from = Point 0 9}])
  print (sumX [p, l.to], getField @"age" ann)
  print (map (.x) (sortOn (.norm) [p, l.to]))
  print (f p.x (g . h) p.y)
  print (#foo :: Label, #bar' (3 :: Int) :: (Label, Int))
  where
    f a k b = k a + b
    g = (* 2)
    h = (+ 1)
