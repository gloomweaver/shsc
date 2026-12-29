{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE ParallelListComp #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UnicodeSyntax #-}

module Main where

import Families.Lib (size)
import qualified Families.Lib as L

data instance L.Store Bool = Bits Int Int

instance L.Stored Bool where
  put l = Bits (length (filter id l)) (length l)
  size (Bits _ n) = n

swap :: (a, b) ⊸ (b, a)
swap (a, b) = (b, a)

twice ∷ (a %1 -> a) → a ⊸ a
twice f x = f (f x)

other :: Bool ⊸ Bool
other True = False
other False = True

main :: IO ()
main = do
  print (size (L.put [True, False, True]))
  print (swap (1 :: Int, 'x'), twice other True)
  print [(a, b, c) | a <- [1 :: Int ..], odd a | (b, _) <- zip "abcd" [()  | _ <- "xyz"], let d = b | c <- [True, False, True, True]]
