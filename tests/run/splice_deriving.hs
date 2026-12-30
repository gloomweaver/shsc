{-# LANGUAGE TemplateHaskell, DerivingVia, StandaloneDeriving #-}
module Main where
import Data.Monoid
newtype A = A Int deriving Show
$([d| deriving via (Sum Int) instance Semigroup A
      deriving via (Sum Int) instance Monoid A
      deriving stock instance Eq A
      deriving instance Ord A |])
main :: IO ()
main = print (A 1 <> A 2 <> mempty) >> print (A 1 < A 2)
