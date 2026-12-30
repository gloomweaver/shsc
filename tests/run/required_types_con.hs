{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RequiredTypeArguments #-}

-- Constructors with types as arguments, and types that look like expressions. GHC 9.10 has neither.
module Main where

data T a where
  Typed :: forall a -> (Show a) => a -> T a
  (:@) :: forall a -> a -> T a

shown :: T a -> String
shown (Typed _ x) = show x
shown (_ :@ _) = "?"

next :: T Int -> Int
next (Int :@ n) = n + 1
next (Typed a n) = (n :: a) + 2

same :: forall a. T a -> a
same (Typed a x) = x :: a
same (a :@ x) = x :: a

idv :: forall a -> a -> a
idv _ x = x

main :: IO ()
main = do
  putStrLn (shown (Typed (type (Int, Bool)) (1, True)) ++ shown (Typed String "x"))
  print (same (Int :@ 3), same (Typed Bool True))
  print (idv (Int -> Int) (+ 1) 2, next (Int :@ 5), next (Typed _ 5))
