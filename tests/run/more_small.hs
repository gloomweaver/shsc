{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE RankNTypes #-}

module Main where

import Data.Monoid (Sum (..))

-- What a derived instance needs under a quantifier.
newtype Bazaar p a b t = Bazaar (forall f. (Applicative f) => p a (f b) -> f t)
  deriving (Functor)

-- Implicit parameters bound by `where`, seen by all guards.
shown :: (?name :: String) => Int -> String
shown n = ?name ++ show n

pick :: Int -> String
pick n
  | n > 0 = shown n
  | otherwise = shown 0 ++ "!"
  where
    ?name = "p"

-- General without a signature.
plus = (+)

main :: IO ()
main = do
  let Bazaar g = fmap length (Bazaar (\f -> f 'x')) :: Bazaar (->) Char String Int
  print (g (\c -> Just [c, c]))
  putStrLn (pick 3 ++ pick (-3))
  print (plus 1 (2 :: Int), plus 0.5 (1 :: Double))
  print (read "(1,'a',\"b\",True)" :: (Int, Char, String, Bool))
  print (read " ( 1 , 2,3 ,4,5,6,(7,8)) " :: (Int, Int, Int, Int, Int, Int, (Int, Int)))
  print (("a", [1 :: Int], Sum (2 :: Int), "x") <> ("b", [2], 3, "y") <> mempty)
  print (("a", "b", "c", "d", "e") <> ("1", "2", "3", "4", "5"))
