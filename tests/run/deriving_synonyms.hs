{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE UnboxedTuples #-}

module Main (main) where

import Synonyms.Pairs (Both, Decl)
import qualified Synonyms.Pairs as P

-- The parameter is not the last argument of what these synonyms stand for, or is deeper in it.
data D s a = D (Decl s a) (P.Tagged a) | E {fields :: P.Fields a}
  deriving (Show, Functor, Foldable, Traversable)

newtype M s a = M (Int -> s -> Both s a)
  deriving (Functor)

run :: M s a -> s -> (s, a)
run (M f) s = case f 1 s of (# t, a #) -> (t, a)

main :: IO ()
main = do
  let d = D (Right (1, [Just 2, Nothing])) (3, [Just 4]) :: D Char Int
  print (fmap (* 2) d)
  print (sum d, length (E [Just 'a', Nothing, Just 'b'] :: D () Char))
  print (traverse (\x -> if x > 1 then Just (show x) else Nothing) d)
  print (run (fmap show (M (\n s -> (# s ++ "!", n + length s #)))) "abc")
