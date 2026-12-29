{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RebindableSyntax #-}

module Main where

import Data.String (IsString (..))
import Prelude hiding (fromInteger, (>>), (>>=))
import qualified Prelude as P

newtype Doc = Doc String

instance IsString Doc where fromString s = Doc ("<" ++ s ++ ">")

instance Semigroup Doc where Doc a <> Doc b = Doc (a ++ b)

text :: Doc -> String
text (Doc s) = s

class Number a where number :: Integer -> a

instance Number Int where number n = P.fromInteger n + P.fromEnum 'd'

instance Number Integer where number n = n

fromInteger :: (Number a) => Integer -> a
fromInteger = number

ifThenElse :: Int -> a -> a -> a
ifThenElse n a b = case compare n (P.fromEnum 'd') of
  EQ -> b
  _ -> a

name :: Int -> String
name 1 = P.id "one"
name 2 = P.id "two"
name _ = P.id "many"

doc :: Doc
doc = do
  "a"
  part "b"
  "c"
  where
    (>>) = (<>)
    part d = d <> "!"

main :: IO ()
main = do
  putStrLn (text doc)
  print (5 :: Int, 5 :: Integer)
  putStrLn (name 1)
  putStrLn (name 7)
  putStrLn (if 0 then P.id "yes" else P.id "no")
  putStrLn (if 3 then P.id "yes" else P.id "no")
  where
    a >> b = a P.>>= \_ -> b
