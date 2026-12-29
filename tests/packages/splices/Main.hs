{-# LANGUAGE TemplateHaskell, QuasiQuotes, DataKinds #-}
module Main where
import Data.Int
import Gen
import Language.Haskell.TH

data P = P { px :: Int, py :: [Maybe String] } deriving Show
data S a = A | B a Int | a :*: a

getters ''P

mkEnum "Colour" ["Red", "Green", "Blue"]

infixr 5 +++
(+++) :: [a] -> [a] -> [a]
a +++ b = a ++ b

[d| twice :: (a -> a) -> a -> a
    twice f = f . f
    data Local = Local Int deriving (Show, Eq) |]

[str|some
text|]

swap :: $(pairT [t| Int |]) -> (Int, Int)
swap (a, b) = $(do { let { v = [| (b, a) |] }; v })

isHi :: String -> Bool
isHi [str|hi|] = True
isHi $(litP (stringL "ho")) = True
isHi _ = False

-- Only the splice tells what `b` is.
cast :: (Integral a, Integral b) => (b -> b) -> a -> a
cast f x = fromIntegral (f (fromIntegral x))

main :: IO ()
main = do
  print ($(power 3) (2 :: Int))
  print ($(sel 2 3) ('a', "b", True)); print $(litE (integerL 42)) 
  let p = P 3 [Just "x"]
  print (get_px p, get_py p)
  print [minBound .. maxBound :: Colour]
  print $(conNames ''S)
  print ($$(tpower 4) 3)
  print (cast $$(half (2 :: Int8)) (300 :: Int))
  print (unP2 $$pair, $$([|| Nothing ||]) :: Maybe Int)
  putStrLn [str|quoted "text"
  on two lines|]
  print (twice (+ 1) (5 :: Int), Local 2 == Local 2, Local 7)
  putStrLn fromQuasi
  print (swap (1, 2), map isHi ["hi", "ho", "ha"])
  let f x = $(varE 'px) x + $(if True then [| 1 |] else [| x |]); y = 1
      z = 2
  print (f p + y + z)
  print $(do { loc <- location; stringE (loc_module loc) })
  print ([1] +++ $([| [2] +++ [3 :: Int] |]))
  $(do
      n <- newName "n"
      doE [bindS (varP n) [| pure 'c' |], noBindS [| print $(varE n) |]])
  print $(stringE . pprint =<< [| \x -> (x, "a") |])
