{-# LANGUAGE OverloadedStrings #-}

import Data.String

newtype B = B String deriving (Eq, Show)

instance IsString B where fromString s = B ('<' : s ++ ">")

f :: Int -> B
f 0 = "zero"
f _ = B "?"

g :: B -> Int
g "one" = 1
g "two" = 2
g _ = 0

h :: (Eq a, IsString a) => a -> a
h "x" = "y"
h a = a

data T = T {name :: String} deriving (Show)

main :: IO ()
main = do
  print (f 0, f 1)
  print (map g ["one", "two", B "two"])
  print (h (B "<x>"), h "x" == ("y" :: String), h (B "q"))
  putStrLn ("plain " ++ show (T "n"))
  mapM_ putStrLn ["a", "b" <> "c"]
  print (case words "x y" of ["x", r] -> r; _ -> "none")
  print (lookup "k" [("k" :: B, 'v')])
