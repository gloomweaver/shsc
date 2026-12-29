{-# LANGUAGE PatternSynonyms, ViewPatterns #-}
module Main where
pattern One x <- Just x
pattern Gone :: Int
pattern Lost x y = Just x
pattern More <- Just z
pattern Where x <- [x] where
  Other x = [x]
f = One 'c'
g (One x y) = 2
main = return ()
