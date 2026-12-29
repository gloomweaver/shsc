{-# LANGUAGE PatternSynonyms, ViewPatterns #-}
module Main where
pattern One x <- Just x
pattern Few :: Int -> Int -> (Int, Int, Int)
pattern Few a b = (a, b, 0)
pattern Bad :: Int -> Bool
pattern Bad a <- Just a
pattern Num2 a = (a, 'c')
h = Few 1 'c' + 1
k (Num2 a) = not a
k (Num2 'c') = True
main = return ()
