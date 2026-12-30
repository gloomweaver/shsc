{-# LANGUAGE TemplateHaskell #-}
module Main where
import Language.Haskell.TH
main :: IO ()
main = do
  a <- runQ (tupP [varP (mkName "x")])
  b <- runQ (tupE [litE (integerL 1)])
  print (a, b, TupP [WildP], TupE [Just (LitE (IntegerL 1))])
