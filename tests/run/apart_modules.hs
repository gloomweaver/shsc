{-# LANGUAGE DisambiguateRecordFields, DuplicateRecordFields, OverloadedRecordDot #-}
module Main where
import Twins.A
import Twins.B
label :: Node -> String
label n = "<" ++ n.label ++ ">"
main :: IO ()
main = do
  putStrLn (a ++ b)
  putStrLn (label (Node {size = 1, label = "l"}))
  let n = (Node 1 "k") {label = "m"}
  putStrLn (label n)
