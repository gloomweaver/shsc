module Main where
import Parser
main :: IO ()
main = mapM_ (print . calc) ["1 + 2 * 3", "(1 + 2) * 3 # note", "100 / 7 - 2 - 1"]
