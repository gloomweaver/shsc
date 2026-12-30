module Main where

import Text.PrettyPrint
import Prelude hiding ((<>))

main :: IO ()
main = putStrLn (render (lbrack <> text "a" <> rbrack <+> lbrace))
