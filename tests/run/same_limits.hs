-- Both modules export the same functions.
module Main (main, setAllocationCounter) where

import GHC.Conc
import System.Mem

main :: IO ()
main = enableAllocationLimit >> disableAllocationLimit >> putStrLn "one of each"
