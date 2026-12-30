{-# LANGUAGE GHC2021 #-}

module Main where

ctl :: ((forall a. (Show a) => [a] -> String) -> r) -> r
ctl k = k show

main :: IO ()
main = putStrLn (ctl (\(run :: [b] -> String) -> run "x" ++ run "y"))
