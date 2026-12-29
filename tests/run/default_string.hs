{-# LANGUAGE OverloadedStrings #-}

import Data.Functor

f :: Maybe Int -> String
f p = "x" ++ show (p $> "txn")

main = putStrLn (f (Just 1))
