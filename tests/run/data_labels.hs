{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE KindSignatures #-}

module Main where

import Data.Data

data Label = Scheme | Host

newtype Text' (l :: Label) = Text' String deriving (Show, Data)

data Uri = Uri (Text' 'Scheme) (Text' 'Host) deriving (Show, Data)

size :: (Typeable l) => Text' l -> Int
size = length . gmapQ (const ())

main :: IO ()
main = print (toConstr (Uri (Text' "a") (Text' "b")), size (Text' "x" :: Text' 'Host))
