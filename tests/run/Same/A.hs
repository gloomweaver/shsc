{-# LANGUAGE DeriveDataTypeable #-}
module Same.A where

import Data.Data (Data)

data T = MkT Int | Pair T [Maybe Bool]
  deriving (Show, Data)
