{-# LANGUAGE NoImplicitPrelude #-}

module Text.Show (Show (..), ShowS, shows, showChar, showString, showParen, showListWith) where

import Shsc.Base

showListWith :: (a -> ShowS) -> [a] -> ShowS
showListWith = showList__
