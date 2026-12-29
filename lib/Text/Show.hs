{-# LANGUAGE NoImplicitPrelude #-}
module Text.Show (Show(..), ShowS, shows, showChar, showString, showParen, showListWith) where
import Shc.Base

showListWith :: (a -> ShowS) -> [a] -> ShowS
showListWith = showList__
