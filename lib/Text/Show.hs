{-# LANGUAGE NoImplicitPrelude #-}
module Text.Show (Show(..), ShowS, shows, showChar, showString, showParen, showListWith) where
import Ghs.Base

showListWith :: (a -> ShowS) -> [a] -> ShowS
showListWith = showList__
