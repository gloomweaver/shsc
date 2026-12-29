{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE UnboxedTuples #-}

module GHC.Show (Show (..), ShowS, shows, showChar, showString, showMultiLineString, showParen, showListWith, showCommaSpace, showList__, showLitChar, showLitString, protectEsc, intToDigit, showSignedInt, appPrec, appPrec1, showSpace, asciiTab) where

import Shsc.Base

appPrec, appPrec1 :: Int
appPrec = 10
appPrec1 = 11

showSpace, showCommaSpace :: ShowS
showSpace = \xs -> ' ' : xs
showCommaSpace = showString ", "

showListWith :: (a -> ShowS) -> [a] -> ShowS
showListWith = showList__

showSignedInt :: Int -> Int -> ShowS
showSignedInt = showsPrec

showMultiLineString :: String -> [String]
showMultiLineString str = go '"' str
  where
    go ch s = case break (== '\n') s of
      (l, _ : s'@(_ : _)) -> (ch : showLitString l "\\n\\") : go '\\' s'
      (l, "\n") -> [ch : showLitString l "\\n\""]
      (l, _) -> [ch : showLitString l "\""]
