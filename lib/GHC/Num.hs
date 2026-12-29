{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE ViewPatterns #-}

module GHC.Num (Num (..), subtract, quotRemInteger, module GHC.Num.Integer, module GHC.Num.Natural) where

import GHC.Num.Integer
import GHC.Num.Natural
import Shsc.Base (Num (..), subtract)

quotRemInteger :: Integer -> Integer -> (# Integer, Integer #)
quotRemInteger = integerQuotRem#
