{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE ViewPatterns #-}

module GHC.Integer.Logarithms (wordLog2#, integerLog2#, integerLogBase#) where

import qualified GHC.Num.Integer as I
import GHC.Prim
import Shsc.Std (Integer)

wordLog2# :: Word# -> Int#
wordLog2# w = 63# -# word2Int# (clz# w)

integerLog2# :: Integer -> Int#
integerLog2# a = word2Int# (I.integerLog2# a)

integerLogBase# :: Integer -> Integer -> Int#
integerLogBase# b a = word2Int# (I.integerLogBase# b a)
