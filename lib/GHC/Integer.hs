{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE ViewPatterns #-}

-- | The older names.
module GHC.Integer (Integer, plusInteger, minusInteger, timesInteger, quotInteger, remInteger, divInteger, modInteger, andInteger, orInteger, xorInteger, gcdInteger, lcmInteger, eqInteger, eqInteger#, neqInteger, neqInteger#, leInteger, leInteger#, ltInteger, ltInteger#, gtInteger, gtInteger#, geInteger, geInteger#, absInteger, negateInteger, signumInteger, complementInteger, compareInteger, divModInteger, quotRemInteger, smallInteger, wordToInteger, integerToInt, integerToWord, shiftLInteger, shiftRInteger, testBitInteger, bitInteger, popCountInteger, hashInteger, doubleFromInteger, floatFromInteger, encodeDoubleInteger, encodeFloatInteger, decodeDoubleInteger) where

import qualified GHC.Num.Integer as I
import GHC.Prim
import Shsc.Std (Bool, Integer, Ordering, isTrue#)

plusInteger :: Integer -> Integer -> Integer
plusInteger = I.integerAdd

minusInteger :: Integer -> Integer -> Integer
minusInteger = I.integerSub

timesInteger :: Integer -> Integer -> Integer
timesInteger = I.integerMul

quotInteger :: Integer -> Integer -> Integer
quotInteger = I.integerQuot

remInteger :: Integer -> Integer -> Integer
remInteger = I.integerRem

divInteger :: Integer -> Integer -> Integer
divInteger = I.integerDiv

modInteger :: Integer -> Integer -> Integer
modInteger = I.integerMod

andInteger :: Integer -> Integer -> Integer
andInteger = I.integerAnd

orInteger :: Integer -> Integer -> Integer
orInteger = I.integerOr

xorInteger :: Integer -> Integer -> Integer
xorInteger = I.integerXor

gcdInteger :: Integer -> Integer -> Integer
gcdInteger = I.integerGcd

lcmInteger :: Integer -> Integer -> Integer
lcmInteger = I.integerLcm

eqInteger :: Integer -> Integer -> Bool
eqInteger = I.integerEq

eqInteger# :: Integer -> Integer -> Int#
eqInteger# = I.integerEq#

neqInteger :: Integer -> Integer -> Bool
neqInteger = I.integerNe

neqInteger# :: Integer -> Integer -> Int#
neqInteger# = I.integerNe#

leInteger :: Integer -> Integer -> Bool
leInteger = I.integerLe

leInteger# :: Integer -> Integer -> Int#
leInteger# = I.integerLe#

ltInteger :: Integer -> Integer -> Bool
ltInteger = I.integerLt

ltInteger# :: Integer -> Integer -> Int#
ltInteger# = I.integerLt#

gtInteger :: Integer -> Integer -> Bool
gtInteger = I.integerGt

gtInteger# :: Integer -> Integer -> Int#
gtInteger# = I.integerGt#

geInteger :: Integer -> Integer -> Bool
geInteger = I.integerGe

geInteger# :: Integer -> Integer -> Int#
geInteger# = I.integerGe#

absInteger :: Integer -> Integer
absInteger = I.integerAbs

negateInteger :: Integer -> Integer
negateInteger = I.integerNegate

signumInteger :: Integer -> Integer
signumInteger = I.integerSignum

complementInteger :: Integer -> Integer
complementInteger = I.integerComplement

compareInteger :: Integer -> Integer -> Ordering
compareInteger = I.integerCompare

divModInteger :: Integer -> Integer -> (# Integer, Integer #)
divModInteger = I.integerDivMod#

quotRemInteger :: Integer -> Integer -> (# Integer, Integer #)
quotRemInteger = I.integerQuotRem#

smallInteger :: Int# -> Integer
smallInteger = I.integerFromInt#

wordToInteger :: Word# -> Integer
wordToInteger = I.integerFromWord#

integerToInt :: Integer -> Int#
integerToInt = I.integerToInt#

integerToWord :: Integer -> Word#
integerToWord = I.integerToWord#

shiftLInteger :: Integer -> Int# -> Integer
shiftLInteger a n = I.integerShiftL# a (int2Word# n)

shiftRInteger :: Integer -> Int# -> Integer
shiftRInteger a n = I.integerShiftR# a (int2Word# n)

testBitInteger :: Integer -> Int# -> Bool
testBitInteger a n = isTrue# (I.integerTestBit# a (int2Word# n))

bitInteger :: Int# -> Integer
bitInteger n = I.integerBit# (int2Word# n)

popCountInteger :: Integer -> Int#
popCountInteger = I.integerPopCount#

hashInteger :: Integer -> Int#
hashInteger = I.integerToInt#

doubleFromInteger :: Integer -> Double#
doubleFromInteger = I.integerToDouble#

floatFromInteger :: Integer -> Float#
floatFromInteger = I.integerToFloat#

encodeDoubleInteger :: Integer -> Int# -> Double#
encodeDoubleInteger = I.integerEncodeDouble#

encodeFloatInteger :: Integer -> Int# -> Float#
encodeFloatInteger = I.integerEncodeFloat#

decodeDoubleInteger :: Double# -> (# Integer, Int# #)
decodeDoubleInteger = I.integerDecodeDouble#
