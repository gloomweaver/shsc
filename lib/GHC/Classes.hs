{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE NoImplicitPrelude #-}

module GHC.Classes (Eq (..), Ord (..), (&&), (||), not, eqInt, neInt, gtInt, geInt, ltInt, leInt, compareInt, compareInt#, eqWord, neWord, gtWord, geWord, ltWord, leWord, compareWord, compareWord#, eqChar, neChar, eqFloat, eqDouble, IP (..), divInt#, modInt#, divModInt#) where

import GHC.Prim
import Shsc.Base (IP (..))
import Shsc.Std

eqInt, neInt, gtInt, geInt, ltInt, leInt :: Int -> Int -> Bool
eqInt = (==)
neInt = (/=)
gtInt = (>)
geInt = (>=)
ltInt = (<)
leInt = (<=)

compareInt :: Int -> Int -> Ordering
compareInt = compare

compareInt# :: Int# -> Int# -> Ordering
compareInt# a b = compare (I# a) (I# b)

eqWord, neWord, gtWord, geWord, ltWord, leWord :: Word -> Word -> Bool
eqWord = (==)
neWord = (/=)
gtWord = (>)
geWord = (>=)
ltWord = (<)
leWord = (<=)

compareWord :: Word -> Word -> Ordering
compareWord = compare

compareWord# :: Word# -> Word# -> Ordering
compareWord# a b = compare (W# a) (W# b)

eqChar, neChar :: Char -> Char -> Bool
eqChar = (==)
neChar = (/=)

eqFloat :: Float -> Float -> Bool
eqFloat = (==)

eqDouble :: Double -> Double -> Bool
eqDouble = (==)

divInt#, modInt# :: Int# -> Int# -> Int#
divInt# a b = case div (I# a) (I# b) of I# c -> c
modInt# a b = case mod (I# a) (I# b) of I# c -> c

divModInt# :: Int# -> Int# -> (# Int#, Int# #)
divModInt# a b = (# divInt# a b, modInt# a b #)
