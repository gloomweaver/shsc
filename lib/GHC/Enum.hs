{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE NoImplicitPrelude #-}

module GHC.Enum (Bounded (..), Enum (..), boundedEnumFrom, boundedEnumFromThen, toEnumError, fromEnumError, succError, predError) where

import Shsc.Base hiding (predError, succError, toEnumError)

boundedEnumFrom :: (Enum a, Bounded a) => a -> [a]
boundedEnumFrom n = map toEnum [fromEnum n .. fromEnum (maxBound `asTypeOf` n)]

boundedEnumFromThen :: (Enum a, Bounded a) => a -> a -> [a]
boundedEnumFromThen a b
  | j >= i = map toEnum [i, j .. fromEnum (maxBound `asTypeOf` a)]
  | otherwise = map toEnum [i, j .. fromEnum (minBound `asTypeOf` a)]
  where
    i = fromEnum a
    j = fromEnum b

toEnumError :: (Show a) => String -> Int -> (a, a) -> b
toEnumError ty i bnds = errorWithoutStackTrace ("Enum.toEnum{" ++ ty ++ "}: tag (" ++ show i ++ ") is outside of bounds " ++ show bnds)

fromEnumError :: (Show a) => String -> a -> b
fromEnumError ty x = errorWithoutStackTrace ("Enum.fromEnum{" ++ ty ++ "}: value (" ++ show x ++ ") is outside of Int's bounds " ++ show (minBound :: Int, maxBound :: Int))

succError, predError :: String -> a
succError ty = errorWithoutStackTrace ("Enum.succ{" ++ ty ++ "}: tried to take `succ' of maxBound")
predError ty = errorWithoutStackTrace ("Enum.pred{" ++ ty ++ "}: tried to take `pred' of minBound")
