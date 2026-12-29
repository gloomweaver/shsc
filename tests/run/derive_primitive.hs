{-# LANGUAGE CPP #-}
{-# LANGUAGE MagicHash #-}

-- Derived instances for fields of primitive types that have another name, and macros
-- whose arguments have parentheses in strings, as in what happy writes.
module Main where

import GHC.Exts

#define TRACE(s)    {- nothing -}
#define NEXT(n,m)   (n + m)

type Number = Int#
type Same = Number

data Action = Fail | Reduce Number | Shift Same Char# deriving (Eq, Ord, Show)

step :: Int -> Int
step x
  | x > 1 -- (a comment
  = TRACE("cannot, (go: (\n" ++ show (x) ++ "\"(")
    NEXT(length "a,(b",x)
  | otherwise
  = TRACE(")") x

main :: IO ()
main = do
  print [Fail, Reduce 3#, Shift (-4#) 'x'#]
  print (Reduce 3# == Reduce 3#, compare (Reduce 3#) (Reduce 2#), Fail < Reduce 1#)
  print (map step [1, 2])
