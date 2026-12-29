{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnboxedTuples #-}

module Main where

import Data.Functor.Classes
import Data.Kind
import GHC.Exts

newtype N = MkN {unMkN :: forall a. (Show a) => a -> String}

f :: Int -> forall a. (Show a) => a -> forall b. (Show b) => b -> String
f n a b = show n ++ show a ++ show b

app :: Bool -> String
app = unMkN (MkN show) @Bool

data a ! b = a :! b deriving (Show)

infixr 0 !

data P a b = MkP (a ! b) !Int !(Bool ! Bool) deriving (Show)

data T (n :: k) = MkT

data D1 n = T @Type n :| ()

pair :: Int# -> (#,#) Int# Int#
pair i = (#,#) i i

two :: (Int, Int :: Type)
two = case pair 3# of (#,#) a b -> (I# a, I# b)

newtype Par a b = Par (a, b)
  deriving
    (Eq)
    via (a, b) ::
          Type

(~~>) :: a -> b -> (a, b)
x ~~> y = (x, y)

main :: IO ()
main = do
  putStrLn (unMkN (MkN show) 'x')
  putStrLn (f 1 'c' True)
  putStrLn (f 1 @Char 'c' @Int 5)
  putStrLn (app True)
  print (MkP (1 :! 'c') 2 (True :! False))
  print two
  print (Par (1, 2) == Par (1, 2))
