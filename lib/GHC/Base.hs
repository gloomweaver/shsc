{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE NoImplicitPrelude #-}

module GHC.Base
  ( module GHC.Prim,
    module GHC.Types,
    module GHC.Classes,
    module GHC.CString,
    module GHC.Magic,
    module GHC.Err,
    module GHC.Maybe,
    Semigroup (..),
    Monoid (..),
    Functor (..),
    Applicative (..),
    Monad (..),
    (=<<),
    MonadPlus (..),
    Alternative (..),
    NonEmpty (..),
    MonadFail,
    String,
    Void,
    absurd,
    vacuous,
    (<**>),
    liftA,
    liftA3,
    join,
    when,
    sequence,
    mapM,
    liftM,
    liftM2,
    liftM3,
    liftM4,
    liftM5,
    ap,
    ord,
    unsafeChr,
    otherwise,
    foldr,
    map,
    (++),
    build,
    augment,
    mapFB,
    eqString,
    minInt,
    maxInt,
    id,
    const,
    (.),
    flip,
    ($),
    ($!),
    until,
    asTypeOf,
    assert,
    breakpoint,
    breakpointCond,
    returnIO,
    bindIO,
    thenIO,
    failIO,
    unIO,
    getTag,
    quotInt,
    remInt,
    divInt,
    modInt,
    quotRemInt,
    divModInt,
    shift_mask,
    unsafePtrEquality#,
    reallyUnsafePtrEquality,
    seq,
  )
where

import Control.Applicative ((<**>))
import Control.Exception (assert)
import Control.Monad (liftM4, liftM5)
import Data.Void (Void, absurd, vacuous)
import GHC.CString
import GHC.Classes
import GHC.Err
import GHC.Exts (augment, breakpoint, breakpointCond, build, reallyUnsafePtrEquality, unsafePtrEquality#)
import GHC.Magic
import GHC.Maybe
import GHC.Prim
import GHC.Types
import Shsc.Std (Foldable (foldr))
import Shsc.Std hiding (foldr)

infixr 0 `mapFB`

mapFB :: (elt -> lst -> lst) -> (a -> elt) -> a -> lst -> lst
mapFB c f = \x ys -> c (f x) ys

minInt, maxInt :: Int
minInt = minBound
maxInt = maxBound

returnIO :: a -> IO a
returnIO = return

bindIO :: IO a -> (a -> IO b) -> IO b
bindIO = (>>=)

thenIO :: IO a -> IO b -> IO b
thenIO = (>>)

failIO :: String -> IO a
failIO s = ioError (userError s)

getTag :: a -> Int#
getTag !x = dataToTag# x

quotInt, remInt, divInt, modInt :: Int -> Int -> Int
quotInt = quot
remInt = rem
divInt = div
modInt = mod

quotRemInt, divModInt :: Int -> Int -> (Int, Int)
quotRemInt = quotRem
divModInt = divMod

shift_mask :: Int# -> Int# -> Int#
shift_mask m b = negateInt# (b <# m)
