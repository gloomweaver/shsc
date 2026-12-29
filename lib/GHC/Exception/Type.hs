{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE NoImplicitPrelude #-}

module GHC.Exception.Type (Exception (..), SomeException (..), ArithException (..), divZeroException, overflowException, underflowException, ratioZeroDenomException) where

import Shsc.Base

divZeroException, overflowException, underflowException, ratioZeroDenomException :: SomeException
divZeroException = toException DivideByZero
overflowException = toException Overflow
underflowException = toException Underflow
ratioZeroDenomException = toException RatioZeroDenominator
