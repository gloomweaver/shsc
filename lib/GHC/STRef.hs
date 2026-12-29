{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}

module GHC.STRef (STRef (..), newSTRef, readSTRef, writeSTRef) where

import Shsc.Base
