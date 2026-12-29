{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE NoImplicitPrelude #-}

module System.Mem.StableName (StableName, makeStableName, hashStableName, eqStableName) where

import GHC.StableName
