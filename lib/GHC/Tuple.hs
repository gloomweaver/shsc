{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}

module GHC.Tuple (Solo (MkSolo, Solo), getSolo, fst, snd) where

import Data.Tuple
import Shsc.Base

pattern Solo :: a -> Solo a
pattern Solo x = MkSolo x

{-# COMPLETE Solo #-}
