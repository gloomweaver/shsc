{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}

module GHC.Ix (Ix (..), indexError) where

import Shsc.Base hiding (indexError)
import qualified Shsc.Base as B

indexError :: (Show a) => (a, a) -> a -> String -> b
indexError = B.indexErrorAt
