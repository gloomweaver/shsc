{-# LANGUAGE NoImplicitPrelude #-}

-- | Combining functions.
module Data.Function (id, const, (.), flip, ($), (&), on, fix, applyWhen) where

import Shsc.Base

-- | Applies the function only if the condition holds.
--
-- >>> applyWhen True (* 2) 5
-- 10
applyWhen :: Bool -> (a -> a) -> a -> a
applyWhen True f x = f x
applyWhen False _ x = x
