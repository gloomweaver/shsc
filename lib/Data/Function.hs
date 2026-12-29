{-# LANGUAGE NoImplicitPrelude #-}
module Data.Function (id, const, (.), flip, ($), (&), on, fix, applyWhen) where
import Hs2.Base

applyWhen :: Bool -> (a -> a) -> a -> a
applyWhen True f x = f x
applyWhen False _ x = x
