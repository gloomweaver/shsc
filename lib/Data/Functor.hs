{-# LANGUAGE NoImplicitPrelude #-}

-- | Applying functions inside of structures.
module Data.Functor (Functor (..), ($>), (<$>), (<&>), void, unzip) where

import Shsc.Base hiding (unzip)

-- | Splits a structure of pairs into two. For a list, the 'unzip' of "Data.List" goes
-- through it only once.
unzip :: (Functor f) => f (a, b) -> (f a, f b)
unzip xs = (fst <$> xs, snd <$> xs)
