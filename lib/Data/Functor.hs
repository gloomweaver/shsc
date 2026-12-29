{-# LANGUAGE NoImplicitPrelude #-}

module Data.Functor (Functor (..), ($>), (<$>), (<&>), void, unzip) where

import Shsc.Base hiding (unzip)

unzip :: (Functor f) => f (a, b) -> (f a, f b)
unzip xs = (fst <$> xs, snd <$> xs)
