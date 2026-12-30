{-# LANGUAGE UnboxedTuples #-}

module Synonyms.Pairs (Tagged, Decl, Fields, Both) where

import Synonyms.Deep

type Tagged a = (Int, Fields a)

type Fields a = [Leaf a]

type Decl s a = Either s (Tagged a)

type Both s a = (# s, a #)
