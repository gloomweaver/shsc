{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE UnboxedTuples #-}

{-# LANGUAGE TypeFamilies #-}

module GHC.IsList (IsList (..)) where

import Control.Applicative (ZipList (..))
import Data.List.NonEmpty (NonEmpty (..))
import Data.Version (Version (..), makeVersion)
import Shsc.Base
import GHC.Stack (CallStack, SrcLoc, fromCallSiteList, getCallStack)

-- | What can be written as a list with `OverloadedLists`.
class IsList l where
  type Item l
  fromList :: [Item l] -> l
  fromListN :: Int -> [Item l] -> l
  fromListN _ = fromList
  toList :: l -> [Item l]

instance IsList [a] where
  type Item [a] = a
  fromList xs = xs
  toList xs = xs

instance IsList (ZipList a) where
  type Item (ZipList a) = a
  fromList = ZipList
  toList = getZipList

instance IsList (NonEmpty a) where
  type Item (NonEmpty a) = a
  fromList (a : as) = a :| as
  fromList [] = errorWithoutStackTrace "NonEmpty.fromList: empty list"
  toList ~(a :| as) = a : as

instance IsList Version where
  type Item Version = Int
  fromList = makeVersion
  toList = versionBranch

instance IsList CallStack where
  type Item CallStack = (String, SrcLoc)
  fromList = fromCallSiteList
  toList = getCallStack
