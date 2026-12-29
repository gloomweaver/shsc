{-# LANGUAGE TypeFamilies #-}
module Unseen.Export (Index (..), Box (..), twice) where

import Unseen.Fields (Box, Index (Index))
import qualified Unseen.Fields as F

twice :: Index -> Index
twice i = Index (2 * F.index i)
