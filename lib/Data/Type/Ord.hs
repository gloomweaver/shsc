{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Order of numbers, strings and characters in types.
module Data.Type.Ord (Compare, OrderingI (..), type (<=), type (<=?), type (>=), type (>=?), type (>), type (>?), type (<), type (<?), Max, Min, OrdCond) where

import Shsc.Base (CmpLit#)

infix 4 <=?, <=, >=?, >=, <?, <, >?, >

type family FromLit# n where
  FromLit# 0 = 'LT
  FromLit# 1 = 'EQ
  FromLit# 2 = 'GT

type Compare a b = FromLit# (CmpLit# a b)

data OrderingI a b where
  LTI :: (Compare a b ~ 'LT) => OrderingI a b
  EQI :: (Compare a a ~ 'EQ) => OrderingI a a
  GTI :: (Compare a b ~ 'GT) => OrderingI a b

deriving instance Show (OrderingI a b)

deriving instance Eq (OrderingI a b)

type family OrdCond o lt eq gt where
  OrdCond 'LT lt eq gt = lt
  OrdCond 'EQ lt eq gt = eq
  OrdCond 'GT lt eq gt = gt

type x <= y = (x <=? y) ~ 'True

type x >= y = (x >=? y) ~ 'True

type x < y = (x <? y) ~ 'True

type x > y = (x >? y) ~ 'True

type m <=? n = OrdCond (Compare m n) 'True 'True 'False

type m >=? n = OrdCond (Compare m n) 'False 'True 'True

type m <? n = OrdCond (Compare m n) 'True 'False 'False

type m >? n = OrdCond (Compare m n) 'False 'False 'True

type Max m n = OrdCond (Compare m n) n n m

type Min m n = OrdCond (Compare m n) m m n
