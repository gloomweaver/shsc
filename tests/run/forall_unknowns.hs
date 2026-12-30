{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Data.Kind

type family Col (f :: Type -> Type) a where
  Col Maybe a = [a]
  Col f a = f a

newtype C' f a = C' (Col f a)

data QF s a = QF Int

data T f = T (Col f Int)

chg :: (forall a. C' f a -> C' g a) -> T f -> T g
chg _ (T _) = undefined

ins :: forall s r. (T (QF s) -> r) -> T Maybe -> r
ins mk dt = mk tbl
  where
    tbl = chg (\(C' fd) -> C' (QF (length fd))) dt

main :: IO ()
main = print 1
