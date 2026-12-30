{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Data.Kind

type Effect = (Type -> Type) -> Type -> Type

data Dispatch = Dynamic | Static

type family DispatchOf (e :: Effect) :: Dispatch

data Error e :: Effect where
  ThrowErrorWith :: (e -> String) -> e -> Error e m a

type instance DispatchOf (Error e) = 'Dynamic

newtype Labeled (label :: k) (e :: Effect) :: Effect where
  Labeled :: forall label e m a. e m a -> Labeled label e m a

type instance DispatchOf (Labeled label e) = DispatchOf e

send :: (DispatchOf e ~ 'Dynamic) => e Maybe a -> Maybe a
send x = x `seq` Nothing

throwErrorWith :: forall label e a. (e -> String) -> e -> Maybe a
throwErrorWith display = send . Labeled @label . ThrowErrorWith display

main :: IO ()
main = print (throwErrorWith @"x" show 'c' :: Maybe Int)
