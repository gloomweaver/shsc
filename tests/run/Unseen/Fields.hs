{-# LANGUAGE TypeFamilies #-}
module Unseen.Fields where

newtype Index = Index {index :: Int}
  deriving (Show)

class Box a where
  type In a
  open :: a -> In a
