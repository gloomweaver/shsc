{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}

-- What `forall sing. ..` in a class is for has the kind of the class's own types.
module Main where

import Data.Kind

type family Sing :: k -> Type

data SBool :: Bool -> Type where
  STrue :: SBool 'True
  SFalse :: SBool 'False

type instance Sing = SBool

deriving instance Show (SBool b)

-- Of another kind than `Sing` in the class below.
type W :: forall k. Box k -> Type
data W p where W :: forall k (a :: k). Sing a -> W ('Box a)

data Box a = Box a

type ShowOne :: k -> Constraint
class (forall (sing :: k -> Type). (sing ~ Sing) => Show (sing z)) => ShowOne (z :: k)

instance (Show (Sing z)) => ShowOne (z :: k)

type ShowAll :: Type -> Constraint
class (forall (z :: k). ShowOne z) => ShowAll k

instance (forall (z :: k). ShowOne z) => ShowAll k

instance (ShowAll k) => Show (W (p :: Box k)) where
  showsPrec p (W s) = showParen (p > 10) (showString "W " . showsPrec 11 s)

data Two (a :: k) = Two (W ('Box a)) (Sing a)

showTwo :: forall k (a :: k). (ShowAll k) => Two a -> String
showTwo (Two w s) = showsPrec 5 w (" & " ++ showsPrec 5 s "")

main :: IO ()
main = do
  print (W STrue)
  putStrLn (showTwo (Two (W SFalse) SFalse))
