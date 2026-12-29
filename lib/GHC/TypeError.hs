{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE TypeFamilies #-}

-- | Error messages written in types.
module GHC.TypeError (ErrorMessage (..), TypeError) where

import Shsc.Base (Symbol)

data ErrorMessage
  = Text Symbol
  | forall t. ShowType t
  | ErrorMessage :<>: ErrorMessage
  | ErrorMessage :$$: ErrorMessage

infixl 6 :<>:

infixl 5 :$$:

-- | Stands for a type error with the message that the argument describes.
type family TypeError (a :: ErrorMessage) :: b
