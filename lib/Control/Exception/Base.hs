module Control.Exception.Base (module Control.Exception, FixIOException (..), NoMatchingContinuationPrompt (..), nonTermination, nestedAtomically, noMatchingContinuationPrompt) where

import Control.Exception

data FixIOException = FixIOException

instance Show FixIOException where showsPrec _ FixIOException = showString "cyclic evaluation in fixIO"

instance Exception FixIOException

data NoMatchingContinuationPrompt = NoMatchingContinuationPrompt

instance Show NoMatchingContinuationPrompt where
  showsPrec _ NoMatchingContinuationPrompt = showString "GHC.Exts.control0#: no matching prompt in the current continuation"

instance Exception NoMatchingContinuationPrompt

nonTermination, nestedAtomically, noMatchingContinuationPrompt :: SomeException
nonTermination = toException NonTermination
nestedAtomically = toException NestedAtomically
noMatchingContinuationPrompt = toException NoMatchingContinuationPrompt
