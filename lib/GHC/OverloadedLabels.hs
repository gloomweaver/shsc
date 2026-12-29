-- | The class behind labels such as @#name@.
module GHC.OverloadedLabels (IsLabel (..)) where

import GHC.TypeLits (Symbol)

-- | With @OverloadedLabels@ the expression @#name@ is @fromLabel \@"name"@.
class IsLabel (x :: Symbol) a where
  fromLabel :: a
