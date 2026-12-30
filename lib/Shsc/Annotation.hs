-- | Annotations that GHC's optimiser knows.
module Shsc.Annotation (SpecConstrAnnotation (..)) where

-- | Whether GHC may make copies of functions for the constructors of the type. Here it
-- changes nothing.
data SpecConstrAnnotation = NoSpecConstr | ForceSpecConstr deriving (Eq)
