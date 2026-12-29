{-# LANGUAGE ExistentialQuantification #-}

-- | What GHC's desugarer refers to.
module GHC.Desugar ((>>>), AnnotationWrapper (..), toAnnotationWrapper) where

import Control.Arrow ((>>>))
import Data.Data (Data)

-- | The value of an @ANN@ pragma.
data AnnotationWrapper = forall a. (Data a) => AnnotationWrapper a

toAnnotationWrapper :: (Data a) => a -> AnnotationWrapper
toAnnotationWrapper = AnnotationWrapper
