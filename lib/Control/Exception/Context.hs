{-# LANGUAGE ExistentialQuantification #-}

module Control.Exception.Context (ExceptionContext (..), emptyExceptionContext, addExceptionAnnotation, getExceptionAnnotations, getAllExceptionAnnotations, mergeExceptionContext, displayExceptionContext, SomeExceptionAnnotation (..), ExceptionAnnotation (..)) where

import Data.List (intercalate)
import Data.Maybe (mapMaybe)
import Data.Typeable

-- | What is known about an exception besides itself.
newtype ExceptionContext = ExceptionContext [SomeExceptionAnnotation]

instance Semigroup ExceptionContext where (<>) = mergeExceptionContext

instance Monoid ExceptionContext where mempty = emptyExceptionContext

data SomeExceptionAnnotation = forall a. (ExceptionAnnotation a) => SomeExceptionAnnotation a

class (Typeable a) => ExceptionAnnotation a where
  displayExceptionAnnotation :: a -> String
  default displayExceptionAnnotation :: (Show a) => a -> String
  displayExceptionAnnotation = show

emptyExceptionContext :: ExceptionContext
emptyExceptionContext = ExceptionContext []

addExceptionAnnotation :: (ExceptionAnnotation a) => a -> ExceptionContext -> ExceptionContext
addExceptionAnnotation x (ExceptionContext xs) = ExceptionContext (SomeExceptionAnnotation x : xs)

mergeExceptionContext :: ExceptionContext -> ExceptionContext -> ExceptionContext
mergeExceptionContext (ExceptionContext a) (ExceptionContext b) = ExceptionContext (a <> b)

getExceptionAnnotations :: (ExceptionAnnotation a) => ExceptionContext -> [a]
getExceptionAnnotations (ExceptionContext xs) = mapMaybe (\(SomeExceptionAnnotation x) -> cast x) xs

getAllExceptionAnnotations :: ExceptionContext -> [SomeExceptionAnnotation]
getAllExceptionAnnotations (ExceptionContext xs) = xs

displayExceptionContext :: ExceptionContext -> String
displayExceptionContext (ExceptionContext xs) = intercalate "\n" [displayExceptionAnnotation a | SomeExceptionAnnotation a <- xs]
