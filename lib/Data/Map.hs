module Data.Map (module Data.Map.Lazy, insertWith') where
import Prelude (Ord)
import Data.Map.Lazy
import qualified Data.Map.Strict as S

insertWith' :: Ord k => (a -> a -> a) -> k -> a -> Map k a -> Map k a
insertWith' = S.insertWith
