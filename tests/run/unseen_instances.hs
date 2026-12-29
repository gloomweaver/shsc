{-# LANGUAGE DeriveGeneric, TypeFamilies #-}

import GHC.Generics (Generic1, from1, to1)
import Text.ParserCombinators.ReadP (readP_to_S)
import Text.Read.Lex (lexChar)
import Unseen.Class
import Unseen.Export
import Unseen.Inst ()

-- `Generic1' looks through synonyms that have the parameter.
data TreeF a b = NodeF a (ForestF a b) | Leaf (Pair b)
  deriving (Show, Generic1)

type ForestF a b = [b]
type Pair x = Maybe [x]

-- `Index (..)' and `Box (..)' have all that the module has under some name.
instance Box Index where
  type In Index = Int
  open = index

main :: IO ()
main = do
  print (open (twice (Index 4)))
  print (contexts (3 :: Int))
  print (every [1, 2 :: Int] :: [Int])
  print (to1 (from1 (NodeF 'a' [True])) :: TreeF Char Bool)
  print (to1 (from1 (Leaf (Just [1]))) :: TreeF Char Int)
  print (readP_to_S lexChar "\\n\\&\\&x", readP_to_S lexChar "ab")
