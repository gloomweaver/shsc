{-# LANGUAGE MagicHash, UnboxedTuples, DeriveDataTypeable #-}
-- Modules of the compiler's own library, under the names they have there.
import qualified Data.Data as D
import Data.Data (Data, toConstr, dataTypeName, dataTypeOf)
import GHC.Internal.Data.Maybe (fromMaybe)
import GHC.Internal.Base (Int (..), (+#))
import GHC.Internal.ClosureTypes (ClosureType (..))

-- A type with the name of one that the derived code uses.
data Fixity = Prefix | Infix Int deriving (Show, Data)

main :: IO ()
main = do
  print (fromMaybe 1 (Just (2 :: Int)))
  print (case 3 of I# n -> I# (n +# 4#))
  print [CONSTR, FUN, ARR_WORDS]
  print (toConstr (Infix 3), dataTypeName (dataTypeOf Prefix) /= "", D.constrFixity (toConstr Prefix))
