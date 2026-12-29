-- | Quasi-quotation: `[name|text|]` is what the quoter `name` makes of the
-- text while the program is compiled.
module Language.Haskell.TH.Quote (QuasiQuoter (..), quoteFile, dataToQa, dataToExpQ, dataToPatQ) where

import Language.Haskell.TH.Syntax
import Shsc.Quote (QuasiQuoter (..))

-- | A quoter that takes the name of a file and passes on what is in it.
quoteFile :: QuasiQuoter -> QuasiQuoter
quoteFile (QuasiQuoter qe qp qt qd) = QuasiQuoter (get qe) (get qp) (get qt) (get qd)
  where
    get :: (String -> Q a) -> String -> Q a
    get old name = do
      text <- runIO (readFile name)
      addDependentFile name
      old text
