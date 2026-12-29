-- | What the compiler uses for quotes besides
-- "Language.Haskell.TH.Syntax".
module Shsc.Quote
  ( QuasiQuoter (..),
    quoted,
    append,
    typedQuote,
    typeOfQuote,
    typeOfSplice,
    noQuote,
  )
where

import Data.Proxy (Proxy)
import Language.Haskell.TH.Syntax

-- | How to read the text of `[name|text|]` in each of the places where it can
-- stand. A quoter is an ordinary value called `name`.
data QuasiQuoter = QuasiQuoter
  { quoteExp :: String -> Q Exp,
    quotePat :: String -> Q Pat,
    quoteType :: String -> Q Type,
    quoteDec :: String -> Q [Dec]
  }

-- | A finished tree.
quoted :: (Quote m) => a -> m a
quoted = pure

append :: [a] -> [a] -> [a]
append = (++)

-- | A typed quote. The function is never called: its result has the type of
-- the quoted expression.
typedQuote :: (Quote m) => (Proxy m -> a) -> m Exp -> Code m a
typedQuote _ = unsafeCodeCoerce

-- | A typed quote whose tree nobody wants.
typeOfQuote :: (Quote m) => (Proxy m -> a) -> Code m a
typeOfQuote _ = noQuote

-- | The type of a typed splice.
typeOfSplice :: Proxy m -> Code m a -> a
typeOfSplice _ _ = noQuote

noQuote :: a
noQuote = errorWithoutStackTrace "a quote was used only for its type"
