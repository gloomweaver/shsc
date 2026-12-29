-- | What instances of `Read` are written with.
module Shsc.Read where

import Shsc.Base (Read (..), readEither, readMaybe)
import Text.ParserCombinators.ReadPrec
import Text.Read.Lex (Lexeme (..))
import qualified Text.Read.Lex as L

lexP :: ReadPrec Lexeme
lexP = lift L.lex

expectP :: Lexeme -> ReadPrec ()
expectP l = lift (L.expect l)

paren :: ReadPrec a -> ReadPrec a
paren p = do
  expectP (Punc "(")
  x <- reset p
  expectP (Punc ")")
  return x

-- | `p`, in any number of parentheses.
parens :: ReadPrec a -> ReadPrec a
parens p = optional
  where
    optional = p +++ mandatory
    mandatory = paren optional

list :: ReadPrec a -> ReadPrec [a]
list p = parens (expectP (Punc "[") >> (listRest False +++ listNext))
  where
    listRest started = do
      Punc c <- lexP
      case c of
        "]" -> return []
        "," | started -> listNext
        _ -> pfail
    listNext = do
      x <- reset p
      xs <- listRest True
      return (x : xs)

readListDefault :: (Read a) => ReadS [a]
readListDefault = readPrec_to_S readListPrec 0

readListPrecDefault :: (Read a) => ReadPrec [a]
readListPrecDefault = list readPrec

readNumber :: (Num a) => (Lexeme -> ReadPrec a) -> ReadPrec a
readNumber convert = parens (do x <- lexP; case x of { Symbol "-" -> negate <$> (lexP >>= convert); _ -> convert x })

readField :: String -> ReadPrec a -> ReadPrec a
readField name p = do
  expectP (Ident name)
  expectP (Punc "=")
  p

readSymField :: String -> ReadPrec a -> ReadPrec a
readSymField name p = do
  expectP (Punc "(")
  expectP (Symbol name)
  expectP (Punc ")")
  expectP (Punc "=")
  p
