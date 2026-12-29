-- | Reading values from text. 'readMaybe' is the one to use for input from outside.
module Text.Read (Read (..), ReadS, reads, read, readParen, lex, readMaybe, readEither, module Text.ParserCombinators.ReadPrec, Lexeme (..), lexP, expectP, parens, readListDefault, readListPrecDefault) where

import Shsc.Base (readEither, readMaybe)
import Shsc.Read
import Text.ParserCombinators.ReadPrec
import Text.Read.Lex (Lexeme (..))
