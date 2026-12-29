{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE UnboxedTuples #-}

module GHC.Read (Read (..), ReadS, lex, lexLitChar, readLitChar, lexDigits, lexP, expectP, paren, parens, list, choose, readListDefault, readListPrecDefault, readNumber, readField, readFieldHash, readSymField, readParen) where

import Numeric (lexDigits)
import Shsc.Base
import Shsc.Read
import Text.ParserCombinators.ReadPrec (pfail, (+++))
import Text.Read.Lex (Lexeme (..))

choose :: [(String, ReadPrec a)] -> ReadPrec a
choose = foldr (\(s, p) r -> (lexP >>= \t -> if named s t then p else pfail) +++ r) pfail
  where
    named s t = case t of
      Ident x -> s == x
      Symbol x -> s == x
      _ -> False

readFieldHash :: String -> ReadPrec a -> ReadPrec a
readFieldHash name val = expectP (Ident name) >> expectP (Symbol "#") >> expectP (Punc "=") >> val
