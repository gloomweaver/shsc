-- | Which characters names and operators start with.
module GHC.Lexeme (startsVarSym, startsVarId, startsConSym, startsConId, startsVarSymASCII, isVarSymChar, okSymChar) where

import Data.Char

-- | Characters of operators.
okSymChar :: Char -> Bool
okSymChar c
  | c `elem` "(),;[]`{}_\"'" = False
  | otherwise = case generalCategory c of
      ConnectorPunctuation -> True
      DashPunctuation -> True
      OtherPunctuation -> True
      InitialQuote -> True
      FinalQuote -> True
      MathSymbol -> True
      CurrencySymbol -> True
      ModifierSymbol -> True
      OtherSymbol -> True
      _ -> False

startsVarSym, startsVarId, startsConSym, startsConId, startsVarSymASCII, isVarSymChar :: Char -> Bool
startsVarSym c = okSymChar c && c /= ':'
startsConSym c = c == ':'
startsVarId c =
  c == '_' || case generalCategory c of
    LowercaseLetter -> True
    OtherLetter -> True
    _ -> False
startsConId c = isUpper c || c == '('
startsVarSymASCII c = c `elem` "!#$%&*+./<=>?@\\^|~-"
isVarSymChar c = c == ':' || startsVarSym c
