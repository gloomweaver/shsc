-- | Kinds of characters.
module GHC.Unicode (GeneralCategory (..), generalCategory, unicodeVersion, isAscii, isLatin1, isControl, isAsciiUpper, isAsciiLower, isPrint, isSpace, isUpper, isUpperCase, isLower, isLowerCase, isAlpha, isDigit, isOctDigit, isHexDigit, isAlphaNum, isPunctuation, isSymbol, toUpper, toLower, toTitle) where

import Data.Char
import Data.Version

-- | The version of Unicode that these functions follow.
unicodeVersion :: Version
unicodeVersion = makeVersion [15, 1, 0]
