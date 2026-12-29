{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | Kinds of characters, and conversions.
module Data.Char
  ( Char,
    isControl,
    isSpace,
    isLower,
    isUpper,
    isLowerCase,
    isUpperCase,
    isAlpha,
    isLetter,
    isDigit,
    isOctDigit,
    isHexDigit,
    isAlphaNum,
    isPrint,
    isPunctuation,
    isSymbol,
    isSeparator,
    isMark,
    isNumber,
    isAscii,
    isLatin1,
    isAsciiUpper,
    isAsciiLower,
    GeneralCategory (..),
    generalCategory,
    toUpper,
    toLower,
    toTitle,
    digitToInt,
    intToDigit,
    ord,
    chr,
    showLitChar,
    lexLitChar,
    readLitChar,
  )
where

import Shsc.Base

-- | Is its code point below 256?
isLatin1 :: Char -> Bool
-- | Is it a letter, of any script? The same as 'isAlpha'.
isLetter :: Char -> Bool
isLetter = isAlpha

-- | Is it punctuation, such as a comma, a bracket or a dash?
isPunctuation :: Char -> Bool
isPunctuation c = between ConnectorPunctuation OtherPunctuation (generalCategory c)

-- | Is it a symbol, such as @+@ or a currency sign?
isSymbol :: Char -> Bool
isSymbol c = between MathSymbol OtherSymbol (generalCategory c)

-- | Is it a space or another separator? Tabs and line breaks are control characters, not
-- separators; see 'isSpace'.
isSeparator :: Char -> Bool
isSeparator c = between Space ParagraphSeparator (generalCategory c)

-- | Is it a mark, such as an accent, that goes with the character before it?
isMark :: Char -> Bool
isMark c = between NonSpacingMark EnclosingMark (generalCategory c)

-- | Is it a digit or number of any script, including fractions and Roman numerals?
isNumber :: Char -> Bool
isNumber c = between DecimalNumber OtherNumber (generalCategory c)

isLatin1 c = c <= '\xff'

between :: (Ord a) => a -> a -> a -> Bool
between a b x = a <= x && x <= b

-- | The form of a letter at the beginning of a word. It differs from 'toUpper' only for a few
-- double letters.
toTitle :: Char -> Char
toTitle = toUpper

-- | The categories that Unicode sorts characters into.
data GeneralCategory
  = UppercaseLetter
  | LowercaseLetter
  | TitlecaseLetter
  | ModifierLetter
  | OtherLetter
  | NonSpacingMark
  | SpacingCombiningMark
  | EnclosingMark
  | DecimalNumber
  | LetterNumber
  | OtherNumber
  | ConnectorPunctuation
  | DashPunctuation
  | OpenPunctuation
  | ClosePunctuation
  | InitialQuote
  | FinalQuote
  | OtherPunctuation
  | MathSymbol
  | CurrencySymbol
  | ModifierSymbol
  | OtherSymbol
  | Space
  | LineSeparator
  | ParagraphSeparator
  | Control
  | Format
  | Surrogate
  | PrivateUse
  | NotAssigned
  deriving (Show, Read, Eq, Ord, Enum, Bounded, Ix)

-- | The Unicode category of a character.
--
-- >>> generalCategory 'a'
-- LowercaseLetter
generalCategory :: Char -> GeneralCategory
generalCategory (C# c) = toEnum (I# (gencat# c))

-- | Is it a capital by the property of Unicode? That takes in a few characters that are not
-- letters.
isUpperCase :: Char -> Bool
-- | Is it a small letter by the property of Unicode? That takes in a few characters that are
-- not letters.
isLowerCase :: Char -> Bool
isLowerCase c = generalCategory c == LowercaseLetter || any (inside c) ["\xaa\xaa", "\xba\xba", "\x2b0\x2b8", "\x2c0\x2c1", "\x2e0\x2e4", "\x345\x345", "\x37a\x37a", "\x10fc\x10fc", "\x1d2c\x1d6a", "\x1d78\x1d78", "\x1d9b\x1dbf", "\x2071\x2071", "\x207f\x207f", "\x2090\x209c", "\x2170\x217f", "\x24d0\x24e9", "\x2c7c\x2c7d", "\xa69c\xa69d", "\xa770\xa770", "\xa7f2\xa7f4", "\xa7f8\xa7f9", "\xab5c\xab5f", "\xab69\xab69", "\x10780\x10780", "\x10783\x10785", "\x10787\x107b0", "\x107b2\x107ba", "\x1e030\x1e06d"]
isUpperCase c = generalCategory c == UppercaseLetter || any (inside c) ["\x2160\x216f", "\x24b6\x24cf", "\x1f130\x1f149", "\x1f150\x1f169", "\x1f170\x1f189"]

inside :: Char -> String -> Bool
inside c [a, b] = a <= c && c <= b
inside _ _ = False
