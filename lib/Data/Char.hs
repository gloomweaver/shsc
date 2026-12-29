{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}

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

isLetter, isPunctuation, isSymbol, isSeparator, isMark, isNumber, isLatin1 :: Char -> Bool
isLetter = isAlpha
isPunctuation c = between ConnectorPunctuation OtherPunctuation (generalCategory c)
isSymbol c = between MathSymbol OtherSymbol (generalCategory c)
isSeparator c = between Space ParagraphSeparator (generalCategory c)
isMark c = between NonSpacingMark EnclosingMark (generalCategory c)
isNumber c = between DecimalNumber OtherNumber (generalCategory c)
isLatin1 c = c <= '\xff'

between :: (Ord a) => a -> a -> a -> Bool
between a b x = a <= x && x <= b

toTitle :: Char -> Char
toTitle = toUpper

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

generalCategory :: Char -> GeneralCategory
generalCategory (C# c) = toEnum (I# (gencat# c))

-- | By the property of the Unicode database, which takes in more than letters.
isLowerCase, isUpperCase :: Char -> Bool
isLowerCase c = generalCategory c == LowercaseLetter || any (inside c) ["\xaa\xaa", "\xba\xba", "\x2b0\x2b8", "\x2c0\x2c1", "\x2e0\x2e4", "\x345\x345", "\x37a\x37a", "\x10fc\x10fc", "\x1d2c\x1d6a", "\x1d78\x1d78", "\x1d9b\x1dbf", "\x2071\x2071", "\x207f\x207f", "\x2090\x209c", "\x2170\x217f", "\x24d0\x24e9", "\x2c7c\x2c7d", "\xa69c\xa69d", "\xa770\xa770", "\xa7f2\xa7f4", "\xa7f8\xa7f9", "\xab5c\xab5f", "\xab69\xab69", "\x10780\x10780", "\x10783\x10785", "\x10787\x107b0", "\x107b2\x107ba", "\x1e030\x1e06d"]
isUpperCase c = generalCategory c == UppercaseLetter || any (inside c) ["\x2160\x216f", "\x24b6\x24cf", "\x1f130\x1f149", "\x1f150\x1f169", "\x1f170\x1f189"]

inside :: Char -> String -> Bool
inside c [a, b] = a <= c && c <= b
inside _ _ = False
