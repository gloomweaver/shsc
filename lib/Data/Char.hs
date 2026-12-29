{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Data.Char
  ( Char,
    isControl,
    isSpace,
    isLower,
    isUpper,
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
  deriving (Show, Eq, Ord, Enum, Bounded)

generalCategory :: Char -> GeneralCategory
generalCategory (C# c) = toEnum (I# (gencat# c))
