import Text.Read
import Text.ParserCombinators.ReadP (readP_to_S, many1, satisfy, sepBy, char, munch1, skipSpaces, eof, gather, string)
import qualified Text.ParserCombinators.ReadP as P
import qualified Text.Read.Lex as L
import Data.Char

data E = N Int | E :+ E | V { name :: String, val :: Double } deriving (Show, Read, Eq)
infixl 6 :+

newtype W = W Int deriving (Show, Eq)
instance Read W where
  readPrec = parens (prec 10 (do Ident "W" <- lexP; W <$> step readPrec))
  readListPrec = readListPrecDefault

main :: IO ()
main = do
  print (read " (W 3)" :: W, read "[W 1,W (2) , (W (-3))]" :: [W])
  print (readMaybe "W" :: Maybe W, readEither "W 1 2" :: Either String W)
  print (read "V {name = \"a\\nb\", val = 1.5e3} :+ N 3" :: E)
  print (fst . last <$> [readP_to_S (sepBy (munch1 isDigit) (char ',')) "1,22,333"])
  print (readP_to_S (P.many (satisfy isAlpha)) "abc")
  print (readP_to_S (gather (string "ab" P.<++ string "a")) "abc")
  print [readP_to_S L.lex s | s <- ["  foo'1 x", "12.5e-3 ", "0x1F", "'\\n'", "\"a\\tb\\1234\\&5\"", "->", "+++", "", "`"]]
  print [fmap L.numberToRational (case readP_to_S L.lex s of { ((Number n, _) : _) -> Just n; _ -> Nothing }) | s <- ["12.5e-3", "3", "0x10"]]
  print (reads "(1,'x',[True,False]) rest" :: [((Int, Char, [Bool]), String)])
  print ((readPrec_to_S readPrec 0 "Just (-3)") :: [(Maybe Int, String)])
