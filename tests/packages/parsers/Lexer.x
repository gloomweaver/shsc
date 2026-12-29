{
module Lexer (Token (..), scan) where
}
%wrapper "basic"
$digit = 0-9
tokens :-
  $white+   ;
  "#".*     ;
  $digit+   { TNum . read }
  [\+\-\*\/\(\)] { TOp . head }
{
data Token = TNum Int | TOp Char deriving (Eq, Show)

scan :: String -> [Token]
scan = alexScanTokens
}
