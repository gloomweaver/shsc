{
module Parser (calc) where
import Lexer
}
%name parse
%tokentype { Token }
%error { parseError }
%token
  num { TNum $$ }
  '+' { TOp '+' }
  '-' { TOp '-' }
  '*' { TOp '*' }
  '/' { TOp '/' }
  '(' { TOp '(' }
  ')' { TOp ')' }
%left '+' '-'
%left '*' '/'
%%
E : E '+' E { $1 + $3 }
  | E '-' E { $1 - $3 }
  | E '*' E { $1 * $3 }
  | E '/' E { $1 `div` $3 }
  | '(' E ')' { $2 }
  | num { $1 }
{
parseError :: [Token] -> a
parseError ts = error ("cannot parse at " ++ show (take 1 ts))

calc :: String -> Int
calc = parse . scan
}
