-- The program checks first and has an error of its own; that one is raised.
import Data.List (uncons)
import Control.Exception

class Loc t where
  parseError :: t -> String -> a

data P = P Int Int

instance Loc P where
  parseError (P a b) m = error (show a ++ ":" ++ show b ++ ": " ++ m)

data Tok = I P String | R P Int | E P Char

instance Loc Tok where
  parseError = parseError . pos

pos :: Tok -> P
pos (I p _) = p
pos (R p _) = p
pos (E p _) = p

inst :: [Tok] -> Tok -> (String, Int)
inst l0 d =
  if null l0 then parseError d ("expected instantiation before " ++ s)
  else if not (isI n) then parseError n "expected name"
  else if null l1 then parseError d "expected ports"
  else (name, length l1)
  where
    s = case d of E _ c -> [c]; _ -> ","
    Just (n, l1) = uncons l0
    I _ name = n
    isI (I _ _) = True
    isI _ = False

main :: IO ()
main = do
  print (inst [I (P 1 1) "a", E (P 1 2) ','] (E (P 9 9) ';'))
  -- Not that of the pattern `Just (n, l1)', which the check comes before.
  r <- try (evaluate (inst [] (E (P 9 9) ';')))
  putStrLn (either (\(ErrorCall e) -> e) show r)
