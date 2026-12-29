{-# LANGUAGE TemplateHaskell, TypeOperators #-}
module Gen where
import Language.Haskell.TH
import Language.Haskell.TH.Quote
import Control.Monad
import Data.Int
import Language.Haskell.TH.Syntax (Lift)

power :: Int -> Q Exp
power 0 = [| const 1 |]
power n = [| \x -> x * $(power (n - 1)) x |]

sel :: Int -> Int -> Q Exp
sel i n = do
  x <- newName "x"
  pure (LamE [TupP [if j == i then VarP x else WildP | j <- [1 .. n]]] (VarE x))

-- | Getters named after the fields.
getters :: Name -> Q [Dec]
getters t = do
  TyConI (DataD _ _ _ _ [RecC _ fs] _) <- reify t
  concat <$> forM fs (\(f, _, ty) -> do
    let g = mkName ("get_" ++ nameBase f)
    d <- funD g [clause [] (normalB (varE f)) []]
    pure [SigD g (AppT (AppT ArrowT (ConT t)) ty), d])

conNames :: Name -> Q Exp
conNames t = do
  i <- reify t
  case i of
    TyConI (DataD _ _ _ _ cs _) -> listE [stringE (nameBase n) | c <- cs, n <- names c]
    _ -> fail ("not a data type: " ++ show t)
  where
    names c = case c of
      NormalC n _ -> [n]
      RecC n _ -> [n]
      InfixC _ n _ -> [n]
      ForallC _ _ d -> names d
      GadtC ns _ _ -> ns
      RecGadtC ns _ _ -> ns

mkEnum :: String -> [String] -> Q [Dec]
mkEnum t cs = pure [DataD [] (mkName t) [] Nothing [NormalC (mkName c) [] | c <- cs] [DerivClause Nothing [ConT ''Show, ConT ''Enum, ConT ''Bounded]]]

tpower :: Int -> Code Q (Int -> Int)
tpower 0 = [|| const 1 ||]
tpower n = [|| \x -> x * $$(tpower (n - 1)) x ||]

str :: QuasiQuoter
str = QuasiQuoter { quoteExp = stringE, quotePat = litP . stringL, quoteType = \s -> litT (strTyLit s), quoteDec = \s -> [d| fromQuasi :: String; fromQuasi = s |] }

pairT :: Q Type -> Q Type
pairT t = [t| ($t, $t) |]

-- | A type that Main does not import by name.
newtype a :*: b = P2 (a, b)

unP2 :: (a :*: b) -> (a, b)
unP2 (P2 x) = x

half :: (Lift a, Integral a) => a -> Code Q (a -> a)
half n = [||\x -> x `quot` n||]

pair :: Code Q (Int8 :*: [Maybe Bool])
pair = [||P2 (100, [Just True, Nothing])||]
