{-# LANGUAGE TemplateHaskell #-}
module Gen where
import Control.Monad
import Language.Haskell.TH
import Language.Haskell.TH.Quote

power :: Int -> Q Exp
power 0 = [| const 1 |]
power n = [| \x -> x * $(power (n - 1)) x |]

-- | Getters for the fields of a record.
getters :: Name -> Q [Dec]
getters t = do
  TyConI (DataD _ _ _ _ [RecC _ fs] _) <- reify t
  concat <$> forM fs (\(f, _, ty) -> do
    let g = mkName ("get" ++ drop 1 (nameBase f))
    x <- newName "x"
    pure [SigD g (AppT (AppT ArrowT (ConT t)) ty), FunD g [Clause [VarP x] (NormalB (AppE (VarE f) (VarE x))) []]])

sel :: Int -> Int -> Q Exp
sel i n = do
  x <- newName "x"
  lamE [tupP [if j == i then varP x else wildP | j <- [1 .. n]]] (varE x)

str :: QuasiQuoter
str = QuasiQuoter { quoteExp = litE . stringL, quotePat = undefined, quoteType = undefined, quoteDec = undefined }

tpower :: Int -> Code Q (Int -> Int)
tpower 0 = [|| const 1 ||]
tpower n = [|| \x -> x * $$(tpower (n - 1)) x ||]
