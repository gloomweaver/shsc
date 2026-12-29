{-# LANGUAGE TemplateHaskellQuotes, TypeFamilies, DataKinds, GADTs, ViewPatterns, MultiWayIf, LambdaCase, MagicHash, UnboxedTuples, RecordWildCards, DerivingStrategies, DeriveLift #-}

-- Quotes as syntax trees and as source, `Lift`, typed quotes and quoted names.
import Data.Char (isAlphaNum, isUpper)
import Data.Proxy
import GHC.Exts
import Language.Haskell.TH.Lib
import Language.Haskell.TH.Ppr
import Language.Haskell.TH.Syntax

data T = MkT { fld :: Int, gld :: Int }
infixl 6 +++
(+++) :: Int -> Int -> Int
(+++) = (+)

-- Library names without their modules, which differ between compilers, and
-- new names numbered from 0.
short :: String -> String
short s = go s []
  where
    go [] _ = []
    go t@(c : r) seen
      | isUpper c, (_, '.' : u@(d : _)) <- span word t, d `notElem` " ),]" || take 2 u == ".)" = go u seen
      | isAlphaNum c = let (a, b) = span word t in number a b seen
      | c == '_', (n@(_ : _), b) <- span (`elem` ['0' .. '9']) r = number t [] seen `seq` new n b seen
      | otherwise = c : go r seen
    word c = isAlphaNum c || c == '_' || c == '\''
    number a b seen = case break (== '_') (reverse a) of
      (n@(_ : _), '_' : x@(_ : _)) | all (`elem` ['0' .. '9']) n -> reverse x ++ new (reverse n) b seen
      _ -> a ++ go b seen
    new n b seen = case lookup n (zip seen [0 :: Int ..]) of
      Just i -> '_' : show i ++ go b seen
      Nothing -> '_' : show (length seen) ++ go b (seen ++ [n])

p :: (Ppr a, Show a) => Q a -> IO ()
p s = do
  t <- runQ s
  putStrLn (short (show t))
  putStrLn (short (unwords (words (pprint t))))

data L a = A | B Int a | a :+ [L a] | R { f :: Maybe a, g :: String } deriving (Show, Lift)
data U = U Int# Char# Double# deriving Lift
newtype N f = N (f Int)
deriving instance Lift (f Int) => Lift (N f)

pair :: (Quote m, Lift a) => a -> m Exp
pair x = [| Just (x, 'c', x) |]

next :: Quote m => Int -> Code m Int
next n = [|| n + 1 ||]

twice :: (Quote m, Num a) => Code m a -> Code m (a, Int)
twice c = [|| ($$c * 2, $$(next 3)) ||]

power :: Int -> Q Exp -> Q Exp
power 0 _ = [| 1 |]
power n x = [| $x * $(power (n - 1) x) |]

getter :: Name -> Q [Dec]
getter n = do
  x <- newName "x"
  pure [FunD n [Clause [VarP x] (NormalB (VarE x)) []]]

main :: IO ()
main = do
  p [| (1 + 2) * (-3) - 4 * 5 |]
  p [| \x -> x +++ 1 : [] |]
  p [| MkT { fld = 1, gld = 2 } |]
  p [| \r -> r { fld = 1 } |]
  p [| \r -> let MkT {..} = r in fld + gld |]
  p [| \MkT { fld = a, gld } -> a |]
  p [| if | True -> 1 | Just x <- Nothing, let {y = x} -> y | otherwise -> 3 |]
  p [| \case { 1 -> 2; _ -> 3 } |]
  p [| (fromIntegral @Int 1, 1#, 2.5, 'x'#, "abc"#, 3##) |]
  p [| (# 1, 2 #) |]
  p [| let f :: a -> a; f x = x; g 0 y = y; g _ (id -> y) | y > 1 = 2 | otherwise = z where z = 3; h = 1; !k = 2; (a, b) = (1, 2) in f |]
  p [| where1 where2 |]
  p [| (.) . (`div` 2) |]
  p [| ((,) 1, (), [], (:), 1 : [], (1, 2)) |]
  p [| [ (x, y) | x <- [1..], y <- "ab", let { z = x } ] |]
  p [| \(x :: Int) -> x |]
  p [| \x@(Just _) [a, b] (c : _) (-1) 1.5 "s" ~z -> x |]
  p [t| forall a b. (a ~ b) => a |]
  p [d| type family F a where { F Int = Bool; F a = a }; type family G a; type instance G Int = Bool |]
  p [d| data G a where { A :: Int -> G Int; B :: forall a. Show a => { bb :: a } -> G a } |]
  p [d| newtype N a = N { unN :: a } deriving stock (Show) deriving newtype Eq |]
  p [d| data a :+: b = a :+: b | forall x. Show x => E x; x <+> y = x |]
  p [d| f :: Int; f = 1 |]
  p [| \x -> $(varE 'x) |]
  p [| "a" ++ show 1 |]
  p [| q + length s |]
  p [| do { rec1 <- pure 1; pure rec1 } |]
  p [| Prelude.map |]
  p [| \a b -> a `seq` b $ a |]
  p (lift [A, B 1 'x', 'c' :+ [A], R Nothing "s"])
  p (lift (U 3# 'c'# 2.5##))
  p (lift (N (Just 1)))
  p (unTypeCode (liftTyped (B 2 True)))
  p (pair (3 :: Int, "x"))
  p (unTypeCode (twice [|| 3 ||]))
  p [| \x -> $(power 3 [| x |]) |]
  p (getter (mkName "id'"))
  mapM_ (putStrLn . nameBase) ['pair, ''T, ''Show, 'A, '(:+), 'f, '(), '(,), ''Maybe]
