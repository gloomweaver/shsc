{-# LANGUAGE DeriveTraversable, GADTs, ScopedTypeVariables, TypeOperators, DataKinds #-}
module Main where

import Control.Applicative
import Control.Arrow hiding (first)
import qualified Control.Arrow as A
import Control.Exception
import Control.Monad
import Control.Monad.ST
import Control.Monad.Zip
import Data.Bifoldable
import Data.Bifunctor (bimap)
import Data.Bitraversable
import Data.Bits
import Data.Char
import Data.Coerce
import Data.Complex
import Data.Dynamic
import Data.Fixed
import Data.Foldable
import Data.Foldable1 (foldMap1, foldlMap1, intercalate1)
import qualified Data.Foldable1 as F1
import Data.Functor.Classes
import Data.Functor.Compose
import Data.Functor.Contravariant
import Data.Functor.Identity
import qualified Data.Functor.Product as P
import qualified Data.Functor.Sum as S
import Data.List (sortBy, unzip5, zip6)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Monoid as M
import Data.Ord
import Data.Proxy
import Data.Semigroup
import Data.Traversable
import Data.Tuple
import Data.Type.Coercion (Coercion (..))
import qualified Data.Type.Coercion as C
import Data.Type.Equality
import Data.Typeable
import Data.Unique
import Data.Version
import Data.Void
import GHC.Fingerprint
import Numeric
import System.Console.GetOpt
import Text.ParserCombinators.ReadP (readP_to_S)
import Text.Printf
import qualified Type.Reflection as R

newtype Age = Age Int deriving (Show, Eq)

data Flag = Verbose | Name String | Level (Maybe String) deriving (Show)

opts :: [OptDescr Flag]
opts =
  [ Option "v" ["verbose"] (NoArg Verbose) "say more",
    Option "n" ["name"] (ReqArg Name "NAME") "a name\non two lines",
    Option "l" ["level", "layer"] (OptArg Level "N") "how much"
  ]

name :: forall a. (Typeable a) => a -> String
name x = case eqT :: Maybe (a :~: Int) of
  Just Refl -> "int " ++ show (x + 1)
  Nothing -> case R.typeRep :: R.TypeRep a of
    R.Fun a b -> "function from " ++ show a ++ " to " ++ show b
    R.App f y -> show f ++ " of " ++ show y
    R.Con c -> "con " ++ show c

main :: IO ()
main = do
  print (getDual (Dual "a" <> Dual "b"), M.getFirst (foldMap (M.First . Just) [1, 2, 3 :: Int]), M.getLast (foldMap (M.Last . Just) [1, 2, 3 :: Int]))
  print (M.getAlt (foldMap M.Alt [Nothing, Just 2, Just 3 :: Maybe Int]), M.getAp (M.Ap (Just "x") <> M.Ap (Just "y")))
  print (minimum (fmap (\x -> Arg (negate x) x) [3, 1, 4 :: Int]), stimes 3 "ab", mtimesDefault 2 "ab", sconcat (Max 1 :| [Max 5, Max 3 :: Max Int]))
  print (read "Sum {getSum = 3}" :: Sum Int, [minBound .. maxBound :: Down Bool], read "Down 3" :: Down Int)
  print (Identity 3 + 4, Compose [Just 1, Nothing], P.Pair [1] (Just 2), S.InL (Just 1) :: S.Sum Maybe [] Int)
  print (read "Compose [Just 1,Nothing]" :: Compose [] Maybe Int, read "Pair [1] (Just 2)" :: P.Product [] Maybe Int)
  print (liftCompare compare (Just 1) (Just 2), eq1 [1, 2] [1, 2], liftEq (\a b -> a == length b) [1, 2] ["a", "bb"])
  putStrLn (liftShowsPrec2 showsPrec showList showsPrec showList 11 (Left 1 :: Either Int Char) "")
  print (readsPrec1 0 "Just 3 rest" :: [(Maybe Int, String)])
  print (bifoldMap show show (1, True), biList (3, 4), bitraverse (\x -> [x, x + 1]) (\y -> [y]) (1, 'a'), bisum (3, 4), bimap succ pred (1, 2))
  print (mapAccumL (\a x -> (a + x, a * x)) 0 [1 .. 5], mapAccumR (\a x -> (a + x, a * x)) 0 [1 .. 5])
  mapAccumM (\a x -> print x >> return (a + x, show a)) 0 [1 .. 3] >>= print
  print (NE.groupBy (\a b -> even a == even b) [2, 4, 1, 3, 6], NE.inits1 (1 :| [2, 3]), NE.transpose ((1 :| [2]) :| [3 :| [4]]), NE.scanl (+) 0 [1, 2, 3])
  print (NE.groupAllWith (`mod` 3) [1 .. 10], NE.insert 3 [1, 2, 4, 5], NE.sortWith negate (1 :| [3, 2]), NE.permutations1 (1 :| [2, 3]))
  print ((1 :| [2]) >>= \x -> x :| [x * 10])
  print (foldMap1 Max (3 :| [5, 1]), F1.head (3 :| []), intercalate1 ", " ("a" :| ["b", "c"]), foldlMap1 show (\s x -> s ++ show x) (1 :| [2, 3]))
  print (mzip (Just 1) (Just 'a'), munzip [(1, 'a'), (2, 'b')])
  print (map (getPredicate (contramap length (Predicate even))) ["a", "bb"], sortBy (getComparison (contramap negate defaultComparison)) [3, 1, 2])
  print (oneBits :: Int, getXor (Xor 5 <> Xor (6 :: Int)), getIor (Ior 5 <> Ior (6 :: Int)), And (12 :: Int) <> And 10, Iff (12 :: Int) <> Iff 10)
  print (isLowerCase '\x2170', isUpperCase '\x24b6', isLowerCase 'A', [c | c <- ['\0' .. '\x24ff'], isLowerCase c /= isLower c])
  print ((1 :+ 2) >>= \x -> x :+ (x + 1) :: Complex Double, sum (3 :+ 4))
  print (name (3 :: Int), name 'x', name (Just 'x'), name not, name [Just True])
  print (map (\d -> (d, fromDynamic d :: Maybe Int)) [toDyn (1 :: Int), toDyn "s", toDyn not], fmap (\d -> fromDyn d False) (dynApply (toDyn not) (toDyn False)))
  print (typeRep (Proxy :: Proxy (Either Int)), splitTyConApp (typeOf (Left 1 :: Either Int Bool)), gcast (Just 1 :: Maybe Int) :: Maybe (Maybe Int), funResultTy (typeOf not) (typeOf True))
  print (testEquality (R.typeRep :: R.TypeRep Int) (R.typeRep :: R.TypeRep Int), castWith Refl 'x', sym Refl :: Int :~: Int)
  print (C.coerceWith (C.trans (Coercion :: Coercion Int Age) (Coercion :: Coercion Age Int)) 3, coerce [Age 1] :: [Int])
  print (3.75 :: Centi, (2 :: Milli) / 3, (-0.5) :: Deci, 7.5 `mod'` 2 :: Double, divMod' (7.5 :: Double) 2 :: (Int, Double), read "3.14" :: Centi, truncate (3.99 :: Centi) :: Int, showFixed True (1.500 :: Milli))
  print (resolution (1 :: Micro), 12 :: Uni)
  a <- newUnique
  b <- newUnique
  print (a == b, a < b, compare a a)
  print (showVersion (makeVersion [1, 2, 3]), [v | (v, "") <- readP_to_S parseVersion "1.20-beta"])
  print (fingerprintString "hello", fingerprintString "", fingerprintString (replicate 100 'x'), fingerprintFingerprints [fingerprintString "a", fingerprintString "b"])
  print (map (\x -> showHFloat x "") [1, 0.1, -1024.5, 0, 1 / 0 :: Double], showGFloatAlt (Just 2) (1e10 :: Double) "", log1p 1e-10 :: Double, expm1 1e-10 :: Double)
  print (zip6 [1] "a" [True] [2] "b" [()], unzip5 [(1, 'a', 2, 'b', 3), (4, 'c', 5, 'd', 6)])
  let show' (o, n, e) = print o >> print n >> mapM_ putStr e
  show' (getOpt Permute opts ["-v", "file", "--name=x", "-nfoo", "-l", "-l3", "--le=4", "--", "-v"])
  show' (getOpt RequireOrder opts ["-x", "--name", "--l", "--verbose=3", "a", "-v"])
  show' (getOpt Permute opts ["--l", "--verbose=3", "--wat", "-n"])
  putStr (usageInfo "Usage:" opts)
  print (runKleisli (Kleisli (\x -> [x, x + 1]) >>> arr (* 2)) 3, runIdentity (runKleisli (A.first (Kleisli (Identity . (+ 1)))) (1, 'x')))
  print (getZipList (ZipList [1, 2] <|> ZipList [7, 8, 9]), runST (fixST (\xs -> return (1 : map (* 2) (take 4 xs)))))
  print (swap (1, 'a'), MkSolo 3, fmap (+ 1) (MkSolo 3), getSolo (MkSolo 'x'), [Proxy ..] == [Proxy :: Proxy Int], (minBound :: Proxy Int))
  r <- try (evaluate (readFixed "x")) :: IO (Either ErrorCall Centi)
  print (either (const "no parse") show r)
  print (clamp (0, 10) 12, comparing Down 1 2, (reads "" :: [(Void, String)]))
  printf "%d %5d|%-5d|%05d %s %c %x %X %o %b %e %g %.3f %+d %% %v %v\n" (1 :: Int) (2 :: Int) (3 :: Int) (4 :: Int) "str" 'c' (255 :: Int) (255 :: Int) (8 :: Int) (5 :: Int) (1.5 :: Double) (0.1 :: Double) (3.14159 :: Double) (7 :: Int) 'v' "w"
  printf "%-10s|%10s|%.2s|%*d\n" "left" "right" "cut" (6 :: Int) (42 :: Int)
  where
    readFixed s = read s :: Centi
