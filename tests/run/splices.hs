{-# LANGUAGE TemplateHaskell, QuasiQuotes #-}

-- Template Haskell splices: what they may stand for, `reify` and errors.
module Main where

import Control.Monad
import Data.List (intercalate)
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (Lift (..))

data Shape a = Circle Double | Square {side :: Int, tag :: a} | a :+: [a]

class Describe a where
  describe :: a -> String
  describe _ = "nothing"
  name :: a -> String

infixl 6 |>
(|>) :: Int -> Int -> Int
a |> b = a * 10 + b

data Point = Point Int Int deriving (Show)

return []

-- What reify knows of the declarations above.
constructors :: [String]
constructors =
  $( do
       TyConI (DataD _ _ _ _ cs _) <- reify ''Shape
       let say c = case c of
             NormalC n l -> nameBase n ++ "/" ++ show (length l)
             RecC n l -> nameBase n ++ concat ["." ++ nameBase f | (f, _, _) <- l]
             InfixC _ n _ -> "(" ++ nameBase n ++ ")"
             _ -> "?"
       listE (map (stringE . say) cs)
   )

-- An instance for each type.
fmap concat $ forM [''Int, ''Bool, ''Point] $ \n ->
  [d|
    instance Describe $(conT n) where
      name _ = $(stringE (nameBase n))
    |]

-- Functions with made-up names, which use each other.
fmap concat $ forM [1 .. 3 :: Int] $ \i -> do
  let f = mkName ("times" ++ show i)
  x <- newName "x"
  sequence [sigD f [t|Int -> Int|], funD f [clause [varP x] (normalB [|$(varE x) * i|]) []]]

data Color = Red | Green | Blue

return []

$( do
     TyConI (DataD _ _ _ _ cs _) <- reify ''Color
     let n = mkName "colorName"
     d <- funD n [clause [conP c []] (normalB (stringE (nameBase c))) [] | NormalC c _ <- cs]
     return [d]
 )

-- Computed while compiling.
primes :: [Int]
primes = $(lift (take 10 [p | p <- [2 :: Int ..], all (\d -> p `mod` d /= 0) [2 .. p - 1]]))

return []

power :: Int -> Int
power x = $(foldr (\_ e -> [|x * $e|]) [|1|] [1 .. 5 :: Int])

second :: (a, b, c) -> b
second $(tupP [wildP, varP (mkName "y"), wildP]) = y

typed :: Int
typed = $$([||3 + 4||])

pair :: $(foldl appT (tupleT 2) [conT ''Int, [t|Maybe Bool|]])
pair = (1, Just True)

known :: String
known =
  $( do
       here <- lookupValueName "primes"
       gone <- lookupValueName "nowhere"
       yes <- isInstance ''Show [ConT ''Point]
       no <- isInstance ''Show [ConT ''Color]
       fix <- reifyFixity '(|>)
       stringE (intercalate " " [show (fmap nameBase here), show gone, show yes, show no, show fix])
   )

recovered :: String
recovered = $(recover (stringE "recovered") (fail "no"))

main :: IO ()
main = do
  print constructors
  putStrLn (unwords [name (1 :: Int), name True, name (Point 1 2), describe 'x'])
  print (times1 5, times2 5, times3 5)
  putStrLn (unwords (map colorName [Red, Green, Blue]))
  print primes
  print (power 3, second ('a', "b", ()), typed, pair)
  putStrLn known
  putStrLn recovered
  print $(lift (Just (3 :: Int), "x"))
  print $(infixE (Just [|1|]) (varE '(|>)) (Just [|2 |> 3|]))
  print $(do nm <- newName "x"; lamE [varP nm] (infixE (Just (varE nm)) (varE '(+)) (Just (litE (integerL 1)))) `appE` [|41 :: Int|])
  where
    _ = side (Square 1 'c')

instance Describe Char where
  describe c = c : "!"
  name _ = "Char"
