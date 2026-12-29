-- | Command line options as GNU programs take them.
module System.Console.GetOpt (getOpt, getOpt', usageInfo, ArgOrder (..), OptDescr (..), ArgDescr (..)) where

import Data.List (isPrefixOf)

data ArgOrder a = RequireOrder | Permute | ReturnInOrder (String -> a)

data OptDescr a = Option [Char] [String] (ArgDescr a) String

data ArgDescr a = NoArg a | ReqArg (String -> a) String | OptArg (Maybe String -> a) String

instance Functor ArgOrder where
  fmap _ RequireOrder = RequireOrder
  fmap _ Permute = Permute
  fmap f (ReturnInOrder g) = ReturnInOrder (f . g)

instance Functor OptDescr where fmap f (Option a b d c) = Option a b (fmap f d) c

instance Functor ArgDescr where
  fmap f (NoArg a) = NoArg (f a)
  fmap f (ReqArg g s) = ReqArg (f . g) s
  fmap f (OptArg g s) = OptArg (f . g) s

-- | What one argument turned out to be.
data Kind a = Opt a | Unknown String | Plain String | End | Bad String

usageInfo :: String -> [OptDescr a] -> String
usageInfo header options = unlines (header : table)
  where
    (ss, ls, ds) = unzip3 (concatMap describe options)
    table = zipWith3 paste (same ss) (same ls) ds
    paste x y z = "  " ++ x ++ "  " ++ y ++ "  " ++ z
    same xs = let n = maximum (0 : map length xs) in [take n (x ++ repeat ' ') | x <- xs]

describe :: OptDescr a -> [(String, String, String)]
describe (Option sos los ad descr) = case lines descr of
  [] -> [(shorts, longs, "")]
  d : ds -> (shorts, longs, d) : [("", "", d') | d' <- ds]
  where
    shorts = commas (map (short ad) sos)
    longs = commas (map (long ad) los)
    commas [] = ""
    commas xs = foldr1 (\a b -> a ++ ", " ++ b) xs
    short (NoArg _) so = "-" ++ [so]
    short (ReqArg _ s) so = "-" ++ [so] ++ " " ++ s
    short (OptArg _ s) so = "-" ++ [so] ++ "[" ++ s ++ "]"
    long (NoArg _) lo = "--" ++ lo
    long (ReqArg _ s) lo = "--" ++ lo ++ "=" ++ s
    long (OptArg _ s) lo = "--" ++ lo ++ "[=" ++ s ++ "]"

getOpt :: ArgOrder a -> [OptDescr a] -> [String] -> ([a], [String], [String])
getOpt order options args = (os, xs, es ++ map (\u -> "unrecognized option `" ++ u ++ "'\n") us)
  where
    (os, xs, us, es) = getOpt' order options args

getOpt' :: ArgOrder a -> [OptDescr a] -> [String] -> ([a], [String], [String], [String])
getOpt' _ _ [] = ([], [], [], [])
getOpt' order options (arg : args) = case (one, order) of
  (Opt o, _) -> (o : os, xs, us, es)
  (Unknown u, _) -> (os, xs, u : us, es)
  (Plain x, RequireOrder) -> ([], x : rest, [], [])
  (Plain x, Permute) -> (os, x : xs, us, es)
  (Plain x, ReturnInOrder f) -> (f x : os, xs, us, es)
  (End, RequireOrder) -> ([], rest, [], [])
  (End, Permute) -> ([], rest, [], [])
  (End, ReturnInOrder f) -> (map f rest, [], [], [])
  (Bad e, _) -> (os, xs, us, e : es)
  where
    (one, rest) = next arg args options
    (os, xs, us, es) = getOpt' order options rest

next :: String -> [String] -> [OptDescr a] -> (Kind a, [String])
next ('-' : '-' : []) rest _ = (End, rest)
next ('-' : '-' : xs) rest options = longOpt xs rest options
next ('-' : x : xs) rest options = shortOpt x xs rest options
next a rest _ = (Plain a, rest)

longOpt :: String -> [String] -> [OptDescr a] -> (Kind a, [String])
longOpt ls rs options = go ads arg rs
  where
    (opt, arg) = break (== '=') ls
    by p = [o | o@(Option _ names _ _) <- options, any (p opt) names]
    exact = by (==)
    found = if null exact then by isPrefixOf else exact
    ads = [ad | Option _ _ ad _ <- found]
    str = "--" ++ opt
    go (_ : _ : _) _ rest = (errAmbig found str, rest)
    go [NoArg a] [] rest = (Opt a, rest)
    go [NoArg _] ('=' : _) rest = (errNoArg str, rest)
    go [ReqArg _ d] [] [] = (errReq d str, [])
    go [ReqArg f _] [] (r : rest) = (Opt (f r), rest)
    go [ReqArg f _] ('=' : xs) rest = (Opt (f xs), rest)
    go [OptArg f _] [] rest = (Opt (f Nothing), rest)
    go [OptArg f _] ('=' : xs) rest = (Opt (f (Just xs)), rest)
    go _ _ rest = (Unknown ("--" ++ ls), rest)

shortOpt :: Char -> String -> [String] -> [OptDescr a] -> (Kind a, [String])
shortOpt y ys rs options = go ads ys rs
  where
    found = [o | o@(Option names _ _ _) <- options, y `elem` names]
    ads = [ad | Option _ _ ad _ <- found]
    str = '-' : [y]
    go (_ : _ : _) _ rest = (errAmbig found str, rest)
    go (NoArg a : _) [] rest = (Opt a, rest)
    go (NoArg a : _) xs rest = (Opt a, ('-' : xs) : rest)
    go (ReqArg _ d : _) [] [] = (errReq d str, [])
    go (ReqArg f _ : _) [] (r : rest) = (Opt (f r), rest)
    go (ReqArg f _ : _) xs rest = (Opt (f xs), rest)
    go (OptArg f _ : _) [] rest = (Opt (f Nothing), rest)
    go (OptArg f _ : _) xs rest = (Opt (f (Just xs)), rest)
    go [] [] rest = (Unknown str, rest)
    go [] xs rest = (Unknown str, ('-' : xs) : rest)

errAmbig :: [OptDescr a] -> String -> Kind b
errAmbig ods str = Bad (usageInfo ("option `" ++ str ++ "' is ambiguous; could be one of:") ods)

errReq :: String -> String -> Kind a
errReq d str = Bad ("option `" ++ str ++ "' requires an argument " ++ d ++ "\n")

errNoArg :: String -> Kind a
errNoArg str = Bad ("option `" ++ str ++ "' doesn't allow an argument\n")
