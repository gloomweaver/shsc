-- | Eq, Ord, Read and Show for types built with type constructors.
module Data.Functor.Classes (Eq1 (..), eq1, Ord1 (..), compare1, Read1 (..), readsPrec1, readPrec1, liftReadListDefault, liftReadListPrecDefault, Show1 (..), showsPrec1, Eq2 (..), eq2, Ord2 (..), compare2, Read2 (..), readsPrec2, readPrec2, liftReadList2Default, liftReadListPrec2Default, Show2 (..), showsPrec2, readsData, readData, readsUnaryWith, readUnaryWith, readsBinaryWith, readBinaryWith, showsUnaryWith, showsBinaryWith, readsUnary, readsUnary1, readsBinary1, showsUnary, showsUnary1, showsBinary1) where

import Data.Complex (Complex (..))
import Data.Functor.Const
import Data.Functor.Identity
import Data.List.NonEmpty (NonEmpty (..))
import Data.Ord (Down (..))
import Data.Proxy
import Data.Tuple (Solo (..))
import Shsc.Read
import Text.ParserCombinators.ReadPrec
import Text.Read.Lex (Lexeme (..))
import Text.Show (showListWith)

class (forall a. (Eq a) => Eq (f a)) => Eq1 f where
  liftEq :: (a -> b -> Bool) -> f a -> f b -> Bool
  default liftEq :: (f ~ f' c, Eq2 f', Eq c) => (a -> b -> Bool) -> f a -> f b -> Bool
  liftEq = liftEq2 (==)

eq1 :: (Eq1 f, Eq a) => f a -> f a -> Bool
eq1 = liftEq (==)

class (Eq1 f, forall a. (Ord a) => Ord (f a)) => Ord1 f where
  liftCompare :: (a -> b -> Ordering) -> f a -> f b -> Ordering
  default liftCompare :: (f ~ f' c, Ord2 f', Ord c) => (a -> b -> Ordering) -> f a -> f b -> Ordering
  liftCompare = liftCompare2 compare

compare1 :: (Ord1 f, Ord a) => f a -> f a -> Ordering
compare1 = liftCompare compare

class (forall a. (Read a) => Read (f a)) => Read1 f where
  {-# MINIMAL liftReadsPrec | liftReadPrec #-}
  liftReadsPrec :: (Int -> ReadS a) -> ReadS [a] -> Int -> ReadS (f a)
  liftReadsPrec rp rl = readPrec_to_S (liftReadPrec (readS_to_Prec rp) (readS_to_Prec (const rl)))
  liftReadList :: (Int -> ReadS a) -> ReadS [a] -> ReadS [f a]
  liftReadList rp rl = readPrec_to_S (list (readS_to_Prec (liftReadsPrec rp rl))) 0
  liftReadPrec :: ReadPrec a -> ReadPrec [a] -> ReadPrec (f a)
  liftReadPrec rp rl = readS_to_Prec (liftReadsPrec (readPrec_to_S rp) (readPrec_to_S rl 0))
  liftReadListPrec :: ReadPrec a -> ReadPrec [a] -> ReadPrec [f a]
  liftReadListPrec rp rl = list (liftReadPrec rp rl)

liftReadListDefault :: (Read1 f) => (Int -> ReadS a) -> ReadS [a] -> ReadS [f a]
liftReadListDefault rp rl = readPrec_to_S (liftReadListPrec (readS_to_Prec rp) (readS_to_Prec (const rl))) 0

liftReadListPrecDefault :: (Read1 f) => ReadPrec a -> ReadPrec [a] -> ReadPrec [f a]
liftReadListPrecDefault rp rl = list (liftReadPrec rp rl)

readsPrec1 :: (Read1 f, Read a) => Int -> ReadS (f a)
readsPrec1 = liftReadsPrec readsPrec readList

readPrec1 :: (Read1 f, Read a) => ReadPrec (f a)
readPrec1 = liftReadPrec readPrec readListPrec

class (forall a. (Show a) => Show (f a)) => Show1 f where
  liftShowsPrec :: (Int -> a -> ShowS) -> ([a] -> ShowS) -> Int -> f a -> ShowS
  default liftShowsPrec :: (f ~ f' b, Show2 f', Show b) => (Int -> a -> ShowS) -> ([a] -> ShowS) -> Int -> f a -> ShowS
  liftShowsPrec = liftShowsPrec2 showsPrec showList
  liftShowList :: (Int -> a -> ShowS) -> ([a] -> ShowS) -> [f a] -> ShowS
  liftShowList sp sl = showListWith (liftShowsPrec sp sl 0)

showsPrec1 :: (Show1 f, Show a) => Int -> f a -> ShowS
showsPrec1 = liftShowsPrec showsPrec showList

class (forall a. (Eq a) => Eq1 (f a)) => Eq2 f where liftEq2 :: (a -> b -> Bool) -> (c -> d -> Bool) -> f a c -> f b d -> Bool

eq2 :: (Eq2 f, Eq a, Eq b) => f a b -> f a b -> Bool
eq2 = liftEq2 (==) (==)

class (Eq2 f, forall a. (Ord a) => Ord1 (f a)) => Ord2 f where liftCompare2 :: (a -> b -> Ordering) -> (c -> d -> Ordering) -> f a c -> f b d -> Ordering

compare2 :: (Ord2 f, Ord a, Ord b) => f a b -> f a b -> Ordering
compare2 = liftCompare2 compare compare

class (forall a. (Read a) => Read1 (f a)) => Read2 f where
  {-# MINIMAL liftReadsPrec2 | liftReadPrec2 #-}
  liftReadsPrec2 :: (Int -> ReadS a) -> ReadS [a] -> (Int -> ReadS b) -> ReadS [b] -> Int -> ReadS (f a b)
  liftReadsPrec2 rp1 rl1 rp2 rl2 =
    readPrec_to_S (liftReadPrec2 (readS_to_Prec rp1) (readS_to_Prec (const rl1)) (readS_to_Prec rp2) (readS_to_Prec (const rl2)))
  liftReadList2 :: (Int -> ReadS a) -> ReadS [a] -> (Int -> ReadS b) -> ReadS [b] -> ReadS [f a b]
  liftReadList2 rp1 rl1 rp2 rl2 = readPrec_to_S (list (readS_to_Prec (liftReadsPrec2 rp1 rl1 rp2 rl2))) 0
  liftReadPrec2 :: ReadPrec a -> ReadPrec [a] -> ReadPrec b -> ReadPrec [b] -> ReadPrec (f a b)
  liftReadPrec2 rp1 rl1 rp2 rl2 =
    readS_to_Prec (liftReadsPrec2 (readPrec_to_S rp1) (readPrec_to_S rl1 0) (readPrec_to_S rp2) (readPrec_to_S rl2 0))
  liftReadListPrec2 :: ReadPrec a -> ReadPrec [a] -> ReadPrec b -> ReadPrec [b] -> ReadPrec [f a b]
  liftReadListPrec2 rp1 rl1 rp2 rl2 = list (liftReadPrec2 rp1 rl1 rp2 rl2)

liftReadList2Default :: (Read2 f) => (Int -> ReadS a) -> ReadS [a] -> (Int -> ReadS b) -> ReadS [b] -> ReadS [f a b]
liftReadList2Default rp1 rl1 rp2 rl2 =
  readPrec_to_S (liftReadListPrec2 (readS_to_Prec rp1) (readS_to_Prec (const rl1)) (readS_to_Prec rp2) (readS_to_Prec (const rl2))) 0

liftReadListPrec2Default :: (Read2 f) => ReadPrec a -> ReadPrec [a] -> ReadPrec b -> ReadPrec [b] -> ReadPrec [f a b]
liftReadListPrec2Default rp1 rl1 rp2 rl2 = list (liftReadPrec2 rp1 rl1 rp2 rl2)

readsPrec2 :: (Read2 f, Read a, Read b) => Int -> ReadS (f a b)
readsPrec2 = liftReadsPrec2 readsPrec readList readsPrec readList

readPrec2 :: (Read2 f, Read a, Read b) => ReadPrec (f a b)
readPrec2 = liftReadPrec2 readPrec readListPrec readPrec readListPrec

class (forall a. (Show a) => Show1 (f a)) => Show2 f where
  liftShowsPrec2 :: (Int -> a -> ShowS) -> ([a] -> ShowS) -> (Int -> b -> ShowS) -> ([b] -> ShowS) -> Int -> f a b -> ShowS
  liftShowList2 :: (Int -> a -> ShowS) -> ([a] -> ShowS) -> (Int -> b -> ShowS) -> ([b] -> ShowS) -> [f a b] -> ShowS
  liftShowList2 sp1 sl1 sp2 sl2 = showListWith (liftShowsPrec2 sp1 sl1 sp2 sl2 0)

showsPrec2 :: (Show2 f, Show a, Show b) => Int -> f a b -> ShowS
showsPrec2 = liftShowsPrec2 showsPrec showList showsPrec showList

-- Building instances

readsData :: (String -> ReadS a) -> Int -> ReadS a
readsData reader d = readParen (d > 10) (\r -> [res | (kw, s) <- lex r, res <- reader kw s])

readData :: ReadPrec a -> ReadPrec a
readData reader = parens (prec 10 reader)

readsUnaryWith :: (Int -> ReadS a) -> String -> (a -> t) -> String -> ReadS t
readsUnaryWith rp name cons kw s = [(cons x, t) | kw == name, (x, t) <- rp 11 s]

readUnaryWith :: ReadPrec a -> String -> (a -> t) -> ReadPrec t
readUnaryWith rp name cons = do expectP (Ident name); x <- step rp; return (cons x)

readsBinaryWith :: (Int -> ReadS a) -> (Int -> ReadS b) -> String -> (a -> b -> t) -> String -> ReadS t
readsBinaryWith rp1 rp2 name cons kw s = [(cons x y, u) | kw == name, (x, t) <- rp1 11 s, (y, u) <- rp2 11 t]

readBinaryWith :: ReadPrec a -> ReadPrec b -> String -> (a -> b -> t) -> ReadPrec t
readBinaryWith rp1 rp2 name cons = do expectP (Ident name); x <- step rp1; y <- step rp2; return (cons x y)

showsUnaryWith :: (Int -> a -> ShowS) -> String -> Int -> a -> ShowS
showsUnaryWith sp name d x = showParen (d > 10) (showString name . showChar ' ' . sp 11 x)

showsBinaryWith :: (Int -> a -> ShowS) -> (Int -> b -> ShowS) -> String -> Int -> a -> b -> ShowS
showsBinaryWith sp1 sp2 name d x y = showParen (d > 10) (showString name . showChar ' ' . sp1 11 x . showChar ' ' . sp2 11 y)

readsUnary :: (Read a) => String -> (a -> t) -> String -> ReadS t
readsUnary = readsUnaryWith readsPrec

readsUnary1 :: (Read1 f, Read a) => String -> (f a -> t) -> String -> ReadS t
readsUnary1 = readsUnaryWith readsPrec1

readsBinary1 :: (Read1 f, Read1 g, Read a) => String -> (f a -> g a -> t) -> String -> ReadS t
readsBinary1 = readsBinaryWith readsPrec1 readsPrec1

showsUnary :: (Show a) => String -> Int -> a -> ShowS
showsUnary = showsUnaryWith showsPrec

showsUnary1 :: (Show1 f, Show a) => String -> Int -> f a -> ShowS
showsUnary1 = showsUnaryWith showsPrec1

showsBinary1 :: (Show1 f, Show1 g, Show a) => String -> Int -> f a -> g a -> ShowS
showsBinary1 = showsBinaryWith showsPrec1 showsPrec1

-- Instances

instance Eq1 Maybe where
  liftEq _ Nothing Nothing = True
  liftEq eq (Just a) (Just b) = eq a b
  liftEq _ _ _ = False

instance Ord1 Maybe where
  liftCompare _ Nothing Nothing = EQ
  liftCompare _ Nothing _ = LT
  liftCompare _ _ Nothing = GT
  liftCompare c (Just a) (Just b) = c a b

instance Read1 Maybe where
  liftReadsPrec rp _ d r = readParen False (\s -> [(Nothing, t) | ("Nothing", t) <- lex s]) r ++ readsData (readsUnaryWith rp "Just" Just) d r

instance Show1 Maybe where
  liftShowsPrec _ _ _ Nothing = showString "Nothing"
  liftShowsPrec sp _ d (Just x) = showsUnaryWith sp "Just" d x

instance Eq1 [] where
  liftEq _ [] [] = True
  liftEq eq (x : xs) (y : ys) = eq x y && liftEq eq xs ys
  liftEq _ _ _ = False

instance Ord1 [] where
  liftCompare _ [] [] = EQ
  liftCompare _ [] _ = LT
  liftCompare _ _ [] = GT
  liftCompare c (x : xs) (y : ys) = c x y <> liftCompare c xs ys

instance Read1 [] where liftReadsPrec _ rl _ = rl

instance Show1 [] where liftShowsPrec _ sl _ = sl

instance Eq1 NonEmpty where liftEq eq (a :| as) (b :| bs) = eq a b && liftEq eq as bs

instance Ord1 NonEmpty where liftCompare c (a :| as) (b :| bs) = c a b <> liftCompare c as bs

instance Read1 NonEmpty where
  liftReadsPrec rp rl d = readParen (d > 5) (\s -> [(a :| as, u) | (a, s') <- rp 6 s, (":|", t) <- lex s', (as, u) <- rl t])

instance Show1 NonEmpty where
  liftShowsPrec sp sl d (a :| as) = showParen (d > 5) (sp 6 a . showString " :| " . sl as)

instance Eq1 Identity where liftEq eq (Identity a) (Identity b) = eq a b

instance Ord1 Identity where liftCompare c (Identity a) (Identity b) = c a b

instance Read1 Identity where liftReadsPrec rp _ = readsData (readsUnaryWith rp "Identity" Identity)

instance Show1 Identity where liftShowsPrec sp _ d (Identity x) = showsUnaryWith sp "Identity" d x

instance Eq1 Down where liftEq eq (Down a) (Down b) = eq a b

instance Ord1 Down where
  liftCompare c (Down a) (Down b) = case c a b of LT -> GT; EQ -> EQ; GT -> LT

instance Read1 Down where liftReadsPrec rp _ = readsData (readsUnaryWith rp "Down" Down)

instance Show1 Down where liftShowsPrec sp _ d (Down x) = showsUnaryWith sp "Down" d x

instance Eq1 Solo where liftEq eq (MkSolo a) (MkSolo b) = eq a b

instance Ord1 Solo where liftCompare c (MkSolo a) (MkSolo b) = c a b

instance Read1 Solo where liftReadsPrec rp _ = readsData (readsUnaryWith rp "MkSolo" MkSolo)

instance Show1 Solo where liftShowsPrec sp _ d (MkSolo x) = showsUnaryWith sp "MkSolo" d x

instance Eq1 Complex where liftEq eq (x :+ y) (u :+ v) = eq x u && eq y v

instance Read1 Complex where
  liftReadsPrec rp _ d = readParen (d > 6) (\s -> [(x :+ y, u) | (x, s') <- rp 7 s, (":+", t) <- lex s', (y, u) <- rp 7 t])

instance Show1 Complex where liftShowsPrec sp _ d (x :+ y) = showParen (d > 6) (sp 7 x . showString " :+ " . sp 7 y)

instance Eq1 Proxy where liftEq _ _ _ = True

instance Ord1 Proxy where liftCompare _ _ _ = EQ

instance Read1 Proxy where liftReadsPrec _ _ _ = readParen False (\r -> [(Proxy, s) | ("Proxy", s) <- lex r])

instance Show1 Proxy where liftShowsPrec _ _ _ _ = showString "Proxy"

instance (Eq a) => Eq1 (Either a) where liftEq = liftEq2 (==)

instance (Ord a) => Ord1 (Either a) where liftCompare = liftCompare2 compare

instance (Read a) => Read1 (Either a) where liftReadsPrec = liftReadsPrec2 readsPrec readList

instance (Show a) => Show1 (Either a) where liftShowsPrec = liftShowsPrec2 showsPrec showList

instance Eq2 Either where
  liftEq2 e _ (Left a) (Left b) = e a b
  liftEq2 _ e (Right a) (Right b) = e a b
  liftEq2 _ _ _ _ = False

instance Ord2 Either where
  liftCompare2 c _ (Left a) (Left b) = c a b
  liftCompare2 _ _ (Left _) _ = LT
  liftCompare2 _ _ _ (Left _) = GT
  liftCompare2 _ c (Right a) (Right b) = c a b

instance Read2 Either where
  liftReadsPrec2 rp1 _ rp2 _ = readsData (\kw s -> readsUnaryWith rp1 "Left" Left kw s ++ readsUnaryWith rp2 "Right" Right kw s)

instance Show2 Either where
  liftShowsPrec2 sp1 _ _ _ d (Left x) = showsUnaryWith sp1 "Left" d x
  liftShowsPrec2 _ _ sp2 _ d (Right x) = showsUnaryWith sp2 "Right" d x

instance (Eq a) => Eq1 ((,) a) where liftEq = liftEq2 (==)

instance (Ord a) => Ord1 ((,) a) where liftCompare = liftCompare2 compare

instance (Read a) => Read1 ((,) a) where liftReadsPrec = liftReadsPrec2 readsPrec readList

instance (Show a) => Show1 ((,) a) where liftShowsPrec = liftShowsPrec2 showsPrec showList

instance Eq2 (,) where liftEq2 e f (a, b) (c, d) = e a c && f b d

instance Ord2 (,) where liftCompare2 e f (a, b) (c, d) = e a c <> f b d

instance Read2 (,) where
  liftReadsPrec2 rp1 _ rp2 _ _ =
    readParen False (\r -> [((x, y), w) | ("(", s) <- lex r, (x, t) <- rp1 0 s, (",", u) <- lex t, (y, v) <- rp2 0 u, (")", w) <- lex v])

instance Show2 (,) where
  liftShowsPrec2 sp1 _ sp2 _ _ (x, y) = showChar '(' . sp1 0 x . showChar ',' . sp2 0 y . showChar ')'

instance (Eq a, Eq b) => Eq1 ((,,) a b) where liftEq = liftEq2 (==)

instance (Ord a, Ord b) => Ord1 ((,,) a b) where liftCompare = liftCompare2 compare

instance (Show a, Show b) => Show1 ((,,) a b) where liftShowsPrec = liftShowsPrec2 showsPrec showList

instance (Eq a) => Eq2 ((,,) a) where liftEq2 e f (u, a, b) (v, c, d) = u == v && e a c && f b d

instance (Ord a) => Ord2 ((,,) a) where liftCompare2 e f (u, a, b) (v, c, d) = compare u v <> e a c <> f b d

instance (Show a) => Show2 ((,,) a) where
  liftShowsPrec2 sp1 _ sp2 _ _ (u, x, y) = showChar '(' . shows u . showChar ',' . sp1 0 x . showChar ',' . sp2 0 y . showChar ')'

instance (Eq a, Eq b, Eq c) => Eq1 ((,,,) a b c) where liftEq = liftEq2 (==)

instance (Ord a, Ord b, Ord c) => Ord1 ((,,,) a b c) where liftCompare = liftCompare2 compare

instance (Show a, Show b, Show c) => Show1 ((,,,) a b c) where liftShowsPrec = liftShowsPrec2 showsPrec showList

instance (Eq a, Eq b) => Eq2 ((,,,) a b) where liftEq2 e f (u, v, a, b) (u', v', c, d) = u == u' && v == v' && e a c && f b d

instance (Ord a, Ord b) => Ord2 ((,,,) a b) where
  liftCompare2 e f (u, v, a, b) (u', v', c, d) = compare u u' <> compare v v' <> e a c <> f b d

instance (Show a, Show b) => Show2 ((,,,) a b) where
  liftShowsPrec2 sp1 _ sp2 _ _ (u, v, x, y) =
    showChar '(' . shows u . showChar ',' . shows v . showChar ',' . sp1 0 x . showChar ',' . sp2 0 y . showChar ')'

instance (Eq a) => Eq1 (Const a) where liftEq = liftEq2 (==)

instance (Ord a) => Ord1 (Const a) where liftCompare = liftCompare2 compare

instance (Read a) => Read1 (Const a) where liftReadsPrec = liftReadsPrec2 readsPrec readList

instance (Show a) => Show1 (Const a) where liftShowsPrec = liftShowsPrec2 showsPrec showList

instance Eq2 Const where liftEq2 eq _ (Const a) (Const b) = eq a b

instance Ord2 Const where liftCompare2 c _ (Const a) (Const b) = c a b

instance Read2 Const where liftReadsPrec2 rp _ _ _ = readsData (readsUnaryWith rp "Const" Const)

instance Show2 Const where liftShowsPrec2 sp _ _ _ d (Const x) = showsUnaryWith sp "Const" d x
