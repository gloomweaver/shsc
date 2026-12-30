-- | Runs the splices of a module. The compiler builds a small program around
-- 'run', starts it, and talks with it over pipes: the program sends the text
-- of its results, and questions about names, which the compiler answers.
--
-- A message is one line of words. Names, types and declarations are words in
-- prefix order, see 'name' and the readers below it.
module Shsc.TH.Run (Splice, run, expS, typedS, patS, typeS, decsS, quasi, Quoter (..)) where

import Control.Exception
import Control.Monad
import Control.Monad.IO.Class (MonadIO (..))
import Data.Char (chr, isAlphaNum, isAscii, ord)
import Data.Dynamic
import Data.IORef
import Foreign.C.String (peekCString)
import Foreign.C.Types (CChar, CSize (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, nullPtr)
import GHC.IO.Handle.FD (fdToHandle)
import Language.Haskell.TH.LanguageExtensions (Extension)
import Language.Haskell.TH.Syntax
import Numeric (readHex, showHex)
import Shsc.Quote (QuasiQuoter (..))
import Shsc.TH.Print
import System.IO
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Internals (c_dup, c_dup2)

-- | A splice, which gives program text.
type Splice = M String

newtype M a = M {runM :: IO a}

instance Functor M where fmap f (M a) = M (fmap f a)

instance Applicative M where
  pure = M . pure
  M f <*> M a = M (f <*> a)

instance Monad M where M a >>= f = M (a >>= runM . f)

instance MonadIO M where liftIO = M

-- | What was reported says why.
data Stop = Stop deriving (Show)

instance Exception Stop

instance MonadFail M where
  fail "Q monad failure" = M (throwIO Stop)
  fail s = M (tell "error" s >> throwIO Stop)

-- The state of a run.

-- | To and from the compiler.
pipes :: IORef (Handle, Handle)
pipes = unsafePerformIO (newIORef (stdout, stdin))
{-# NOINLINE pipes #-}

unique :: IORef Integer
unique = unsafePerformIO (newIORef 0)
{-# NOINLINE unique #-}

-- | Errors and warnings of the current splice, the last one first.
told :: IORef [(String, String)]
told = unsafePerformIO (newIORef [])
{-# NOINLINE told #-}

kept :: IORef [Dynamic]
kept = unsafePerformIO (newIORef [])
{-# NOINLINE kept #-}

finalizers :: IORef [Q ()]
finalizers = unsafePerformIO (newIORef [])
{-# NOINLINE finalizers #-}

current :: IORef Int
current = unsafePerformIO (newIORef 0)
{-# NOINLINE current #-}

tell :: String -> String -> IO ()
tell k s = modifyIORef told ((k, s) :)

send :: String -> IO ()
send s = do
  (h, _) <- readIORef pipes
  hPutStrLn h s
  hFlush h

-- | Asks the compiler and reads its answer.
ask :: [String] -> Reader a -> IO a
ask ws r = do
  send (unwords ws)
  (_, h) <- readIORef pipes
  l <- hGetLine h
  case words l of
    "ok" : a -> pure (fst (r a))
    _ : m : _ -> tell "error" (dec m) >> throwIO Stop
    _ -> throwIO Stop

-- | Runs all splices; the first new name gets the first number.
run :: Integer -> [Splice] -> IO ()
run from ss = do
  out <- fdToHandle =<< c_dup 1
  inp <- fdToHandle =<< c_dup 0
  -- What the splices print must not get between the messages.
  _ <- c_dup2 2 1
  hSetEncoding out utf8
  hSetEncoding inp utf8
  writeIORef pipes (out, inp)
  writeIORef unique from
  _ <- c_looked_at 1
  forM_ (zip [0 ..] ss) $ \(i, s) -> do
    writeIORef current i
    splice i s
  fs <- readIORef finalizers
  mapM_ (\f -> splice (-1) ("" <$ runQ f)) (reverse fs)
  hFlush stdout
  -- The files that were read, if the results depend on nothing else.
  p <- c_looked_at 0
  unless (p == nullPtr) $ peekCString p >>= \l -> send (unwords ("used" : map enc (lines l)))
  send "end"

foreign import ccall "hs_looked_at" c_looked_at :: Int -> IO (Ptr CChar)

splice :: Int -> Splice -> IO ()
splice i (M m) = do
  writeIORef told []
  r <- try (m >>= \t -> evaluate (length t) >> pure t)
  case r of
    Right _ -> pure ()
    Left e
      | Just Stop <- fromException e -> pure ()
      | otherwise -> tell "error" ("Exception when trying to run compile-time code:\n" ++ displayException (e :: SomeException))
  ms <- reverse <$> readIORef told
  forM_ ms $ \(k, s) -> send (unwords [k, show i, enc s])
  case r of
    Right t | all ((/= "error") . fst) ms -> send ("done " ++ show i ++ " " ++ t)
    _ -> send ("failed " ++ show i)

expS :: Q Exp -> Splice
expS q = expText <$> runQ q

typedS :: Code Q a -> Splice
typedS = expS . unTypeCode

patS :: Q Pat -> Splice
patS q = patText <$> runQ q

typeS :: Q Type -> Splice
typeS q = typeText <$> runQ q

decsS :: Q [Dec] -> Splice
decsS q = do
  ds <- runQ q
  M (declare ds)
  pure (decsText ds)

-- | Tells which names of its own a list of declarations defines, so that the
-- rest of the module can use them without their numbers.
declare :: [Dec] -> IO ()
declare ds = do
  i <- readIORef current
  let ns = [[if t then "t" else "v", enc o, enc (nameText n)] | (t, n@(Name (OccName o) f)) <- concatMap defined ds, numbered f]
  unless (null ns) (send (unwords ("names" : show i : concat ns)))
  where
    numbered (NameU _) = True
    numbered (NameL _) = True
    numbered _ = False

-- | The names that it defines, and whether they are those of types.
defined :: Dec -> [(Bool, Name)]
defined d = case d of
  FunD n _ -> vals [n]
  ValD p _ _ -> vals (patNames p)
  DataD _ n _ _ cs _ -> typ n (concatMap conNames cs)
  NewtypeD _ n _ _ c _ -> typ n (conNames c)
  TypeDataD n _ _ cs -> [(True, x) | x <- n : concatMap conNames cs]
  TySynD n _ _ -> typ n []
  ClassD _ n _ _ ds -> (True, n) : concatMap inClass ds
  SigD n _ -> vals [n]
  ForeignD (ImportF _ _ _ n _) -> vals [n]
  DataFamilyD n _ _ -> typ n []
  DataInstD _ _ _ _ cs _ -> vals (concatMap conNames cs)
  NewtypeInstD _ _ _ _ c _ -> vals (conNames c)
  OpenTypeFamilyD (TypeFamilyHead n _ _ _) -> typ n []
  ClosedTypeFamilyD (TypeFamilyHead n _ _ _) _ -> typ n []
  PatSynD n args _ _ -> vals (n : case args of RecordPatSyn fs -> fs; _ -> [])
  _ -> []
  where
    vals = map (\n -> (False, n))
    typ n cs = (True, n) : vals cs
    inClass x = case x of
      FunD {} -> []
      _ -> defined x

conNames :: Con -> [Name]
conNames c = case c of
  RecC n fs -> n : [f | (f, _, _) <- fs]
  RecGadtC ns fs _ -> ns ++ [f | (f, _, _) <- fs]
  ForallC _ _ x -> conNames x
  _ -> get_cons_names c

patNames :: Pat -> [Name]
patNames p = case p of
  VarP n -> [n]
  TupP ps -> concatMap patNames ps
  UnboxedTupP ps -> concatMap patNames ps
  UnboxedSumP x _ _ -> patNames x
  ConP _ _ ps -> concatMap patNames ps
  InfixP a _ b -> patNames a ++ patNames b
  UInfixP a _ b -> patNames a ++ patNames b
  ParensP x -> patNames x
  TildeP x -> patNames x
  BangP x -> patNames x
  AsP n x -> n : patNames x
  RecP _ fs -> concatMap (patNames . snd) fs
  ListP ps -> concatMap patNames ps
  SigP x _ -> patNames x
  ViewP _ x -> patNames x
  _ -> []

-- | What `[q|text|]` is, in each place.
data Quoter = QExp | QPat | QType | QDecs

quasi :: Quoter -> QuasiQuoter -> String -> Splice
quasi k q s = case k of
  QExp -> expS (quoteExp q s)
  QPat -> patS (quotePat q s)
  QType -> typeS (quoteType q s)
  QDecs -> decsS (quoteDec q s)

instance Quasi M where
  qNewName s = M $ do
    n <- readIORef unique
    writeIORef unique $! n + 1
    pure (mkNameU s n)
  qReport b s = M (tell (if b then "error" else "warning") s)
  qRecover (M h) (M m) = M $ do
    old <- readIORef told
    writeIORef told []
    r <- try m
    new <- readIORef told
    let bad = any ((== "error") . fst) new
    case r of
      Right x | not bad -> writeIORef told (new ++ old) >> pure x
      Left e | Just a <- fromException e -> throwIO (a :: SomeAsyncException)
      _ -> writeIORef told old >> h
  qLookupName t s = M (ask ["lookup", if t then "t" else "v", enc s] (opt name))
  qReify n = M (ask ("reify" : putName n) info)
  qReifyFixity n = M (ask ("fixity" : putName n) (opt fixity))
  qReifyType n = M (ask ("type" : putName n) type_)
  qReifyInstances n ts = M (ask ("instances" : putName n ++ [enc (unwords (map typeText ts))]) (list decl))
  qReifyRoles n = M (ask ("roles" : putName n) (list (word' role)))
    where
      role "n" = NominalR
      role "p" = PhantomR
      role _ = RepresentationalR
  qReifyAnnotations _ = pure []
  qReifyModule _ = fail "reifyModule is not supported"
  qReifyConStrictness n = M (ask ("strictness" : putName n) (list (word' (\s -> if s == "!" then DecidedStrict else DecidedLazy))))
  qLocation = M $ do
    i <- readIORef current
    ask ["location", show i] (is Loc <&> string <&> string <&> string <&> place <&> place)
    where
      place = is (,) <&> number <&> number
  qGetPackageRoot = M currentFolder
  qAddDependentFile p = M (send ("depend " ++ enc p))
  qAddTempFile s = M (ask ["temp", enc s] string)
  qAddTopDecls ds = M $ do
    declare ds
    send ("top " ++ decsText ds)
  qAddForeignFilePath _ _ = fail "C code in splices is not supported"
  qAddModFinalizer f = M (modifyIORef finalizers (f :))
  qAddCorePlugin _ = fail "addCorePlugin is not supported"
  qGetQ = M ((\ds -> case [x | Just x <- map fromDynamic ds] of x : _ -> Just x; [] -> Nothing) <$> readIORef kept)
  qPutQ x = M (modifyIORef kept (toDyn x :))
  qIsExtEnabled e = (e `elem`) <$> qExtsEnabled
  qExtsEnabled = M ((\ws -> [e | (s, e) <- allExtensions, s `elem` ws]) <$> ask ["extensions"] (list string))
  qPutDoc _ _ = pure ()
  qGetDoc _ = pure Nothing

foreign import ccall unsafe "getcwd" getcwd :: Ptr CChar -> CSize -> IO (Ptr CChar)

currentFolder :: IO FilePath
currentFolder = allocaBytes 4097 (\p -> getcwd p 4096 >> peekCString p)

allExtensions :: [(String, Extension)]
allExtensions = [(show e, e) | e <- [minBound .. maxBound]]

-- Words.

-- | Any text as one word.
enc :: String -> String
enc "" = "%"
enc s = concatMap one s
  where
    one c
      | isAscii c && (isAlphaNum c || c `elem` "_.'") = [c]
      | otherwise = '%' : showHex (ord c) ";"

dec :: String -> String
dec "%" = ""
dec s = case s of
  '%' : r | (h, ';' : t) <- break (== ';') r, [(n, "")] <- readHex h -> chr n : dec t
  c : r -> c : dec r
  [] -> []

putName :: Name -> [String]
putName n@(Name (OccName o) f) = case f of
  NameS -> ["s", enc o]
  NameQ (ModName m) -> ["q", enc m, enc o]
  NameG s (PkgName p) (ModName m) -> ["g", space s, enc p, enc m, enc o]
  _ -> ["s", enc (nameText n)]
  where
    space s = case s of
      TcClsName -> "t"
      _ -> "v"

type Reader a = [String] -> (a, [String])

word' :: (String -> a) -> Reader a
word' f (w : r) = (f w, r)
word' _ [] = error "an answer of the compiler ended too early"

string :: Reader String
string = word' dec

number :: Reader Int
number = word' read

list :: Reader a -> Reader [a]
list f ws = go n r
  where
    (n, r) = number ws
    go 0 t = ([], t)
    go k t = let (x, u) = f t; (xs, v) = go (k - 1) u in (x : xs, v)

opt :: Reader a -> Reader (Maybe a)
opt f ws = case list f ws of
  (x : _, r) -> (Just x, r)
  (_, r) -> (Nothing, r)

-- | Readers one after the other.
(<&>) :: Reader (a -> b) -> Reader a -> Reader b
(f <&> g) ws = let (h, r) = f ws; (x, s) = g r in (h x, s)

infixl 4 <&>

is :: a -> Reader a
is x r = (x, r)

name :: Reader Name
name (w : ws) = case w of
  "s" -> (is mkNameS <&> string) ws
  "f" -> (is mkNameG_fld <&> string <&> string <&> string <&> string) ws
  "t" -> (is mkNameG_tc <&> string <&> string <&> string) ws
  "d" -> (is mkNameG_d <&> string <&> string <&> string) ws
  "tuple" -> (is tupleTypeName <&> number) ws
  "tupled" -> (is tupleDataName <&> number) ws
  _ -> (is mkNameG_v <&> string <&> string <&> string) ws
name [] = error "an answer of the compiler ended too early"

type_ :: Reader Type
type_ (w : ws) = case w of
  "var" -> (is VarT <&> name) ws
  "con" -> (is ConT <&> name) ws
  "pcon" -> (is PromotedT <&> name) ws
  "app" -> (is AppT <&> type_ <&> type_) ws
  "fun" -> (ArrowT, ws)
  "eq" -> (EqualityT, ws)
  "star" -> (StarT, ws)
  "constraint" -> (ConstraintT, ws)
  "list" -> (ListT, ws)
  "tuple" -> (is TupleT <&> number) ws
  "forall" -> (is ForallT <&> list (binder SpecifiedSpec) <&> list type_ <&> type_) ws
  "num" -> (is (LitT . NumTyLit . read) <&> string) ws
  "str" -> (is (LitT . StrTyLit) <&> string) ws
  "chr" -> (is (LitT . CharTyLit . head) <&> string) ws
  _ -> (WildCardT, ws)
type_ [] = error "an answer of the compiler ended too early"

binder :: f -> Reader (TyVarBndr f)
binder f (w : ws) = case w of
  "k" -> (is (\n k -> KindedTV n f k) <&> name <&> type_) ws
  _ -> (is (\n -> PlainTV n f) <&> name) ws
binder _ [] = error "an answer of the compiler ended too early"

field :: Reader BangType
field = is (,) <&> strictness <&> type_

strictness :: Reader Bang
strictness = word' (\s -> Bang NoSourceUnpackedness (if s == "!" then SourceStrict else NoSourceStrictness))

con :: Reader Con
con (w : ws) = case w of
  "normal" -> (is NormalC <&> name <&> list field) ws
  "rec" -> (is RecC <&> name <&> list named) ws
  "infix" -> (is (\n a b -> InfixC a n b) <&> name <&> field <&> field) ws
  "forall" -> (is ForallC <&> list (binder SpecifiedSpec) <&> list type_ <&> con) ws
  "gadt" -> (is (\n -> GadtC [n]) <&> name <&> list field <&> type_) ws
  _ -> (is (\n -> RecGadtC [n]) <&> name <&> list named <&> type_) ws
  where
    named = is (,,) <&> name <&> strictness <&> type_
con [] = error "an answer of the compiler ended too early"

fixity :: Reader Fixity
fixity = is (\d p -> Fixity p d) <&> word' (\s -> case s of "l" -> InfixL; "r" -> InfixR; _ -> InfixN) <&> number

decl :: Reader Dec
decl (w : ws) = case w of
  "data" -> (is (\n bs cs -> DataD [] n bs Nothing cs []) <&> name <&> list bndr <&> list con) ws
  "newtype" -> (is (\n bs c -> NewtypeD [] n bs Nothing c []) <&> name <&> list bndr <&> con) ws
  "synonym" -> (is TySynD <&> name <&> list bndr <&> type_) ws
  "class" -> (is ClassD <&> list type_ <&> name <&> list bndr <&> list dep <&> list decl) ws
  "sig" -> (is SigD <&> name <&> type_) ws
  "instance" -> (is (\cx t -> InstanceD Nothing cx t []) <&> list type_ <&> type_) ws
  "open" -> (is (\n bs k -> OpenTypeFamilyD (TypeFamilyHead n bs (KindSig k) Nothing)) <&> name <&> list bndr <&> type_) ws
  "closed" -> (is (\n bs k es -> ClosedTypeFamilyD (TypeFamilyHead n bs (KindSig k) Nothing) es) <&> name <&> list bndr <&> type_ <&> list eqn) ws
  "datafam" -> (is (\n bs k -> DataFamilyD n bs (Just k)) <&> name <&> list bndr <&> type_) ws
  "datainst" -> (is (\t cs -> DataInstD [] Nothing t Nothing cs []) <&> type_ <&> list con) ws
  "newinst" -> (is (\t c -> NewtypeInstD [] Nothing t Nothing c []) <&> type_ <&> con) ws
  _ -> (is TySynInstD <&> eqn) ws
  where
    bndr = binder BndrReq
    dep = is FunDep <&> list name <&> list name
    eqn = is (TySynEqn Nothing) <&> type_ <&> type_
decl [] = error "an answer of the compiler ended too early"

info :: Reader Info
info (w : ws) = case w of
  "class" -> (is ClassI <&> decl <&> list decl) ws
  "method" -> (is ClassOpI <&> name <&> type_ <&> name) ws
  "tycon" -> (is TyConI <&> decl) ws
  "family" -> (is FamilyI <&> decl <&> list decl) ws
  "prim" -> (is PrimTyConI <&> name <&> number <&> word' (== "1")) ws
  "con" -> (is DataConI <&> name <&> type_ <&> name) ws
  "synonym" -> (is PatSynI <&> name <&> type_) ws
  _ -> (is (\n t -> VarI n t Nothing) <&> name <&> type_) ws
info [] = error "an answer of the compiler ended too early"
