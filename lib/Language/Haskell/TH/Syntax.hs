{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Haskell programs as data, and the monad in which a program makes them.
module Language.Haskell.TH.Syntax
  ( Name (..),
    NameFlavour (..),
    NameSpace (..),
    NameIs (..),
    ModName (..),
    PkgName (..),
    OccName (..),
    Quote (..),
    Quasi (..),
    Q (..),
    Lift (..),
    TExp (..),
    Code (..),
    Bytes (..),
    ForeignSrcLang (..),
    Extension (..),
    addCorePlugin,
    addDependentFile,
    addForeignFile,
    addForeignFilePath,
    addForeignSource,
    addModFinalizer,
    addTempFile,
    addTopDecls,
    addrToByteArray,
    addrToByteArrayName,
    badIO,
    bindCode,
    bindCode_,
    cmpEq,
    compareBytes,
    counter,
    dataToExpQ,
    dataToPatQ,
    dataToQa,
    defaultFixity,
    eqBytes,
    extsEnabled,
    falseName,
    getDoc,
    getPackageRoot,
    getQ,
    get_cons_names,
    hoistCode,
    isExtEnabled,
    isInstance,
    joinCode,
    justName,
    leftName,
    liftCode,
    liftData,
    liftString,
    location,
    lookupName,
    lookupTypeName,
    lookupValueName,
    makeRelativeToProject,
    manyName,
    maxPrecedence,
    memcmp,
    mkModName,
    mkName,
    mkNameG,
    mkNameG_d,
    mkNameG_fld,
    mkNameG_tc,
    mkNameG_v,
    mkNameL,
    mkNameQ,
    mkNameS,
    mkNameU,
    mkOccName,
    mkPkgName,
    mk_tup_name,
    modString,
    nameBase,
    nameModule,
    namePackage,
    nameSpace,
    newDeclarationGroup,
    newNameIO,
    nonemptyName,
    nothingName,
    occString,
    oneName,
    pkgString,
    putDoc,
    putQ,
    recover,
    reify,
    reifyAnnotations,
    reifyConStrictness,
    reifyFixity,
    reifyInstances,
    reifyModule,
    reifyRoles,
    reifyType,
    report,
    reportError,
    reportWarning,
    rightName,
    runIO,
    runQ,
    sequenceQ,
    showName,
    showName',
    thenCmp,
    trueName,
    tupleDataName,
    tupleTypeName,
    unTypeCode,
    unTypeQ,
    unboxedSumDataName,
    unboxedSumTypeName,
    unboxedTupleDataName,
    unboxedTupleTypeName,
    unsafeCodeCoerce,
    unsafeTExpCoerce,
    AnnLookup (..),
    AnnTarget (..),
    Arity,
    Bang (..),
    BangType,
    BndrVis (..),
    Body (..),
    Callconv (..),
    CharPos,
    Clause (..),
    Con (..),
    Cxt,
    Dec (..),
    DecidedStrictness (..),
    DerivClause (..),
    DerivStrategy (..),
    DocLoc (..),
    Exp (..),
    FamilyResultSig (..),
    FieldExp,
    FieldPat,
    Fixity (..),
    FixityDirection (..),
    Foreign (..),
    FunDep (..),
    Guard (..),
    Info (..),
    InjectivityAnn (..),
    Inline (..),
    InstanceDec,
    Kind,
    Lit (..),
    Loc (..),
    Match (..),
    Module (..),
    ModuleInfo (..),
    NamespaceSpecifier (..),
    Overlap (..),
    ParentName,
    Pat (..),
    PatSynArgs (..),
    PatSynDir (..),
    PatSynType,
    Phases (..),
    Pragma (..),
    Pred,
    Range (..),
    Role (..),
    RuleBndr (..),
    RuleMatch (..),
    Safety (..),
    SourceStrictness (..),
    SourceUnpackedness (..),
    Specificity (..),
    Stmt (..),
    Strict,
    StrictType,
    SumAlt,
    SumArity,
    TyLit (..),
    TySynEqn (..),
    TyVarBndr (..),
    Type (..),
    TypeFamilyHead (..),
    Uniq,
    Unlifted,
    VarBangType,
    VarStrictType,
  )
where

import Control.Applicative (Alternative (..))
import Control.Monad
import Control.Monad.Fix (MonadFix (..))
import Control.Monad.IO.Class (MonadIO (..))
import Data.Array.Byte (ByteArray (..))
import Data.Char (isAlpha, isAlphaNum, isUpper)
import Data.Complex (Complex (..))
import Data.Data hiding (Fixity (..))
import Data.Fixed (Fixed (..))
import Data.Functor.Identity (Identity (..))
import Data.IORef
import Data.Int
import Data.List.NonEmpty (NonEmpty (..))
import Data.Ratio
import Data.Void (Void, absurd)
import Data.Word
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.ForeignPtr (ForeignPtr, withForeignPtr)
import Foreign.Marshal.Array (peekArray)
import Foreign.Ptr (Ptr, plusPtr)
import GHC.Base (Int (..))
import GHC.Generics (Generic)
import GHC.IsList (toList)
import GHC.Prim (Addr#, copyAddrToByteArray#, newByteArray#, unsafeFreezeByteArray#)
import GHC.ST (ST (..), runST)
import Language.Haskell.TH.LanguageExtensions (Extension (..))
import Numeric.Natural (Natural)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)

-- Names.

-- | The name of a module, such as `Data.Map`.
newtype ModName = ModName String deriving (Show, Eq, Ord, Data, Generic)

-- | The name of a package.
newtype PkgName = PkgName String deriving (Show, Eq, Ord, Data, Generic)

-- | A name without a module.
newtype OccName = OccName String deriving (Show, Eq, Ord, Data, Generic)

-- | A name of a program. `mkName` makes one that means whatever is in scope,
-- `newName` one that is different from all others, and `'f` or `''T` one that
-- always means what it means here.
data Name = Name OccName NameFlavour deriving (Eq, Data, Generic)

instance Ord Name where compare (Name o f) (Name p g) = compare f g <> compare o p

instance Show Name where show = showName

-- | What a name refers to: something in scope (`NameS`, `NameQ`), a variable
-- with a number of its own (`NameU`, `NameL`) or a definition of a module.
data NameFlavour
  = NameS
  | NameQ ModName
  | NameU !Uniq
  | NameL !Uniq
  | NameG NameSpace PkgName ModName
  deriving (Eq, Ord, Show, Data, Generic)

-- | Which kind of thing a global name is.
data NameSpace = VarName | DataName | TcClsName | FldName {fldParent :: !String} deriving (Eq, Ord, Show, Data, Generic)

-- | How a name is to be shown: by itself, before arguments or as an operator.
data NameIs = Alone | Applied | Infix

mkModName :: String -> ModName
mkModName = ModName

modString :: ModName -> String
modString (ModName m) = m

mkPkgName :: String -> PkgName
mkPkgName = PkgName

pkgString :: PkgName -> String
pkgString (PkgName m) = m

mkOccName :: String -> OccName
mkOccName = OccName

occString :: OccName -> String
occString (OccName o) = o

-- | The name without its module.
--
-- >>> nameBase (mkName "Data.Map.insert")
-- "insert"
nameBase :: Name -> String
nameBase (Name o _) = occString o

-- | The module that is part of the name.
nameModule :: Name -> Maybe String
nameModule (Name _ (NameQ m)) = Just (modString m)
nameModule (Name _ (NameG _ _ m)) = Just (modString m)
nameModule _ = Nothing

-- | The package that is part of the name.
namePackage :: Name -> Maybe String
namePackage (Name _ (NameG _ p _)) = Just (pkgString p)
namePackage _ = Nothing

-- | The kind of thing that a global name is.
nameSpace :: Name -> Maybe NameSpace
nameSpace (Name _ (NameG n _ _)) = Just n
nameSpace _ = Nothing

-- | A name that means what is in scope where it is used. It may have a module
-- in front.
mkName :: String -> Name
mkName s = case go [] s of
  ([], o) -> Name (OccName o) NameS
  (ms, o) -> Name (OccName o) (NameQ (ModName (foldr1 (\a b -> a ++ '.' : b) (reverse ms))))
  where
    go ms t@(c : _)
      | isUpper c, (m, '.' : r@(_ : _)) <- span inside t = go (m : ms) r
    go ms t = (ms, t)
    inside c = isAlphaNum c || c == '_' || c == '\''

mkNameU :: String -> Uniq -> Name
mkNameU s u = Name (OccName s) (NameU u)

mkNameL :: String -> Uniq -> Name
mkNameL s u = Name (OccName s) (NameL u)

mkNameQ :: String -> String -> Name
mkNameQ m o = Name (OccName o) (NameQ (ModName m))

mkNameG :: NameSpace -> String -> String -> String -> Name
mkNameG n p m o = Name (OccName o) (NameG n (PkgName p) (ModName m))

mkNameS :: String -> Name
mkNameS n = Name (OccName n) NameS

-- | Names of a value, a type and a constructor, by package, module and name.
mkNameG_v, mkNameG_tc, mkNameG_d :: String -> String -> String -> Name
mkNameG_v = mkNameG VarName
mkNameG_tc = mkNameG TcClsName
mkNameG_d = mkNameG DataName

-- | The name of a record field, with one constructor of its type.
mkNameG_fld :: String -> String -> String -> String -> Name
mkNameG_fld p m c = mkNameG (FldName c) p m

-- | The name as text, with its module or number.
showName :: Name -> String
showName = showName' Alone

showName' :: NameIs -> Name -> String
showName' ni nm = case ni of
  Alone -> whole
  Applied
    | word -> whole
    | otherwise -> "(" ++ whole ++ ")"
  Infix
    | word -> "`" ++ whole ++ "`"
    | otherwise -> whole
  where
    Name (OccName o) flavour = nm
    whole = case flavour of
      NameS -> o
      NameQ m -> modString m ++ "." ++ o
      NameU u -> o ++ "_" ++ show u
      NameL u -> o ++ "_" ++ show u
      NameG _ _ m -> modString m ++ "." ++ o
    word = case o of
      c : _ -> isAlpha c || c == '_' || c == '[' || c == '(' && take 2 o /= "(#" || c == '('
      [] -> False

baseName :: NameSpace -> String -> Name
baseName s = mkNameG s "ghc-internal" "Shsc.Base"

trueName, falseName, nothingName, justName, leftName, rightName, nonemptyName, oneName, manyName :: Name
trueName = baseName DataName "True"
falseName = baseName DataName "False"
nothingName = baseName DataName "Nothing"
justName = baseName DataName "Just"
leftName = baseName DataName "Left"
rightName = baseName DataName "Right"
nonemptyName = baseName DataName ":|"
oneName = mkNameG DataName "ghc-prim" "GHC.Types" "One"
manyName = mkNameG DataName "ghc-prim" "GHC.Types" "Many"

-- | The constructor and the type of tuples with that many parts.
tupleDataName, tupleTypeName :: Int -> Name
tupleDataName n = mk_tup_name n DataName True
tupleTypeName n = mk_tup_name n TcClsName True

unboxedTupleDataName, unboxedTupleTypeName :: Int -> Name
unboxedTupleDataName n = mk_tup_name n DataName False
unboxedTupleTypeName n = mk_tup_name n TcClsName False

mk_tup_name :: Int -> NameSpace -> Bool -> Name
mk_tup_name n space boxed = mkNameG space "ghc-prim" (if boxed then "GHC.Tuple" else "GHC.Types") occ
  where
    commas = replicate (n - 1) ','
    occ
      | not boxed = if space == DataName then "(#" ++ commas ++ "#)" else "Tuple" ++ show n ++ "#"
      | space == DataName = if n == 1 then "MkSolo" else "(" ++ commas ++ ")"
      | n == 0 = "Unit"
      | n == 1 = "Solo"
      | otherwise = "Tuple" ++ show n

unboxedSumDataName :: SumAlt -> SumArity -> Name
unboxedSumDataName a n = mkNameG DataName "ghc-prim" "GHC.Types" ("(#" ++ replicate (a - 1) '|' ++ "_" ++ replicate (n - a) '|' ++ "#)")

unboxedSumTypeName :: SumArity -> Name
unboxedSumTypeName n = mkNameG TcClsName "ghc-prim" "GHC.Types" ("Sum" ++ show n ++ "#")

-- Monads.

-- | Monads that can make new names: `Q` and `IO`.
class (Monad m) => Quote m where
  -- | A name that no other name is equal to. The text is for people.
  newName :: String -> m Name

instance Quote IO where newName = newNameIO

instance Quote Q where newName s = Q (qNewName s)

counter :: IORef Uniq
counter = unsafePerformIO (newIORef 0)
{-# NOINLINE counter #-}

newNameIO :: String -> IO Name
newNameIO s = do
  n <- atomicModifyIORef' counter (\c -> (c + 1, c))
  pure (mkNameU s n)

-- | What `Q` needs from the monad that runs it: the compiler, or `IO`, which
-- can only make names and do actions.
class (MonadIO m, MonadFail m) => Quasi m where
  qNewName :: String -> m Name
  qReport :: Bool -> String -> m ()
  qRecover :: m a -> m a -> m a
  qLookupName :: Bool -> String -> m (Maybe Name)
  qReify :: Name -> m Info
  qReifyFixity :: Name -> m (Maybe Fixity)
  qReifyType :: Name -> m Type
  qReifyInstances :: Name -> [Type] -> m [Dec]
  qReifyRoles :: Name -> m [Role]
  qReifyAnnotations :: (Data a) => AnnLookup -> m [a]
  qReifyModule :: Module -> m ModuleInfo
  qReifyConStrictness :: Name -> m [DecidedStrictness]
  qLocation :: m Loc
  qRunIO :: IO a -> m a
  qGetPackageRoot :: m FilePath
  qAddDependentFile :: FilePath -> m ()
  qAddTempFile :: String -> m FilePath
  qAddTopDecls :: [Dec] -> m ()
  qAddForeignFilePath :: ForeignSrcLang -> String -> m ()
  qAddModFinalizer :: Q () -> m ()
  qAddCorePlugin :: String -> m ()
  qGetQ :: (Typeable a) => m (Maybe a)
  qPutQ :: (Typeable a) => a -> m ()
  qIsExtEnabled :: Extension -> m Bool
  qExtsEnabled :: m [Extension]
  qPutDoc :: DocLoc -> String -> m ()
  qGetDoc :: DocLoc -> m (Maybe String)
  qRunIO = liftIO

instance Quasi IO where
  qNewName = newNameIO
  qReport True msg = hPutStrLn stderr ("Template Haskell error: " ++ msg)
  qReport False msg = hPutStrLn stderr ("Template Haskell error: " ++ msg)
  qRecover _ _ = badIO "recover"
  qLookupName _ _ = badIO "lookupName"
  qReify _ = badIO "reify"
  qReifyFixity _ = badIO "reifyFixity"
  qReifyType _ = badIO "reifyType"
  qReifyInstances _ _ = badIO "reifyInstances"
  qReifyRoles _ = badIO "reifyRoles"
  qReifyAnnotations _ = badIO "reifyAnnotations"
  qReifyModule _ = badIO "reifyModule"
  qReifyConStrictness _ = badIO "reifyConStrictness"
  qLocation = badIO "location"
  qGetPackageRoot = badIO "getPackageRoot"
  qAddDependentFile _ = badIO "addDependentFile"
  qAddTempFile _ = badIO "addTempFile"
  qAddTopDecls _ = badIO "addTopDecls"
  qAddForeignFilePath _ _ = badIO "addForeignFilePath"
  qAddModFinalizer _ = badIO "addModFinalizer"
  qAddCorePlugin _ = badIO "addCorePlugin"
  qGetQ = badIO "getQ"
  qPutQ _ = badIO "putQ"
  qIsExtEnabled _ = badIO "isExtEnabled"
  qExtsEnabled = badIO "extsEnabled"
  qPutDoc _ _ = badIO "putDoc"
  qGetDoc _ = badIO "getDoc"

badIO :: String -> IO a
badIO op = do
  qReport True ("Can't do `" ++ op ++ "' in the IO monad")
  fail "Template Haskell failure"

instance Quasi Q where
  qNewName = newName
  qReport = report
  qRecover = recover
  qLookupName = lookupName
  qReify = reify
  qReifyFixity = reifyFixity
  qReifyType = reifyType
  qReifyInstances = reifyInstances
  qReifyRoles = reifyRoles
  qReifyAnnotations = reifyAnnotations
  qReifyModule = reifyModule
  qReifyConStrictness = reifyConStrictness
  qLocation = location
  qRunIO = runIO
  qGetPackageRoot = getPackageRoot
  qAddDependentFile = addDependentFile
  qAddTempFile = addTempFile
  qAddTopDecls = addTopDecls
  qAddForeignFilePath = addForeignFilePath
  qAddModFinalizer = addModFinalizer
  qAddCorePlugin = addCorePlugin
  qGetQ = getQ
  qPutQ = putQ
  qIsExtEnabled = isExtEnabled
  qExtsEnabled = extsEnabled
  qPutDoc = putDoc
  qGetDoc = getDoc

-- | Computations that run while a program is compiled.
newtype Q a = Q {unQ :: forall m. (Quasi m) => m a}

-- | Runs a computation in another monad.
runQ :: (Quasi m) => Q a -> m a
runQ (Q m) = m

instance Functor Q where fmap f (Q x) = Q (fmap f x)

instance Applicative Q where
  pure x = Q (pure x)
  Q f <*> Q x = Q (f <*> x)
  Q m *> Q n = Q (m *> n)

instance Monad Q where Q m >>= k = Q (m >>= \x -> unQ (k x))

instance MonadFail Q where fail s = report True s >> Q (fail "Q monad failure")

instance MonadIO Q where liftIO x = Q (qRunIO x)

instance MonadFix Q where
  mfix k = do
    r <- runIO (newIORef (errorWithoutStackTrace "Q: a recursive result was used too early"))
    ans <- runIO (unsafePerformLater r)
    result <- k ans
    runIO (writeIORef r result)
    pure result
    where
      unsafePerformLater r = pure (unsafePerformIO (readIORef r))

instance Alternative Q where
  empty = fail "Q: empty"
  a <|> b = recover b a

instance MonadPlus Q

instance (Semigroup a) => Semigroup (Q a) where a <> b = (<>) <$> a <*> b

instance (Monoid a) => Monoid (Q a) where mempty = pure mempty

-- | Reports an error (`True`) or a warning, and goes on.
report :: Bool -> String -> Q ()
report b s = Q (qReport b s)

reportError :: String -> Q ()
reportError = report True

reportWarning :: String -> Q ()
reportWarning = report False

-- | `recover handler main` runs the handler when `main` fails.
recover :: Q a -> Q a -> Q a
recover (Q r) (Q m) = Q (qRecover r m)

-- | Finds a type (`True`) or a value in scope.
lookupName :: Bool -> String -> Q (Maybe Name)
lookupName ns s = Q (qLookupName ns s)

lookupTypeName, lookupValueName :: String -> Q (Maybe Name)
lookupTypeName = lookupName True
lookupValueName = lookupName False

-- | What the compiler knows about a name.
reify :: Name -> Q Info
reify v = Q (qReify v)

-- | The fixity of a name, if it was declared.
reifyFixity :: Name -> Q (Maybe Fixity)
reifyFixity nm = Q (qReifyFixity nm)

-- | The type of a value, or the kind of a type.
reifyType :: Name -> Q Type
reifyType nm = Q (qReifyType nm)

-- | The declarations around the current one that were already checked.
newDeclarationGroup :: Q [Dec]
newDeclarationGroup = pure []

-- | The instances of a class that may fit the types.
reifyInstances :: Name -> [Type] -> Q [InstanceDec]
reifyInstances cls tys = Q (qReifyInstances cls tys)

reifyRoles :: Name -> Q [Role]
reifyRoles nm = Q (qReifyRoles nm)

reifyAnnotations :: (Data a) => AnnLookup -> Q [a]
reifyAnnotations an = Q (qReifyAnnotations an)

reifyModule :: Module -> Q ModuleInfo
reifyModule m = Q (qReifyModule m)

reifyConStrictness :: Name -> Q [DecidedStrictness]
reifyConStrictness n = Q (qReifyConStrictness n)

-- | Whether there is an instance that may fit the types.
isInstance :: Name -> [Type] -> Q Bool
isInstance nm tys = not . null <$> reifyInstances nm tys

-- | Where the splice is.
location :: Q Loc
location = Q qLocation

-- | Does an action while compiling.
runIO :: IO a -> Q a
runIO m = Q (qRunIO m)

getPackageRoot :: Q FilePath
getPackageRoot = Q qGetPackageRoot

-- | A path below the folder of the package.
makeRelativeToProject :: FilePath -> Q FilePath
makeRelativeToProject fp
  | take 1 fp /= "/" = (\root -> root ++ "/" ++ fp) <$> getPackageRoot
  | otherwise = pure fp

-- | Compile again when the file changes.
addDependentFile :: FilePath -> Q ()
addDependentFile fp = Q (qAddDependentFile fp)

addTempFile :: String -> Q FilePath
addTempFile suffix = Q (qAddTempFile suffix)

addTopDecls :: [Dec] -> Q ()
addTopDecls ds = Q (qAddTopDecls ds)

addForeignFilePath :: ForeignSrcLang -> FilePath -> Q ()
addForeignFilePath lang fp = Q (qAddForeignFilePath lang fp)

addForeignSource, addForeignFile :: ForeignSrcLang -> String -> Q ()
addForeignSource lang src = do
  path <- addTempFile (case lang of LangC -> ".c"; LangCxx -> ".cpp"; LangObjc -> ".m"; LangObjcxx -> ".mm"; LangAsm -> ".s"; LangJs -> ".js"; RawObject -> ".a")
  runIO (writeFile path src)
  addForeignFilePath lang path
addForeignFile = addForeignSource

addModFinalizer :: Q () -> Q ()
addModFinalizer act = Q (qAddModFinalizer act)

addCorePlugin :: String -> Q ()
addCorePlugin plugin = Q (qAddCorePlugin plugin)

-- | A value that an earlier splice of the module left with `putQ`.
getQ :: (Typeable a) => Q (Maybe a)
getQ = Q qGetQ

putQ :: (Typeable a) => a -> Q ()
putQ x = Q (qPutQ x)

isExtEnabled :: Extension -> Q Bool
isExtEnabled ext = Q (qIsExtEnabled ext)

extsEnabled :: Q [Extension]
extsEnabled = Q qExtsEnabled

putDoc :: DocLoc -> String -> Q ()
putDoc t s = Q (qPutDoc t s)

getDoc :: DocLoc -> Q (Maybe String)
getDoc n = Q (qGetDoc n)

-- | The languages of `addForeignSource`.
data ForeignSrcLang = LangC | LangCxx | LangObjc | LangObjcxx | LangAsm | LangJs | RawObject deriving (Eq, Show, Generic)

sequenceQ :: forall m. (Monad m) => forall a. [m a] -> m [a]
sequenceQ = sequence

-- Typed expressions.

-- | An expression of type `a`.
newtype TExp a = TExp {unType :: Exp}

-- | A computation in `m` that gives an expression of type `a`: the type of
-- `[|| .. ||]`.
newtype Code m a = Code {examineCode :: m (TExp a)}

unTypeQ :: (Quote m) => m (TExp a) -> m Exp
unTypeQ m = m >>= \(TExp e) -> pure e

-- | Claims that an expression has a type. Nothing checks it.
unsafeTExpCoerce :: (Quote m) => m Exp -> m (TExp a)
unsafeTExpCoerce m = TExp <$> m

-- | Forgets the type.
unTypeCode :: (Quote m) => Code m a -> m Exp
unTypeCode = unTypeQ . examineCode

-- | Claims that an expression has a type. Nothing checks it.
unsafeCodeCoerce :: (Quote m) => m Exp -> Code m a
unsafeCodeCoerce m = Code (unsafeTExpCoerce m)

liftCode :: m (TExp a) -> Code m a
liftCode = Code

-- | Runs in another monad.
hoistCode :: (Monad m) => (forall x. m x -> n x) -> Code m a -> Code n a
hoistCode f (Code a) = Code (f a)

-- | Uses the result of an action to make an expression.
bindCode :: (Monad m) => m a -> (a -> Code m b) -> Code m b
bindCode q k = Code (q >>= examineCode . k)

bindCode_ :: (Monad m) => m a -> Code m b -> Code m b
bindCode_ q c = Code (q >> examineCode c)

joinCode :: (Monad m) => m (Code m a) -> Code m a
joinCode = flip bindCode id

-- Values as expressions.

-- | Types whose values can be turned into expressions. A quote does that with
-- the local variables in it. `deriving (Lift)` makes an instance.
class Lift t where
  -- | An expression for the value.
  lift :: (Quote m) => t -> m Exp
  lift = unTypeCode . liftTyped

  -- | An expression for the value, with its type.
  liftTyped :: (Quote m) => t -> Code m t
  liftTyped = unsafeCodeCoerce . lift

  {-# MINIMAL lift | liftTyped #-}

instance Lift Integer where lift x = pure (LitE (IntegerL (toInteger x)))

instance Lift Int where lift x = pure (LitE (IntegerL (toInteger x)))

instance Lift Int8 where lift x = pure (LitE (IntegerL (toInteger x)))

instance Lift Int16 where lift x = pure (LitE (IntegerL (toInteger x)))

instance Lift Int32 where lift x = pure (LitE (IntegerL (toInteger x)))

instance Lift Int64 where lift x = pure (LitE (IntegerL (toInteger x)))

instance Lift Word where lift x = pure (LitE (IntegerL (toInteger x)))

instance Lift Word8 where lift x = pure (LitE (IntegerL (toInteger x)))

instance Lift Word16 where lift x = pure (LitE (IntegerL (toInteger x)))

instance Lift Word32 where lift x = pure (LitE (IntegerL (toInteger x)))

instance Lift Word64 where lift x = pure (LitE (IntegerL (toInteger x)))

instance Lift Natural where lift x = pure (LitE (IntegerL (toInteger x)))

instance (Integral a) => Lift (Ratio a) where lift x = pure (LitE (RationalL (toRational x)))

instance Lift Float where lift x = pure (LitE (RationalL (toRational x)))

instance Lift Double where lift x = pure (LitE (RationalL (toRational x)))

instance Lift Char where lift x = pure (LitE (CharL x))

instance Lift Bool where lift b = pure (ConE (if b then trueName else falseName))

instance (Lift a) => Lift (Maybe a) where
  lift Nothing = pure (ConE nothingName)
  lift (Just x) = AppE (ConE justName) <$> lift x

instance (Lift a, Lift b) => Lift (Either a b) where
  lift (Left y) = AppE (ConE leftName) <$> lift y
  lift (Right y) = AppE (ConE rightName) <$> lift y

instance (Lift a) => Lift [a] where
  lift xs = do
    es <- mapM lift xs
    pure (case mapM char es of Just s@(_ : _) -> ListE (map (LitE . CharL) s); _ -> ListE es)
    where
      char (LitE (CharL c)) = Just c
      char _ = Nothing

-- | An expression for a string, as one literal.
liftString :: (Quote m) => String -> m Exp
liftString s = pure (LitE (StringL s))

instance (Lift a) => Lift (NonEmpty a) where
  lift (x :| xs) = (\a b -> InfixE (Just a) (ConE nonemptyName) (Just b)) <$> lift x <*> lift xs

instance (Lift a) => Lift (Complex a) where
  lift (x :+ y) = (\a b -> InfixE (Just a) (ConE (mkNameG_d "ghc-internal" "Data.Complex" ":+")) (Just b)) <$> lift x <*> lift y

instance Lift (Fixed a) where
  lift (MkFixed x) = pure (AppE (ConE (mkNameG_d "base" "Data.Fixed" "MkFixed")) (LitE (IntegerL x)))

instance (Lift a) => Lift (Identity a) where
  lift (Identity x) = AppE (ConE (mkNameG_d "ghc-internal" "Data.Functor.Identity" "Identity")) <$> lift x

instance Lift Void where lift = pure . absurd

instance Lift () where lift () = pure (ConE (tupleDataName 0))

instance (Lift a, Lift b) => Lift (a, b) where
  lift (a, b) = TupE . map Just <$> sequence [lift a, lift b]

instance (Lift a, Lift b, Lift c) => Lift (a, b, c) where
  lift (a, b, c) = TupE . map Just <$> sequence [lift a, lift b, lift c]

instance (Lift a, Lift b, Lift c, Lift d) => Lift (a, b, c, d) where
  lift (a, b, c, d) = TupE . map Just <$> sequence [lift a, lift b, lift c, lift d]

instance (Lift a, Lift b, Lift c, Lift d, Lift e) => Lift (a, b, c, d, e) where
  lift (a, b, c, d, e) = TupE . map Just <$> sequence [lift a, lift b, lift c, lift d, lift e]

instance (Lift a, Lift b, Lift c, Lift d, Lift e, Lift f) => Lift (a, b, c, d, e, f) where
  lift (a, b, c, d, e, f) = TupE . map Just <$> sequence [lift a, lift b, lift c, lift d, lift e, lift f]

instance (Lift a, Lift b, Lift c, Lift d, Lift e, Lift f, Lift g) => Lift (a, b, c, d, e, f, g) where
  lift (a, b, c, d, e, f, g) = TupE . map Just <$> sequence [lift a, lift b, lift c, lift d, lift e, lift f, lift g]

instance Lift ByteArray where
  lift a = do
    let bytes = toList a
    pure (AppE (AppE (VarE addrToByteArrayName) (LitE (IntegerL (fromIntegral (length bytes))))) (LitE (StringPrimL bytes)))

addrToByteArrayName :: Name
addrToByteArrayName = mkNameG_v "template-haskell" "Language.Haskell.TH.Syntax" "addrToByteArray"

-- | Copies that many bytes.
addrToByteArray :: Int -> Addr# -> ByteArray
addrToByteArray (I# len) addr =
  runST
    ( ST
        ( \s -> case newByteArray# len s of
            (# s1, mb #) -> case copyAddrToByteArray# addr mb 0# len s1 of
              s2 -> case unsafeFreezeByteArray# mb s2 of
                (# s3, ret #) -> (# s3, ByteArray ret #)
        )
    )

-- | A constructor application, literal or list for any value, by way of `Data`.
-- The first three functions say how to make each of them, and the fourth one
-- can take over for some types.
dataToQa :: forall m a k q. (Quote m, Data a) => (Name -> k) -> (Lit -> m q) -> (k -> [m q] -> m q) -> (forall b. (Data b) => b -> Maybe (m q)) -> a -> m q
dataToQa mkCon mkLit appCon anti t = case anti t of
  Just y -> y
  Nothing -> case constrRep constr of
    AlgConstr _ -> appCon (mkCon conName) (gmapQ (dataToQa mkCon mkLit appCon anti) t)
    IntConstr n -> mkLit (IntegerL n)
    FloatConstr n -> mkLit (RationalL n)
    CharConstr c -> mkLit (CharL c)
  where
    constr = toConstr t
    con = typeRepTyCon (typeOf t)
    conName = case showConstr constr of
      "(:)" -> baseName DataName ":"
      "[]" -> baseName DataName "[]"
      "()" -> tupleDataName 0
      s@('(' : ',' : _) -> tupleDataName (length s - 1)
      -- A function in place of a constructor, for an abstract type.
      s@(c : _)
        | isAlpha c,
          not (isUpper c) -> case break (== '.') s of
            _ -> mkNameG_v (tyConPackage con) (tyConModule con) s
      s -> mkNameG_d (tyConPackage con) (tyConModule con) s

-- | An expression for any value. The function can take over for some types.
dataToExpQ :: (Quote m, Data a) => (forall b. (Data b) => b -> Maybe (m Exp)) -> a -> m Exp
dataToExpQ = dataToQa con (pure . LitE) (foldl (\x y -> AppE <$> x <*> y))
  where
    con n = pure (if isVar n then VarE n else ConE n)
    isVar n = nameSpace n == Just VarName

-- | `lift` for any value with `Data`.
liftData :: (Quote m, Data a) => a -> m Exp
liftData = dataToExpQ (const Nothing)

-- | A pattern for any value.
dataToPatQ :: (Quote m, Data a) => (forall b. (Data b) => b -> Maybe (m Pat)) -> a -> m Pat
dataToPatQ = dataToQa id (pure . LitP) (\n ps -> ConP n [] <$> sequence ps)

-- | Bytes in memory, for `BytesPrimL`.
data Bytes = Bytes {bytesPtr :: ForeignPtr Word8, bytesOffset :: Word, bytesSize :: Word} deriving (Data, Generic)

instance Show Bytes where
  show b = unsafePerformIO (withForeignPtr (bytesPtr b) (\p -> peekBytes (p `plusPtr` fromIntegral (bytesOffset b)) (fromIntegral (bytesSize b))))

instance Eq Bytes where (==) = eqBytes

instance Ord Bytes where compare = compareBytes

eqBytes :: Bytes -> Bytes -> Bool
eqBytes a b = bytesSize a == bytesSize b && compareBytes a b == EQ

compareBytes :: Bytes -> Bytes -> Ordering
compareBytes a b = compare (content a) (content b)
  where
    content x = unsafePerformIO (withForeignPtr (bytesPtr x) (\p -> peekArray (fromIntegral (bytesSize x)) (p `plusPtr` fromIntegral (bytesOffset x) :: Ptr Word8)))

peekBytes :: Ptr Word8 -> Int -> IO String
peekBytes p n = map (toEnum . fromIntegral) <$> peekArray n p

foreign import ccall unsafe "memcmp" memcmp :: Ptr a -> Ptr b -> CSize -> IO CInt

cmpEq :: Ordering -> Bool
cmpEq EQ = True
cmpEq _ = False

thenCmp :: Ordering -> Ordering -> Ordering
thenCmp EQ o2 = o2
thenCmp o1 _ = o1

-- Syntax trees.

-- | The highest precedence of an operator, 9.
maxPrecedence :: Int
maxPrecedence = 9

-- | The fixity of operators without a declaration.
defaultFixity :: Fixity
defaultFixity = Fixity maxPrecedence InfixL

-- | The names of the constructors that a `Con` declares.
get_cons_names :: Con -> [Name]
get_cons_names con = case con of
  NormalC n _ -> [n]
  RecC n _ -> [n]
  InfixC _ n _ -> [n]
  ForallC _ _ c -> get_cons_names c
  GadtC ns _ _ -> ns
  RecGadtC ns _ _ -> ns

-- | Where to look for annotations.
data AnnLookup
  = AnnLookupModule Module
  | AnnLookupName Name
  deriving (Show, Eq, Ord, Data, Generic)

-- | What an annotation is about.
data AnnTarget
  = ModuleAnnotation
  | TypeAnnotation Name
  | ValueAnnotation Name
  deriving (Show, Eq, Ord, Data, Generic)

type Arity = Int

-- | Pragma and strictness of a field.
data Bang
  = Bang SourceUnpackedness SourceStrictness
  deriving (Show, Eq, Ord, Data, Generic)

type BangType = (Bang, Type)

-- | Whether a parameter of a declaration is visible: `a` or `@a`.
data BndrVis
  = BndrReq
  | BndrInvis
  deriving (Show, Eq, Ord, Data, Generic)

-- | The right side of a definition or an alternative.
data Body
  = GuardedB [(Guard, Exp)]
  | NormalB Exp
  deriving (Show, Eq, Ord, Data, Generic)

-- | How a foreign function is called.
data Callconv
  = CCall
  | StdCall
  | CApi
  | Prim
  | JavaScript
  deriving (Show, Eq, Ord, Data, Generic)

type CharPos = (Int, Int)

-- | An equation: `f { p1 p2 = body where decs }`.
data Clause
  = Clause [Pat] Body [Dec]
  deriving (Show, Eq, Ord, Data, Generic)

-- | A constructor in a data declaration.
data Con
  = NormalC Name [BangType]
  | RecC Name [VarBangType]
  | InfixC BangType Name BangType
  | ForallC [TyVarBndr Specificity] Cxt Con
  | GadtC [Name] [BangType] Type
  | RecGadtC [Name] [VarBangType] Type
  deriving (Show, Eq, Ord, Data, Generic)

type Cxt = [Pred]

-- | A declaration.
data Dec
  = FunD Name [Clause]
  | ValD Pat Body [Dec]
  | DataD Cxt Name [TyVarBndr BndrVis] (Maybe Kind) [Con] [DerivClause]
  | NewtypeD Cxt Name [TyVarBndr BndrVis] (Maybe Kind) Con [DerivClause]
  | TypeDataD Name [TyVarBndr BndrVis] (Maybe Kind) [Con]
  | TySynD Name [TyVarBndr BndrVis] Type
  | ClassD Cxt Name [TyVarBndr BndrVis] [FunDep] [Dec]
  | InstanceD (Maybe Overlap) Cxt Type [Dec]
  | SigD Name Type
  | KiSigD Name Kind
  | ForeignD Foreign
  | InfixD Fixity NamespaceSpecifier Name
  | DefaultD [Type]
  | PragmaD Pragma
  | DataFamilyD Name [TyVarBndr BndrVis] (Maybe Kind)
  | DataInstD Cxt (Maybe [TyVarBndr ()]) Type (Maybe Kind) [Con] [DerivClause]
  | NewtypeInstD Cxt (Maybe [TyVarBndr ()]) Type (Maybe Kind) Con [DerivClause]
  | TySynInstD TySynEqn
  | OpenTypeFamilyD TypeFamilyHead
  | ClosedTypeFamilyD TypeFamilyHead [TySynEqn]
  | RoleAnnotD Name [Role]
  | StandaloneDerivD (Maybe DerivStrategy) Cxt Type
  | DefaultSigD Name Type
  | PatSynD Name PatSynArgs PatSynDir Pat
  | PatSynSigD Name PatSynType
  | ImplicitParamBindD String Exp
  deriving (Show, Eq, Ord, Data, Generic)

-- | What the compiler made of a field.
data DecidedStrictness
  = DecidedLazy
  | DecidedStrict
  | DecidedUnpack
  deriving (Show, Eq, Ord, Data, Generic)

-- | A `deriving` clause.
data DerivClause
  = DerivClause (Maybe DerivStrategy) Cxt
  deriving (Show, Eq, Ord, Data, Generic)

-- | How an instance is derived.
data DerivStrategy
  = StockStrategy
  | AnyclassStrategy
  | NewtypeStrategy
  | ViaStrategy Type
  deriving (Show, Eq, Ord, Data, Generic)

-- | What documentation is about.
data DocLoc
  = ModuleDoc
  | DeclDoc Name
  | ArgDoc Name Int
  | InstDoc Type
  deriving (Show, Eq, Ord, Data, Generic)

-- | An expression.
data Exp
  = VarE Name
  | ConE Name
  | LitE Lit
  | AppE Exp Exp
  | AppTypeE Exp Type
  | InfixE (Maybe Exp) Exp (Maybe Exp)
  | UInfixE Exp Exp Exp
  | ParensE Exp
  | LamE [Pat] Exp
  | LamCaseE [Match]
  | LamCasesE [Clause]
  | TupE [Maybe Exp]
  | UnboxedTupE [Maybe Exp]
  | UnboxedSumE Exp SumAlt SumArity
  | CondE Exp Exp Exp
  | MultiIfE [(Guard, Exp)]
  | LetE [Dec] Exp
  | CaseE Exp [Match]
  | DoE (Maybe ModName) [Stmt]
  | MDoE (Maybe ModName) [Stmt]
  | CompE [Stmt]
  | ArithSeqE Range
  | ListE [Exp]
  | SigE Exp Type
  | RecConE Name [FieldExp]
  | RecUpdE Exp [FieldExp]
  | StaticE Exp
  | UnboundVarE Name
  | LabelE String
  | ImplicitParamVarE String
  | GetFieldE Exp String
  | ProjectionE (NonEmpty String)
  | TypedBracketE Exp
  | TypedSpliceE Exp
  | TypeE Type
  deriving (Show, Eq, Ord, Data, Generic)

-- | The result of a type family.
data FamilyResultSig
  = NoSig
  | KindSig Kind
  | TyVarSig (TyVarBndr ())
  deriving (Show, Eq, Ord, Data, Generic)

type FieldExp = (Name, Exp)

type FieldPat = (Name, Pat)

-- | Precedence and direction of an operator.
data Fixity
  = Fixity Int FixityDirection
  deriving (Show, Eq, Ord, Data, Generic)

-- | To which side an operator groups.
data FixityDirection
  = InfixL
  | InfixR
  | InfixN
  deriving (Show, Eq, Ord, Data, Generic)

-- | A foreign import or export.
data Foreign
  = ImportF Callconv Safety String Name Type
  | ExportF Callconv String Name Type
  deriving (Show, Eq, Ord, Data, Generic)

-- | A functional dependency.
data FunDep
  = FunDep [Name] [Name]
  deriving (Show, Eq, Ord, Data, Generic)

-- | What stands after `|`.
data Guard
  = NormalG Exp
  | PatG [Stmt]
  deriving (Show, Eq, Ord, Data, Generic)

-- | What `reify` gives for a name.
data Info
  = ClassI Dec [InstanceDec]
  | ClassOpI Name Type ParentName
  | TyConI Dec
  | FamilyI Dec [InstanceDec]
  | PrimTyConI Name Arity Unlifted
  | DataConI Name Type ParentName
  | PatSynI Name PatSynType
  | VarI Name Type (Maybe Dec)
  | TyVarI Name Type
  deriving (Show, Eq, Ord, Data, Generic)

-- | What the result of a type family determines.
data InjectivityAnn
  = InjectivityAnn Name [Name]
  deriving (Show, Eq, Ord, Data, Generic)

-- | Which `INLINE` pragma.
data Inline
  = NoInline
  | Inline
  | Inlinable
  deriving (Show, Eq, Ord, Data, Generic)

type InstanceDec = Dec

type Kind = Type

-- | A literal.
data Lit
  = CharL Char
  | StringL String
  | IntegerL Integer
  | RationalL Rational
  | IntPrimL Integer
  | WordPrimL Integer
  | FloatPrimL Rational
  | DoublePrimL Rational
  | StringPrimL [Word8]
  | BytesPrimL Bytes
  | CharPrimL Char
  deriving (Show, Eq, Ord, Data, Generic)

-- | A place in a source file.
data Loc
  = Loc {loc_filename :: String, loc_package :: String, loc_module :: String, loc_start :: CharPos, loc_end :: CharPos}
  deriving (Show, Eq, Ord, Data, Generic)

-- | An alternative of `case`.
data Match
  = Match Pat Body [Dec]
  deriving (Show, Eq, Ord, Data, Generic)

-- | A module of a package.
data Module
  = Module PkgName ModName
  deriving (Show, Eq, Ord, Data, Generic)

-- | What `reifyModule` gives: the imports.
data ModuleInfo
  = ModuleInfo [Module]
  deriving (Show, Eq, Ord, Data, Generic)

-- | Which names a fixity is for.
data NamespaceSpecifier
  = NoNamespaceSpecifier
  | TypeNamespaceSpecifier
  | DataNamespaceSpecifier
  deriving (Show, Eq, Ord, Data, Generic)

-- | Which `OVERLAPPING` pragma.
data Overlap
  = Overlappable
  | Overlapping
  | Overlaps
  | Incoherent
  deriving (Show, Eq, Ord, Data, Generic)

type ParentName = Name

-- | A pattern.
data Pat
  = LitP Lit
  | VarP Name
  | TupP [Pat]
  | UnboxedTupP [Pat]
  | UnboxedSumP Pat SumAlt SumArity
  | ConP Name [Type] [Pat]
  | InfixP Pat Name Pat
  | UInfixP Pat Name Pat
  | ParensP Pat
  | TildeP Pat
  | BangP Pat
  | AsP Name Pat
  | WildP
  | RecP Name [FieldPat]
  | ListP [Pat]
  | SigP Pat Type
  | ViewP Exp Pat
  | TypeP Type
  | InvisP Type
  deriving (Show, Eq, Ord, Data, Generic)

-- | The arguments of a pattern synonym.
data PatSynArgs
  = PrefixPatSyn [Name]
  | InfixPatSyn Name Name
  | RecordPatSyn [Name]
  deriving (Show, Eq, Ord, Data, Generic)

-- | Whether a pattern synonym is also an expression.
data PatSynDir
  = Unidir
  | ImplBidir
  | ExplBidir [Clause]
  deriving (Show, Eq, Ord, Data, Generic)

type PatSynType = Type

-- | When a pragma is active.
data Phases
  = AllPhases
  | FromPhase Int
  | BeforePhase Int
  deriving (Show, Eq, Ord, Data, Generic)

-- | A pragma.
data Pragma
  = InlineP Name Inline RuleMatch Phases
  | OpaqueP Name
  | SpecialiseP Name Type (Maybe Inline) Phases
  | SpecialiseInstP Type
  | RuleP String (Maybe [TyVarBndr ()]) [RuleBndr] Exp Exp Phases
  | AnnP AnnTarget Exp
  | LineP Int String
  | CompleteP [Name] (Maybe Name)
  | SCCP Name (Maybe String)
  deriving (Show, Eq, Ord, Data, Generic)

type Pred = Type

-- | `[a, b .. c]` with some parts left out.
data Range
  = FromR Exp
  | FromThenR Exp Exp
  | FromToR Exp Exp
  | FromThenToR Exp Exp Exp
  deriving (Show, Eq, Ord, Data, Generic)

-- | The role of a type parameter.
data Role
  = NominalR
  | RepresentationalR
  | PhantomR
  | InferR
  deriving (Show, Eq, Ord, Data, Generic)

-- | A variable of a rewrite rule.
data RuleBndr
  = RuleVar Name
  | TypedRuleVar Name Type
  deriving (Show, Eq, Ord, Data, Generic)

-- | `CONLIKE` or not.
data RuleMatch
  = ConLike
  | FunLike
  deriving (Show, Eq, Ord, Data, Generic)

-- | Whether a foreign function may call back.
data Safety
  = Unsafe
  | Safe
  | Interruptible
  deriving (Show, Eq, Ord, Data, Generic)

-- | The strictness written on a field.
data SourceStrictness
  = NoSourceStrictness
  | SourceLazy
  | SourceStrict
  deriving (Show, Eq, Ord, Data, Generic)

-- | The `UNPACK` pragma of a field.
data SourceUnpackedness
  = NoSourceUnpackedness
  | SourceNoUnpack
  | SourceUnpack
  deriving (Show, Eq, Ord, Data, Generic)

-- | Whether a type variable can be given with `@`.
data Specificity
  = SpecifiedSpec
  | InferredSpec
  deriving (Show, Eq, Ord, Data, Generic)

-- | A statement of `do` or a comprehension.
data Stmt
  = BindS Pat Exp
  | LetS [Dec]
  | NoBindS Exp
  | ParS [[Stmt]]
  | RecS [Stmt]
  deriving (Show, Eq, Ord, Data, Generic)

type Strict = Bang

type StrictType = BangType

type SumAlt = Int

type SumArity = Int

-- | A literal in a type.
data TyLit
  = NumTyLit Integer
  | StrTyLit String
  | CharTyLit Char
  deriving (Show, Eq, Ord, Data, Generic)

-- | An equation of a type family.
data TySynEqn
  = TySynEqn (Maybe [TyVarBndr ()]) Type Type
  deriving (Show, Eq, Ord, Data, Generic)

-- | A bound type variable, with a flag that depends on the place.
data TyVarBndr flag
  = PlainTV Name flag
  | KindedTV Name flag Kind
  deriving (Show, Eq, Ord, Data, Generic, Functor, Foldable, Traversable)

-- | A type.
data Type
  = ForallT [TyVarBndr Specificity] Cxt Type
  | ForallVisT [TyVarBndr ()] Type
  | AppT Type Type
  | AppKindT Type Kind
  | SigT Type Kind
  | VarT Name
  | ConT Name
  | PromotedT Name
  | InfixT Type Name Type
  | UInfixT Type Name Type
  | PromotedInfixT Type Name Type
  | PromotedUInfixT Type Name Type
  | ParensT Type
  | TupleT Int
  | UnboxedTupleT Int
  | UnboxedSumT SumArity
  | ArrowT
  | MulArrowT
  | EqualityT
  | ListT
  | PromotedTupleT Int
  | PromotedNilT
  | PromotedConsT
  | StarT
  | ConstraintT
  | LitT TyLit
  | WildCardT
  | ImplicitParamT String Type
  deriving (Show, Eq, Ord, Data, Generic)

-- | The first line of a type family.
data TypeFamilyHead
  = TypeFamilyHead Name [TyVarBndr BndrVis] FamilyResultSig (Maybe InjectivityAnn)
  deriving (Show, Eq, Ord, Data, Generic)

type Uniq = Integer

type Unlifted = Bool

type VarBangType = (Name, Bang, Type)

type VarStrictType = VarBangType
