{-# LANGUAGE FlexibleInstances #-}

-- | Functions that build syntax trees. Each takes computations for the parts,
-- so quotes and these functions can be mixed: `varE`, `appE`, `lamE` make what
-- the constructors `VarE`, `AppE`, `LamE` stand for.
module Language.Haskell.TH.Lib
  ( DefaultBndrFlag (..),
    classD,
    closedTypeFamilyD,
    conP,
    constraintK,
    dataD,
    dataFamilyD,
    dataInstD,
    derivClause,
    doE,
    forallC,
    forallT,
    kindSig,
    kindedTV,
    mdoE,
    mkBytes,
    newtypeD,
    newtypeInstD,
    noSig,
    openTypeFamilyD,
    plainTV,
    pragRuleD,
    sigT,
    standaloneDerivWithStrategyD,
    starK,
    tupE,
    tySynD,
    tySynEqn,
    tyVarSig,
    unboxedTupE,
    BangQ,
    BangTypeQ,
    BodyQ,
    ClauseQ,
    CodeQ,
    ConQ,
    CxtQ,
    DecQ,
    DecsQ,
    DerivClauseQ,
    DerivStrategyQ,
    ExpQ,
    FamilyResultSigQ,
    FieldExpQ,
    FieldPatQ,
    GuardQ,
    InfoQ,
    KindQ,
    MatchQ,
    PatQ,
    PatSynArgsQ,
    PatSynDirQ,
    PredQ,
    RangeQ,
    RuleBndrQ,
    SourceStrictnessQ,
    SourceUnpackednessQ,
    StmtQ,
    StrictTypeQ,
    TExpQ,
    TyLitQ,
    TySynEqnQ,
    TyVarBndrSpec,
    TyVarBndrUnit,
    TyVarBndrVis,
    TypeQ,
    VarBangTypeQ,
    VarStrictTypeQ,
    anyclassStrategy,
    appE,
    appK,
    appKindT,
    appT,
    appTypeE,
    appsE,
    arithSeqE,
    arrowK,
    arrowT,
    asP,
    bang,
    bangP,
    bangType,
    bindS,
    bndrInvis,
    bndrReq,
    bytesPrimL,
    cApi,
    cCall,
    caseE,
    charL,
    charPrimL,
    charTyLit,
    classP,
    clause,
    compE,
    conE,
    conK,
    conT,
    condE,
    cxt,
    dataD_doc,
    dataInstD_doc,
    defaultD,
    defaultSigD,
    doublePrimL,
    dyn,
    equalP,
    equalityT,
    explBidir,
    fieldExp,
    fieldPat,
    floatPrimL,
    forImpD,
    forallVisT,
    fromE,
    fromR,
    fromThenE,
    fromThenR,
    fromThenToE,
    fromThenToR,
    fromToE,
    fromToR,
    funD,
    funD_doc,
    funDep,
    gadtC,
    getFieldE,
    guardedB,
    implBidir,
    implicitParamBindD,
    implicitParamT,
    implicitParamVarE,
    inferR,
    inferredSpec,
    infixApp,
    infixC,
    infixE,
    infixLD,
    infixND,
    infixP,
    infixPatSyn,
    infixRD,
    infixT,
    injectivityAnn,
    instanceD,
    instanceWithOverlapD,
    intPrimL,
    integerL,
    interruptible,
    invisP,
    isStrict,
    javaScript,
    kiSigD,
    kindedBndrTV,
    kindedInvisTV,
    labelE,
    lam1E,
    lamCaseE,
    lamCasesE,
    lamE,
    letE,
    letS,
    listE,
    listK,
    listP,
    listT,
    litE,
    litP,
    litT,
    match,
    moduleAnnotation,
    mulArrowT,
    multiIfE,
    newtypeD_doc,
    newtypeInstD_doc,
    newtypeStrategy,
    noBindS,
    noSourceStrictness,
    noSourceUnpackedness,
    nominalR,
    normalB,
    normalC,
    normalG,
    normalGE,
    notStrict,
    numTyLit,
    parS,
    parensE,
    parensP,
    parensT,
    patG,
    patGE,
    patSynD,
    patSynD_doc,
    patSynSigD,
    phantomR,
    plainBndrTV,
    plainInvisTV,
    pragAnnD,
    pragCompleteD,
    pragInlD,
    pragLineD,
    pragSpecD,
    pragSpecInlD,
    pragSpecInstD,
    prefixPatSyn,
    prim,
    projectionE,
    promotedConsT,
    promotedInfixT,
    promotedNilT,
    promotedT,
    promotedTupleT,
    promotedUInfixT,
    rationalL,
    recC,
    recConE,
    recGadtC,
    recP,
    recS,
    recUpdE,
    recordPatSyn,
    representationalR,
    roleAnnotD,
    ruleVar,
    safe,
    sectionL,
    sectionR,
    sigD,
    sigE,
    sigP,
    sourceLazy,
    sourceNoUnpack,
    sourceStrict,
    sourceUnpack,
    specifiedSpec,
    standaloneDerivD,
    staticE,
    stdCall,
    stockStrategy,
    strTyLit,
    strictType,
    stringE,
    stringL,
    stringPrimL,
    thisModule,
    tildeP,
    tupP,
    tupleK,
    tupleT,
    tySynInstD,
    uInfixE,
    uInfixP,
    uInfixT,
    unboundVarE,
    unboxedSumE,
    unboxedSumP,
    unboxedSumT,
    unboxedTupP,
    unboxedTupleT,
    unidir,
    unpacked,
    unsafe,
    valD,
    valueAnnotation,
    varBangType,
    varE,
    varK,
    varP,
    varStrictType,
    varT,
    viaStrategy,
    viewP,
    wildCardT,
    wildP,
    withDecDoc,
    withDecsDoc,
    wordPrimL,
  )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Word (Word8)
import Foreign.ForeignPtr (ForeignPtr)
import Language.Haskell.TH.Syntax

-- | The flag that `plainTV` gives a variable when nothing is said.
class DefaultBndrFlag flag where defaultBndrFlag :: flag

instance DefaultBndrFlag () where defaultBndrFlag = ()

instance DefaultBndrFlag Specificity where defaultBndrFlag = SpecifiedSpec

instance DefaultBndrFlag BndrVis where defaultBndrFlag = BndrReq

first3 :: (Quote m) => (m a, b, c) -> m a
first3 (a, _, _) = a

type BangQ = Q Bang

type BangTypeQ = Q BangType

type BodyQ = Q Body

type ClauseQ = Q Clause

type CodeQ = Code Q

type ConQ = Q Con

type CxtQ = Q Cxt

type DecQ = Q Dec

type DecsQ = Q [Dec]

type DerivClauseQ = Q DerivClause

type DerivStrategyQ = Q DerivStrategy

type ExpQ = Q Exp

type FamilyResultSigQ = Q FamilyResultSig

type FieldExpQ = Q FieldExp

type FieldPatQ = Q FieldPat

type GuardQ = Q Guard

type InfoQ = Q Info

type KindQ = Q Kind

type MatchQ = Q Match

type PatQ = Q Pat

type PatSynArgsQ = Q PatSynArgs

type PatSynDirQ = Q PatSynDir

type PredQ = Q Pred

type RangeQ = Q Range

type RuleBndrQ = Q RuleBndr

type SourceStrictnessQ = Q SourceStrictness

type SourceUnpackednessQ = Q SourceUnpackedness

type StmtQ = Q Stmt

type StrictTypeQ = Q StrictType

type TExpQ a = Q (TExp a)

type TyLitQ = Q TyLit

type TySynEqnQ = Q TySynEqn

type TyVarBndrSpec = TyVarBndr Specificity

type TyVarBndrUnit = TyVarBndr ()

type TyVarBndrVis = TyVarBndr BndrVis

type TypeQ = Q Type

type VarBangTypeQ = Q VarBangType

type VarStrictTypeQ = Q VarStrictType

classD :: (Quote m) => m Cxt -> Name -> [TyVarBndr BndrVis] -> [FunDep] -> [m Dec] -> m Dec
classD a b c d e = ClassD <$> a <*> pure b <*> pure c <*> pure d <*> sequence e

closedTypeFamilyD :: (Quote m) => Name -> [TyVarBndr BndrVis] -> FamilyResultSig -> Maybe InjectivityAnn -> [m TySynEqn] -> m Dec
closedTypeFamilyD tc tvs result inj eqns = ClosedTypeFamilyD (TypeFamilyHead tc tvs result inj) <$> sequence eqns

conP :: (Quote m) => Name -> [m Pat] -> m Pat
conP n ps = ConP n [] <$> sequence ps

constraintK :: Kind
constraintK = ConstraintT

dataD :: (Quote m) => m Cxt -> Name -> [TyVarBndr BndrVis] -> Maybe Kind -> [m Con] -> [m DerivClause] -> m Dec
dataD a b c d e f = DataD <$> a <*> pure b <*> pure c <*> pure d <*> sequence e <*> sequence f

dataFamilyD :: (Quote m) => Name -> [TyVarBndr BndrVis] -> Maybe Kind -> m Dec
dataFamilyD a b c = pure (DataFamilyD a b c)

dataInstD :: (Quote m) => m Cxt -> Name -> [m Type] -> Maybe Kind -> [m Con] -> [m DerivClause] -> m Dec
dataInstD ctx tc ts k cs ds = (\c t cons derivs -> DataInstD c Nothing (foldl AppT (ConT tc) t) k cons derivs) <$> ctx <*> sequence ts <*> sequence cs <*> sequence ds

derivClause :: (Quote m) => Maybe DerivStrategy -> [m Pred] -> m DerivClause
derivClause mds p = DerivClause mds <$> sequence p

doE :: (Quote m) => [m Stmt] -> m Exp
doE = fmap (DoE Nothing) . sequence

forallC :: (Quote m) => [TyVarBndr Specificity] -> m Cxt -> m Con -> m Con
forallC a b c = ForallC a <$> b <*> c

forallT :: (Quote m) => [TyVarBndr Specificity] -> m Cxt -> m Type -> m Type
forallT a b c = ForallT a <$> b <*> c

kindSig :: Kind -> FamilyResultSig
kindSig = KindSig

kindedTV :: (DefaultBndrFlag flag) => Name -> Kind -> TyVarBndr flag
kindedTV n = KindedTV n defaultBndrFlag

mdoE :: (Quote m) => [m Stmt] -> m Exp
mdoE = fmap (MDoE Nothing) . sequence

mkBytes :: ForeignPtr Word8 -> Word -> Word -> Bytes
mkBytes = Bytes

newtypeD :: (Quote m) => m Cxt -> Name -> [TyVarBndr BndrVis] -> Maybe Kind -> m Con -> [m DerivClause] -> m Dec
newtypeD a b c d e f = NewtypeD <$> a <*> pure b <*> pure c <*> pure d <*> e <*> sequence f

newtypeInstD :: (Quote m) => m Cxt -> Name -> [m Type] -> Maybe Kind -> m Con -> [m DerivClause] -> m Dec
newtypeInstD ctx tc ts k c ds = (\x t con derivs -> NewtypeInstD x Nothing (foldl AppT (ConT tc) t) k con derivs) <$> ctx <*> sequence ts <*> c <*> sequence ds

noSig :: FamilyResultSig
noSig = NoSig

openTypeFamilyD :: (Quote m) => Name -> [TyVarBndr BndrVis] -> FamilyResultSig -> Maybe InjectivityAnn -> m Dec
openTypeFamilyD tc tvs result inj = pure (OpenTypeFamilyD (TypeFamilyHead tc tvs result inj))

plainTV :: (DefaultBndrFlag flag) => Name -> TyVarBndr flag
plainTV n = PlainTV n defaultBndrFlag

pragRuleD :: (Quote m) => String -> [m RuleBndr] -> m Exp -> m Exp -> Phases -> m Dec
pragRuleD n bndrs lhs rhs phases = (\b l r -> PragmaD (RuleP n Nothing b l r phases)) <$> sequence bndrs <*> lhs <*> rhs

sigT :: (Quote m) => m Type -> Kind -> m Type
sigT t k = (`SigT` k) <$> t

standaloneDerivWithStrategyD :: (Quote m) => Maybe DerivStrategy -> m Cxt -> m Type -> m Dec
standaloneDerivWithStrategyD mds ctx ty = StandaloneDerivD mds <$> ctx <*> ty

starK :: Kind
starK = StarT

tupE :: (Quote m) => [m Exp] -> m Exp
tupE [e] = e
tupE es = TupE . map Just <$> sequence es

tySynD :: (Quote m) => Name -> [TyVarBndr BndrVis] -> m Type -> m Dec
tySynD a b c = TySynD a b <$> c

tySynEqn :: (Quote m) => Maybe [TyVarBndr ()] -> m Type -> m Type -> m TySynEqn
tySynEqn a b c = TySynEqn a <$> b <*> c

tyVarSig :: TyVarBndr () -> FamilyResultSig
tyVarSig = TyVarSig

unboxedTupE :: (Quote m) => [m Exp] -> m Exp
unboxedTupE es = UnboxedTupE . map Just <$> sequence es

anyclassStrategy :: (Quote m) => m DerivStrategy
anyclassStrategy = pure AnyclassStrategy

appE :: (Quote m) => m Exp -> m Exp -> m Exp
appE a b = AppE <$> a <*> b

appK :: Kind -> Kind -> Kind
appK = AppT

appKindT :: (Quote m) => m Type -> m Kind -> m Type
appKindT a b = AppKindT <$> a <*> b

appT :: (Quote m) => m Type -> m Type -> m Type
appT a b = AppT <$> a <*> b

appTypeE :: (Quote m) => m Exp -> m Type -> m Exp
appTypeE a b = AppTypeE <$> a <*> b

appsE :: (Quote m) => [m Exp] -> m Exp
appsE [] = error "appsE []"
appsE [x] = x
appsE (x : y : zs) = appsE ((x `appE` y) : zs)

arithSeqE :: (Quote m) => m Range -> m Exp
arithSeqE a = ArithSeqE <$> a

arrowK :: Kind
arrowK = ArrowT

arrowT :: (Quote m) => m Type
arrowT = pure ArrowT

asP :: (Quote m) => Name -> m Pat -> m Pat
asP a b = AsP a <$> b

bang :: (Quote m) => m SourceUnpackedness -> m SourceStrictness -> m Bang
bang a b = Bang <$> a <*> b

bangP :: (Quote m) => m Pat -> m Pat
bangP a = BangP <$> a

bangType :: (Quote m) => m Bang -> m Type -> m BangType
bangType = liftA2 (,)

bindS :: (Quote m) => m Pat -> m Exp -> m Stmt
bindS a b = BindS <$> a <*> b

bndrInvis :: BndrVis
bndrInvis = BndrInvis

bndrReq :: BndrVis
bndrReq = BndrReq

bytesPrimL :: Bytes -> Lit
bytesPrimL = BytesPrimL

cApi :: Callconv
cApi = CApi

cCall :: Callconv
cCall = CCall

caseE :: (Quote m) => m Exp -> [m Match] -> m Exp
caseE a b = CaseE <$> a <*> sequence b

charL :: Char -> Lit
charL = CharL

charPrimL :: Char -> Lit
charPrimL = CharPrimL

charTyLit :: (Quote m) => Char -> m TyLit
charTyLit a = pure (CharTyLit a)

classP :: (Quote m) => Name -> [m Type] -> m Pred
classP cla tys = foldl AppT (ConT cla) <$> sequence tys

clause :: (Quote m) => [m Pat] -> m Body -> [m Dec] -> m Clause
clause a b c = Clause <$> sequence a <*> b <*> sequence c

compE :: (Quote m) => [m Stmt] -> m Exp
compE a = CompE <$> sequence a

conE :: (Quote m) => Name -> m Exp
conE a = pure (ConE a)

conK :: Name -> Kind
conK = ConT

conT :: (Quote m) => Name -> m Type
conT a = pure (ConT a)

condE :: (Quote m) => m Exp -> m Exp -> m Exp -> m Exp
condE a b c = CondE <$> a <*> b <*> c

cxt :: (Quote m) => [m Pred] -> m Cxt
cxt = sequence

dataD_doc :: Q Cxt -> Name -> [Q (TyVarBndr BndrVis)] -> Maybe (Q Kind) -> [(Q Con, Maybe String, [Maybe String])] -> [Q DerivClause] -> Maybe String -> Q Dec
dataD_doc c n tvs k cons ds _ = (\c' tvs' k' cons' ds' -> DataD c' n tvs' k' cons' ds') <$> c <*> sequence tvs <*> sequence k <*> mapM first3 cons <*> sequence ds

dataInstD_doc :: Q Cxt -> Maybe [Q (TyVarBndr ())] -> Q Type -> Maybe (Q Kind) -> [(Q Con, Maybe String, [Maybe String])] -> [Q DerivClause] -> Maybe String -> Q Dec
dataInstD_doc c tvs t k cons ds _ = DataInstD <$> c <*> mapM sequence tvs <*> t <*> sequence k <*> mapM first3 cons <*> sequence ds

defaultD :: (Quote m) => [m Type] -> m Dec
defaultD a = DefaultD <$> sequence a

defaultSigD :: (Quote m) => Name -> m Type -> m Dec
defaultSigD a b = DefaultSigD a <$> b

doublePrimL :: Rational -> Lit
doublePrimL = DoublePrimL

dyn :: (Quote m) => String -> m Exp
dyn s = pure (VarE (mkName s))

equalP :: (Quote m) => m Type -> m Type -> m Pred
equalP a b = (\x y -> AppT (AppT EqualityT x) y) <$> a <*> b

equalityT :: (Quote m) => m Type
equalityT = pure EqualityT

explBidir :: (Quote m) => [m Clause] -> m PatSynDir
explBidir a = ExplBidir <$> sequence a

fieldExp :: (Quote m) => Name -> m Exp -> m (Name, Exp)
fieldExp s e = (,) s <$> e

fieldPat :: (Quote m) => Name -> m Pat -> m FieldPat
fieldPat s p = (,) s <$> p

floatPrimL :: Rational -> Lit
floatPrimL = FloatPrimL

forImpD :: (Quote m) => Callconv -> Safety -> String -> Name -> m Type -> m Dec
forImpD cc s str n ty = ForeignD . ImportF cc s str n <$> ty

forallVisT :: (Quote m) => [m (TyVarBndr ())] -> m Type -> m Type
forallVisT a b = ForallVisT <$> sequence a <*> b

fromE :: (Quote m) => m Exp -> m Exp
fromE x = ArithSeqE . FromR <$> x

fromR :: (Quote m) => m Exp -> m Range
fromR a = FromR <$> a

fromThenE :: (Quote m) => m Exp -> m Exp -> m Exp
fromThenE x y = ArithSeqE <$> fromThenR x y

fromThenR :: (Quote m) => m Exp -> m Exp -> m Range
fromThenR a b = FromThenR <$> a <*> b

fromThenToE :: (Quote m) => m Exp -> m Exp -> m Exp -> m Exp
fromThenToE x y z = ArithSeqE <$> fromThenToR x y z

fromThenToR :: (Quote m) => m Exp -> m Exp -> m Exp -> m Range
fromThenToR a b c = FromThenToR <$> a <*> b <*> c

fromToE :: (Quote m) => m Exp -> m Exp -> m Exp
fromToE x y = ArithSeqE <$> fromToR x y

fromToR :: (Quote m) => m Exp -> m Exp -> m Range
fromToR a b = FromToR <$> a <*> b

funD :: (Quote m) => Name -> [m Clause] -> m Dec
funD a b = FunD a <$> sequence b

funD_doc :: Name -> [Q Clause] -> Maybe String -> [Maybe String] -> Q Dec
funD_doc n cs _ _ = funD n cs

funDep :: [Name] -> [Name] -> FunDep
funDep = FunDep

gadtC :: (Quote m) => [Name] -> [m StrictType] -> m Type -> m Con
gadtC a b c = GadtC a <$> sequence b <*> c

getFieldE :: (Quote m) => m Exp -> String -> m Exp
getFieldE a b = GetFieldE <$> a <*> pure b

guardedB :: (Quote m) => [m (Guard, Exp)] -> m Body
guardedB a = GuardedB <$> sequence a

implBidir :: (Quote m) => m PatSynDir
implBidir = pure ImplBidir

implicitParamBindD :: (Quote m) => String -> m Exp -> m Dec
implicitParamBindD a b = ImplicitParamBindD a <$> b

implicitParamT :: (Quote m) => String -> m Type -> m Type
implicitParamT a b = ImplicitParamT a <$> b

implicitParamVarE :: (Quote m) => String -> m Exp
implicitParamVarE a = pure (ImplicitParamVarE a)

inferR :: Role
inferR = InferR

inferredSpec :: Specificity
inferredSpec = InferredSpec

infixApp :: (Quote m) => m Exp -> m Exp -> m Exp -> m Exp
infixApp x y z = infixE (Just x) y (Just z)

infixC :: (Quote m) => m (Bang, Type) -> Name -> m (Bang, Type) -> m Con
infixC a b c = InfixC <$> a <*> pure b <*> c

infixE :: (Quote m) => Maybe (m Exp) -> m Exp -> Maybe (m Exp) -> m Exp
infixE (Just x) op (Just y) = (\a o b -> InfixE (Just a) o (Just b)) <$> x <*> op <*> y
infixE Nothing op (Just y) = (\o b -> InfixE Nothing o (Just b)) <$> op <*> y
infixE (Just x) op Nothing = (\a o -> InfixE (Just a) o Nothing) <$> x <*> op
infixE Nothing op Nothing = (\o -> InfixE Nothing o Nothing) <$> op

infixLD :: (Quote m) => Int -> Name -> m Dec
infixLD p nm = pure (InfixD (Fixity p InfixL) NoNamespaceSpecifier nm)

infixND :: (Quote m) => Int -> Name -> m Dec
infixND p nm = pure (InfixD (Fixity p InfixN) NoNamespaceSpecifier nm)

infixP :: (Quote m) => m Pat -> Name -> m Pat -> m Pat
infixP a b c = InfixP <$> a <*> pure b <*> c

infixPatSyn :: (Quote m) => Name -> Name -> m PatSynArgs
infixPatSyn a b = pure (InfixPatSyn a b)

infixRD :: (Quote m) => Int -> Name -> m Dec
infixRD p nm = pure (InfixD (Fixity p InfixR) NoNamespaceSpecifier nm)

infixT :: (Quote m) => m Type -> Name -> m Type -> m Type
infixT a b c = InfixT <$> a <*> pure b <*> c

injectivityAnn :: Name -> [Name] -> InjectivityAnn
injectivityAnn = InjectivityAnn

instanceD :: (Quote m) => m Cxt -> m Type -> [m Dec] -> m Dec
instanceD = instanceWithOverlapD Nothing

instanceWithOverlapD :: (Quote m) => Maybe Overlap -> m Cxt -> m Type -> [m Dec] -> m Dec
instanceWithOverlapD o ctx ty ds = InstanceD o <$> ctx <*> ty <*> sequence ds

intPrimL :: Integer -> Lit
intPrimL = IntPrimL

integerL :: Integer -> Lit
integerL = IntegerL

interruptible :: Safety
interruptible = Interruptible

invisP :: (Quote m) => m Type -> m Pat
invisP a = InvisP <$> a

isStrict :: (Quote m) => m Strict
isStrict = bang noSourceUnpackedness sourceStrict

javaScript :: Callconv
javaScript = JavaScript

kiSigD :: (Quote m) => Name -> m Kind -> m Dec
kiSigD a b = KiSigD a <$> b

kindedBndrTV :: (Quote m) => Name -> BndrVis -> m Kind -> m (TyVarBndr BndrVis)
kindedBndrTV n v k = KindedTV n v <$> k

kindedInvisTV :: (Quote m) => Name -> Specificity -> m Kind -> m (TyVarBndr Specificity)
kindedInvisTV n v k = KindedTV n v <$> k

labelE :: (Quote m) => String -> m Exp
labelE a = pure (LabelE a)

lam1E :: (Quote m) => m Pat -> m Exp -> m Exp
lam1E p e = lamE [p] e

lamCaseE :: (Quote m) => [m Match] -> m Exp
lamCaseE a = LamCaseE <$> sequence a

lamCasesE :: (Quote m) => [m Clause] -> m Exp
lamCasesE a = LamCasesE <$> sequence a

lamE :: (Quote m) => [m Pat] -> m Exp -> m Exp
lamE a b = LamE <$> sequence a <*> b

letE :: (Quote m) => [m Dec] -> m Exp -> m Exp
letE a b = LetE <$> sequence a <*> b

letS :: (Quote m) => [m Dec] -> m Stmt
letS a = LetS <$> sequence a

listE :: (Quote m) => [m Exp] -> m Exp
listE a = ListE <$> sequence a

listK :: Kind
listK = ListT

listP :: (Quote m) => [m Pat] -> m Pat
listP a = ListP <$> sequence a

listT :: (Quote m) => m Type
listT = pure ListT

litE :: (Quote m) => Lit -> m Exp
litE a = pure (LitE a)

litP :: (Quote m) => Lit -> m Pat
litP a = pure (LitP a)

litT :: (Quote m) => m TyLit -> m Type
litT a = LitT <$> a

match :: (Quote m) => m Pat -> m Body -> [m Dec] -> m Match
match a b c = Match <$> a <*> b <*> sequence c

moduleAnnotation :: AnnTarget
moduleAnnotation = ModuleAnnotation

mulArrowT :: (Quote m) => m Type
mulArrowT = pure MulArrowT

multiIfE :: (Quote m) => [m (Guard, Exp)] -> m Exp
multiIfE a = MultiIfE <$> sequence a

newtypeD_doc :: Q Cxt -> Name -> [Q (TyVarBndr BndrVis)] -> Maybe (Q Kind) -> (Q Con, Maybe String, [Maybe String]) -> [Q DerivClause] -> Maybe String -> Q Dec
newtypeD_doc c n tvs k con ds _ = (\c' tvs' k' con' ds' -> NewtypeD c' n tvs' k' con' ds') <$> c <*> sequence tvs <*> sequence k <*> first3 con <*> sequence ds

newtypeInstD_doc :: Q Cxt -> Maybe [Q (TyVarBndr ())] -> Q Type -> Maybe (Q Kind) -> (Q Con, Maybe String, [Maybe String]) -> [Q DerivClause] -> Maybe String -> Q Dec
newtypeInstD_doc c tvs t k con ds _ = NewtypeInstD <$> c <*> mapM sequence tvs <*> t <*> sequence k <*> first3 con <*> sequence ds

newtypeStrategy :: (Quote m) => m DerivStrategy
newtypeStrategy = pure NewtypeStrategy

noBindS :: (Quote m) => m Exp -> m Stmt
noBindS a = NoBindS <$> a

noSourceStrictness :: (Quote m) => m SourceStrictness
noSourceStrictness = pure NoSourceStrictness

noSourceUnpackedness :: (Quote m) => m SourceUnpackedness
noSourceUnpackedness = pure NoSourceUnpackedness

nominalR :: Role
nominalR = NominalR

normalB :: (Quote m) => m Exp -> m Body
normalB a = NormalB <$> a

normalC :: (Quote m) => Name -> [m BangType] -> m Con
normalC a b = NormalC a <$> sequence b

normalG :: (Quote m) => m Exp -> m Guard
normalG a = NormalG <$> a

normalGE :: (Quote m) => m Exp -> m Exp -> m (Guard, Exp)
normalGE g e = (,) . NormalG <$> g <*> e

notStrict :: (Quote m) => m Strict
notStrict = bang noSourceUnpackedness noSourceStrictness

numTyLit :: (Quote m) => Integer -> m TyLit
numTyLit a = pure (NumTyLit a)

parS :: (Quote m) => [[m Stmt]] -> m Stmt
parS a = ParS <$> mapM sequence a

parensE :: (Quote m) => m Exp -> m Exp
parensE a = ParensE <$> a

parensP :: (Quote m) => m Pat -> m Pat
parensP a = ParensP <$> a

parensT :: (Quote m) => m Type -> m Type
parensT a = ParensT <$> a

patG :: (Quote m) => [m Stmt] -> m Guard
patG a = PatG <$> sequence a

patGE :: (Quote m) => [m Stmt] -> m Exp -> m (Guard, Exp)
patGE ss e = (,) . PatG <$> sequence ss <*> e

patSynD :: (Quote m) => Name -> m PatSynArgs -> m PatSynDir -> m Pat -> m Dec
patSynD a b c d = PatSynD a <$> b <*> c <*> d

patSynD_doc :: Name -> Q PatSynArgs -> Q PatSynDir -> Q Pat -> Maybe String -> [Maybe String] -> Q Dec
patSynD_doc n a d p _ _ = patSynD n a d p

patSynSigD :: (Quote m) => Name -> m Type -> m Dec
patSynSigD a b = PatSynSigD a <$> b

phantomR :: Role
phantomR = PhantomR

plainBndrTV :: (Quote m) => Name -> BndrVis -> m (TyVarBndr BndrVis)
plainBndrTV n v = pure (PlainTV n v)

plainInvisTV :: (Quote m) => Name -> Specificity -> m (TyVarBndr Specificity)
plainInvisTV n v = pure (PlainTV n v)

pragAnnD :: (Quote m) => AnnTarget -> m Exp -> m Dec
pragAnnD target e = PragmaD . AnnP target <$> e

pragCompleteD :: (Quote m) => [Name] -> Maybe Name -> m Dec
pragCompleteD cls mty = pure (PragmaD (CompleteP cls mty))

pragInlD :: (Quote m) => Name -> Inline -> RuleMatch -> Phases -> m Dec
pragInlD name inline rm phases = pure (PragmaD (InlineP name inline rm phases))

pragLineD :: (Quote m) => Int -> String -> m Dec
pragLineD line file = pure (PragmaD (LineP line file))

pragSpecD :: (Quote m) => Name -> m Type -> Phases -> m Dec
pragSpecD n ty phases = (\t -> PragmaD (SpecialiseP n t Nothing phases)) <$> ty

pragSpecInlD :: (Quote m) => Name -> m Type -> Inline -> Phases -> m Dec
pragSpecInlD n ty inline phases = (\t -> PragmaD (SpecialiseP n t (Just inline) phases)) <$> ty

pragSpecInstD :: (Quote m) => m Type -> m Dec
pragSpecInstD ty = PragmaD . SpecialiseInstP <$> ty

prefixPatSyn :: (Quote m) => [Name] -> m PatSynArgs
prefixPatSyn a = pure (PrefixPatSyn a)

prim :: Callconv
prim = Prim

projectionE :: (Quote m) => NonEmpty String -> m Exp
projectionE a = pure (ProjectionE a)

promotedConsT :: (Quote m) => m Type
promotedConsT = pure PromotedConsT

promotedInfixT :: (Quote m) => m Type -> Name -> m Type -> m Type
promotedInfixT a b c = PromotedInfixT <$> a <*> pure b <*> c

promotedNilT :: (Quote m) => m Type
promotedNilT = pure PromotedNilT

promotedT :: (Quote m) => Name -> m Type
promotedT a = pure (PromotedT a)

promotedTupleT :: (Quote m) => Int -> m Type
promotedTupleT a = pure (PromotedTupleT a)

promotedUInfixT :: (Quote m) => m Type -> Name -> m Type -> m Type
promotedUInfixT a b c = PromotedUInfixT <$> a <*> pure b <*> c

rationalL :: Rational -> Lit
rationalL = RationalL

recC :: (Quote m) => Name -> [m VarBangType] -> m Con
recC a b = RecC a <$> sequence b

recConE :: (Quote m) => Name -> [m (Name, Exp)] -> m Exp
recConE a b = RecConE a <$> sequence b

recGadtC :: (Quote m) => [Name] -> [m VarStrictType] -> m Type -> m Con
recGadtC a b c = RecGadtC a <$> sequence b <*> c

recP :: (Quote m) => Name -> [m FieldPat] -> m Pat
recP a b = RecP a <$> sequence b

recS :: (Quote m) => [m Stmt] -> m Stmt
recS a = RecS <$> sequence a

recUpdE :: (Quote m) => m Exp -> [m (Name, Exp)] -> m Exp
recUpdE a b = RecUpdE <$> a <*> sequence b

recordPatSyn :: (Quote m) => [Name] -> m PatSynArgs
recordPatSyn a = pure (RecordPatSyn a)

representationalR :: Role
representationalR = RepresentationalR

roleAnnotD :: (Quote m) => Name -> [Role] -> m Dec
roleAnnotD a b = pure (RoleAnnotD a b)

ruleVar :: (Quote m) => Name -> m RuleBndr
ruleVar a = pure (RuleVar a)

safe :: Safety
safe = Safe

sectionL :: (Quote m) => m Exp -> m Exp -> m Exp
sectionL x y = infixE (Just x) y Nothing

sectionR :: (Quote m) => m Exp -> m Exp -> m Exp
sectionR x y = infixE Nothing x (Just y)

sigD :: (Quote m) => Name -> m Type -> m Dec
sigD a b = SigD a <$> b

sigE :: (Quote m) => m Exp -> m Type -> m Exp
sigE a b = SigE <$> a <*> b

sigP :: (Quote m) => m Pat -> m Type -> m Pat
sigP a b = SigP <$> a <*> b

sourceLazy :: (Quote m) => m SourceStrictness
sourceLazy = pure SourceLazy

sourceNoUnpack :: (Quote m) => m SourceUnpackedness
sourceNoUnpack = pure SourceNoUnpack

sourceStrict :: (Quote m) => m SourceStrictness
sourceStrict = pure SourceStrict

sourceUnpack :: (Quote m) => m SourceUnpackedness
sourceUnpack = pure SourceUnpack

specifiedSpec :: Specificity
specifiedSpec = SpecifiedSpec

standaloneDerivD :: (Quote m) => m Cxt -> m Type -> m Dec
standaloneDerivD = standaloneDerivWithStrategyD Nothing

staticE :: (Quote m) => m Exp -> m Exp
staticE a = StaticE <$> a

stdCall :: Callconv
stdCall = StdCall

stockStrategy :: (Quote m) => m DerivStrategy
stockStrategy = pure StockStrategy

strTyLit :: (Quote m) => String -> m TyLit
strTyLit a = pure (StrTyLit a)

strictType :: (Quote m) => m Strict -> m Type -> m StrictType
strictType = bangType

stringE :: (Quote m) => String -> m Exp
stringE = litE . StringL

stringL :: String -> Lit
stringL = StringL

stringPrimL :: [Word8] -> Lit
stringPrimL = StringPrimL

thisModule :: Q Module
thisModule = (\loc -> Module (mkPkgName (loc_package loc)) (mkModName (loc_module loc))) <$> location

tildeP :: (Quote m) => m Pat -> m Pat
tildeP a = TildeP <$> a

tupP :: (Quote m) => [m Pat] -> m Pat
tupP a = TupP <$> sequence a

tupleK :: Int -> Kind
tupleK = TupleT

tupleT :: (Quote m) => Int -> m Type
tupleT a = pure (TupleT a)

tySynInstD :: (Quote m) => m TySynEqn -> m Dec
tySynInstD a = TySynInstD <$> a

uInfixE :: (Quote m) => m Exp -> m Exp -> m Exp -> m Exp
uInfixE a b c = UInfixE <$> a <*> b <*> c

uInfixP :: (Quote m) => m Pat -> Name -> m Pat -> m Pat
uInfixP a b c = UInfixP <$> a <*> pure b <*> c

uInfixT :: (Quote m) => m Type -> Name -> m Type -> m Type
uInfixT a b c = UInfixT <$> a <*> pure b <*> c

unboundVarE :: (Quote m) => Name -> m Exp
unboundVarE a = pure (UnboundVarE a)

unboxedSumE :: (Quote m) => m Exp -> SumAlt -> SumArity -> m Exp
unboxedSumE a b c = UnboxedSumE <$> a <*> pure b <*> pure c

unboxedSumP :: (Quote m) => m Pat -> SumAlt -> SumArity -> m Pat
unboxedSumP a b c = UnboxedSumP <$> a <*> pure b <*> pure c

unboxedSumT :: (Quote m) => SumArity -> m Type
unboxedSumT a = pure (UnboxedSumT a)

unboxedTupP :: (Quote m) => [m Pat] -> m Pat
unboxedTupP a = UnboxedTupP <$> sequence a

unboxedTupleT :: (Quote m) => Int -> m Type
unboxedTupleT a = pure (UnboxedTupleT a)

unidir :: (Quote m) => m PatSynDir
unidir = pure Unidir

unpacked :: (Quote m) => m Strict
unpacked = bang sourceUnpack sourceStrict

unsafe :: Safety
unsafe = Unsafe

valD :: (Quote m) => m Pat -> m Body -> [m Dec] -> m Dec
valD a b c = ValD <$> a <*> b <*> sequence c

valueAnnotation :: Name -> AnnTarget
valueAnnotation = ValueAnnotation

varBangType :: (Quote m) => Name -> m BangType -> m VarBangType
varBangType v bt = (\(b, t) -> (v, b, t)) <$> bt

varE :: (Quote m) => Name -> m Exp
varE a = pure (VarE a)

varK :: Name -> Kind
varK = VarT

varP :: (Quote m) => Name -> m Pat
varP a = pure (VarP a)

varStrictType :: (Quote m) => Name -> m StrictType -> m VarStrictType
varStrictType = varBangType

varT :: (Quote m) => Name -> m Type
varT a = pure (VarT a)

viaStrategy :: (Quote m) => m Type -> m DerivStrategy
viaStrategy a = ViaStrategy <$> a

viewP :: (Quote m) => m Exp -> m Pat -> m Pat
viewP a b = ViewP <$> a <*> b

wildCardT :: (Quote m) => m Type
wildCardT = pure WildCardT

wildP :: (Quote m) => m Pat
wildP = pure WildP

withDecDoc :: String -> Q Dec -> Q Dec
withDecDoc doc = fmap (\d -> d) . (<* pure doc)

withDecsDoc :: String -> Q [Dec] -> Q [Dec]
withDecsDoc doc = (<* pure doc)

wordPrimL :: Integer -> Lit
wordPrimL = WordPrimL
