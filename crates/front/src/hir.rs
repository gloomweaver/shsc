//! Renamed program. All modules share one set of arenas, every name is an id,
//! operators are resolved, and `do`, comprehensions, sections, records and
//! deriving are already gone.
use syntax::ast::{Assoc, List, NONE};
use syntax::intern::Sym;
use syntax::lexer::Lit;
use syntax::span::Span;

macro_rules! ids {
    ($($n:ident),*) => {$(
        #[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, PartialOrd, Ord, Default)]
        pub struct $n(pub u32);
        impl From<u32> for $n { fn from(i: u32) -> $n { $n(i) } }
        impl From<$n> for u32 { fn from(i: $n) -> u32 { i.0 } }
        impl $n {
            pub const NONE: $n = $n(NONE);
            pub fn some(self) -> Option<$n> { (self.0 != NONE).then_some(self) }
        }
    )*};
}
ids!(VarId, DConId, TyConId, ClassId, InstId, ModId, EId, PId, TId, MatchId, RId, BindId, GroupId, SId);

/// A value name: top-level function, method, field selector or local.
#[derive(Clone, Copy, Debug)]
pub struct Var {
    pub name: Sym,
    pub module: ModId,
    pub kind: VarKind,
    pub fixity: Option<(Assoc, u32)>,
    pub span: Span,
    /// Has an INLINE pragma.
    pub inline: bool,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum VarKind {
    Local,
    Top,
    Method(ClassId, u32),
    Selector(TyConId),
    /// `foreign import`; index into `Hir::foreigns`.
    Foreign(u32),
}

#[derive(Clone)]
pub struct DCon {
    pub name: Sym,
    pub module: ModId,
    pub tycon: TyConId,
    pub tag: u32,
    pub args: Vec<TId>,
    pub strict: Vec<bool>,
    /// Those with an UNPACK pragma.
    pub unpack: Vec<bool>,
    /// One selector per argument for records.
    pub fields: Vec<VarId>,
    pub ex_vars: Vec<Sym>,
    /// Of variables that its `forall` gives one.
    pub kinds: Vec<(Sym, Kind)>,
    pub ctx: Vec<TId>,
    /// Explicit GADT result.
    pub result: Option<TId>,
    pub infix: bool,
    pub fixity: Option<(Assoc, u32)>,
    pub span: Span,
}

/// What is known about the kind of a type.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub enum Kind {
    #[default]
    Unknown,
    Type,
    /// `ZeroBitType`: of `State# s` and `Proxy# a`.
    Token,
    /// Of a data constructor in a type: this type with some arguments.
    Data(TyConId),
    /// As it is written.
    Of(TId),
    /// `TYPE r` for another `r` than `LiftedRep`: the name of its constructor, or
    /// `UnliftedRep`.
    Rep(Sym),
}
syntax::save_enum! { Kind { 0 Unknown, 1 Type, 2 Token, 3 Data(a), 4 Of(a), 5 Rep(a) } }

#[derive(Clone)]
pub struct TyCon {
    pub name: Sym,
    pub module: ModId,
    pub vars: Vec<Sym>,
    pub cons: Vec<DConId>,
    pub newtype: bool,
    pub synonym: Option<TId>,
    pub fixity: Option<(Assoc, u32)>,
    /// A number, string or character in a type.
    pub lit: Option<Lit>,
    pub family: Option<FamInfo>,
    /// Of the parameters and of the whole, as far as they are written.
    pub kinds: Vec<Kind>,
    pub kind: Kind,
    pub span: Span,
}

#[derive(Clone, Copy)]
pub struct FamInfo {
    pub data: bool,
    pub closed: bool,
    /// Parameters that the result determines, one bit for each.
    pub inj: u64,
    /// The class that it is declared in.
    pub class: ClassId,
}

/// `F a b = t`, or an instance of a data family.
#[derive(Clone)]
pub struct TyEqn {
    pub fam: TyConId,
    pub lhs: Vec<TId>,
    pub rhs: EqnRhs,
    /// The instance it is part of.
    pub inst: Option<InstId>,
    /// In a class, for instances that do not say.
    pub default: bool,
    /// Of variables that are written with one.
    pub kinds: Vec<(Sym, Kind)>,
    /// Those in `F @k a = ..`.
    pub kind_args: Vec<Kind>,
    pub module: ModId,
    pub span: Span,
}

#[derive(Clone, Copy)]
pub enum EqnRhs {
    Ty(TId),
    /// The type of a data family's instance.
    Data(TyConId),
}

#[derive(Clone)]
pub struct Class {
    pub name: Sym,
    pub module: ModId,
    pub vars: Vec<Sym>,
    pub supers: Vec<TId>,
    pub methods: Vec<VarId>,
    pub sigs: Vec<TId>,
    pub defaults: Vec<Option<BindId>>,
    /// Types of defaults that differ from the method's.
    pub default_sigs: Vec<Option<TId>>,
    /// Pairs of variable positions: these determine those.
    pub deps: Vec<(Vec<u32>, Vec<u32>)>,
    pub kinds: Vec<Kind>,
    pub fixity: Option<(Assoc, u32)>,
    pub span: Span,
}

#[derive(Clone)]
pub struct Inst {
    pub class: ClassId,
    pub module: ModId,
    pub ctx: Vec<TId>,
    pub args: Vec<TId>,
    /// One slot per class method.
    pub methods: Vec<Option<BindId>>,
    /// From a `deriving` clause: the context has to be inferred.
    pub infer_ctx: bool,
    /// Reuse the dictionary of the represented type.
    pub via_newtype: bool,
    /// Or of this type instead, from `deriving via`.
    pub via: Option<TId>,
    pub kinds: Vec<(Sym, Kind)>,
    /// `C (T :: k -> Type)`: which argument is written with a kind.
    pub head_kinds: Vec<(u32, Kind)>,
    pub span: Span,
}

#[derive(Clone)]
pub struct Foreign {
    pub var: VarId,
    pub entity: String,
    /// `prim` imports name a primitive operation; the rest are C functions.
    pub prim: bool,
    pub ty: TId,
}

#[derive(Clone, Copy, Debug)]
pub enum HExpr {
    Var(VarId),
    Con(DConId),
    Lit(u32),
    App(EId, List<EId>),
    Lam(List<PId>, EId),
    Let(List<GroupId>, EId),
    If(EId, EId, EId),
    Case(EId, List<MatchId>),
    /// Guards without a scrutinee (`if | ...`).
    Guarded(RId),
    Sig(EId, TId),
    TyApp(EId, TId),
}

#[derive(Clone, Copy, Debug)]
pub enum HPat {
    Wild,
    Var(VarId),
    /// The flag is true for a negated literal.
    Lit(u32, bool),
    Con(DConId, List<PId>),
    As(VarId, PId),
    Lazy(PId),
    Bang(PId),
    Sig(PId, TId),
    View(EId, PId),
}

#[derive(Clone, Copy, Debug)]
pub enum HTy {
    Var(Sym),
    Con(TyConId),
    /// Class used as a type constructor in a context.
    Class(ClassId),
    App(TId, List<TId>),
    Fun(TId, TId),
    Forall(List<Sym>, TId),
    Qual(List<TId>, TId),
    Equal(TId, TId),
    Star,
    /// `_` or anything else to be inferred.
    Hole,
}

#[derive(Clone, Copy, Debug)]
pub enum HStmt {
    Bind(PId, EId),
    Let(List<GroupId>),
    Guard(EId),
}

/// One equation or case alternative.
#[derive(Clone, Copy, Debug)]
pub struct Match {
    pub pats: List<PId>,
    pub rhs: RId,
}

/// Triples of guard-list start, length and body, under `wheres`.
#[derive(Clone, Copy, Debug)]
pub struct HRhs {
    pub guards: List<u32>,
    pub wheres: List<GroupId>,
}

#[derive(Clone, Copy, Debug)]
pub enum BindKind {
    /// All equations have the same number of patterns, possibly zero.
    Fun(VarId, List<MatchId>),
    Pat(PId, RId),
}

#[derive(Clone, Copy, Debug)]
pub struct Bind {
    pub kind: BindKind,
    pub module: ModId,
}

/// Strongly connected set of bindings, counting every use. `parts` splits it
/// further for type checking, where a use of a variable with a signature does
/// not count: each part is a count followed by that many binding ids.
#[derive(Clone, Copy, Debug)]
pub struct Group {
    pub parts: List<u32>,
    pub rec: bool,
}

#[derive(Clone)]
pub struct Module {
    pub name: Sym,
    pub file: String,
    pub src: String,
    /// Typed at the interactive prompt, which has rules of its own.
    pub repl: bool,
    /// Without the monomorphism restriction.
    pub general: bool,
    /// With DeepSubsumption.
    pub deep: bool,
    /// With ImpredicativeTypes: types inside of others may have quantifiers.
    pub impredicative: bool,
    /// PolyKinds: a kind of which nothing is known is any kind, not `Type`.
    pub poly: bool,
    /// The modules that it needs.
    pub deps: Vec<u32>,
    /// Of a C header.
    pub c: Option<std::sync::Arc<cimport::CModule>>,
}

/// A pattern synonym `P`. The pattern `P x y` is `(matcher -> con x y)`, where
/// `con` belongs to a type of its own whose other constructor means no match.
#[derive(Clone)]
pub struct PatSyn {
    /// `P` as a function; it also stands for the synonym in scopes.
    pub builder: VarId,
    pub matcher: VarId,
    pub con: DConId,
    pub none: DConId,
    /// Whether `P` can be used in expressions.
    pub both: bool,
}

/// How much of each table of `Hir` there was when a module was done. Tables grow
/// module by module, so this is where the next module's part starts.
#[derive(Clone, Copy, Default, Debug)]
pub struct Mark {
    pub vars: u32,
    pub cons: u32,
    pub tycons: u32,
    pub classes: u32,
    pub insts: u32,
    pub eqns: u32,
    pub foreigns: u32,
    pub syns: u32,
    pub top: u32,
    pub exprs: u32,
    pub pats: u32,
}

#[derive(Clone, Default)]
pub struct Hir {
    /// One for each module.
    pub marks: Vec<Mark>,
    pub syns: Vec<PatSyn>,
    /// Types given to constructors in patterns, `C @t x`.
    pub pat_tys: syntax::intern::FxMap<PId, Vec<TId>>,
    /// With RequiredTypeArguments: expressions and patterns that are types, what literals and
    /// constructors are as types.
    pub uses_required: bool,
    pub expr_types: syntax::intern::FxMap<EId, TId>,
    pub pat_types: syntax::intern::FxMap<PId, TId>,
    pub lit_types: syntax::intern::FxMap<u32, TId>,
    pub con_types: syntax::intern::FxMap<DConId, TId>,
    /// Builders and fields of pattern synonyms.
    pub syn_of: syntax::intern::FxMap<VarId, u32>,
    /// Local bindings that keep their type variables open, for MonoLocalBinds. Only for the type checker.
    pub mono: syntax::intern::FxSet<BindId>,
    pub modules: Vec<Module>,
    pub vars: Vec<Var>,
    pub cons: Vec<DCon>,
    pub tycons: Vec<TyCon>,
    pub classes: Vec<Class>,
    pub insts: Vec<Inst>,
    pub eqns: Vec<TyEqn>,
    pub foreigns: Vec<Foreign>,
    /// Declared types of variables that have a signature.
    pub sigs: syntax::intern::FxMap<VarId, TId>,
    /// Top-level binding groups, in dependency order.
    pub top: Vec<GroupId>,
    /// `default (...)` declarations by module.
    pub defaults: Vec<(ModId, Vec<TId>)>,

    pub exprs: Vec<HExpr>,
    pub espans: Vec<Span>,
    pub pats: Vec<HPat>,
    pub pspans: Vec<Span>,
    pub tys: Vec<HTy>,
    pub tspans: Vec<Span>,
    pub stmts: Vec<HStmt>,
    pub matches: Vec<Match>,
    pub mspans: Vec<Span>,
    pub rhss: Vec<HRhs>,
    pub binds: Vec<Bind>,
    pub groups: Vec<Group>,
    /// String literals that go through `fromString`.
    pub over_strs: syntax::intern::FxSet<u32>,
    /// Variables in `tys` that are written with the kind `ZeroBitType`.
    pub tokens: syntax::intern::FxSet<u32>,
    /// Kinds that are written in a type: of a variable there, or of one that a
    /// `forall` there binds.
    pub var_kinds: syntax::intern::FxMap<(u32, Sym), Kind>,
    /// Variables in braces, `forall {a}`, by the type or the kind they belong to: they
    /// take no type arguments.
    pub inferred: syntax::intern::FxSet<(u32, Sym)>,
    /// Splices that were not run may have given instances.
    pub loose: bool,
    pub lits: Vec<Lit>,
    pub extra: Vec<u32>,
    pub known: Known,
}

impl Hir {
    /// Where the parts of module `m` and those after it start.
    pub fn mark(&self, m: usize) -> Mark {
        if m == 0 { Mark::default() } else { self.marks[m - 1] }
    }
    pub fn end(&self) -> Mark {
        Mark {
            vars: self.vars.len() as u32,
            cons: self.cons.len() as u32,
            tycons: self.tycons.len() as u32,
            classes: self.classes.len() as u32,
            insts: self.insts.len() as u32,
            eqns: self.eqns.len() as u32,
            foreigns: self.foreigns.len() as u32,
            syns: self.syns.len() as u32,
            top: self.top.len() as u32,
            exprs: self.exprs.len() as u32,
            pats: self.pats.len() as u32,
        }
    }
    #[inline]
    pub fn raw<T>(&self, l: List<T>) -> &[u32] {
        &self.extra[l.start as usize..(l.start + l.len) as usize]
    }
    #[inline]
    pub fn list<T: From<u32>>(
        &self,
        l: List<T>,
    ) -> impl DoubleEndedIterator<Item = T> + ExactSizeIterator + '_ {
        self.raw(l).iter().map(|i| T::from(*i))
    }
    #[inline]
    pub fn nth<T: From<u32>>(&self, l: List<T>, i: u32) -> T {
        debug_assert!(i < l.len);
        T::from(self.extra[(l.start + i) as usize])
    }
    pub fn var(&self, v: VarId) -> &Var {
        &self.vars[v.0 as usize]
    }
    pub fn con(&self, c: DConId) -> &DCon {
        &self.cons[c.0 as usize]
    }
    pub fn tycon(&self, c: TyConId) -> &TyCon {
        &self.tycons[c.0 as usize]
    }
    pub fn class(&self, c: ClassId) -> &Class {
        &self.classes[c.0 as usize]
    }
    pub fn bind(&self, b: BindId) -> Bind {
        self.binds[b.0 as usize]
    }
    pub fn group(&self, g: GroupId) -> Group {
        self.groups[g.0 as usize]
    }
    /// The type-checking parts of a group.
    pub fn parts(&self, g: GroupId) -> Vec<Vec<BindId>> {
        let raw = self.raw(self.group(g).parts);
        let mut out = Vec::new();
        let mut i = 0;
        while i < raw.len() {
            let n = raw[i] as usize;
            out.push(raw[i + 1..i + 1 + n].iter().map(|b| BindId(*b)).collect());
            i += 1 + n;
        }
        out
    }
    pub fn guards(&self, r: HRhs) -> impl Iterator<Item = (List<SId>, EId)> + '_ {
        self.raw(r.guards).chunks(3).map(|c| (List::new(c[0], c[1]), EId(c[2])))
    }
}

macro_rules! known {
    (vars { $($v:ident $vs:literal,)* } cons { $($c:ident $cs:literal,)* }
     types { $($t:ident $ts:literal,)* } classes { $($k:ident $ks:literal,)* }) => {
        /// Entities the compiler itself refers to, all defined in `Shsc.Base`.
        #[derive(Clone, Copy)]
        pub struct Known {
            $(pub $v: VarId,)* $(pub $c: DConId,)* $(pub $t: TyConId,)* $(pub $k: ClassId,)*
        }
        impl Default for Known {
            fn default() -> Known {
                Known {
                    $($v: VarId::NONE,)* $($c: DConId::NONE,)*
                    $($t: TyConId::NONE,)* $($k: ClassId::NONE,)*
                }
            }
        }
        impl Known {
            /// Fills in every entity by name; returns the names that are missing.
            pub fn fill(
                &mut self,
                mut var: impl FnMut(&str) -> Option<VarId>,
                mut con: impl FnMut(&str) -> Option<DConId>,
                mut ty: impl FnMut(&str) -> Option<TyConId>,
                mut class: impl FnMut(&str) -> Option<ClassId>,
            ) -> Vec<&'static str> {
                let mut missing = Vec::new();
                $(match var($vs) { Some(x) => self.$v = x, None => missing.push($vs) })*
                $(match con($cs) { Some(x) => self.$c = x, None => missing.push($cs) })*
                $(match ty($ts) { Some(x) => self.$t = x, None => missing.push($ts) })*
                $(match class($ks) { Some(x) => self.$k = x, None => missing.push($ks) })*
                missing
            }
        }
    };
}
known! {
    vars {
        bind ">>=", then ">>", fail "fail", negate "negate", minus "-", eq "==", ge ">=",
        from_integer "fromInteger", from_rational "fromRational", from_string "fromString",
        enum_from "enumFrom", enum_from_then "enumFromThen", enum_from_to "enumFromTo",
        enum_from_then_to "enumFromThenTo", apply "$",
        pat_error "patError", sel_error "recSelError", con_error "recConError",
        no_method "noMethodError", unpack "unpackCString#", unpack_utf8 "unpackCStringUtf8#",
        eq_string "eqString", mk_ratio "mkRationalLit", big_lit "integerFromWords#",
        main_wrapper "runMainIO", mk_tr_con "mkTrCon#", mk_tr_app "mkTrApp#", mk_tr_nat "mkTrNat#", mk_tr_symbol "mkTrSymbol#", mk_tr_char "mkTrChar#", callback "callback#", otherwise "otherwise",
        tag_to_enum "tagToEnum#", as_integer "asInteger", as_rational "asRational", as_string "asString",
    }
    cons {
        nil "[]", cons ":", required "(type)", unit "()", true_ "True", false_ "False", i_hash "I#", c_hash "C#",
        d_hash "D#", f_hash "F#", w_hash "W#", integer_small "IS",
    }
    types {
        list "[]", t_required "(type)", t_unit "()", fun "->", bool "Bool", char "Char", int "Int", integer "Integer",
        double "Double", float "Float", word "Word", io "IO",
        int_h "Int#", word_h "Word#", char_h "Char#", double_h "Double#", float_h "Float#",
        addr_h "Addr#", bytes_h "ByteArray#", mut_bytes_h "MutByteArray#", world "World#", ret "Ret#", pair_h "(#,#)", ev_h "Ev#",
        f_add "+", f_sub "-", f_mul "*", f_pow "^", f_div "Div", f_mod "Mod", f_log2 "Log2", f_cmp "CmpLit#",
        f_append "AppendSymbol", f_cons "ConsSymbol", f_head "HeadChar#", f_tail "TailSymbol#",
        f_ord "CharToNat", f_chr "NatToChar", any "Any#", natural "Natural", symbol "Symbol",
    }
    classes {
        c_eq "Eq", c_ord "Ord", c_show "Show", c_num "Num", c_integral "Integral",
        c_fractional "Fractional", c_monad "Monad", c_enum "Enum", c_is_string "IsString", c_typeable "Typeable",
        c_coercible "Coercible", c_nat "KnownNat", c_symbol "KnownSymbol", c_char "KnownChar",
        c_with_dict "WithDict", c_has_field "HasField", c_equal "Equal#", c_unit "CUnit#", c_pair "CPair#", c_ip "IP",
    }
}

use syntax::{save_plain, save_struct};
save_plain!(
    VarId, DConId, TyConId, ClassId, InstId, ModId, EId, PId, TId, MatchId, RId, BindId, GroupId, SId, Var, FamInfo, EqnRhs, HExpr,
    HPat, HTy, HStmt, Match, HRhs, Bind, Group, Mark, Known,
);
save_struct! {
    DCon { name, module, tycon, tag, args, strict, unpack, fields, ex_vars, kinds, ctx, result, infix, fixity, span }
    TyCon { name, module, vars, cons, newtype, synonym, fixity, lit, family, kinds, kind, span }
    TyEqn { fam, lhs, rhs, inst, default, kinds, kind_args, module, span }
    Class { name, module, vars, supers, methods, sigs, defaults, default_sigs, deps, kinds, fixity, span }
    Inst { class, module, ctx, args, methods, infer_ctx, via_newtype, via, kinds, head_kinds, span }
    Foreign { var, entity, prim, ty }
    PatSyn { builder, matcher, con, none, both }
    Hir {
        marks, syns, pat_tys, uses_required, expr_types, pat_types, lit_types, con_types, syn_of, mono, modules, vars, cons, tycons, classes, insts, eqns, foreigns, sigs, top, defaults, exprs, espans,
        pats, pspans, tys, tspans, stmts, matches, mspans, rhss, binds, groups, over_strs, tokens, var_kinds, inferred, loose, lits, extra, known,
    }
}
/// Without what only modules of the prompt and C headers have; those are never saved.
impl syntax::save::Save for Module {
    fn put(&self, o: &mut syntax::save::Out) {
        let Module { name, file, src, repl, general, deep, impredicative, poly, deps, c } = self;
        assert!(!repl && c.is_none());
        name.put(o);
        file.put(o);
        src.put(o);
        general.put(o);
        deep.put(o);
        impredicative.put(o);
        poly.put(o);
        deps.put(o);
    }
    fn get(i: &mut syntax::save::In) -> Self {
        Module { name: Sym::get(i), file: String::get(i), src: String::get(i), general: bool::get(i), deep: bool::get(i), impredicative: bool::get(i), poly: bool::get(i), deps: Vec::get(i), repl: false, c: None }
    }
}
