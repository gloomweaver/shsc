//! Renamer and module resolver: loaded modules to HIR.
//!
//! Modules arrive in dependency order. Names from imports are looked up on
//! demand, so importing a large module costs nothing per unused name.
use crate::derive::{BASE_QUAL, QUALS};
use crate::hir::*;
use crate::load::Source;
use syntax::ast::*;
use syntax::intern::{FxMap, FxSet, Interner, Sym};
use syntax::lexer::Lit;
use syntax::span::{Diag, Span};

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Val {
    Var(VarId),
    Con(DConId),
}
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Ty {
    Con(TyConId),
    Class(ClassId),
}

/// The names a module defines, exports or takes from an import.
#[derive(Clone, Default)]
pub struct Names {
    pub vals: FxMap<Sym, Val>,
    pub types: FxMap<Sym, Ty>,
    /// Other fields of the same name, see DuplicateRecordFields.
    pub more: FxMap<Sym, Vec<Val>>,
}

impl Names {
    /// Adds a value. Two fields can have the same name; else false says that the
    /// name was taken.
    fn put(&mut self, s: Sym, v: Val, field: impl Fn(Val) -> bool) -> bool {
        let Some(old) = self.vals.get(&s).copied() else {
            self.vals.insert(s, v);
            return true;
        };
        if old == v {
            return true;
        }
        let fields = (field(old), field(v));
        if fields != (true, true) {
            let (first, other) = if fields.1 { (old, v) } else { (v, old) };
            self.vals.insert(s, first);
            // With NoFieldSelectors a function can have the name of a field.
            if fields != (false, false) {
                self.more.entry(s).or_default().push(other);
            }
            return false;
        }
        let l = self.more.entry(s).or_default();
        if !l.contains(&v) {
            l.push(v);
        }
        true
    }
    pub fn has(&self, s: Sym, v: Val) -> bool {
        self.vals.get(&s) == Some(&v) || self.more.get(&s).is_some_and(|l| l.contains(&v))
    }
    pub fn all(&self) -> impl Iterator<Item = (Sym, Val)> + '_ {
        self.vals.iter().map(|(s, v)| (*s, *v)).chain(self.more.iter().flat_map(|(s, l)| l.iter().map(|v| (*s, *v))))
    }
}

#[derive(Clone)]
pub enum Filter {
    All,
    Only(Names),
    Hiding(FxSet<Sym>, FxSet<Sym>),
}

#[derive(Clone)]
pub struct Imp {
    pub dep: usize,
    pub qual: Sym,
    pub qualified: bool,
    pub filter: Filter,
}

#[derive(Clone, Default)]
pub struct Scope {
    pub tops: Names,
    pub exports: Names,
    pub imports: Vec<Imp>,
}

/// What a name means at the top level of module `m`. `get` picks values or
/// types, `hidden` the matching half of a hiding list.
pub fn lookup<T: PartialEq + Copy>(
    scopes: &[Scope],
    mods: &[Source],
    m: usize,
    n: Name,
    get: &impl Fn(&Names, Sym) -> Option<T>,
    hidden: &impl for<'x> Fn(&'x FxSet<Sym>, &'x FxSet<Sym>) -> &'x FxSet<Sym>,
) -> Vec<T> {
    let mut out: Vec<T> = Vec::new();
    let sc = &scopes[m];
    let own = |r: &crate::load::Context| r.recursive || get(&scopes[m].tops, n.n).is_some() && r.generated.contains(&n.n);
    let own = mods[m].repl.as_ref().is_none_or(own);
    if own && (n.q == Sym(0) || n.q == mods[m].name) {
        out.extend(get(&sc.tops, n.n));
    }
    if let Some(r) = &mods[m].repl {
        if n.q == Sym(0) {
            // The latest definition hides all others.
            let mut all = own.then_some(m).into_iter().chain(r.session.iter().copied());
            if let Some(t) = all.find_map(|s| get(&scopes[s].tops, n.n)) {
                return vec![t];
            }
        }
        for i in &r.inside {
            for t in lookup(scopes, mods, *i, n, get, hidden) {
                if !out.contains(&t) {
                    out.push(t);
                }
            }
        }
    }
    for i in &sc.imports {
        if if n.q == Sym(0) { i.qualified } else { i.qual != n.q } {
            continue;
        }
        let found = match &i.filter {
            Filter::All => get(&scopes[i.dep].exports, n.n),
            Filter::Only(only) => get(only, n.n),
            Filter::Hiding(v, t) if hidden(v, t).contains(&n.n) => None,
            Filter::Hiding(..) => get(&scopes[i.dep].exports, n.n),
        };
        if let Some(f) = found {
            if !out.contains(&f) {
                out.push(f);
            }
        }
    }
    out
}
pub fn lookup_val(scopes: &[Scope], mods: &[Source], m: usize, n: Name) -> Vec<Val> {
    let mut out = lookup(scopes, mods, m, n, &|s, n| s.vals.get(&n).copied(), &|v, _| v);
    // Only fields have others of their name.
    if matches!(out.last(), Some(Val::Var(_))) {
        for k in 0.. {
            let l = lookup(scopes, mods, m, n, &|s, n| s.more.get(&n)?.get(k).copied(), &|v, _| v);
            if l.is_empty() {
                break;
            }
            l.into_iter().for_each(|v| if !out.contains(&v) { out.push(v) });
        }
    }
    out
}
pub fn lookup_ty(scopes: &[Scope], mods: &[Source], m: usize, n: Name) -> Vec<Ty> {
    lookup(scopes, mods, m, n, &|s, n| s.types.get(&n).copied(), &|_, t| t)
}

#[derive(Clone, Copy)]
pub enum OpTok {
    Operand(u32),
    Op(u32, (Assoc, u32)),
    Neg(Span),
}

/// What a comprehension continues with once its generators run dry.
#[derive(Clone, Copy)]
enum Tail {
    Nil,
    Go(VarId, VarId),
}

enum RawBind {
    Fun(Sym, Vec<DeclId>),
    /// A pattern binding without the variables that have their own.
    Pat(DeclId, Vec<Sym>),
    /// One variable of a pattern binding.
    Apart(DeclId, Sym, Span),
    /// A pattern synonym's matcher (0), builder (1) and fields.
    Syn(u32, u32),
}

/// What a place in the source refers to.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Ref {
    Val(Val),
    Ty(Ty),
    /// Index of a module.
    Mod(usize),
}

/// Ranges of HIR ids that come from a module's own text, without what
/// `deriving` generated.
#[derive(Clone, Default, Debug)]
pub struct Own {
    pub exprs: std::ops::Range<u32>,
    pub pats: std::ops::Range<u32>,
    pub vars: std::ops::Range<u32>,
}

/// Facts about the source that only editors want.
#[derive(Clone, Default)]
pub struct Index {
    /// Uses of names. A span may hold more than the name: it is then the first
    /// token in it that spells the name.
    pub refs: Vec<(ModId, Span, Ref)>,
    pub own: Vec<Own>,
    /// Local variables with the variable of this module that they hide.
    pub shadows: Vec<(VarId, VarId)>,
    /// Local variables in scope at the place asked for.
    pub locals: Vec<VarId>,
}

/// What renaming a module needs to know about earlier ones besides `Hir` and scopes.
#[derive(Clone, Default)]
pub struct More {
    pub hidden: FxSet<VarId>,
    pub promoted: FxMap<DConId, TyConId>,
    pub ty_lits: Vec<(Lit, TyConId)>,
    pub bundles: Vec<(Ty, Sym, Val)>,
    pub assoc: Vec<(Ty, Sym, Ty)>,
    pub fam_reps: Vec<(TyConId, TyConId)>,
}

#[derive(Clone, Default)]
pub struct Output {
    pub hir: Hir,
    pub errors: Vec<(ModId, Diag)>,
    /// `main` of the last module.
    pub main: Option<VarId>,
    pub scopes: Vec<Scope>,
    /// Filled in by `rename_indexed`.
    pub index: Index,
    /// For going on with more modules.
    pub more: More,
}

pub struct Renamer<'a> {
    pub h: Hir,
    pub names: &'a mut Interner,
    pub scopes: Vec<Scope>,
    pub mods: &'a [Source],
    pub m: usize,
    pub a: &'a Ast,
    lit_base: u32,
    in_derived: bool,
    val_cache: FxMap<Name, Option<Val>>,
    ty_cache: FxMap<Name, Option<Ty>>,
    pub local: FxMap<Sym, VarId>,
    pub undo: Vec<(Sym, Option<VarId>)>,
    /// Every variable use so far, for dependency analysis.
    uses: Vec<VarId>,
    /// With MonoLocalBinds.
    mono: bool,
    /// Kinds of `_` on the left of a family's equation, which get names there.
    wild_kinds: Option<Vec<(Sym, Kind)>>,
    /// Variables of local bindings that only use what is closed itself.
    closed: syntax::intern::FxSet<VarId>,
    base_qual: Sym,
    quals: [(Sym, Sym); 6],
    /// `fromListN`, `fromList` and `toList` with `OverloadedLists`.
    lists: Option<[VarId; 3]>,
    /// With `RebindableSyntax`, syntax means the names in scope.
    rebind: bool,
    /// Types may be arguments: RequiredTypeArguments.
    pub required: bool,
    /// NamedWildCards: `_a` in a type is anything.
    named_wild: bool,
    /// Inside of a kind, where `forall k ->` asks for nothing.
    in_kind: bool,
    /// The module whose functions the `do` around here uses, if it names one.
    do_from: Sym,
    /// Selectors of fields whose type has a hidden type variable: only for patterns.
    hidden: FxSet<VarId>,
    pub q: crate::quote::State,
    pub empty: Sym,
    s_go: Sym,
    pub s_v: Sym,
    s_newtype: Sym,
    indexed: bool,
    index: Index,
    /// Module and offset for `Index::locals`.
    probe: Option<(usize, u32)>,
    errors: Vec<(ModId, Diag)>,
    /// Constructors used in types, and literals: each has a type constructor.
    promoted: FxMap<DConId, TyConId>,
    ty_lits: Vec<(Lit, TyConId)>,
    /// Constructors exported together with a type that is not theirs.
    bundles: Vec<(Ty, Sym, Val)>,
    /// Types declared in classes.
    assoc: Vec<(Ty, Sym, Ty)>,
    /// Data families with the types of their instances.
    fam_reps: Vec<(TyConId, TyConId)>,
    /// The same types by declaration, in this module.
    data_insts: FxMap<DeclId, TyConId>,
    /// Where this module's part of `Hir::syns` starts.
    syn_base: u32,
    /// Kind variables of the synonym at hand, which nothing is known about.
    kinds: Vec<Sym>,
    /// Variables that the pattern being renamed leaves to other bindings.
    apart: Vec<Sym>,
}

/// How text made for the prompt refers to `Shsc.Interactive`.
pub const PROMPT_QUAL: &str = "P'";
const MAX_TUPLE: u32 = 64;
/// Alternatives of an unboxed sum.
const MAX_SUM: u8 = 8;
pub const DEFAULT_FIXITY: (Assoc, u32) = (Assoc::Left, 9);

pub fn rename(mods: &[Source], names: &mut Interner) -> Output {
    resume(Output::default(), mods, names, mods.len(), false, None)
}

/// Also fills in `Output::index`, with the locals in scope at `probe`.
pub fn rename_indexed(mods: &[Source], names: &mut Interner, probe: Option<(usize, u32)>) -> Output {
    resume(Output::default(), mods, names, mods.len(), true, probe)
}

/// Goes on after the modules that `done` has, up to `to`. The result is the same as
/// that of renaming all of them at once.
pub fn resume(
    done: Output,
    mods: &[Source],
    names: &mut Interner,
    to: usize,
    indexed: bool,
    probe: Option<(usize, u32)>,
) -> Output {
    let from = done.hir.modules.len();
    let Output { hir, errors, scopes, index, more, .. } = done;
    let More { hidden, promoted, ty_lits, bundles, assoc, fam_reps } = more;
    let base_qual = names.intern(BASE_QUAL);
    let quals = QUALS.map(|(q, m)| (names.intern(q), names.intern(m)));
    let (s_go, s_v) = (names.intern("go"), names.intern("v"));
    let s_newtype = names.intern("newtype'deriving");
    let mut r = Renamer {
        h: hir,
        names,
        scopes,
        mods,
        m: 0,
        a: &mods[0].ast,
        lit_base: 0,
        in_derived: false,
        val_cache: FxMap::default(),
        ty_cache: FxMap::default(),
        local: FxMap::default(),
        undo: Vec::new(),
        uses: Vec::new(),
        mono: false,
        wild_kinds: None,
        closed: Default::default(),
        base_qual,
        quals,
        lists: None,
        rebind: false,
        required: false,
        named_wild: false,
        in_kind: false,
        do_from: Sym(0),
        hidden,
        q: Default::default(),
        empty: Sym(0),
        s_go,
        s_v,
        s_newtype,
        indexed,
        index,
        probe,
        errors,
        promoted,
        ty_lits,
        bundles,
        assoc,
        fam_reps,
        data_insts: FxMap::default(),
        syn_base: 0,
        kinds: vec![],
        apart: Vec::new(),
    };
    for i in from..to {
        r.module(i);
        let end = r.h.end();
        r.h.marks.push(end);
    }
    let s_main = r.names.intern("main");
    // Usually defined in the last module, but it may only pass it on.
    let main = match r.scopes.last().and_then(|s| s.exports.vals.get(&s_main).or(s.tops.vals.get(&s_main))) {
        Some(Val::Var(v)) => Some(*v),
        _ => None,
    };
    let more = More { hidden: r.hidden, promoted: r.promoted, ty_lits: r.ty_lits, bundles: r.bundles, assoc: r.assoc, fam_reps: r.fam_reps };
    Output { hir: r.h, errors: r.errors, main, scopes: r.scopes, index: r.index, more }
}

impl<'a> Renamer<'a> {
    pub fn err(&mut self, span: Span, msg: impl Into<String>) {
        let mut msg = msg.into();
        if self.in_derived {
            msg = format!("in derived code: {msg}");
        }
        // Patterns are looked at more than once.
        let m = self.mid();
        if !self.errors.iter().any(|(n, d)| *n == m && d.span == span && d.msg == msg) {
            self.errors.push((m, Diag::new(span, msg)));
        }
    }
    fn mid(&self) -> ModId {
        ModId(self.m as u32)
    }
    #[inline]
    pub fn note(&mut self, span: Span, r: Ref) {
        if self.indexed && !self.in_derived {
            self.index.refs.push((self.mid(), span, r));
        }
    }
    /// Remembers the locals when the place asked for is inside `span`.
    #[inline]
    fn look(&mut self, span: Span) {
        if let Some((m, at)) = self.probe {
            if m == self.m && span.lo <= at && at <= span.hi && !self.in_derived {
                self.index.locals = self.local.values().copied().collect();
            }
        }
    }
    /// The name may come from code that did not parse or a module that is not
    /// there, which was reported before.
    pub fn excused(&self, n: Name) -> bool {
        let src = &self.mods[self.m];
        n.q == Sym(0) && (src.ast.loose || src.ast.lost.contains(&n.n))
            || src.deps.iter().enumerate().any(|(k, d)| {
                let imp = src.ast.imports.get(k);
                let fits = n.q == Sym(0) || imp.is_some_and(|i| i.alias.unwrap_or(i.module) == n.q);
                fits && self.gone(*d, n.n)
            })
    }

    // ----- arena helpers -----

    pub fn mk<T>(&mut self, items: impl IntoIterator<Item = impl Into<u32>>) -> List<T> {
        let start = self.h.extra.len() as u32;
        self.h.extra.extend(items.into_iter().map(Into::into));
        List::new(start, self.h.extra.len() as u32 - start)
    }
    pub fn e(&mut self, n: HExpr, span: Span) -> EId {
        self.h.exprs.push(n);
        self.h.espans.push(span);
        EId(self.h.exprs.len() as u32 - 1)
    }
    pub fn p(&mut self, n: HPat, span: Span) -> PId {
        self.h.pats.push(n);
        self.h.pspans.push(span);
        PId(self.h.pats.len() as u32 - 1)
    }
    fn t(&mut self, n: HTy, span: Span) -> TId {
        self.h.tys.push(n);
        self.h.tspans.push(span);
        TId(self.h.tys.len() as u32 - 1)
    }
    pub fn evar(&mut self, v: VarId, span: Span) -> EId {
        self.uses.push(v);
        self.e(HExpr::Var(v), span)
    }
    pub fn app(&mut self, f: EId, args: &[EId], span: Span) -> EId {
        let l = self.mk(args.iter().copied());
        self.e(HExpr::App(f, l), span)
    }
    pub fn call(&mut self, f: VarId, args: &[EId], span: Span) -> EId {
        let f = self.evar(f, span);
        self.app(f, args, span)
    }
    /// A function that syntax stands for.
    fn meant(&mut self, f: VarId, args: &[EId], span: Span) -> EId {
        if !self.rebind {
            return self.call(f, args, span);
        }
        let n = self.h.var(f).name;
        let f = self.var(Name::unqual(n), span);
        let f = self.e(f, span);
        self.app(f, args, span)
    }
    /// The same for the statements of a `do` block, which may name a module.
    fn step(&mut self, f: VarId, args: &[EId], span: Span) -> EId {
        if self.do_from == Sym(0) {
            return self.meant(f, args, span);
        }
        let n = Name { q: self.do_from, n: self.h.var(f).name };
        let f = self.var(n, span);
        let f = self.e(f, span);
        self.app(f, args, span)
    }
    /// A literal, which is made by the function in scope with `RebindableSyntax`.
    fn lit_expr(&mut self, l: LitId, span: Span) -> EId {
        let l = self.lit_base + l.0;
        let k = self.h.known;
        let (typed, made) = match self.h.lits[l as usize] {
            _ if !self.rebind => return self.e(HExpr::Lit(l), span),
            Lit::Int(_) | Lit::BigInt(_) => (k.as_integer, k.from_integer),
            Lit::Frac(_) => (k.as_rational, k.from_rational),
            Lit::Str(_) if self.h.over_strs.contains(&l) => (k.as_string, k.from_string),
            _ => return self.e(HExpr::Lit(l), span),
        };
        let plain = self.h.lits[l as usize].clone();
        self.h.lits.push(plain);
        let x = self.e(HExpr::Lit(self.h.lits.len() as u32 - 1), span);
        let x = self.call(typed, &[x], span);
        self.meant(made, &[x], span)
    }
    fn literal_pat(&mut self, l: LitId, neg: bool, span: Span) -> HPat {
        let i = self.lit_base + l.0;
        let plain = match self.h.lits[i as usize] {
            Lit::Int(_) | Lit::BigInt(_) | Lit::Frac(_) => false,
            Lit::Str(_) => !self.h.over_strs.contains(&i),
            _ => true,
        };
        if !self.rebind || plain {
            return HPat::Lit(i, neg);
        }
        // `((== l) -> True)`
        let mut x = self.lit_expr(l, span);
        if neg {
            x = self.meant(self.h.known.negate, &[x], span);
        }
        let v = self.fresh(self.s_v, span);
        let (y, p) = (self.evar(v, span), self.p(HPat::Var(v), span));
        let e = self.meant(self.h.known.eq, &[y, x], span);
        let ps = self.mk([p]);
        let f = self.e(HExpr::Lam(ps, e), span);
        let yes = self.p(HPat::Con(self.h.known.true_, List::empty()), span);
        HPat::View(f, yes)
    }
    pub fn con_app(&mut self, c: DConId, args: &[EId], span: Span) -> EId {
        let f = self.e(HExpr::Con(c), span);
        if args.is_empty() { f } else { self.app(f, args, span) }
    }
    pub fn string(&mut self, s: &str, span: Span) -> EId {
        self.h.lits.push(Lit::Str(s.chars().map(|c| c as u32).collect()));
        self.e(HExpr::Lit(self.h.lits.len() as u32 - 1), span)
    }
    fn plain_rhs(&mut self, e: EId) -> RId {
        let guards = self.mk([0, 0, e.0]);
        self.h.rhss.push(HRhs { guards, wheres: List::empty() });
        RId(self.h.rhss.len() as u32 - 1)
    }
    fn mtch(&mut self, pats: &[PId], rhs: RId, span: Span) -> MatchId {
        let pats = self.mk(pats.iter().copied());
        self.h.matches.push(Match { pats, rhs });
        self.h.mspans.push(span);
        MatchId(self.h.matches.len() as u32 - 1)
    }
    fn arm(&mut self, pats: &[PId], e: EId, span: Span) -> MatchId {
        let r = self.plain_rhs(e);
        self.mtch(pats, r, span)
    }
    fn new_bind(&mut self, kind: BindKind) -> BindId {
        self.h.binds.push(Bind { kind, module: self.mid() });
        BindId(self.h.binds.len() as u32 - 1)
    }
    fn single_group(&mut self, b: BindId, rec: bool) -> GroupId {
        let parts = self.mk([1, b.0]);
        self.h.groups.push(Group { parts, rec });
        GroupId(self.h.groups.len() as u32 - 1)
    }
    fn new_var(&mut self, name: Sym, kind: VarKind, span: Span) -> VarId {
        self.h.vars.push(Var { name, module: self.mid(), kind, fixity: None, span, inline: false });
        VarId(self.h.vars.len() as u32 - 1)
    }
    pub fn fresh(&mut self, name: Sym, span: Span) -> VarId {
        self.new_var(name, VarKind::Local, span)
    }

    // ----- scopes -----

    pub fn declare(&mut self, name: Sym, span: Span) -> VarId {
        let v = self.new_var(name, VarKind::Local, span);
        if self.indexed && !self.in_derived {
            let old = self.local.get(&name).copied().or_else(|| {
                match self.scopes[self.m].tops.vals.get(&name) {
                    Some(Val::Var(v)) => Some(*v),
                    _ => None,
                }
            });
            if let Some(old) = old {
                self.index.shadows.push((v, old));
            }
        }
        let old = self.local.insert(name, v);
        self.undo.push((name, old));
        v
    }
    pub fn restore(&mut self, mark: usize) {
        while self.undo.len() > mark {
            let (n, old) = self.undo.pop().unwrap();
            match old {
                Some(v) => self.local.insert(n, v),
                None => self.local.remove(&n),
            };
        }
    }

    fn list_functions(&mut self) -> Option<[VarId; 3]> {
        let m = self.names.intern("GHC.IsList");
        let m = self.mods[..self.m].iter().position(|x| x.name == m)?;
        let f = ["fromListN", "fromList", "toList"].map(|n| {
            let n = self.names.intern(n);
            match self.scopes[m].tops.vals.get(&n) {
                Some(Val::Var(v)) => *v,
                _ => VarId::NONE,
            }
        });
        Some(f)
    }
    /// The module that a qualifier of derived code means.
    fn derived_qual(&self, q: Sym) -> Option<usize> {
        if q == self.base_qual {
            return Some(0);
        }
        if let Some(x) = self.quals.iter().find(|x| x.0 == q) {
            return self.mods.iter().position(|m| m.name == x.1);
        }
        None
    }
    pub fn find_val(&self, n: Name) -> Vec<Val> {
        if let Some(m) = self.derived_qual(n.q) {
            let s = &self.scopes[m];
            return s.tops.vals.get(&n.n).or_else(|| s.exports.vals.get(&n.n)).copied().into_iter().collect();
        }
        if let Some(q) = crate::splice::parts(self.names.str(n.q)) {
            return crate::splice::placed(&self.scopes, self.mods, self.names, q, &|s| s.vals.get(&n.n).copied()).into_iter().collect();
        }
        lookup_val(&self.scopes, self.mods, self.m, n)
    }
    pub fn find_ty(&self, n: Name) -> Vec<Ty> {
        if let Some(m) = self.derived_qual(n.q) {
            return self.scopes[m].tops.types.get(&n.n).copied().into_iter().collect();
        }
        if let Some(q) = crate::splice::parts(self.names.str(n.q)) {
            return crate::splice::placed(&self.scopes, self.mods, self.names, q, &|s| s.types.get(&n.n).copied()).into_iter().collect();
        }
        lookup_ty(&self.scopes, self.mods, self.m, n)
    }

    pub fn show_name(&self, n: Name) -> String {
        if n.q == Sym(0) {
            self.names.str(n.n).to_string()
        } else {
            format!("{}.{}", self.names.str(n.q), self.names.str(n.n))
        }
    }

    /// Global value by name, with an error when missing or ambiguous.
    pub fn global(&mut self, n: Name, span: Span, what: &str) -> Option<Val> {
        if let Some(r) = self.val_cache.get(&n) {
            if r.is_some() {
                return *r;
            }
        }
        let mut found = self.find_val(n);
        if what != "record field" && found.iter().any(|v| self.is_field(*v)) {
            found.retain(|v| !self.apart(*v));
        }
        if found.is_empty() && n.q == Sym(0) {
            // Built-in syntax is in scope everywhere.
            found.extend(self.builtin_con(n.n).map(Val::Con));
        }
        // Derived code means the type's own constructors.
        if found.len() > 1 && self.in_derived {
            let own = self.scopes[self.m].tops.vals.get(&n.n).copied();
            found = own.filter(|v| found.contains(v)).map_or(found, |v| vec![v]);
        }
        if found.len() > 1 {
            self.err(span, format!("ambiguous occurrence `{}'", self.show_name(n)));
        } else if found.is_empty() && !self.excused(n) {
            let own = self.mods[self.m].own.as_ref().is_some_and(|o| o.vals.contains_key(&n.n) || o.is_local(n.n, span));
            let why = if own { "; a splice can only use what other modules define, apart from quotes" } else { "" };
            self.err(span, format!("{what} not in scope: `{}'{why}", self.show_name(n)));
        }
        let r = found.first().copied();
        self.val_cache.insert(n, r);
        r
    }
    pub fn builtin_con(&self, n: Sym) -> Option<DConId> {
        let s = self.names.str(n);
        if s == ":" || s == "[]" || s.starts_with('(') {
            if let Some(Val::Con(c)) = self.scopes[0].tops.vals.get(&n) {
                return Some(*c);
            }
        }
        None
    }
    fn dcon(&mut self, n: Name, span: Span) -> Option<DConId> {
        match self.global(n, span, "data constructor")? {
            Val::Con(c) => {
                self.note(span, Ref::Val(Val::Con(c)));
                Some(c)
            }
            Val::Var(_) => None,
        }
    }
    /// A constructor in a pattern or record; for a pattern synonym the one that
    /// holds its parts.
    fn syn_or_con(&mut self, n: Name, span: Span) -> Option<DConId> {
        if let Some(Val::Var(v)) = self.global(n, span, "data constructor") {
            let s = *self.h.syn_of.get(&v)?;
            self.note(span, Ref::Val(Val::Var(v)));
            return Some(self.h.syns[s as usize].con);
        }
        self.dcon(n, span)
    }
    fn syn_of_con(&self, c: DConId) -> Option<usize> {
        self.h.syns.binary_search_by_key(&c.0, |s| s.con.0).ok()
    }
    /// `c args`, or the pattern synonym's function in place of `c`.
    fn build(&mut self, c: DConId, args: &[EId], span: Span) -> EId {
        let Some(s) = self.syn_of_con(c) else { return self.con_app(c, args, span) };
        let s = &self.h.syns[s];
        let (both, v) = (s.both, s.builder);
        if !both {
            self.one_way(v, span);
        }
        self.uses.push(v);
        let f = self.evar(v, span);
        if args.is_empty() { f } else { self.app(f, args, span) }
    }
    fn one_way(&mut self, v: VarId, span: Span) {
        let m = format!("the pattern synonym `{}' cannot be used in an expression", self.names.str(self.h.var(v).name));
        self.err(span, m);
    }
    pub fn is_syn(&self, v: Val) -> bool {
        matches!(v, Val::Var(v) if self.h.syn_of.contains_key(&v))
    }
    fn tyname(&mut self, n: Name, span: Span) -> Option<Ty> {
        if let Some(Some(r)) = self.ty_cache.get(&n).copied() {
            self.note(span, Ref::Ty(r));
            return Some(r);
        }
        let mut found = self.find_ty(n);
        if found.len() > 1 && self.in_derived {
            let own = self.scopes[self.m].tops.types.get(&n.n).copied();
            found = own.filter(|t| found.contains(t)).map_or(found, |t| vec![t]);
        }
        if found.len() > 1 {
            self.err(span, format!("ambiguous occurrence `{}'", self.show_name(n)));
        } else if found.is_empty() && !self.excused(n) {
            let m = format!("type constructor or class not in scope: `{}'", self.show_name(n));
            self.err(span, m);
        }
        let r = found.first().copied();
        self.ty_cache.insert(n, r);
        if let Some(t) = r {
            self.note(span, Ref::Ty(t));
        }
        r
    }

    // ----- modules -----

    fn module(&mut self, i: usize) {
        let src = &self.mods[i];
        self.m = i;
        self.a = &src.ast;
        self.in_derived = false;
        self.required = src.ast.exts.iter().any(|e| self.names.str(*e) == "RequiredTypeArguments");
        self.h.uses_required |= self.required;
        self.in_kind = false;
        self.named_wild = src.ast.exts.iter().any(|e| self.names.str(*e) == "NamedWildCards");
        self.val_cache.clear();
        self.ty_cache.clear();
        self.uses.clear();
        self.closed.clear();
        // The last one that says something about it counts.
        self.mono = src.ast.exts.iter().rev().find_map(|e| match self.names.str(*e) {
            "MonoLocalBinds" | "TypeFamilies" | "TypeFamilyDependencies" | "GADTs" | "GHC2024" => Some(true),
            "NoMonoLocalBinds" => Some(false),
            _ => None,
        }).unwrap_or(false);
        self.h.modules.push(Module {
            name: src.name,
            file: src.file.clone(),
            src: src.src.clone(),
            repl: src.repl.is_some(),
            general: src.ast.exts.iter().any(|e| self.names.str(*e) == "NoMonomorphismRestriction"),
            impredicative: src.ast.exts.iter().any(|e| self.names.str(*e) == "ImpredicativeTypes"),
            deep: src.ast.exts.iter().any(|e| matches!(self.names.str(*e), "DeepSubsumption" | "Haskell2010" | "Haskell98")),
            poly: {
                let says = |f: fn(&str) -> Option<bool>| src.ast.exts.iter().rev().find_map(|e| f(self.names.str(*e)));
                let own = says(|e| match e {
                    "PolyKinds" | "TypeInType" => Some(true),
                    "NoPolyKinds" => Some(false),
                    _ => None,
                });
                own.or_else(|| says(|e| matches!(e, "Haskell2010" | "Haskell98").then_some(false))).unwrap_or(true)
            },
            deps: src.deps.iter().chain(&src.also).map(|d| *d as u32).collect(),
            c: src.c.clone(),
        });
        self.scopes.push(Scope::default());
        let count = |h: &Hir| [h.exprs.len() as u32, h.pats.len() as u32, h.vars.len() as u32];
        let before = count(&self.h);
        if i == 0 {
            self.builtins();
        }
        self.imports(src);
        self.top_types();
        self.top_values();
        if i == 0 {
            self.fill_known();
        }
        self.exports();
        self.fixities();
        self.h.loose |= src.ast.loose;

        self.lit_base = self.h.lits.len() as u32;
        self.h.lits.extend(src.ast.lits.iter().cloned());
        if src.ast.exts.iter().any(|e| self.names.str(*e) == "OverloadedStrings") {
            let l = src.ast.lits.iter().zip(self.lit_base..);
            self.h.over_strs.extend(l.filter(|l| matches!(l.0, Lit::Str(_))).map(|l| l.1));
        }
        self.type_bodies();
        self.synonym_types();
        self.classes_and_instances();
        if let Some(b) = src.of_boot {
            // The module's own signatures count.
            let vals: Vec<Val> = self.scopes[b].tops.vals.values().copied().collect();
            let own: Vec<Sym> = src.ast.decls.iter().filter_map(|d| if let Decl::Sig(vs, _) = src.ast[*d] { Some(src.ast.list(vs)) } else { None }).flatten().collect();
            for v in vals {
                if let Val::Var(v) = v {
                    if own.contains(&self.h.var(v).name) {
                        self.h.sigs.remove(&v);
                    }
                }
            }
        }
        let decls = &src.ast.decls;
        let on = src.ast.exts.iter().any(|e| self.names.str(*e) == "OverloadedLists");
        self.lists = on.then(|| self.list_functions()).flatten();
        self.rebind = src.ast.exts.iter().any(|e| self.names.str(*e) == "RebindableSyntax");
        self.bindings(decls, true);
        for d in decls {
            if let Decl::Splice(e) = src.ast[*d] {
                self.unrun(e);
            }
        }
        self.instance_bodies();
        self.typed_defaults();
        if self.required {
            self.term_types(before[0], before[1]);
        }
        self.inline_pragmas(&src.ast.inline, before[2]);
        let after = count(&self.h);
        let [exprs, pats, vars] = [0, 1, 2].map(|k| before[k]..after[k]);
        self.index.own.push(Own { exprs, pats, vars });
        self.check_boot();
        if let Some(d) = &src.derived {
            self.a = d;
            self.in_derived = true;
            self.lists = None;
            self.rebind = false;
            self.lit_base = self.h.lits.len() as u32;
            self.h.lits.extend(d.lits.iter().cloned());
            self.classes_and_instances();
            self.instance_bodies();
            self.typed_defaults();
        }
    }

    /// Marks what INLINE pragmas name: the variable or method nearest to each, of those
    /// that the module defines, from `first` on.
    fn inline_pragmas(&mut self, pragmas: &[(Sym, u32)], first: u32) {
        if pragmas.is_empty() {
            return;
        }
        let mut named: FxMap<Sym, Vec<u32>> = FxMap::default();
        for (s, _) in pragmas {
            named.entry(*s).or_default();
            let c = self.names.intern(&format!("$c{}", self.names.str(*s)));
            named.entry(c).or_default();
        }
        for (i, v) in self.h.vars.iter().enumerate().skip(first as usize) {
            if let Some(l) = named.get_mut(&v.name) {
                l.push(i as u32);
            }
        }
        for (s, at) in pragmas {
            let c = self.names.intern(&format!("$c{}", self.names.str(*s)));
            let all = named[s].iter().chain(&named[&c]);
            if let Some(i) = all.min_by_key(|i| self.h.vars[**i as usize].span.lo.abs_diff(*at)) {
                self.h.vars[*i as usize].inline = true;
            }
        }
    }

    /// Types with syntax of their own: lists, tuples, unit and functions.
    fn builtins(&mut self) {
        let sp = Span::default();
        let tv: Vec<Sym> = (0..MAX_TUPLE).map(|i| self.names.intern(&format!("t{i}"))).collect();
        let vars: Vec<TId> = tv.iter().map(|v| self.t(HTy::Var(*v), sp)).collect();
        let add = |r: &mut Self, name: &str, n: usize, cons: &[(&str, Vec<TId>)]| {
            let s = r.names.intern(name);
            let id = TyConId(r.h.tycons.len() as u32);
            let mut ids = Vec::new();
            for (tag, (c, args)) in cons.iter().enumerate() {
                let cs = r.names.intern(c);
                let cid = DConId(r.h.cons.len() as u32);
                r.h.cons.push(DCon {
                    name: cs,
                    module: ModId(0),
                    tycon: id,
                    tag: tag as u32,
                    strict: vec![false; args.len()],
                    unpack: vec![],
                    args: args.clone(),
                    fields: vec![],
                    ex_vars: vec![],
                    kinds: vec![],
                    ctx: vec![],
                    result: None,
                    infix: *c == ":",
                    fixity: (*c == ":").then_some((Assoc::Right, 5)),
                    span: sp,
                });
                r.scopes[0].tops.vals.insert(cs, Val::Con(cid));
                ids.push(cid);
            }
            r.h.tycons.push(TyCon {
                name: s,
                module: ModId(0),
                vars: tv[..n].to_vec(),
                cons: ids,
                newtype: false,
                synonym: None,
                fixity: None,
                lit: None,
                family: None,
                kinds: vec![Kind::Unknown; n],
                kind: if name.starts_with("(#") { Kind::Unknown } else { Kind::Type },
                span: sp,
            });
            r.scopes[0].tops.types.insert(s, Ty::Con(id));
            id
        };
        add(self, "->", 2, &[]);
        add(self, "()", 0, &[("()", vec![])]);
        for n in 2..=MAX_TUPLE as usize {
            let name = format!("({})", ",".repeat(n - 1));
            add(self, &name, n, &[(&name, vars[..n].to_vec())]);
            let name = format!("(#{}#)", ",".repeat(n - 1));
            add(self, &name, n, &[(&name, vars[..n].to_vec())]);
        }
        for n in 2..=MAX_SUM {
            let cons: Vec<String> = (0..n).map(|i| Self::sum_con(i, n)).collect();
            let cons: Vec<(&str, Vec<TId>)> = cons.iter().enumerate().map(|(i, c)| (&c[..], vec![vars[i]])).collect();
            add(self, &Self::sum(n), n as usize, &cons);
        }
        // `[a]` occurs inside its own constructor; the id is the next one.
        let list = self.t(HTy::Con(TyConId(self.h.tycons.len() as u32)), sp);
        let args = self.mk([vars[0]]);
        let tail = self.t(HTy::App(list, args), sp);
        add(self, "[]", 1, &[("[]", vec![]), (":", vec![vars[0], tail])]);
        add(self, REQUIRED, 1, &[(REQUIRED, vec![])]);
    }

    fn fill_known(&mut self) {
        let mut k = std::mem::take(&mut self.h.known);
        let names = std::cell::RefCell::new(&mut *self.names);
        let tops = &self.scopes[0].tops;
        let val = |s: &str| tops.vals.get(&names.borrow_mut().intern(s)).copied();
        let ty = |s: &str| tops.types.get(&names.borrow_mut().intern(s)).copied();
        let missing = k.fill(
            |s| match val(s) {
                Some(Val::Var(v)) => Some(v),
                _ => None,
            },
            |s| match val(s) {
                Some(Val::Con(v)) => Some(v),
                _ => None,
            },
            |s| match ty(s) {
                Some(Ty::Con(v)) => Some(v),
                _ => None,
            },
            |s| match ty(s) {
                Some(Ty::Class(v)) => Some(v),
                _ => None,
            },
        );
        self.h.known = k;
        if !missing.is_empty() {
            self.err(Span::default(), format!("Shsc.Base does not define: {}", missing.join(", ")));
        }
    }

    fn imports(&mut self, src: &Source) {
        for (k, i) in src.ast.imports.iter().enumerate() {
            let dep = src.deps[k];
            self.note(i.span, Ref::Mod(dep));
            let filter = match &i.items {
                None => Filter::All,
                Some(items) => {
                    let mut only = Names::default();
                    for it in items {
                        let n = it.name.n;
                        let ex = &self.scopes[dep].exports;
                        let val = ex.vals.get(&n).copied().filter(|_| !it.typ);
                        let ty = ex.types.get(&n).copied();
                        // `(+)` is the function where there is one.
                        let only_val = it.pattern || matches!(val, Some(v @ Val::Var(_)) if !self.is_syn(v));
                        let mut ok = false;
                        // A plain capitalised name is a type; hiding also hides
                        // a constructor of that name.
                        match val {
                            Some(v) if it.pattern || matches!(v, Val::Var(_)) && !(self.is_syn(v) && ty.is_some()) => {
                                only.put(n, v, |v| self.is_field(v));
                                for v in ex.more.get(&n).into_iter().flatten() {
                                    only.put(n, *v, |v| self.is_field(v));
                                }
                                self.note(it.span, Ref::Val(v));
                                ok = true;
                            }
                            Some(v) if i.hiding => {
                                only.vals.insert(n, v);
                                ok = true;
                            }
                            _ => {}
                        }
                        if let Some(t) = ty.filter(|_| !only_val) {
                            ok = true;
                            only.types.insert(n, t);
                            self.note(it.span, Ref::Ty(t));
                            let subs = self.children(t);
                            if matches!(it.subs, Subs::All | Subs::Both(..)) {
                                for (s, v) in &subs {
                                    if self.scopes[dep].exports.has(*s, *v) {
                                        only.put(*s, *v, |v| self.is_field(v));
                                    }
                                }
                                for (s, t) in self.assoc_types(t) {
                                    if self.scopes[dep].exports.types.get(&s) == Some(&t) {
                                        only.types.insert(s, t);
                                    }
                                }
                            }
                            match it.subs {
                                Subs::None | Subs::All => {}
                                Subs::Some(a, b) | Subs::Both(a, b) => {
                                    let l: List<Sym> = List::new(a, b);
                                    for s in src.ast.list(l) {
                                        if let Some(t) = self.assoc_types(t).into_iter().find(|x| x.0 == s) {
                                            only.types.insert(s, t.1);
                                            continue;
                                        }
                                        let ex = &self.scopes[dep].exports;
                                        match subs.iter().find(|(n, v)| *n == s && ex.has(*n, *v)) {
                                            Some((_, v)) => {
                                                only.put(s, *v, |v| self.is_field(v));
                                                self.note(it.span, Ref::Val(*v));
                                            }
                                            None if i.hiding || self.gone(dep, s) => {}
                                            None => {
                                                let m = format!(
                                                    "`{}' does not export `{}' under `{}'",
                                                    self.names.str(i.module),
                                                    self.names.str(s),
                                                    self.names.str(n)
                                                );
                                                self.err(it.span, m);
                                            }
                                        }
                                    }
                                }
                            }
                        }
                        if !ok && !i.hiding && !self.gone(dep, n) {
                            let m = format!(
                                "module `{}' does not export `{}'",
                                self.names.str(i.module),
                                self.names.str(n)
                            );
                            self.err(it.span, m);
                        }
                    }
                    if i.hiding {
                        Filter::Hiding(
                            only.vals.keys().copied().collect(),
                            only.types.keys().copied().collect(),
                        )
                    } else {
                        Filter::Only(only)
                    }
                }
            };
            let qual = i.alias.unwrap_or(i.module);
            self.scopes[self.m].imports.push(Imp { dep, qual, qualified: i.qualified, filter });
        }
        // Behind C headers there is `pureC', also without the alias.
        for (k, i) in src.ast.imports.iter().enumerate().filter(|i| i.1.c) {
            let (dep, pure_c) = (src.deps[k], self.names.intern("pureC"));
            let own = |d: &DeclId| matches!(src.ast[*d], Decl::Clause(s, ..) if s == pure_c);
            let v = self.scopes[dep].exports.vals.get(&pure_c).copied();
            if let Some(v) = v.filter(|_| !src.ast.decls.iter().any(own)) {
                let only = Names { vals: [(pure_c, v)].into_iter().collect(), types: FxMap::default(), more: FxMap::default() };
                let qual = i.alias.unwrap_or(i.module);
                self.scopes[self.m].imports.push(Imp { dep, qual, qualified: false, filter: Filter::Only(only) });
            }
        }
        if src.implicit_prelude {
            let dep = *src.deps.last().unwrap();
            let qual = self.mods[dep].name;
            self.scopes[self.m].imports.push(Imp { dep, qual, qualified: false, filter: Filter::All });
        }
    }

    /// `s` may be missing from the module because of a reported error.
    fn gone(&self, dep: usize, s: Sym) -> bool {
        self.mods[dep].missing || self.mods[dep].ast.loose || self.mods[dep].ast.lost.contains(&s)
    }

    /// Constructors and fields of a type, or methods of a class.
    fn children(&self, t: Ty) -> Vec<(Sym, Val)> {
        let mut out = Vec::new();
        match t {
            Ty::Con(t) => {
                for c in &self.h.tycon(t).cons {
                    let c0 = self.h.con(*c);
                    out.push((c0.name, Val::Con(*c)));
                    out.extend(c0.fields.iter().map(|f| (self.h.var(*f).name, Val::Var(*f))));
                }
                for (_, r) in self.fam_reps.iter().filter(|r| r.0 == t) {
                    out.extend(self.children(Ty::Con(*r)));
                }
            }
            Ty::Class(c) => {
                let c = self.h.class(c);
                out.extend(c.methods.iter().map(|m| (self.h.var(*m).name, Val::Var(*m))));
            }
        }
        out.extend(self.bundles.iter().filter(|b| b.0 == t).map(|b| (b.1, b.2)));
        out
    }

    /// Types that belong to a class or are the constructors of a `type data`.
    fn assoc_types(&self, t: Ty) -> Vec<(Sym, Ty)> {
        self.assoc.iter().filter(|a| a.0 == t).map(|a| (a.1, a.2)).collect()
    }

    fn exports(&mut self) {
        let src = &self.mods[self.m];
        let mut ex = Names::default();
        let mut clash = Vec::new();
        let mut add = |vars: &[Var], ex: &mut Names, s: Sym, v: Val, span: Span| {
            if !ex.put(s, v, |v| matches!(v, Val::Var(v) if matches!(vars[v.0 as usize].kind, VarKind::Selector(_)))) {
                clash.push((s, span));
            }
        };
        match &src.ast.exports {
            None => {
                let t = &self.scopes[self.m].tops;
                ex.vals = t.vals.clone();
                ex.more = t.more.clone();
                ex.types = t.types.clone();
            }
            Some(items) => {
                for it in items {
                    if it.module {
                        let q = it.name.n;
                        let sc = &self.scopes[self.m];
                        if q == src.name {
                            for (s, v) in sc.tops.all() {
                                add(&self.h.vars, &mut ex, s, v, it.span);
                            }
                            ex.types.extend(&sc.tops.types);
                        }
                        // Names in scope both as `x` and as `M.x`.
                        for i in sc.imports.iter().filter(|i| i.qual == q && !i.qualified) {
                            let from = match &i.filter {
                                Filter::Only(n) => n,
                                _ => &self.scopes[i.dep].exports,
                            };
                            let hide = match &i.filter {
                                Filter::Hiding(v, t) => Some((v, t)),
                                _ => None,
                            };
                            for (s, v) in from.all() {
                                if hide.is_none_or(|h| !h.0.contains(&s)) {
                                    add(&self.h.vars, &mut ex, s, v, it.span);
                                }
                            }
                            for (s, t) in &from.types {
                                if hide.is_none_or(|h| !h.1.contains(s)) {
                                    ex.types.insert(*s, *t);
                                }
                            }
                        }
                        continue;
                    }
                    let first = self.names.str(it.name.n).chars().next().unwrap_or('_');
                    let is_type = !it.pattern && (first.is_uppercase() || first == ':' || it.subs != Subs::None || it.typ || self.find_val(it.name).is_empty() && !self.find_ty(it.name).is_empty());
                    if is_type {
                        let Some(t) = self.tyname(it.name, it.span) else { continue };
                        ex.types.insert(it.name.n, t);
                        let subs = self.children(t);
                        if matches!(it.subs, Subs::All | Subs::Both(..)) {
                            // Only what is itself in scope here, under any qualifier.
                            let quals: Vec<Sym> = [it.name.q, Sym(0)].into_iter().chain(src.ast.imports.iter().map(|i| i.alias.unwrap_or(i.module))).collect();
                            for (s, v) in &subs {
                                if quals.iter().any(|q| self.find_val(Name { q: *q, n: *s }).contains(v)) {
                                    add(&self.h.vars, &mut ex, *s, *v, it.span);
                                }
                            }
                            for (s, t) in self.assoc_types(t) {
                                if quals.iter().any(|q| self.find_ty(Name { q: *q, n: s }).contains(&t)) {
                                    ex.types.insert(s, t);
                                }
                            }
                        }
                        match it.subs {
                            Subs::None | Subs::All => {}
                            Subs::Some(a, b) | Subs::Both(a, b) => {
                                let l: List<Sym> = List::new(a, b);
                                for s in src.ast.list(l) {
                                    if let Some(t) = self.assoc_types(t).into_iter().find(|x| x.0 == s) {
                                        ex.types.insert(s, t.1);
                                        continue;
                                    }
                                    // A synonym that is in scope hides a part of the same name that is not.
                                    let syn = matches!(self.find_val(Name::unqual(s))[..], [v] if self.is_syn(v));
                                    match subs.iter().find(|(n, _)| *n == s && !syn) {
                                        Some((_, v)) => {
                                            add(&self.h.vars, &mut ex, s, *v, it.span);
                                            self.note(it.span, Ref::Val(*v));
                                        }
                                        None if matches!(self.find_val(Name::unqual(s))[..], [v] if matches!(v, Val::Con(_)) || self.is_syn(v)) => {
                                            let v = self.find_val(Name::unqual(s))[0];
                                            add(&self.h.vars, &mut ex, s, v, it.span);
                                            self.bundles.push((t, s, v));
                                        }
                                        None => {
                                            let m = format!(
                                                "`{}' is not a constructor, field or method of `{}'",
                                                self.names.str(s),
                                                self.show_name(it.name)
                                            );
                                            self.err(it.span, m);
                                        }
                                    }
                                }
                            }
                        }
                    } else if let Some(v) = self.global(it.name, it.span, "exported variable") {
                        add(&self.h.vars, &mut ex, it.name.n, v, it.span);
                        self.note(it.span, Ref::Val(v));
                    }
                }
            }
        }
        if src.c.is_some() {
            // Constants are written with a prefix, see `cimport`.
            let all: Vec<(Sym, Val)> = ex.vals.iter().map(|(s, v)| (*s, *v)).collect();
            for (s, v) in all {
                let Some(n) = self.names.str(s).strip_prefix(cimport::CONSTANT).map(str::to_string) else { continue };
                let n = self.names.intern(&n);
                ex.vals.remove(&s);
                ex.vals.insert(n, v);
                if let Val::Var(v) = v {
                    self.h.vars[v.0 as usize].name = n;
                }
            }
        }
        for (s, span) in clash {
            self.err(span, format!("conflicting exports for `{}'", self.names.str(s)));
        }
        self.scopes[self.m].exports = ex;
    }

    // ----- collecting top-level names -----

    fn add_type(&mut self, name: Sym, t: Ty, span: Span) {
        if self.scopes[self.m].tops.types.insert(name, t).is_some() {
            self.err(span, format!("multiple declarations of `{}'", self.names.str(name)));
        }
    }
    fn add_val(&mut self, name: Sym, v: Val, span: Span) {
        let has = |x: &str| self.mods[self.m].ast.exts.iter().any(|e| self.names.str(*e) == x);
        let (twins, apart) = (has("DuplicateRecordFields"), has("NoFieldSelectors"));
        let (vars, syns, names) = (&self.h.vars, &self.h.syn_of, &self.names);
        // Also those of pattern synonyms.
        let of_syn = |v: &VarId| syns.contains_key(v) && names.str(vars[v.0 as usize].name).starts_with(|c: char| c == '_' || c.is_lowercase());
        let field = |v| (twins || apart) && matches!(v, Val::Var(v) if matches!(vars[v.0 as usize].kind, VarKind::Selector(_)) || of_syn(&v));
        let mixed = apart && self.scopes[self.m].tops.vals.get(&name).is_some_and(|o| field(*o) != field(v));
        if !self.scopes[self.m].tops.put(name, v, field) && !mixed {
            self.err(span, format!("multiple declarations of `{}'", self.names.str(name)));
        }
    }

    pub fn binder_syms(&self, l: List<TypeId>) -> Vec<Sym> {
        self.a
            .list(l)
            .map(|t| match self.a[t] {
                Type::Var(s) => s,
                Type::Kinded(t, _) => match self.a[t] {
                    Type::Var(s) => s,
                    _ => Sym(0),
                },
                _ => Sym(0),
            })
            .collect()
    }

    /// The parameters that only a kind signature shows get names too.
    fn more_syms(&mut self, l: List<TypeId>, more: u32) -> Vec<Sym> {
        let mut v = self.binder_syms(l);
        for i in 0..more {
            let s = self.names.intern(&format!("t'{i}"));
            v.push(s);
        }
        v
    }
    /// Type variables of `t` in order of appearance.
    fn type_vars(&self, t: TypeId, out: &mut Vec<Sym>) {
        let many = |l: List<TypeId>, out: &mut Vec<Sym>| self.a.list(l).for_each(|t| self.type_vars(t, out));
        match self.a[t] {
            Type::Var(s) => {
                if !out.contains(&s) {
                    out.push(s);
                }
            }
            Type::App(f, l) => {
                self.type_vars(f, out);
                many(l, out);
            }
            Type::Fun(a, b) | Type::Equal(a, b) => {
                self.type_vars(a, out);
                self.type_vars(b, out);
            }
            Type::List(t) | Type::Kinded(t, _) | Type::Bang(t) => self.type_vars(t, out),
            Type::Tuple(l) | Type::Ops(l) | Type::PromotedList(l) | Type::PromotedTuple(l) | Type::Unboxed(l) | Type::Sum(l) => many(l, out),
            Type::Forall(..) | Type::Qual(..) => {}
            Type::Con(_) | Type::ListCon | Type::FunCon | Type::TupleCon(_) | Type::Star | Type::Promoted(_) | Type::Lit(_) | Type::Wild | Type::Splice(_) => {}
        }
    }
    fn family(&mut self, i: u32, class: ClassId, span: Span) {
        let f = self.a.family[i as usize];
        let vars = self.binder_syms(f.vars);
        let inj = self.a.list(f.inj).filter_map(|n| vars.iter().position(|v| *v == n)).fold(0, |b, i| b | 1u64.checked_shl(i as u32).unwrap_or(0));
        let id = self.put_tycon(TyCon {
            name: f.name,
            module: self.mid(),
            vars,
            cons: vec![],
            newtype: false,
            synonym: None,
            fixity: None,
            lit: None,
            family: Some(FamInfo { data: f.data, closed: f.closed, inj, class }),
            kinds: vec![],
            kind: Kind::Unknown,
            span,
        });
        let t = Ty::Con(id);
        self.add_type(f.name, t, span);
        if class != ClassId::NONE {
            self.assoc.push((Ty::Class(class), f.name, t));
        }
    }
    /// The type of a data family's instance.
    fn data_inst(&mut self, d: DeclId, i: u32) {
        let data = self.a.data[i as usize];
        let mut vars = Vec::new();
        self.a.list(data.vars).for_each(|t| self.type_vars(t, &mut vars));
        for i in 0..data.more {
            vars.push(self.names.intern(&format!("t'{i}")));
        }
        self.h.tycons.push(TyCon {
            name: data.name,
            module: self.mid(),
            vars,
            cons: vec![],
            newtype: data.newtype,
            synonym: None,
            fixity: None,
            lit: None,
            family: None,
            kinds: vec![],
            kind: Kind::Unknown,
            span: self.a.decl_span(d),
        });
        self.data_insts.insert(d, TyConId(self.h.tycons.len() as u32 - 1));
    }

    /// Everything in the `.hs-boot` file has to be in the module too.
    fn check_boot(&mut self) {
        let Some(b) = self.mods[self.m].of_boot else { return };
        let tops = &self.scopes[b].tops;
        let vals = tops.all().filter_map(|(_, v)| match v {
            Val::Var(v) => Some((self.h.var(v).module, self.h.var(v).name)),
            Val::Con(c) => Some((self.h.con(c).module, self.h.con(c).name)),
        });
        let types = tops.types.values().map(|t| match t {
            Ty::Con(c) => (self.h.tycon(*c).module, self.h.tycon(*c).name),
            Ty::Class(c) => (self.h.class(*c).module, self.h.class(*c).name),
        });
        let mut left: Vec<String> = vals.chain(types).filter(|x| x.0 .0 as usize == b).map(|x| self.names.str(x.1).to_string()).collect();
        left.sort();
        for n in left {
            self.err(Span::default(), format!("`{n}' is in the .hs-boot file but not in the module"));
        }
    }

    /// What the module's `.hs-boot` file calls `n`. The module's own
    /// declaration takes the place of the one there.
    fn booted_ty(&self, n: Sym) -> Option<Ty> {
        let b = self.mods[self.m].of_boot?;
        self.scopes[b].tops.types.get(&n).copied()
    }
    fn booted_val(&self, n: Sym) -> Option<Val> {
        let b = self.mods[self.m].of_boot?;
        self.scopes[b].tops.vals.get(&n).copied()
    }
    fn put_tycon(&mut self, c: TyCon) -> TyConId {
        if let Some(Ty::Con(id)) = self.booted_ty(c.name) {
            self.h.tycons[id.0 as usize] = c;
            return id;
        }
        self.h.tycons.push(c);
        TyConId(self.h.tycons.len() as u32 - 1)
    }
    fn put_class(&mut self, c: Class) -> ClassId {
        if let Some(Ty::Class(id)) = self.booted_ty(c.name) {
            self.h.classes[id.0 as usize] = c;
            return id;
        }
        self.h.classes.push(c);
        ClassId(self.h.classes.len() as u32 - 1)
    }
    fn put_con(&mut self, c: DCon) -> DConId {
        if let Some(Val::Con(id)) = self.booted_val(c.name) {
            self.h.cons[id.0 as usize] = c;
            return id;
        }
        self.h.cons.push(c);
        DConId(self.h.cons.len() as u32 - 1)
    }
    /// A variable of the module itself.
    fn top_var(&mut self, name: Sym, kind: VarKind, span: Span) -> VarId {
        if let Some(Val::Var(id)) = self.booted_val(name) {
            self.h.vars[id.0 as usize] = Var { name, module: self.mid(), kind, fixity: None, span, inline: false };
            return id;
        }
        self.new_var(name, kind, span)
    }

    fn top_types(&mut self) {
        let module = self.mid();
        self.data_insts.clear();
        for d in &self.a.decls {
            let span = self.a.decl_span(*d);
            match self.a[*d] {
                Decl::Data(i) => {
                    let d = self.a.data[i as usize];
                    let vars = self.more_syms(d.vars, d.more);
                    let id = self.put_tycon(TyCon {
                        name: d.name,
                        module,
                        vars,
                        cons: vec![],
                        newtype: d.newtype,
                        synonym: None,
                        fixity: None,
                        lit: None,
                        family: None,
                        kinds: vec![],
                        kind: Kind::Unknown,
                        span,
                    });
                    self.add_type(d.name, Ty::Con(id), span);
                    if let Some(t) = d.of.and_then(|of| self.scopes[self.m].tops.types.get(&of)) {
                        self.assoc.push((*t, d.name, Ty::Con(id)));
                    }
                }
                Decl::TypeSyn(name, vars, _) => {
                    let id = self.put_tycon(TyCon {
                        name,
                        module,
                        vars: self.binder_syms(vars),
                        cons: vec![],
                        newtype: false,
                        synonym: Some(TId::NONE),
                        fixity: None,
                        lit: None,
                        family: None,
                        kinds: vec![],
                        kind: Kind::Unknown,
                        span,
                    });
                    self.add_type(name, Ty::Con(id), span);
                }
                Decl::Class(i) => {
                    let c = self.a.class[i as usize];
                    let vars = self.binder_syms(c.vars);
                    let raw: Vec<u32> = self.a.raw(c.deps).to_vec();
                    let mut deps = Vec::new();
                    let mut k = 0;
                    while k < raw.len() {
                        let (n, m) = (raw[k] as usize, raw[k + 1] as usize);
                        let pos = |s: &u32| vars.iter().position(|v| v.0 == *s).unwrap_or(0) as u32;
                        let from = raw[k + 2..k + 2 + n].iter().map(pos).collect();
                        let to = raw[k + 2 + n..k + 2 + n + m].iter().map(pos).collect();
                        deps.push((from, to));
                        k += 2 + n + m;
                    }
                    let id = self.put_class(Class {
                        name: c.name,
                        module,
                        vars,
                        supers: vec![],
                        methods: vec![],
                        sigs: vec![],
                        defaults: vec![],
                        default_sigs: vec![],
                        deps,
                        kinds: vec![],
                        fixity: None,
                        span,
                    });
                    self.add_type(c.name, Ty::Class(id), span);
                    for d in self.a.list(c.decls) {
                        if let Decl::Family(i) = self.a[d] {
                            self.family(i, id, self.a.decl_span(d));
                        }
                    }
                }
                Decl::Family(i) => self.family(i, ClassId::NONE, span),
                Decl::DataInst(i) => self.data_inst(*d, i),
                Decl::Instance(i) => {
                    for d in self.a.list(self.a.inst[i as usize].decls) {
                        if let Decl::DataInst(i) = self.a[d] {
                            self.data_inst(d, i);
                        }
                    }
                }
                _ => {}
            }
        }
    }

    fn own_type(&self, n: Sym) -> Ty {
        self.scopes[self.m].tops.types[&n]
    }

    fn inst_cons(&mut self, d: DeclId, i: u32) {
        let (tc, data) = (self.data_insts[&d], self.a.data[i as usize]);
        self.data_cons(data, tc);
        if let Some(Ty::Con(f)) = self.tyname(Name { q: data.qual, n: data.name }, self.a.decl_span(d)) {
            self.fam_reps.push((f, tc));
        }
    }
    fn data_cons(&mut self, d: DataDecl, tc: TyConId) {
        let mut selectors: FxMap<Sym, VarId> = FxMap::default();
        for (tag, c) in self.a.list(d.cons).enumerate() {
            let span = self.a.con_span(c);
            let c = self.a[c];
            let mut fields = Vec::new();
            for l in self.a.list(c.labels) {
                if let Some(v) = selectors.get(&l) {
                    if fields.contains(v) {
                        self.err(span, format!("duplicate field `{}'", self.names.str(l)));
                    }
                    fields.push(*v);
                    continue;
                }
                let v = self.top_var(l, VarKind::Selector(tc), span);
                self.add_val(l, Val::Var(v), span);
                selectors.insert(l, v);
                fields.push(v);
            }
            let ex_vars = self.binder_syms(c.forall);
            let id = self.put_con(DCon {
                name: c.name,
                module: self.mid(),
                tycon: tc,
                tag: tag as u32,
                args: vec![],
                strict: self
                    .a
                    .list(c.args)
                    .map(|t| matches!(self.a[t], Type::Bang(_)))
                    .collect(),
                unpack: self.a.list(c.args).map(|t| self.a.unpack.binary_search(&self.a.type_span(t).lo).is_ok()).collect(),
                fields,
                ex_vars,
                kinds: vec![],
                ctx: vec![],
                result: None,
                infix: c.infix,
                fixity: None,
                span,
            });
            self.h.tycons[tc.0 as usize].cons.push(id);
            self.add_val(c.name, Val::Con(id), span);
        }
    }

    /// Declares the pattern synonyms with all that belongs to them.
    fn synonyms(&mut self) {
        self.syn_base = self.h.syns.len() as u32;
        let spans: Vec<(u32, Span)> = self
            .a
            .decls
            .iter()
            .filter_map(|d| if let Decl::PatSyn(i) = self.a[*d] { Some((i, self.a.decl_span(*d))) } else { None })
            .collect();
        for (i, s) in self.a.patsyn.iter().enumerate() {
            let span = spans.iter().find(|x| x.0 == i as u32).map_or(Span::default(), |x| x.1);
            let id = self.h.syns.len() as u32;
            let args: Vec<Sym> = self.a.list(s.args).collect();
            let text = self.names.str(s.name).to_string();
            let [matcher, none] = ["$m", "$n"].map(|p| self.names.intern(&format!("{p}{text}")));
            self.h.tycons.push(TyCon {
                name: self.names.intern(&format!("$r{text}")),
                module: self.mid(),
                vars: args.clone(),
                cons: vec![],
                newtype: false,
                synonym: None,
                fixity: None,
                lit: None,
                family: None,
                kinds: vec![],
                kind: Kind::Unknown,
                span,
            });
            let tycon = TyConId(self.h.tycons.len() as u32 - 1);
            let builder = self.new_var(s.name, VarKind::Top, span);
            let matcher = self.new_var(matcher, VarKind::Top, span);
            let mut fields = Vec::new();
            if s.record {
                for f in &args {
                    let v = self.new_var(*f, VarKind::Top, span);
                    self.h.syn_of.insert(v, id);
                    self.add_val(*f, Val::Var(v), span);
                    fields.push(v);
                }
            }
            let con = DConId(self.h.cons.len() as u32);
            for (tag, name) in [s.name, none].into_iter().enumerate() {
                let n = if tag == 0 { args.len() } else { 0 };
                self.h.cons.push(DCon {
                    name,
                    module: self.mid(),
                    tycon,
                    tag: tag as u32,
                    args: vec![],
                    strict: vec![false; n],
                    unpack: vec![],
                    fields: std::mem::take(&mut fields),
                    ex_vars: vec![],
                    kinds: vec![],
                    ctx: vec![],
                    result: None,
                    infix: s.infix && tag == 0,
                    fixity: None,
                    span,
                });
            }
            let none = DConId(con.0 + 1);
            self.h.tycons[tycon.0 as usize].cons = vec![con, none];
            self.add_val(s.name, Val::Var(builder), span);
            self.h.syn_of.insert(builder, id);
            self.h.syns.push(crate::hir::PatSyn { builder, matcher, con, none, both: s.dir != PatDir::Match });
        }
    }
    /// Types of the parts, from the signatures.
    fn synonym_types(&mut self) {
        for (i, s) in self.a.patsyn.iter().enumerate() {
            let con = self.h.syns[self.syn_base as usize + i].con;
            let span = self.h.con(con).span;
            // Without a signature each argument has a type variable to itself.
            let args: Vec<TId> = self.a.list(s.args).collect::<Vec<Sym>>().into_iter().map(|v| self.t(HTy::Var(v), span)).collect();
            self.h.cons[con.0 as usize].args = args;
        }
        for d in &self.a.decls {
            let Decl::PatSig(names, t) = self.a[*d] else { continue };
            let span = self.a.decl_span(*d);
            for n in self.a.list(names).collect::<Vec<Sym>>() {
                match self.a.patsyn.iter().position(|s| s.name == n) {
                    Some(i) => self.synonym_type(i, t, span),
                    None => {
                        let m = format!("signature for the pattern synonym `{}', which is not defined here", self.names.str(n));
                        self.err(span, m);
                    }
                }
            }
        }
    }
    /// `pattern P :: forall univ. needed => forall ex. given => a -> b -> t`
    fn synonym_type(&mut self, i: usize, mut t: TypeId, span: Span) {
        let s = &self.h.syns[self.syn_base as usize + i];
        let (builder, matcher, con, both) = (s.builder, s.matcher, s.con, s.both);
        let (mut univ, mut ex, mut need, mut give) = (None, vec![], List::empty(), List::empty());
        if let Type::Forall(vs, r) = self.a[t] {
            (univ, t) = (Some(self.binder_syms(vs)), r);
        }
        if let Type::Qual(c, r) = self.a[t] {
            (need, t) = (c, r);
        }
        if let Type::Forall(vs, r) = self.a[t] {
            (ex, t) = (self.binder_syms(vs), r);
        }
        if let Type::Qual(c, r) = self.a[t] {
            (give, t) = (c, r);
        }
        let mut args = Vec::new();
        for _ in 0..self.a.patsyn[i].args.len {
            let Type::Fun(a, r) = self.a[t] else {
                let m = format!("the type of the pattern synonym `{}' has too few arguments", self.names.str(self.h.var(builder).name));
                self.err(span, m);
                return;
            };
            args.push(a);
            t = r;
        }
        let univ = univ.unwrap_or_else(|| {
            let mut vs = Vec::new();
            self.type_vars(t, &mut vs);
            self.a.list(need).for_each(|c| self.type_vars(c, &mut vs));
            let mut all = vs.clone();
            args.iter().copied().chain(self.a.list(give)).for_each(|c| self.type_vars(c, &mut all));
            ex.extend(all.into_iter().filter(|v| !vs.contains(v)).filter(|v| !ex.contains(v)).collect::<Vec<_>>());
            vs
        });
        let (need, give) = (self.context(need), self.context(give));
        let args: Vec<TId> = args.into_iter().map(|a| self.ty(a)).collect();
        let scrut = self.ty(t);
        let tycon = self.h.con(con).tycon;
        self.h.tycons[tycon.0 as usize].vars = univ.clone();
        let c = &mut self.h.cons[con.0 as usize];
        (c.args, c.ex_vars, c.ctx) = (args.clone(), ex.clone(), give.clone());
        let sigma = |r: &mut Self, vs: &[Sym], ctx: Vec<TId>, t: TId| {
            let t = if ctx.is_empty() { t } else {
                let ctx = r.mk(ctx);
                r.t(HTy::Qual(ctx, t), span)
            };
            let vs = r.mk(vs.iter().map(|v| v.0));
            r.t(HTy::Forall(vs, t), span)
        };
        let vars: Vec<TId> = univ.iter().map(|v| self.t(HTy::Var(*v), span)).collect();
        let mut res = self.t(HTy::Con(tycon), span);
        if !vars.is_empty() {
            let vars = self.mk(vars);
            res = self.t(HTy::App(res, vars), span);
        }
        let f = self.t(HTy::Fun(scrut, res), span);
        let f = sigma(self, &univ, need.clone(), f);
        if self.h.sigs.insert(matcher, f).is_some() {
            let m = format!("duplicate type signature for `{}'", self.names.str(self.h.var(builder).name));
            self.err(span, m);
        }
        if both {
            let mut f = scrut;
            for a in args.into_iter().rev() {
                f = self.t(HTy::Fun(a, f), span);
            }
            let all: Vec<Sym> = univ.into_iter().chain(ex).collect();
            let ctx = need.into_iter().chain(give).collect();
            let f = sigma(self, &all, ctx, f);
            self.h.sigs.insert(builder, f);
        }
    }
    fn synonym_bind(&mut self, i: u32, part: u32) -> BindId {
        let syn = self.a.patsyn[i as usize];
        let s = &self.h.syns[(self.syn_base + i) as usize];
        let (builder, matcher, con, none) = (s.builder, s.matcher, s.con, s.none);
        let span = self.h.con(con).span;
        let args: Vec<Sym> = self.a.list(syn.args).collect();
        let mark = self.undo.len();
        let (var, arms) = match part {
            0 => {
                let mut bound = Vec::new();
                self.pat_vars(syn.pat, &mut bound);
                let p = self.bind_pat(syn.pat);
                let mut parts = Vec::new();
                for a in &args {
                    if bound.iter().any(|b| b.0 == *a) {
                        let v = self.binder(*a);
                        parts.push(self.evar(v, span));
                    } else {
                        self.err(span, format!("the right-hand side of a pattern synonym does not bind `{}'", self.names.str(*a)));
                        parts.push(self.e(HExpr::Var(VarId::NONE), span));
                    }
                }
                for (b, span) in bound {
                    if !args.contains(&b) {
                        self.err(span, format!("`{}' is not an argument of the pattern synonym", self.names.str(b)));
                    }
                }
                let yes = self.con_app(con, &parts, span);
                let no = self.con_app(none, &[], span);
                let w = self.p(HPat::Wild, span);
                (matcher, vec![self.arm(&[p], yes, span), self.arm(&[w], no, span)])
            }
            1 if syn.dir == PatDir::Both => {
                let ps: Vec<PId> = args
                    .iter()
                    .map(|a| {
                        let v = self.declare(*a, span);
                        self.p(HPat::Var(v), span)
                    })
                    .collect();
                let e = self.expr(syn.expr);
                (builder, vec![self.arm(&ps, e, span)])
            }
            1 => (builder, self.builder_arms(syn.name, syn.build, args.len(), span)),
            k => {
                let k = k as usize - 2;
                let v = self.fresh(self.s_v, span);
                let ps = (0..args.len()).map(|j| self.p(if j == k { HPat::Var(v) } else { HPat::Wild }, span)).collect();
                let p = self.con_pat(con, ps, span);
                let p = self.p(p, span);
                let e = self.evar(v, span);
                let w = self.p(HPat::Wild, span);
                let s = self.string(&format!("No match in record selector {}", self.names.str(args[k])), span);
                let no = self.call(self.h.known.sel_error, &[s], span);
                (self.h.con(con).fields[k], vec![self.arm(&[p], e, span), self.arm(&[w], no, span)])
            }
        };
        self.restore(mark);
        let arms = self.mk(arms);
        self.new_bind(BindKind::Fun(var, arms))
    }
    /// The clauses in `pattern P x <- p where P x = e`, which look like
    /// pattern bindings.
    fn builder_arms(&mut self, name: Sym, l: List<DeclId>, n: usize, span: Span) -> Vec<MatchId> {
        let (mut out, mut arity) = (Vec::new(), None);
        for d in self.a.list(l) {
            let span = self.a.decl_span(d);
            let Decl::PatBind(mut p, r) = self.a[d] else {
                self.err(span, "expected an equation for the pattern synonym");
                continue;
            };
            let (head, ps) = loop {
                match self.a[p] {
                    Pat::Paren(q) => p = q,
                    Pat::Con(c, l) => break (c.n, self.a.list(l).collect::<Vec<PatId>>()),
                    Pat::Ops(l) if l.len == 3 => {
                        let v: Vec<PatId> = self.a.list(l).collect();
                        let Pat::Con(c, _) = self.a[v[1]] else { break (Sym(0), vec![]) };
                        break (c.n, vec![v[0], v[2]]);
                    }
                    _ => break (Sym(0), vec![]),
                }
            };
            // `P = f` leaves out arguments like any function.
            if head != name || ps.len() > n || *arity.get_or_insert(ps.len()) != ps.len() {
                let m = format!("expected an equation for `{}' with {n} arguments", self.names.str(name));
                self.err(span, m);
                continue;
            }
            let mark = self.undo.len();
            let ps = self.bind_all(ps);
            let r = self.rhs(r);
            self.restore(mark);
            out.push(self.mtch(&ps, r, span));
        }
        if out.is_empty() {
            self.err(span, "a pattern synonym with `where' needs an equation there");
            let e = self.e(HExpr::Var(VarId::NONE), span);
            out.push(self.arm(&[], e, span));
        }
        out
    }

    fn top_values(&mut self) {
        let mut last_clause = None;
        self.synonyms();
        for d in &self.a.decls {
            let span = self.a.decl_span(*d);
            let prev = last_clause.take();
            match self.a[*d] {
                Decl::Data(i) => {
                    let d = self.a.data[i as usize];
                    let Ty::Con(tc) = self.own_type(d.name) else { continue };
                    self.data_cons(d, tc);
                }
                Decl::DataInst(i) => self.inst_cons(*d, i),
                Decl::Instance(i) => {
                    for d in self.a.list(self.a.inst[i as usize].decls) {
                        if let Decl::DataInst(i) = self.a[d] {
                            self.inst_cons(d, i);
                        }
                    }
                }
                Decl::Class(i) => {
                    let c = self.a.class[i as usize];
                    let Ty::Class(cls) = self.own_type(c.name) else { continue };
                    for d in self.a.list(c.decls) {
                        let Decl::Sig(vs, _) = self.a[d] else { continue };
                        for v in self.a.list(vs) {
                            let k = self.h.class(cls).methods.len() as u32;
                            let span = self.a.decl_span(d);
                            let id = self.top_var(v, VarKind::Method(cls, k), span);
                            let c = &mut self.h.classes[cls.0 as usize];
                            c.methods.push(id);
                            c.defaults.push(None);
                            c.default_sigs.push(None);
                            self.add_val(v, Val::Var(id), span);
                        }
                    }
                }
                Decl::Clause(f, pats, _) => {
                    // Later equations of the same function.
                    if prev != Some(f) || pats.is_empty() {
                        let v = self.top_var(f, VarKind::Top, span);
                        self.add_val(f, Val::Var(v), span);
                    }
                    last_clause = Some(f);
                }
                Decl::PatBind(p, _) => {
                    let mut vs = Vec::new();
                    self.pat_vars(p, &mut vs);
                    for (s, span) in vs {
                        let v = self.top_var(s, VarKind::Top, span);
                        self.add_val(s, Val::Var(v), span);
                    }
                }
                Decl::Foreign(n, ..) => {
                    let v = self.top_var(n, VarKind::Foreign(0), span);
                    self.add_val(n, Val::Var(v), span);
                }
                Decl::Sig(vs, _) if self.mods[self.m].boot => {
                    for v in self.a.list(vs) {
                        let id = self.top_var(v, VarKind::Top, span);
                        self.add_val(v, Val::Var(id), span);
                    }
                }
                _ => {}
            }
        }
    }

    fn fixities(&mut self) {
        let a = self.a;
        let mut all: Vec<DeclId> = a.decls.clone();
        for c in &a.class {
            all.extend(a.list(c.decls));
        }
        for d in all {
            let Decl::Fixity(assoc, prec, ops) = a[d] else { continue };
            for o in a.list(ops) {
                let ty = self.scopes[self.m].tops.types.get(&o).copied();
                match ty {
                    Some(Ty::Con(c)) => self.h.tycons[c.0 as usize].fixity = Some((assoc, prec)),
                    Some(Ty::Class(c)) => self.h.classes[c.0 as usize].fixity = Some((assoc, prec)),
                    None => {}
                }
                match self.scopes[self.m].tops.vals.get(&o) {
                    Some(Val::Var(v)) => {
                        self.h.vars[v.0 as usize].fixity = Some((assoc, prec));
                        if let Some(s) = self.h.syn_of.get(v) {
                            let s = &self.h.syns[*s as usize];
                            if s.builder == *v {
                                self.h.cons[s.con.0 as usize].fixity = Some((assoc, prec));
                            }
                        }
                    }
                    Some(Val::Con(c)) => self.h.cons[c.0 as usize].fixity = Some((assoc, prec)),
                    None if ty.is_some() => {}
                    None => {
                        let m = format!("fixity declaration for `{}', which is not defined here", self.names.str(o));
                        self.err(a.decl_span(d), m);
                    }
                }
            }
        }
    }

    // ----- types -----

    fn tys(&mut self, l: List<TypeId>) -> Vec<TId> {
        let v: Vec<TypeId> = self.a.list(l).collect();
        v.into_iter().map(|t| self.ty(t)).collect()
    }
    /// Constraints; `(a, b)` among them stands for its parts.
    fn context(&mut self, l: List<TypeId>) -> Vec<TId> {
        let mut out = Vec::new();
        for t in self.a.list(l).collect::<Vec<_>>() {
            match self.a[t] {
                Type::Tuple(l) => out.extend(self.context(l)),
                Type::TupleCon(0) => {}
                _ => out.push(self.ty(t)),
            }
        }
        out
    }
    /// The kind that `t` is. What cannot be understood is not an error: nothing
    /// is known then.
    fn kind(&mut self, t: TypeId) -> Kind {
        if let Type::Con(n) = self.a[t] {
            if let [Ty::Con(c)] = self.find_ty(n)[..] {
                let t = self.h.tycon(c);
                let module = self.names.str(self.h.modules[t.module.0 as usize].name);
                if module == "GHC.Types" && self.names.str(t.name) == "ZeroBitType" {
                    return Kind::Token;
                }
            }
        }
        let n = self.errors.len();
        let outer = std::mem::replace(&mut self.in_kind, true);
        let k = self.ty(t);
        self.in_kind = outer;
        if self.errors.len() > n {
            self.errors.truncate(n);
            return Kind::Unknown;
        }
        Kind::Of(k)
    }
    fn param_kinds(&mut self, vars: List<TypeId>) -> Vec<Kind> {
        let vars: Vec<TypeId> = self.a.list(vars).collect();
        vars.into_iter().map(|v| if let Type::Kinded(_, k) = self.a[v] { self.kind(k) } else { Kind::Unknown }).collect()
    }
    /// The first `n` arguments of a kind, as far as there are any, and the rest.
    fn split_kind(&mut self, mut k: TypeId, n: usize) -> (Vec<Kind>, Kind) {
        let mut l = Vec::new();
        let mut braced = Vec::new();
        // Of the variables that a `forall` binds.
        let mut bound = Vec::new();
        loop {
            match self.a[k] {
                Type::Forall(vs, r) => {
                    braced.extend(self.braced(vs));
                    bound = self.param_kinds(vs);
                    k = r;
                }
                // `forall a b -> kind` has one arrow for each of them.
                Type::Fun(a, r) if self.a.is_required(a, self.names) && l.len() < n => {
                    l.push(if bound.is_empty() { Kind::Unknown } else { bound.remove(0) });
                    k = r;
                }
                Type::Fun(a, r) if l.len() < n => {
                    l.push(self.kind(a));
                    k = r;
                }
                _ => break,
            }
        }
        for k in &l {
            if let Kind::Of(t) = k {
                self.h.inferred.extend(braced.iter().map(|s| (t.0, *s)));
            }
        }
        (l, self.kind(k))
    }
    /// Those of the binders that are in braces.
    fn braced(&self, l: List<TypeId>) -> Vec<Sym> {
        if self.a.braced.is_empty() {
            return vec![];
        }
        let is = self.a.list(l).map(|t| self.a.braced.binary_search(&t.0).is_ok());
        self.binder_syms(l).into_iter().zip(is).filter(|x| x.1).map(|x| x.0).collect()
    }
    /// Kinds of parameters and of the whole: from `type T :: kind`, or from the
    /// parameters and the kind after them.
    fn decl_kinds(&mut self, name: Sym, vars: List<TypeId>, more: u32, sig: TypeId) -> (Vec<Kind>, Option<Kind>) {
        let mut kinds = self.param_kinds(vars);
        let n = kinds.len() + more as usize;
        let mut res = None;
        if sig.0 != NONE {
            let (l, r) = self.split_kind(sig, more as usize);
            kinds.extend(l);
            res = Some(r);
        }
        kinds.resize(n, Kind::Unknown);
        if let Some((_, k)) = self.a.kind_sigs.iter().find(|x| x.0 == name).copied() {
            let (l, r) = self.split_kind(k, n);
            if l.len() == n {
                return (l, Some(r));
            }
        }
        (kinds, res)
    }
    /// Variables in `t` that are written with a kind.
    fn kinded(&mut self, t: TypeId, out: &mut Vec<(Sym, Kind)>) {
        match self.a[t] {
            Type::Kinded(v, k) => match (self.a[v], self.kind(k)) {
                (_, Kind::Unknown) => self.kinded(v, out),
                (Type::Var(v), k) => out.push((v, k)),
                (_, k) => {
                    // Of no variable, but the kind may have some itself.
                    out.push((self.names.intern("_"), k));
                    self.kinded(v, out);
                }
            },
            Type::App(f, l) => {
                self.kinded(f, out);
                self.a.list(l).collect::<Vec<_>>().into_iter().for_each(|t| self.kinded(t, out));
            }
            Type::Fun(a, b) | Type::Equal(a, b) => {
                self.kinded(a, out);
                self.kinded(b, out);
            }
            Type::List(t) | Type::Bang(t) => self.kinded(t, out),
            Type::Tuple(l) | Type::Ops(l) | Type::PromotedList(l) | Type::PromotedTuple(l) => self.a.list(l).collect::<Vec<_>>().into_iter().for_each(|t| self.kinded(t, out)),
            Type::Forall(vs, t) => {
                self.a.list(vs).collect::<Vec<_>>().into_iter().for_each(|t| self.kinded(t, out));
                self.kinded(t, out);
            }
            Type::Qual(c, t) => {
                self.a.list(c).collect::<Vec<_>>().into_iter().for_each(|t| self.kinded(t, out));
                self.kinded(t, out);
            }
            _ => {}
        }
    }
    /// The type constructor that stands for a data constructor in types.
    fn promote(&mut self, c: DConId, span: Span) -> TId {
        if let Some(t) = self.promoted.get(&c) {
            return self.t(HTy::Con(*t), span);
        }
        let name = format!("'{}", self.names.str(self.h.con(c).name));
        let t = self.type_atom(&name, None);
        let d = &self.h.cons[c.0 as usize];
        let tc = &mut self.h.tycons[t.0 as usize];
        tc.fixity = d.fixity;
        tc.kinds = vec![Kind::Unknown; d.strict.len()];
        tc.kind = Kind::Data(d.tycon);
        self.promoted.insert(c, t);
        self.t(HTy::Con(t), span)
    }
    fn type_atom(&mut self, name: &str, lit: Option<Lit>) -> TyConId {
        self.h.tycons.push(TyCon {
            name: self.names.intern(name),
            module: ModId(0),
            vars: vec![],
            cons: vec![],
            newtype: false,
            synonym: None,
            fixity: None,
            lit,
            family: None,
            kinds: vec![],
            kind: Kind::Unknown,
            span: Span::default(),
        });
        TyConId(self.h.tycons.len() as u32 - 1)
    }
    fn type_lit(&mut self, lit: &Lit) -> TyConId {
        if let Some(x) = self.ty_lits.iter().find(|x| x.0 == *lit) {
            return x.1;
        }
        let c = self.type_atom(&syntax::dump::lit_text(lit, self.names), Some(lit.clone()));
        self.ty_lits.push((lit.clone(), c));
        c
    }
    fn known_con(&mut self, name: &str) -> Option<DConId> {
        let s = self.names.intern(name);
        match self.scopes[0].tops.vals.get(&s) {
            Some(Val::Con(c)) => Some(*c),
            _ => None,
        }
    }
    fn promoted_name(&mut self, n: Name, span: Span) -> HTy {
        match self.dcon(n, span) {
            Some(c) => {
                let t = self.promote(c, span);
                self.h.tys[t.0 as usize]
            }
            None => HTy::Hole,
        }
    }
    fn sum(n: u8) -> String {
        format!("(#{}#)", "|".repeat(n as usize - 1))
    }
    /// Alternative `i` of an unboxed sum with `n` of them.
    fn sum_con(i: u8, n: u8) -> String {
        format!("(#{}_{}#)", "|".repeat(i as usize), "|".repeat((n - i - 1) as usize))
    }
    fn unboxed(l: u32) -> String {
        match l {
            0 => "()".into(),
            1 => "Ret#".into(),
            n => format!("(#{}#)", ",".repeat(n as usize - 1)),
        }
    }
    /// `t0 op1 t1 ...` by the fixities of the operators.
    fn type_ops(&mut self, l: List<TypeId>, span: Span) -> TId {
        let mut toks = Vec::new();
        for (i, t) in self.a.list(l).collect::<Vec<_>>().into_iter().enumerate() {
            if i % 2 == 1 && matches!(self.a[t], Type::Con(n) if self.names.str(n.n) == "~" && self.names.str(n.q) == "B'") {
                toks.push(OpTok::Op(u32::MAX, (Assoc::None, 4)));
                continue;
            }
            let t = self.ty(t);
            toks.push(if i % 2 == 0 {
                OpTok::Operand(t.0)
            } else {
                let fix = match self.h.tys[t.0 as usize] {
                    HTy::Con(c) => self.h.tycon(c).fixity,
                    HTy::Class(c) => self.h.class(c).fixity,
                    _ => None,
                };
                OpTok::Op(t.0, fix.unwrap_or(DEFAULT_FIXITY))
            });
        }
        let t = self.resolve(toks, span, |s, op, a, b| {
            let span = s.h.tspans[a as usize].to(s.h.tspans[b as usize]);
            if op == u32::MAX {
                return s.t(HTy::Equal(TId(a), TId(b)), span).0;
            }
            let l = s.mk([a, b]);
            s.t(HTy::App(TId(op), l), span).0
        });
        TId(t)
    }
    fn known_ty(&mut self, name: &str, span: Span) -> TId {
        let s = self.names.intern(name);
        match self.scopes[0].tops.types.get(&s) {
            Some(Ty::Con(c)) => self.t(HTy::Con(*c), span),
            _ => {
                self.err(span, format!("unsupported type `{name}'"));
                self.t(HTy::Hole, span)
            }
        }
    }
    fn tuple_ty(&mut self, n: u32, span: Span) -> TId {
        let name = format!("({})", ",".repeat(n.saturating_sub(1) as usize));
        self.known_ty(&name, span)
    }
    fn ty(&mut self, t: TypeId) -> TId {
        let span = self.a.type_span(t);
        let node = match self.a[t] {
            Type::Var(s) if self.kinds.contains(&s) => HTy::Con(self.h.known.any),
            Type::Var(s) if self.named_wild && self.names.str(s).starts_with('_') => HTy::Hole,
            Type::Var(s) => HTy::Var(s),
            Type::Con(n) if self.names.str(n.n) == REQUIRED => {
                if !self.required && !self.in_derived {
                    self.err(span, "`forall ... ->' in the type of a term needs RequiredTypeArguments");
                }
                HTy::Con(self.h.known.t_required)
            }
            // Without a tick a constructor is meant when there is no such type.
            Type::Con(n) if self.find_ty(n).is_empty() && (matches!(self.find_val(n)[..], [Val::Con(_)]) || self.builtin_con(n.n).is_some()) => self.promoted_name(n, span),
            Type::Con(n) => match self.tyname(n, span) {
                Some(Ty::Con(c)) => HTy::Con(c),
                Some(Ty::Class(c)) => HTy::Class(c),
                None => HTy::Hole,
            },
            Type::App(f, l) => {
                let f = self.ty(f);
                let l = self.tys(l);
                HTy::App(f, self.mk(l))
            }
            Type::Fun(a, b) if self.in_kind && self.a.is_required(a, self.names) => return self.ty(b),
            Type::Fun(a, b) => {
                let a = self.ty(a);
                HTy::Fun(a, self.ty(b))
            }
            Type::List(e) => {
                let f = self.known_ty("[]", span);
                let e = self.ty(e);
                HTy::App(f, self.mk([e]))
            }
            Type::Tuple(l) => {
                let f = self.tuple_ty(l.len, span);
                let l = self.tys(l);
                HTy::App(f, self.mk(l))
            }
            Type::ListCon => return self.known_ty("[]", span),
            Type::FunCon => return self.known_ty("->", span),
            Type::TupleCon(n) => return self.tuple_ty(n, span),
            Type::Forall(vs, t) => {
                let bs = vs;
                let kinds = self.param_kinds(vs);
                let own = self.binder_syms(vs);
                let vs = self.mk(own.iter().map(|s| s.0));
                let b = self.ty(t);
                let r = self.t(HTy::Forall(vs, b), span);
                self.h.inferred.extend(self.braced(bs).into_iter().map(|s| (r.0, s)));
                let known = own.into_iter().zip(kinds).filter(|x| matches!(x.1, Kind::Of(_)));
                self.h.var_kinds.extend(known.map(|(s, k)| ((r.0, s), k)));
                return r;
            }
            Type::Qual(c, t) => {
                let c = self.context(c);
                let c = self.mk(c);
                HTy::Qual(c, self.ty(t))
            }
            Type::Kinded(t, k) => {
                if let (Type::Wild, Some(n)) = (self.a[t], self.wild_kinds.as_ref().map(Vec::len)) {
                    let s = self.names.intern(&format!("_{n}"));
                    let k = self.kind(k);
                    self.wild_kinds.as_mut().unwrap().push((s, k));
                    return self.t(HTy::Var(s), span);
                }
                let r = self.ty(t);
                match (self.kind(k), self.h.tys[r.0 as usize]) {
                    (Kind::Token, _) => _ = self.h.tokens.insert(r.0),
                    (k @ Kind::Of(_), HTy::Var(s)) => _ = self.h.var_kinds.insert((r.0, s), k),
                    _ => {}
                }
                return r;
            }
            Type::Bang(t) => return self.ty(t),
            Type::Equal(a, b) => {
                let a = self.ty(a);
                HTy::Equal(a, self.ty(b))
            }
            Type::Star => HTy::Star,
            Type::Ops(l) => return self.type_ops(l, span),
            Type::Promoted(n) => self.promoted_name(n, span),
            Type::PromotedList(l) => {
                let (Some(nil), Some(cons)) = (self.known_con("[]"), self.known_con(":")) else { return self.t(HTy::Hole, span) };
                let (mut t, cons) = (self.promote(nil, span), self.promote(cons, span));
                for x in self.a.list(l).collect::<Vec<_>>().into_iter().rev() {
                    let x = self.ty(x);
                    let l = self.mk([x, t]);
                    t = self.t(HTy::App(cons, l), span);
                }
                return t;
            }
            Type::PromotedTuple(l) => {
                let name = format!("({})", ",".repeat((l.len as usize).saturating_sub(1)));
                let Some(c) = self.known_con(&name) else { return self.t(HTy::Hole, span) };
                let f = self.promote(c, span);
                let l = self.tys(l);
                HTy::App(f, self.mk(l))
            }
            Type::Sum(l) => {
                let f = self.known_ty(&Self::sum(l.len as u8), span);
                let l = self.tys(l);
                HTy::App(f, self.mk(l))
            }
            Type::Unboxed(l) => {
                let f = self.known_ty(&Self::unboxed(l.len), span);
                if l.is_empty() {
                    return f;
                }
                let l = self.tys(l);
                HTy::App(f, self.mk(l))
            }
            Type::Lit(l) => {
                let lit = &self.a.lits[l.0 as usize];
                HTy::Con(self.type_lit(lit))
            }
            Type::Wild => HTy::Hole,
            Type::Splice(e) => {
                self.unrun(e);
                HTy::Hole
            }
        };
        self.t(node, span)
    }

    /// `instance C (# #)` in a module that also has `instance C ()`: here both are the same
    /// type, and the second one counts.
    fn unit_twin(&self, head: TypeId) -> bool {
        let parts = |t: TypeId| {
            let (c, args) = self.split_head(t);
            match (self.a[c], args.last().map(|t| self.a[*t])) {
                (Type::Con(c), Some(t)) => Some((c, t)),
                _ => None,
            }
        };
        let Some((class, Type::Unboxed(l))) = parts(head) else { return false };
        l.is_empty()
            && self.a.inst.iter().any(|i| matches!(parts(i.head), Some((c, Type::TupleCon(0))) if c == class))
    }

    fn con_bodies(&mut self, d: DataDecl, tc: TyConId, span: Span) {
        let ids = self.h.tycon(tc).cons.clone();
        for (c, id) in self.a.list(d.cons).zip(ids) {
            let c = self.a[c];
            let args = self.tys(c.args);
            let ctx = self.context(c.ctx);
            let result = (c.result != NONE).then(|| self.ty(TypeId(c.result)));
            let mut kinds = Vec::new();
            self.a.list(c.forall).collect::<Vec<_>>().into_iter().for_each(|t| self.kinded(t, &mut kinds));
            let con = &mut self.h.cons[id.0 as usize];
            (con.args, con.ctx, con.result, con.kinds) = (args, ctx, result, kinds);
            if d.newtype && (con.args.len() != 1 || d.cons.len != 1) {
                self.err(span, "a newtype needs one constructor with one field");
            }
        }
        self.selectors(tc, span);
    }
    /// Head and arguments of `F a b`, `a `F` b` and `(a `F` b) c`.
    fn split_head(&self, t: TypeId) -> (TypeId, Vec<TypeId>) {
        let (mut head, mut args) = (t, Vec::new());
        loop {
            match self.a[head] {
                Type::App(f, l) => {
                    args.splice(0..0, self.a.list(l));
                    head = f;
                }
                Type::Ops(l) if l.len == 3 => {
                    let v: Vec<TypeId> = self.a.list(l).collect();
                    args.splice(0..0, [v[0], v[2]]);
                    head = v[1];
                }
                Type::Kinded(t, _) => head = t,
                _ => return (head, args),
            }
        }
    }
    /// An equation of a type family or an instance of a data family.
    fn type_inst(&mut self, d: DeclId, inst: Option<InstId>, default: bool) {
        let span = self.a.decl_span(d);
        let in_closed = !default && inst.is_none() && !self.a.decls.contains(&d);
        let mut kind_args = Vec::new();
        let (head, args, rhs) = match self.a[d] {
            Decl::TyInst(l, r) => {
                let (head, args) = self.split_head(l);
                let Type::Con(n) = self.a[head] else {
                    self.err(self.a.type_span(l), "malformed type family equation");
                    return;
                };
                if !self.a.kind_args.is_empty() {
                    let ks: Vec<TypeId> = self.a.kind_args.iter().filter(|k| k.0 == l || k.0 == head).map(|k| k.1).collect();
                    kind_args = ks.into_iter().map(|k| self.kind(k)).collect();
                }
                (n, args, EqnRhs::Ty(self.ty(r)))
            }
            Decl::DataInst(i) => {
                let (data, tc) = (self.a.data[i as usize], self.data_insts[&d]);
                self.con_bodies(data, tc, span);
                (Name { q: data.qual, n: data.name }, self.a.list(data.vars).collect(), EqnRhs::Data(tc))
            }
            _ => return,
        };
        // In an instance the name belongs to the class, in scope or not.
        let own = inst
            .map(|i| self.h.insts[i.0 as usize].class)
            .and_then(|c| self.assoc.iter().find(|a| a.0 == Ty::Class(c) && a.1 == head.n));
        let Some(t) = own.map(|a| a.2).or_else(|| self.tyname(head, span)) else {
            return;
        };
        let fam = match t {
            Ty::Con(c) if self.h.tycon(c).family.is_some_and(|f| f.data == matches!(rhs, EqnRhs::Data(_))) => c,
            _ => {
                let what = if matches!(rhs, EqnRhs::Data(_)) { "data" } else { "type" };
                self.err(span, format!("`{}' is not a {what} family", self.show_name(head)));
                return;
            }
        };
        if self.h.tycon(fam).family.is_some_and(|f| f.closed) && !in_closed {
            self.err(span, format!("`{}' is a closed family, which takes no more instances", self.show_name(head)));
            return;
        }
        let n = self.h.tycon(fam).vars.len();
        if matches!(rhs, EqnRhs::Ty(_)) && args.len() != n {
            self.err(span, format!("an equation of `{}' needs {n} arguments", self.show_name(head)));
            return;
        }
        let mut kinds = Vec::new();
        args.iter().for_each(|t| self.kinded(*t, &mut kinds));
        self.wild_kinds = Some(vec![]);
        let lhs = args.into_iter().map(|t| self.ty(t)).collect();
        kinds.extend(self.wild_kinds.take().unwrap());
        // Their variables are for the right side too.
        let s = self.names.intern("_");
        kinds.extend(kind_args.iter().filter(|k| matches!(k, Kind::Of(_))).map(|k| (s, *k)));
        self.h.eqns.push(TyEqn { fam, lhs, rhs, inst, default, kinds, kind_args, module: self.mid(), span });
    }

    fn family_kinds(&mut self, i: u32) {
        let f = self.a.family[i as usize];
        if let Ty::Con(tc) = self.own_type(f.name) {
            let (kinds, res) = self.decl_kinds(f.name, f.vars, f.more, f.kind);
            let t = &mut self.h.tycons[tc.0 as usize];
            // Without a word about it the result is a type, but in a closed family the
            // equations say it.
            let closed = t.family.is_some_and(|f| f.closed);
            // So are the parameters of an open one, but a class says them too.
            let top = !closed && t.family.is_some_and(|f| f.class == ClassId::NONE);
            let kinds = kinds.into_iter().map(|k| if top && k == Kind::Unknown { Kind::Type } else { k }).collect();
            (t.kinds, t.kind) = (kinds, res.unwrap_or(if closed { Kind::Unknown } else { Kind::Type }));
        }
    }
    /// Of a primitive type.
    fn prim_kind(&mut self, n: Sym) -> Kind {
        let rep = match self.names.str(n) {
            "Int#" => "IntRep",
            "Word#" => "WordRep",
            "Double#" => "DoubleRep",
            "Float#" => "FloatRep",
            "Addr#" => "AddrRep",
            "MutVar#" | "MVar#" | "Thread#" | "Array#" | "MutArray#" | "ByteArray#" | "MutByteArray#" => "UnliftedRep",
            _ => return Kind::Unknown,
        };
        Kind::Rep(self.names.intern(rep))
    }
    fn type_bodies(&mut self) {
        for d in &self.a.decls {
            let span = self.a.decl_span(*d);
            match self.a[*d] {
                Decl::Data(i) => {
                    let d = self.a.data[i as usize];
                    let Ty::Con(tc) = self.own_type(d.name) else { continue };
                    let of = d.of.and_then(|of| match self.scopes[self.m].tops.types.get(&of) {
                        Some(Ty::Con(c)) => Some(*c),
                        _ => None,
                    });
                    let (kinds, res) = self.decl_kinds(d.name, d.vars, d.more, d.kind);
                    let prim = self.mid().0 == 0 && self.names.str(d.name).ends_with('#');
                    // `data D :: Effect` or `Exp Type`, where that is the name of a kind with arrows.
                    let named = |t: &TId| {
                        let mut t = *t;
                        while let HTy::App(f, _) = self.h.tys[t.0 as usize] {
                            t = f;
                        }
                        matches!(self.h.tys[t.0 as usize], HTy::Con(c) if self.h.tycon(c).synonym.is_some())
                    };
                    let kind = match res {
                        _ if prim => self.prim_kind(d.name),
                        Some(Kind::Of(t)) if named(&t) => Kind::Of(t),
                        _ => Kind::Type,
                    };
                    let t = &mut self.h.tycons[tc.0 as usize];
                    (t.kinds, t.kind) = (kinds, of.map_or(kind, Kind::Data));
                    self.con_bodies(d, tc, span);
                }
                Decl::Family(i) => {
                    self.family_kinds(i);
                    for d in self.a.list(self.a.family[i as usize].eqs) {
                        self.type_inst(d, None, false);
                    }
                }
                Decl::TyInst(..) | Decl::DataInst(_) => self.type_inst(*d, None, false),
                Decl::TypeSyn(name, vars, t) => {
                    let Ty::Con(tc) = self.own_type(name) else { continue };
                    let mut kinds = Vec::new();
                    for v in self.a.list(vars).collect::<Vec<TypeId>>() {
                        if let Type::Kinded(_, k) = self.a[v] {
                            self.type_vars(k, &mut kinds);
                        }
                    }
                    let own = self.binder_syms(vars);
                    kinds.retain(|k| !own.contains(k));
                    self.kinds = kinds;
                    let t = self.ty(t);
                    self.kinds.clear();
                    self.h.tycons[tc.0 as usize].synonym = Some(t);
                    let kinds = self.param_kinds(vars);
                    if kinds.iter().any(|k| *k != Kind::Unknown) {
                        self.h.tycons[tc.0 as usize].kinds = kinds;
                    }
                }
                Decl::Foreign(n, entity, t) => {
                    let Some(Val::Var(v)) = self.scopes[self.m].tops.vals.get(&n).copied() else {
                        continue;
                    };
                    let ty = self.ty(t);
                    let entity = match self.a.lits.get(entity as usize) {
                        Some(Lit::Str(s)) => s.iter().filter_map(|c| char::from_u32(*c)).collect(),
                        _ => self.names.str(n).to_string(),
                    };
                    // Primitive operations are written `foreign import prim`.
                    let text = &self.mods[self.m].src[span.lo as usize..span.hi as usize];
                    let how = text.split_whitespace().nth(2);
                    let prim = how == Some("prim");
                    let entity = match how {
                        _ if prim => entity,
                        Some("capi") => capi_entity(&entity, self.names.str(n)),
                        _ => c_entity(&entity, self.names.str(n)),
                    };
                    let k = self.h.foreigns.len() as u32;
                    self.h.vars[v.0 as usize].kind = VarKind::Foreign(k);
                    self.h.sigs.insert(v, ty);
                    self.h.foreigns.push(Foreign { var: v, entity, prim, ty });
                }
                Decl::Default(l) => {
                    let l = self.tys(l);
                    self.h.defaults.push((self.mid(), l));
                }
                _ => {}
            }
        }
    }

    /// Whether the type of a constructor's field has a variable that the type
    /// of the whole does not show.
    fn hides(&self, c: DConId, f: VarId) -> bool {
        let con = self.h.con(c);
        let Some(at) = con.fields.iter().position(|x| *x == f) else { return false };
        let mut field = Vec::new();
        self.free_vars(con.args[at], &mut field);
        match con.result {
            Some(r) => {
                let mut shown = Vec::new();
                self.free_vars(r, &mut shown);
                field.iter().any(|v| !shown.contains(v))
            }
            None => field.iter().any(|v| con.ex_vars.contains(v)),
        }
    }
    fn free_vars(&self, t: TId, out: &mut Vec<Sym>) {
        let list = |l: List<TId>, out: &mut Vec<Sym>| self.h.list(l).for_each(|t| self.free_vars(t, out));
        match self.h.tys[t.0 as usize] {
            HTy::Var(v) => out.push(v),
            HTy::App(f, l) => {
                self.free_vars(f, out);
                list(l, out);
            }
            HTy::Fun(a, b) | HTy::Equal(a, b) => {
                self.free_vars(a, out);
                self.free_vars(b, out);
            }
            HTy::Forall(vs, t) => {
                let mut inner = Vec::new();
                self.free_vars(t, &mut inner);
                let bound: Vec<Sym> = self.h.list(vs).collect();
                out.extend(inner.into_iter().filter(|v| !bound.contains(v)));
            }
            HTy::Qual(c, t) => {
                list(c, out);
                self.free_vars(t, out);
            }
            HTy::Con(_) | HTy::Class(_) | HTy::Star | HTy::Hole => {}
        }
    }

    /// `x (C _ v _) = v` for every constructor with the field.
    fn selectors(&mut self, tc: TyConId, span: Span) {
        let cons = self.h.tycon(tc).cons.clone();
        let mut done: Vec<VarId> = Vec::new();
        for c in &cons {
            for f in self.h.con(*c).fields.clone() {
                if done.contains(&f) {
                    continue;
                }
                done.push(f);
                let mut arms = Vec::new();
                if cons.iter().any(|c| self.hides(*c, f)) {
                    self.hidden.insert(f);
                    let s = self.string(self.names.str(self.h.var(f).name).to_string().as_str(), span);
                    let e = self.call(self.h.known.sel_error, &[s], span);
                    let arm = self.arm(&[], e, span);
                    let arms = self.mk(vec![arm]);
                    let b = self.new_bind(BindKind::Fun(f, arms));
                    let g = self.single_group(b, false);
                    self.h.top.push(g);
                    continue;
                }
                for c in &cons {
                    let con = self.h.con(*c);
                    let Some(at) = con.fields.iter().position(|x| *x == f) else { continue };
                    let n = con.args.len();
                    let v = self.fresh(self.s_v, span);
                    let pats: Vec<PId> = (0..n)
                        .map(|i| self.p(if i == at { HPat::Var(v) } else { HPat::Wild }, span))
                        .collect();
                    let pats = self.mk(pats);
                    let p = self.p(HPat::Con(*c, pats), span);
                    let e = self.evar(v, span);
                    arms.push(self.arm(&[p], e, span));
                }
                if arms.len() < cons.len() {
                    let w = self.p(HPat::Wild, span);
                    let msg = format!("No match in record selector {}", self.names.str(self.h.var(f).name));
                    let s = self.string(&msg, span);
                    let e = self.call(self.h.known.sel_error, &[s], span);
                    arms.push(self.arm(&[w], e, span));
                }
                let arms = self.mk(arms);
                let b = self.new_bind(BindKind::Fun(f, arms));
                let g = self.single_group(b, false);
                self.h.top.push(g);
            }
        }
    }

    // ----- classes and instances -----

    fn classes_and_instances(&mut self) {
        for d in &self.a.decls {
            let span = self.a.decl_span(*d);
            match self.a[*d] {
                Decl::Class(i) => {
                    let c = self.a.class[i as usize];
                    let Ty::Class(cls) = self.own_type(c.name) else { continue };
                    let supers = self.context(c.ctx);
                    let mut sigs = Vec::new();
                    for d in self.a.list(c.decls) {
                        if let Decl::Sig(vs, t) = self.a[d] {
                            for _ in 0..vs.len {
                                sigs.push(self.ty(t));
                            }
                        }
                    }
                    for d in self.a.list(c.decls) {
                        let Decl::DefaultSig(vs, t) = self.a[d] else { continue };
                        for v in self.a.list(vs) {
                            let t = self.ty(t);
                            let methods = &self.h.class(cls).methods;
                            match methods.iter().position(|m| self.h.var(*m).name == v) {
                                Some(i) => self.h.classes[cls.0 as usize].default_sigs[i] = Some(t),
                                None => {
                                    let m = format!("default signature for `{}', which is not a method here", self.names.str(v));
                                    self.err(self.a.decl_span(d), m);
                                }
                            }
                        }
                    }
                    for d in self.a.list(c.decls) {
                        if let Decl::Family(i) = self.a[d] {
                            self.family_kinds(i);
                        }
                        self.type_inst(d, None, true);
                    }
                    let (kinds, _) = self.decl_kinds(c.name, c.vars, 0, TypeId(NONE));
                    let c = &mut self.h.classes[cls.0 as usize];
                    c.supers = supers;
                    // A second class of the same name, which is an error, adds its methods.
                    c.sigs.extend(sigs);
                    c.kinds = kinds;
                }
                Decl::Instance(i) => {
                    let inst = self.a.inst[i as usize];
                    let (mut ctx, mut head) = (vec![], inst.head);
                    while let Type::Forall(_, t) = self.a[head] {
                        head = t;
                    }
                    let has_ctx = matches!(self.a[head], Type::Qual(..));
                    if let Type::Qual(c, h) = self.a[head] {
                        ctx = self.context(c);
                        head = h;
                    }
                    let (cls, args) = self.split_head(head);
                    let cspan = self.a.type_span(cls);
                    let class = match self.a[cls] {
                        Type::Con(n) => match self.tyname(n, cspan) {
                            Some(Ty::Class(c)) => Some(c),
                            Some(_) => {
                                self.err(cspan, format!("`{}' is not a class", self.show_name(n)));
                                None
                            }
                            None => None,
                        },
                        _ => {
                            self.err(cspan, "malformed instance head");
                            None
                        }
                    };
                    let mut kinds = Vec::new();
                    self.kinded(inst.head, &mut kinds);
                    let mut head_kinds = Vec::new();
                    for (i, t) in args.iter().enumerate() {
                        let Type::Kinded(x, k) = self.a[*t] else { continue };
                        if !matches!(self.a[x], Type::Var(_)) {
                            head_kinds.push((i as u32, self.kind(k)));
                        }
                    }
                    let mut args: Vec<TId> = args.into_iter().map(|t| self.ty(t)).collect();
                    if self.in_derived {
                        if let (Some(c), Some(t)) = (class, args.last_mut()) {
                            self.shorten(c, t);
                        }
                    }
                    // Kept even when broken, so that bodies line up by index.
                    let class = class.filter(|_| !self.unit_twin(head));
                    let class = class.unwrap_or(ClassId::NONE);
                    let n = if class == ClassId::NONE { 0 } else { self.h.class(class).methods.len() };
                    self.h.insts.push(Inst {
                        class,
                        module: self.mid(),
                        ctx,
                        args,
                        methods: vec![None; n],
                        infer_ctx: self.in_derived && !has_ctx,
                        via_newtype: false,
                        via: None,
                        kinds,
                        head_kinds,
                        span,
                    });
                    let id = InstId(self.h.insts.len() as u32 - 1);
                    for d in self.a.list(inst.decls) {
                        self.type_inst(d, Some(id), false);
                    }
                }
                _ => {}
            }
        }
    }

    /// How many arguments the last parameter of a class takes, from its methods and
    /// superclasses. `None` if they do not tell.
    fn takes(&self, c: ClassId, depth: u32) -> Option<usize> {
        let class = self.h.class(c);
        let v = *class.vars.last()?;
        // `class C (f :: k -> Type)`
        if let Some(Kind::Of(k)) = class.kinds.last() {
            let (mut k, mut n) = (*k, 0);
            loop {
                match self.h.tys[k.0 as usize] {
                    HTy::Forall(_, r) => k = r,
                    HTy::Fun(_, r) => (k, n) = (r, n + 1),
                    HTy::Con(c) if self.h.tycon(c).synonym.is_some_and(|_| self.h.tycon(c).vars.is_empty()) => k = self.h.tycon(c).synonym.unwrap(),
                    HTy::Con(_) => return Some(n),
                    _ => break,
                }
            }
        }
        let mut found = None;
        class.sigs.iter().for_each(|t| self.applied_to(*t, v, &mut found));
        for t in class.supers.iter().filter(|_| depth < 10) {
            let HTy::App(f, l) = self.h.tys[t.0 as usize] else { continue };
            let (HTy::Class(d), Some(last)) = (self.h.tys[f.0 as usize], self.h.list(l).last()) else { continue };
            if found.is_none() && matches!(self.h.tys[last.0 as usize], HTy::Var(w) if w == v) {
                found = self.takes(d, depth + 1);
            }
        }
        found
    }
    fn applied_to(&self, t: TId, v: Sym, found: &mut Option<usize>) {
        let is = |t: TId| matches!(self.h.tys[t.0 as usize], HTy::Var(w) if w == v);
        match self.h.tys[t.0 as usize] {
            HTy::App(f, l) => {
                if is(f) {
                    *found = Some(l.len as usize);
                } else {
                    self.applied_to(f, v, found);
                }
                // As an argument its kind is not known here.
                self.h.list(l).filter(|t| !is(*t)).for_each(|t| self.applied_to(t, v, found));
            }
            HTy::Fun(a, b) => {
                for t in [a, b] {
                    if is(t) { *found = Some(0) } else { self.applied_to(t, v, found) }
                }
            }
            HTy::Forall(_, t) => self.applied_to(t, v, found),
            HTy::Qual(l, t) => {
                self.h.list(l).for_each(|t| self.applied_to(t, v, found));
                if is(t) { *found = Some(0) } else { self.applied_to(t, v, found) }
            }
            _ => {}
        }
    }
    /// `T a b c` in a derived instance without the parameters that the class adds.
    fn shorten(&mut self, c: ClassId, t: &mut TId) {
        let HTy::App(f, l) = self.h.tys[t.0 as usize] else { return };
        let HTy::Con(tc) = self.h.tys[f.0 as usize] else { return };
        if self.h.tycon(tc).family.is_some() {
            return;
        }
        let Some(n) = self.takes(c, 0) else { return };
        let keep = self.h.tycon(tc).vars.len().saturating_sub(n);
        if n == 0 || keep >= l.len as usize || self.h.tycon(tc).synonym.is_some() {
            return;
        }
        let span = self.h.tspans[t.0 as usize];
        let l: Vec<TId> = self.h.list(l).take(keep).collect();
        *t = if keep == 0 {
            f
        } else {
            let l = self.mk(l);
            self.t(HTy::App(f, l), span)
        };
    }

    fn instance_bodies(&mut self) {
        let count = self.a.inst.len();
        let mut next = self.h.insts.len() - count;
        for d in &self.a.decls {
            match self.a[*d] {
                // An `.hs-boot` file only says which methods there are.
                Decl::Class(_) if self.mods[self.m].boot => {}
                Decl::Class(i) => {
                    let c = self.a.class[i as usize];
                    let Ty::Class(cls) = self.own_type(c.name) else { continue };
                    let decls: Vec<DeclId> = self.a.list(c.decls).collect();
                    for (slot, b) in self.method_binds(cls, &decls, "$dm") {
                        self.h.classes[cls.0 as usize].defaults[slot] = Some(b);
                    }
                }
                Decl::Instance(i) => {
                    let id = next;
                    next += 1;
                    let class = self.h.insts[id].class;
                    if class == ClassId::NONE {
                        continue;
                    }
                    let decls: Vec<DeclId> = self.a.list(self.a.inst[i as usize].decls).collect();
                    if let [d] = decls[..] {
                        if let Decl::Clause(f, _, r) = self.a[d] {
                            if f == self.s_newtype {
                                // `() :: t` says what to go through.
                                let (_, e) = self.a.guards(self.a[r]).next().unwrap();
                                if let Expr::Sig(_, t) = self.a[e] {
                                    let t = self.ty(t);
                                    self.h.insts[id].via = Some(t);
                                }
                                self.h.insts[id].via_newtype = true;
                                continue;
                            }
                        }
                    }
                    for (slot, b) in self.method_binds(class, &decls, "$c") {
                        self.h.insts[id].methods[slot] = Some(b);
                    }
                }
                _ => {}
            }
        }
    }

    /// An instance without a method whose default has a type of its own gets
    /// `method = default`, which is checked like any other definition.
    fn typed_defaults(&mut self) {
        let from = self.h.insts.len() - self.a.inst.len();
        for id in from..self.h.insts.len() {
            let inst = &self.h.insts[id];
            if inst.class == ClassId::NONE || inst.via_newtype {
                continue;
            }
            let (class, span) = (inst.class, inst.span);
            for k in 0..inst.methods.len() {
                let c = self.h.class(class);
                let (None, Some(_), Some(b)) = (self.h.insts[id].methods[k], c.default_sigs[k], c.defaults[k]) else { continue };
                let BindKind::Fun(d, _) = self.h.bind(b).kind else { continue };
                let name = self.h.var(c.methods[k]).name;
                let name = self.names.intern(&format!("$c{}", self.names.str(name)));
                let v = self.new_var(name, VarKind::Top, span);
                // The class's parameters may only be in families.
                let mut e = self.evar(d, span);
                for t in self.h.insts[id].args.clone() {
                    e = self.e(HExpr::TyApp(e, t), span);
                }
                let arm = self.arm(&[], e, span);
                let arms = self.mk([arm]);
                self.h.insts[id].methods[k] = Some(self.new_bind(BindKind::Fun(v, arms)));
            }
        }
    }

    fn method_binds(&mut self, cls: ClassId, decls: &[DeclId], prefix: &str) -> Vec<(usize, BindId)> {
        let mut out: Vec<(usize, BindId)> = Vec::new();
        for raw in self.raw_binds(decls) {
            let (f, clauses) = match raw {
                RawBind::Fun(f, c) => (f, c),
                RawBind::Pat(d, _) | RawBind::Apart(d, ..) => {
                    self.err(self.a.decl_span(d), "pattern binding in a class or instance body");
                    continue;
                }
                RawBind::Syn(..) => continue,
            };
            let span = self.a.decl_span(clauses[0]);
            let methods = &self.h.class(cls).methods;
            let Some(slot) = methods.iter().position(|m| self.h.var(*m).name == f) else {
                let m = format!(
                    "`{}' is not a method of class `{}'",
                    self.names.str(f),
                    self.names.str(self.h.class(cls).name)
                );
                self.err(span, m);
                continue;
            };
            if out.iter().any(|(s, _)| *s == slot) {
                self.err(span, format!("conflicting definitions for `{}'", self.names.str(f)));
                continue;
            }
            let method = self.h.class(cls).methods[slot];
            self.note(span, Ref::Val(Val::Var(method)));
            let name = self.names.intern(&format!("{prefix}{}", self.names.str(f)));
            let v = self.new_var(name, VarKind::Top, span);
            // A signature with `forall` names variables for the body, which
            // then is `let f :: sig; f = .. in f`.
            let sig = |default: bool| {
                decls.iter().find_map(|d| match self.a[*d] {
                    Decl::Sig(vs, t) if !default => self.a.list(vs).any(|s| s == f).then_some(t),
                    Decl::DefaultSig(vs, t) if default => self.a.list(vs).any(|s| s == f).then_some(t),
                    _ => None,
                })
            };
            let sig = sig(true).or_else(|| sig(false)).filter(|t| matches!(self.a[*t], Type::Forall(..)));
            let b = match sig {
                None => self.fun_bind(v, f, &clauses),
                Some(t) => {
                    let g = self.fresh(f, span);
                    let t = self.ty(t);
                    self.h.sigs.insert(g, t);
                    let b = self.fun_bind(g, f, &clauses);
                    let gs = self.single_group(b, false);
                    let body = self.evar(g, span);
                    let gs = self.mk([gs]);
                    let e = self.e(HExpr::Let(gs, body), span);
                    let arm = self.arm(&[], e, span);
                    let arms = self.mk([arm]);
                    self.new_bind(BindKind::Fun(v, arms))
                }
            };
            out.push((slot, b));
        }
        out
    }

    // ----- bindings -----

    /// Groups adjacent equations and reports misplaced declarations.
    fn raw_binds(&mut self, decls: &[DeclId]) -> Vec<RawBind> {
        let mut out: Vec<RawBind> = Vec::new();
        let mut open = false;
        for d in decls {
            match self.a[*d] {
                Decl::Clause(f, pats, _) => {
                    if let (true, Some(RawBind::Fun(g, v))) = (open && !pats.is_empty(), out.last_mut()) {
                        if *g == f {
                            v.push(*d);
                            continue;
                        }
                    }
                    out.push(RawBind::Fun(f, vec![*d]));
                    open = !pats.is_empty();
                    continue;
                }
                Decl::PatBind(p, _) => {
                    let poly = self.polymorphic(p, decls);
                    out.extend(poly.iter().map(|(s, sp)| RawBind::Apart(*d, *s, *sp)));
                    out.push(RawBind::Pat(*d, poly.into_iter().map(|x| x.0).collect()));
                }
                Decl::PatSyn(i) => {
                    let s = self.a.patsyn[i as usize];
                    out.push(RawBind::Syn(i, 0));
                    if s.dir != PatDir::Match {
                        out.push(RawBind::Syn(i, 1));
                    }
                    if s.record {
                        out.extend((0..s.args.len).map(|k| RawBind::Syn(i, k + 2)));
                    }
                }
                _ => {}
            }
            open = false;
        }
        out
    }

    /// Variables of a pattern binding whose signatures have type variables.
    /// Each gets a binding of its own: `v = let p = e in v`.
    fn polymorphic(&self, p: PatId, decls: &[DeclId]) -> Vec<(Sym, Span)> {
        let mut vars = Vec::new();
        // `!v = e' is checked against the signature as it is.
        let mut inner = p;
        while let Pat::Bang(q) | Pat::Paren(q) = self.a[inner] {
            inner = q;
        }
        if matches!(self.a[inner], Pat::Var(_)) {
            return vars;
        }
        if decls.iter().any(|d| matches!(self.a[*d], Decl::Sig(..))) {
            self.pat_vars(p, &mut vars);
        }
        vars.retain(|v| {
            decls.iter().any(|d| match self.a[*d] {
                Decl::Sig(vs, t) if self.a.list(vs).any(|s| s == v.0) => {
                    let mut free = Vec::new();
                    self.type_vars(t, &mut free);
                    matches!(self.a[t], Type::Forall(..)) || !free.is_empty()
                }
                _ => false,
            })
        });
        vars
    }

    fn fun_bind(&mut self, v: VarId, name: Sym, clauses: &[DeclId]) -> BindId {
        let mut arms = Vec::new();
        let mut arity = None;
        for d in clauses {
            let Decl::Clause(_, pats, rhs) = self.a[*d] else { unreachable!() };
            let span = self.a.decl_span(*d);
            if *arity.get_or_insert(pats.len) != pats.len {
                let m = format!("equations for `{}' have different numbers of arguments", self.names.str(name));
                self.err(span, m);
                continue;
            }
            self.note(span, Ref::Val(Val::Var(v)));
            let mark = self.undo.len();
            let ps = self.bind_pats(pats);
            let r = self.rhs(rhs);
            self.restore(mark);
            arms.push(self.mtch(&ps, r, span));
        }
        let arms = self.mk(arms);
        self.new_bind(BindKind::Fun(v, arms))
    }

    /// Renames one declaration list. Its variables are declared here for local
    /// lists; the caller restores the scope. Top-level ones exist already.
    fn bindings(&mut self, decls: &[DeclId], top: bool) -> Vec<GroupId> {
        let raw = self.raw_binds(decls);
        let mut syms: Vec<(Sym, Span)> = Vec::new();
        // Binder ranges of each binding in `vars`.
        let mut starts = Vec::with_capacity(raw.len() + 1);
        let mut matchers = Vec::new();
        for b in &raw {
            starts.push(syms.len());
            match b {
                RawBind::Fun(f, c) => syms.push((*f, self.a.decl_span(c[0]))),
                RawBind::Apart(_, s, span) => syms.push((*s, *span)),
                RawBind::Pat(d, apart) => {
                    let Decl::PatBind(p, _) = self.a[*d] else { unreachable!() };
                    let n = syms.len();
                    self.pat_vars(p, &mut syms);
                    let mut k = 0;
                    syms.retain(|x| {
                        k += 1;
                        k <= n || !apart.contains(&x.0)
                    });
                }
                RawBind::Syn(i, k) => {
                    let s = &self.h.syns[(self.syn_base + i) as usize];
                    let v = match k {
                        0 => s.matcher,
                        1 => s.builder,
                        k => self.h.con(s.con).fields[*k as usize - 2],
                    };
                    matchers.push((syms.len(), v));
                    syms.push((self.h.var(v).name, self.h.var(v).span));
                }
            }
        }
        starts.push(syms.len());
        let mut vars: Vec<VarId> = if top {
            syms.iter()
                .map(|(s, _)| match self.scopes[self.m].tops.vals.get(s) {
                    Some(Val::Var(v)) => *v,
                    _ => VarId::NONE,
                })
                .collect()
        } else {
            self.check_distinct(&syms);
            syms.iter().map(|(s, sp)| self.declare(*s, *sp)).collect()
        };
        for (i, v) in matchers {
            vars[i] = v;
        }

        for d in decls {
            let span = self.a.decl_span(*d);
            match self.a[*d] {
                Decl::Sig(vs, t) => {
                    for s in self.a.list(vs) {
                        let Some(i) = syms.iter().position(|x| x.0 == s) else {
                            if let (true, Some(Val::Var(v))) = (self.mods[self.m].boot, self.scopes[self.m].tops.vals.get(&s).copied()) {
                                let t = self.ty(t);
                                self.h.sigs.insert(v, t);
                                continue;
                            }
                            if self.excused(Name::unqual(s)) {
                                continue;
                            }
                            let m = format!("type signature for `{}' lacks a binding", self.names.str(s));
                            self.err(span, m);
                            continue;
                        };
                        self.note(span, Ref::Val(Val::Var(vars[i])));
                        let t = self.ty(t);
                        if self.h.sigs.insert(vars[i], t).is_some() {
                            let m = format!("duplicate type signature for `{}'", self.names.str(s));
                            self.err(span, m);
                        }
                    }
                }
                Decl::Fixity(a, p, ops) if !top => {
                    for o in self.a.list(ops) {
                        if let Some(i) = syms.iter().position(|x| x.0 == o) {
                            self.h.vars[vars[i].0 as usize].fixity = Some((a, p));
                        }
                    }
                }
                _ => {}
            }
        }

        // Rename the bodies and note which siblings each one uses.
        let mut owner: FxMap<VarId, usize> = FxMap::default();
        for (i, w) in starts.windows(2).enumerate() {
            for v in &vars[w[0]..w[1]] {
                owner.insert(*v, i);
            }
        }
        let mut ids = Vec::with_capacity(raw.len());
        let mut all: Vec<Vec<usize>> = Vec::with_capacity(raw.len());
        let mut typed: Vec<Vec<usize>> = Vec::with_capacity(raw.len());
        // Which ones use a variable from outside that is not closed.
        let mut open = vec![false; raw.len()];
        if self.mono && !top {
            // Known here already for what is defined inside of these.
            let h = &self.h;
            self.closed.extend(vars.iter().filter(|v| h.sigs.contains_key(v)));
        }
        for (i, b) in raw.iter().enumerate() {
            let mark = self.uses.len();
            ids.push(match b {
                RawBind::Fun(f, c) => self.fun_bind(vars[starts[i]], *f, c),
                RawBind::Apart(d, s, span) => {
                    let Decl::PatBind(p, r) = self.a[*d] else { unreachable!() };
                    let r = self.rhs(r);
                    let mark = self.undo.len();
                    let mut own = Vec::new();
                    self.pat_vars(p, &mut own);
                    for (s, span) in own {
                        self.declare(s, span);
                    }
                    let p = self.pat(p);
                    let b = self.new_bind(BindKind::Pat(p, r));
                    let g = self.single_group(b, false);
                    let g = self.mk(vec![g]);
                    let e = self.var(Name::unqual(*s), *span);
                    let e = self.e(e, *span);
                    self.restore(mark);
                    let e = self.e(HExpr::Let(g, e), *span);
                    let arm = self.arm(&[], e, *span);
                    let arms = self.mk([arm]);
                    self.new_bind(BindKind::Fun(vars[starts[i]], arms))
                }
                RawBind::Pat(d, apart) => {
                    let Decl::PatBind(p, r) = self.a[*d] else { unreachable!() };
                    let old = std::mem::replace(&mut self.apart, apart.clone());
                    let p = self.pat(p);
                    self.apart = old;
                    let r = self.rhs(r);
                    self.new_bind(BindKind::Pat(p, r))
                }
                RawBind::Syn(i, k) => self.synonym_bind(*i, *k),
            });
            let mut used = Vec::new();
            let mut used_t = Vec::new();
            for v in &self.uses[mark..] {
                if let Some(o) = owner.get(v) {
                    used.push(*o);
                    if !self.h.sigs.contains_key(v) {
                        used_t.push(*o);
                    }
                } else if self.mono && !top && !open[i] {
                    open[i] = self.local.get(&self.h.var(*v).name) == Some(v) && !self.closed.contains(v);
                }
            }
            if top {
                self.uses.clear();
            }
            for u in [&mut used, &mut used_t] {
                u.sort_unstable();
                u.dedup();
            }
            all.push(used);
            typed.push(used_t);
        }

        let mut out = Vec::new();
        for comp in scc(&all, &(0..raw.len()).collect::<Vec<_>>()) {
            let rec = comp.len() > 1 || all[comp[0]].contains(&comp[0]);
            let mut parts = Vec::new();
            for part in scc(&typed, &comp) {
                // A part comes after those that it uses.
                let is_open = part.iter().any(|i| open[*i] || typed[*i].iter().any(|j| open[*j]));
                for i in part.iter().filter(|_| self.mono && !top) {
                    open[*i] = is_open;
                    if is_open {
                        self.h.mono.insert(ids[*i]);
                    }
                    let own = &vars[starts[*i]..starts[*i + 1]];
                    self.closed.extend(own.iter().filter(|v| !is_open || self.h.sigs.contains_key(v)));
                }
                parts.push(part.len() as u32);
                parts.extend(part.iter().map(|i| ids[*i].0));
            }
            let parts = self.mk(parts);
            self.h.groups.push(Group { parts, rec });
            out.push(GroupId(self.h.groups.len() as u32 - 1));
        }
        if top {
            self.h.top.extend(out.iter().copied());
            for d in decls {
                if let Decl::Export(n, entity, t) = self.a[*d] {
                    self.foreign_export(n, entity, t, self.a.decl_span(*d));
                }
            }
        }
        out
    }

    /// `foreign export ccall "f" g :: t` defines a variable `g :: t` of its own,
    /// so that an overloaded `g` is used at that type.
    fn foreign_export(&mut self, n: Name, entity: u32, t: TypeId, span: Span) {
        let entity = match self.a.lits.get(entity as usize) {
            Some(Lit::Str(s)) => s.iter().filter_map(|c| char::from_u32(*c)).collect(),
            _ => self.names.str(n.n).to_string(),
        };
        let name = self.names.intern(&format!("export${entity}"));
        let v = self.new_var(name, VarKind::Top, span);
        let ty = self.ty(t);
        let e = self.var(n, span);
        let e = self.e(e, span);
        let arm = self.arm(&[], e, span);
        let arms = self.mk(vec![arm]);
        let b = self.new_bind(BindKind::Fun(v, arms));
        let g = self.single_group(b, false);
        self.h.top.push(g);
        self.h.sigs.insert(v, ty);
        self.h.foreigns.push(Foreign { var: v, entity: format!("export {entity}"), prim: false, ty });
    }

    fn local_binds(&mut self, l: List<DeclId>) -> List<GroupId> {
        if l.is_empty() {
            return List::empty();
        }
        let v: Vec<DeclId> = self.a.list(l).collect();
        let g = self.bindings(&v, false);
        self.mk(g)
    }

    fn rhs(&mut self, r: RhsId) -> RId {
        let r = self.a[r];
        let mark = self.undo.len();
        let wheres = self.local_binds(r.wheres);
        let mut out = Vec::new();
        let alts: Vec<_> = self.a.guards(r).collect();
        for (g, e) in alts {
            let mark = self.undo.len();
            let mut ss = Vec::new();
            for s in self.a.list(g) {
                let s = match self.a[s] {
                    Stmt::Expr(e) => HStmt::Guard(self.expr(e)),
                    Stmt::Let(ds) => HStmt::Let(self.local_binds(ds)),
                    Stmt::Bind(p, e) => {
                        let e = self.expr(e);
                        let p = self.bind_pat(p);
                        HStmt::Bind(p, e)
                    }
                };
                self.h.stmts.push(s);
                ss.push(self.h.stmts.len() as u32 - 1);
            }
            let ss: List<SId> = self.mk(ss);
            let e = self.expr(e);
            self.restore(mark);
            out.extend([ss.start, ss.len, e.0]);
        }
        self.restore(mark);
        let guards = self.mk(out);
        self.h.rhss.push(HRhs { guards, wheres });
        RId(self.h.rhss.len() as u32 - 1)
    }

    // ----- patterns -----

    pub fn pat_vars(&self, p: PatId, out: &mut Vec<(Sym, Span)>) {
        let span = self.a.pat_span(p);
        match self.a[p] {
            Pat::Var(s) => out.push((s, span)),
            Pat::As(s, p) => {
                out.push((s, span));
                self.pat_vars(p, out);
            }
            Pat::Sum(p, ..) => self.pat_vars(p, out),
            Pat::Con(_, l) | Pat::Ops(l) | Pat::Tuple(l) | Pat::Unboxed(l) | Pat::List(l) => {
                for p in self.a.list(l) {
                    self.pat_vars(p, out);
                }
            }
            Pat::Rec(c, fs, rest) => {
                for f in self.a.list(fs) {
                    let span = self.a.field_span(f);
                    let f = self.a[f];
                    if f.val == NONE {
                        out.push((f.name.n, span));
                    } else {
                        self.pat_vars(PatId(f.val), out);
                    }
                }
                if rest {
                    out.extend(self.wildcard_fields(c, fs).into_iter().map(|(s, _)| (s, span)));
                }
            }
            Pat::Lazy(p) | Pat::Bang(p) | Pat::Sig(p, _) | Pat::View(_, p) | Pat::Paren(p) => {
                self.pat_vars(p, out)
            }
            Pat::Wild | Pat::Lit(_) | Pat::NegLit(_) | Pat::TyArg(_) | Pat::Splice(_) => {}
        }
    }
    /// Fields that `..` stands for, with their positions.
    pub fn wildcard_fields(&self, c: Name, given: List<FieldId>) -> Vec<(Sym, usize)> {
        let c = match self.find_val(c).first().copied() {
            Some(Val::Con(c)) => c,
            Some(Val::Var(v)) if self.is_syn(Val::Var(v)) => self.h.syns[self.h.syn_of[&v] as usize].con,
            _ => return vec![],
        };
        let given: Vec<Sym> = self.a.list(given).map(|f| self.a[f].name.n).collect();
        let fields = &self.h.con(c).fields;
        let names = fields.iter().map(|f| self.h.var(*f).name).enumerate();
        names.filter(|(_, n)| !given.contains(n)).map(|(i, n)| (n, i)).collect()
    }
    pub fn check_distinct(&mut self, vs: &[(Sym, Span)]) {
        let mut sorted: Vec<_> = vs.to_vec();
        sorted.sort_by_key(|(s, sp)| (*s, sp.lo));
        for w in sorted.windows(2) {
            if w[0].0 == w[1].0 {
                self.err(w[1].1, format!("conflicting definitions for `{}'", self.names.str(w[0].0)));
            }
        }
    }
    fn bind_pats(&mut self, l: List<PatId>) -> Vec<PId> {
        self.bind_all(self.a.list(l).collect())
    }
    fn bind_all(&mut self, ps: Vec<PatId>) -> Vec<PId> {
        let mut vs = Vec::new();
        for p in &ps {
            self.pat_vars(*p, &mut vs);
        }
        if self.required {
            // `(type a)` binds a type only.
            let mut types = Vec::new();
            for p in &ps {
                let Pat::Paren(q) = self.a[*p] else { continue };
                let Pat::TyArg(t) = self.a[q] else { continue };
                let mut own = Vec::new();
                self.type_vars(t, &mut own);
                types.extend(own.into_iter().map(|s| (s, self.a.pat_span(q))));
            }
            self.check_distinct(&types);
        }
        if vs.len() > 1 {
            self.check_distinct(&vs);
        }
        for (s, sp) in vs {
            self.declare(s, sp);
        }
        ps.into_iter().map(|p| self.pat(p)).collect()
    }
    fn bind_pat(&mut self, p: PatId) -> PId {
        let mut vs = Vec::new();
        self.pat_vars(p, &mut vs);
        self.check_distinct(&vs);
        for (s, sp) in vs {
            self.declare(s, sp);
        }
        self.pat(p)
    }
    /// The variable a pattern binds, which has been declared before.
    fn binder(&self, s: Sym) -> VarId {
        if let Some(v) = self.local.get(&s) {
            return *v;
        }
        match self.scopes[self.m].tops.vals.get(&s) {
            Some(Val::Var(v)) => *v,
            _ => unreachable!("undeclared pattern variable"),
        }
    }
    fn pats(&mut self, l: List<PatId>) -> Vec<PId> {
        let v: Vec<PatId> = self.a.list(l).collect();
        v.into_iter().map(|p| self.pat(p)).collect()
    }
    fn con_pat(&mut self, c: DConId, args: Vec<PId>, span: Span) -> HPat {
        let want = self.h.con(c).args.len().max(self.h.con(c).strict.len());
        if want != args.len() {
            let m = format!(
                "constructor `{}' should have {want} arguments, but has been given {}",
                self.names.str(self.h.con(c).name),
                args.len()
            );
            self.err(span, m);
            return HPat::Wild;
        }
        let node = HPat::Con(c, self.mk(args));
        let Some(s) = self.syn_of_con(c) else { return node };
        let m = self.h.syns[s].matcher;
        self.uses.push(m);
        let e = self.evar(m, span);
        HPat::View(e, self.p(node, span))
    }
    pub fn tuple_con(&mut self, n: u32, span: Span) -> Option<DConId> {
        let s = self.names.intern(&format!("({})", ",".repeat(n.saturating_sub(1) as usize)));
        self.dcon(Name::unqual(s), span)
    }

    fn pat(&mut self, p: PatId) -> PId {
        let span = self.a.pat_span(p);
        let node = match self.a[p] {
            Pat::Wild => HPat::Wild,
            Pat::Var(s) if self.apart.contains(&s) => HPat::Wild,
            Pat::Var(s) => HPat::Var(self.binder(s)),
            Pat::Lit(l) => self.literal_pat(l, false, span),
            Pat::NegLit(l) => self.literal_pat(l, true, span),
            Pat::Con(n, _) if self.only_type(n) => {
                let t = self.pat_as_type(p);
                let p = self.p(HPat::Wild, span);
                self.h.pat_types.insert(p, t);
                return p;
            }
            Pat::Paren(q) if self.required && matches!(self.a[q], Pat::TyArg(_)) => {
                let Pat::TyArg(t) = self.a[q] else { unreachable!() };
                let (t, kind) = if let Type::Kinded(t, k) = self.a[t] { (t, Some(k)) } else { (t, None) };
                let t = self.ty(t);
                let p = self.p(HPat::Wild, span);
                self.h.pat_types.insert(p, t);
                let Some(k) = kind else { return p };
                HPat::Sig(p, self.ty(k))
            }
            Pat::Con(n, l) => {
                let (types, l): (Vec<PatId>, Vec<PatId>) = self.a.list(l).partition(|p| matches!(self.a[*p], Pat::TyArg(_)));
                let args: Vec<PId> = l.into_iter().map(|p| self.pat(p)).collect();
                if let Some(Val::Var(v)) = self.global(n, span, "data constructor").filter(|v| !self.is_syn(*v)) {
                    // A constant of a C header: `((== c) -> True)`.
                    if !args.is_empty() {
                        self.err(span, format!("the constant `{}' has no arguments", self.show_name(n)));
                    }
                    self.note(span, Ref::Val(Val::Var(v)));
                    let c = self.evar(v, span);
                    let e = self.call(self.h.known.eq, &[c], span);
                    let yes = self.p(HPat::Con(self.h.known.true_, List::empty()), span);
                    return self.p(HPat::View(e, yes), span);
                }
                match self.syn_or_con(n, span) {
                    Some(c) if !types.is_empty() => {
                        let types: Vec<TId> = types
                            .into_iter()
                            .map(|p| {
                                let Pat::TyArg(t) = self.a[p] else { unreachable!() };
                                self.ty(t)
                            })
                            .collect();
                        let node = self.con_pat(c, args, span);
                        // The constructor may be inside of a pattern synonym's view.
                        let inner = if let HPat::View(_, p) = node { Some(p) } else { None };
                        let p = self.p(node, span);
                        self.h.pat_tys.insert(inner.unwrap_or(p), types);
                        return p;
                    }
                    Some(c) => self.con_pat(c, args, span),
                    None => HPat::Wild,
                }
            }
            Pat::Ops(l) => {
                let v: Vec<PatId> = self.a.list(l).collect();
                let mut toks = Vec::new();
                for (i, p) in v.iter().enumerate() {
                    if i % 2 == 0 {
                        toks.push(OpTok::Operand(self.pat(*p).0));
                    } else {
                        let sp = self.a.pat_span(*p);
                        let Pat::Con(n, _) = self.a[*p] else { unreachable!() };
                        let c = self.syn_or_con(n, sp);
                        let fix = c.and_then(|c| self.h.con(c).fixity).unwrap_or(DEFAULT_FIXITY);
                        toks.push(OpTok::Op(c.map_or(NONE, |c| c.0), fix));
                    }
                }
                let r = self.resolve(toks, span, |r, op, a, b| {
                    let sp = r.h.pspans[a as usize].to(r.h.pspans[b as usize]);
                    let node = if op == NONE {
                        HPat::Wild
                    } else {
                        r.con_pat(DConId(op), vec![PId(a), PId(b)], sp)
                    };
                    r.p(node, sp).0
                });
                return PId(r);
            }
            Pat::Rec(n, fs, rest) => {
                let Some(c) = self.syn_or_con(n, span) else { return self.p(HPat::Wild, span) };
                let arity = self.h.con(c).args.len();
                let mut args: Vec<Option<PId>> = vec![None; arity];
                for f in self.a.list(fs) {
                    let fspan = self.a.field_span(f);
                    let f = self.a[f];
                    let Some(at) = self.field_index(c, f.name, fspan) else { continue };
                    let p = if f.val == NONE {
                        self.p(HPat::Var(self.binder(f.name.n)), fspan)
                    } else {
                        self.pat(PatId(f.val))
                    };
                    args[at] = Some(p);
                }
                if rest {
                    for (s, at) in self.wildcard_fields(n, fs) {
                        args[at] = Some(self.p(HPat::Var(self.binder(s)), span));
                    }
                }
                let args: Vec<PId> =
                    args.into_iter().map(|a| a.unwrap_or_else(|| self.p(HPat::Wild, span))).collect();
                self.con_pat(c, args, span)
            }
            Pat::Sum(p, i, n) => {
                let arg = self.pat(p);
                match self.known_con(&Self::sum_con(i, n)) {
                    Some(c) => self.con_pat(c, vec![arg], span),
                    None => {
                        self.err(span, format!("unboxed sums have at most {MAX_SUM} alternatives"));
                        HPat::Wild
                    }
                }
            }
            Pat::Unboxed(l) => {
                let c = self.known_con(&Self::unboxed(l.len));
                let args = self.pats(l);
                match c {
                    Some(c) => self.con_pat(c, args, span),
                    None => HPat::Wild,
                }
            }
            Pat::Tuple(l) => {
                let args = self.pats(l);
                match self.tuple_con(l.len, span) {
                    Some(c) => HPat::Con(c, self.mk(args)),
                    None => HPat::Wild,
                }
            }
            Pat::List(l) => {
                let args = self.pats(l);
                let mut p = self.p(HPat::Con(self.h.known.nil, List::empty()), span);
                for a in args.into_iter().rev() {
                    let l = self.mk([a, p]);
                    p = self.p(HPat::Con(self.h.known.cons, l), span);
                }
                if let Some([_, _, to_list]) = self.lists {
                    let f = self.evar(to_list, span);
                    return self.p(HPat::View(f, p), span);
                }
                return p;
            }
            Pat::As(s, p) if self.apart.contains(&s) => return self.pat(p),
            Pat::As(s, p) => {
                let v = self.binder(s);
                HPat::As(v, self.pat(p))
            }
            Pat::Lazy(p) => HPat::Lazy(self.pat(p)),
            Pat::Bang(p) => HPat::Bang(self.pat(p)),
            Pat::Sig(p, t) => {
                let p = self.pat(p);
                HPat::Sig(p, self.ty(t))
            }
            Pat::View(e, p) => {
                let e = self.expr(e);
                HPat::View(e, self.pat(p))
            }
            Pat::Paren(p) => return self.pat(p),
            Pat::Splice(e) => {
                self.unrun(e);
                // Unlike a wildcard, it may not match everything.
                let e = self.e(HExpr::Var(VarId::NONE), span);
                HPat::View(e, self.p(HPat::Wild, span))
            }
            Pat::TyArg(_) => {
                self.err(span, "a type argument needs a constructor");
                HPat::Wild
            }
        };
        self.p(node, span)
    }

    /// Whether matching can neither fail nor needs a fallback.
    fn irrefutable(&self, p: PId) -> bool {
        match self.h.pats[p.0 as usize] {
            HPat::Wild | HPat::Var(_) | HPat::Lazy(_) => true,
            HPat::As(_, p) | HPat::Bang(p) | HPat::Sig(p, _) => self.irrefutable(p),
            HPat::Con(c, l) => {
                let tc = self.h.con(c).tycon;
                self.h.tycon(tc).cons.len() == 1 && self.h.list(l).all(|p| self.irrefutable(p))
            }
            HPat::Lit(..) | HPat::View(..) => false,
        }
    }

    // ----- operators -----

    fn op_fixity(&self, op: EId) -> (Assoc, u32) {
        if let Some(t) = self.h.expr_types.get(&op) {
            let f = if let HTy::Con(c) = self.h.tys[t.0 as usize] { self.h.tycon(c).fixity } else { None };
            return f.unwrap_or(DEFAULT_FIXITY);
        }
        match self.h.exprs[op.0 as usize] {
            HExpr::Var(v) if v != VarId::NONE => self.h.var(v).fixity,
            HExpr::Con(c) => self.h.con(c).fixity,
            _ => None,
        }
        .unwrap_or(DEFAULT_FIXITY)
    }

    /// Resolution by fixity: the algorithm of section 10.6 of the report.
    pub fn resolve(
        &mut self,
        toks: Vec<OpTok>,
        span: Span,
        bin: fn(&mut Self, u32, u32, u32) -> u32,
    ) -> u32 {
        let mut pos = 0;
        match self.parse_neg(&toks, &mut pos, (Assoc::None, -1), bin) {
            Some(r) => r,
            None => {
                self.err(span, "cannot mix these operators without parentheses (conflicting fixities)");
                toks.iter()
                    .find_map(|t| match t {
                        OpTok::Operand(e) => Some(*e),
                        _ => None,
                    })
                    .unwrap()
            }
        }
    }
    fn parse_neg(
        &mut self,
        toks: &[OpTok],
        pos: &mut usize,
        op1: (Assoc, i32),
        bin: fn(&mut Self, u32, u32, u32) -> u32,
    ) -> Option<u32> {
        let mut left = match toks[*pos] {
            OpTok::Neg(span) => {
                if op1.1 >= 6 {
                    return None;
                }
                *pos += 1;
                let r = self.parse_neg(toks, pos, (Assoc::Left, 6), bin)?;
                let sp = span.to(self.h.espans[r as usize]);
                self.negated(EId(r), sp).0
            }
            OpTok::Operand(e) => {
                *pos += 1;
                e
            }
            OpTok::Op(..) => unreachable!(),
        };
        while let Some(OpTok::Op(op, (assoc, prec))) = toks.get(*pos).copied() {
            let prec = prec as i32;
            if op1.1 == prec && (op1.0 != assoc || op1.0 == Assoc::None) {
                return None;
            }
            if op1.1 > prec || op1.1 == prec && op1.0 == Assoc::Left {
                break;
            }
            *pos += 1;
            let right = self.parse_neg(toks, pos, (assoc, prec), bin)?;
            left = bin(self, op, left, right);
        }
        Some(left)
    }

    /// `- 5` becomes a negative literal through `negate`, which the type
    /// checker folds when the type is known.
    fn negated(&mut self, e: EId, span: Span) -> EId {
        if let Some(e) = self.q_negated(e, span) {
            return e;
        }
        self.meant(self.h.known.negate, &[e], span)
    }

    fn binary(&mut self, op: EId, a: EId, b: EId) -> EId {
        let span = self.h.espans[a.0 as usize].to(self.h.espans[b.0 as usize]);
        // `f $ x` is `f x`, also for polymorphic arguments as in `runST $ do`.
        if matches!(self.h.exprs[op.0 as usize], HExpr::Var(v) if v == self.h.known.apply) {
            // `f x $ y` is `f x y`: the type of the result says something about that of `x`.
            if let HExpr::App(f, l) = self.h.exprs[a.0 as usize] {
                let mut l: Vec<EId> = self.h.list(l).collect();
                l.push(b);
                return self.app(f, &l, span);
            }
            return self.app(a, &[b], span);
        }
        self.app(op, &[a, b], span)
    }

    // ----- expressions -----

    fn exprs(&mut self, l: List<ExprId>) -> Vec<EId> {
        let v: Vec<ExprId> = self.a.list(l).collect();
        v.into_iter().map(|e| self.expr(e)).collect()
    }

    pub fn var(&mut self, n: Name, span: Span) -> HExpr {
        if n.q == Sym(0) {
            if let Some(v) = self.local.get(&n.n) {
                let v = *v;
                self.uses.push(v);
                self.note(span, Ref::Val(Val::Var(v)));
                self.check_level(v, span);
                return HExpr::Var(v);
            }
        }
        match self.global(n, span, "variable") {
            Some(Val::Var(v)) => {
                if self.hidden.contains(&v) {
                    let s = self.show_name(n);
                    self.err(span, format!("cannot use record selector `{s}' as a function: its type has a hidden type variable; use a pattern"));
                }
                self.uses.push(v);
                self.note(span, Ref::Val(Val::Var(v)));
                HExpr::Var(v)
            }
            Some(Val::Con(c)) => HExpr::Con(c),
            None => HExpr::Var(VarId::NONE),
        }
    }

    /// Whether only a type has this name, and may be an argument.
    fn only_type(&self, n: Name) -> bool {
        self.required
            && !(n.q == Sym(0) && self.local.contains_key(&n.n))
            && self.find_val(n).is_empty()
            && self.builtin_con(n.n).is_none()
            && !self.find_ty(n).is_empty()
    }
    fn type_as_expr(&mut self, t: TId, span: Span) -> EId {
        let e = self.e(HExpr::Var(VarId::NONE), span);
        self.h.expr_types.insert(e, t);
        e
    }
    /// What constructors and literals of a module are as types.
    fn term_types(&mut self, exprs: u32, pats: u32) {
        let exprs = self.h.exprs[exprs as usize..].iter().filter_map(|e| match e {
            HExpr::Con(c) => Some(Ok(*c)),
            HExpr::Lit(l) => Some(Err(*l)),
            _ => None,
        });
        let pats = self.h.pats[pats as usize..].iter().filter_map(|p| match p {
            HPat::Con(c, _) => Some(Ok(*c)),
            HPat::Lit(l, false) => Some(Err(*l)),
            _ => None,
        });
        for x in exprs.chain(pats).collect::<Vec<_>>() {
            match x {
                Ok(c) if self.syn_of_con(c).is_none() => {
                    let t = self.promote(c, Span::default());
                    self.h.con_types.insert(c, t);
                }
                Ok(_) => {}
                Err(l) => {
                    let lit = self.h.lits[l as usize].clone();
                    let t = self.type_lit(&lit);
                    let t = self.t(HTy::Con(t), Span::default());
                    self.h.lit_types.insert(l, t);
                }
            }
        }
    }
    /// A pattern that is a type, with a type constructor in front.
    fn pat_as_type(&mut self, p: PatId) -> TId {
        let span = self.a.pat_span(p);
        let node = match self.a[p] {
            Pat::Var(s) => HTy::Var(s),
            Pat::Paren(p) | Pat::Sig(p, _) => return self.pat_as_type(p),
            Pat::TyArg(t) => return self.ty(t),
            Pat::Con(n, l) => {
                let f = self.only_type(n);
                let c = if f { self.tyname(n, span) } else { None };
                let f = match c {
                    Some(Ty::Con(c)) => HTy::Con(c),
                    Some(Ty::Class(c)) => HTy::Class(c),
                    None => self.promoted_name(n, span),
                };
                let l: Vec<PatId> = self.a.list(l).collect();
                if l.is_empty() {
                    f
                } else {
                    let f = self.t(f, span);
                    let l: Vec<TId> = l.into_iter().map(|p| self.pat_as_type(p)).collect();
                    HTy::App(f, self.mk(l))
                }
            }
            Pat::Wild => HTy::Hole,
            _ => {
                self.err(span, "this pattern cannot be part of a type");
                HTy::Hole
            }
        };
        self.t(node, span)
    }

    pub fn expr(&mut self, e: ExprId) -> EId {
        let span = self.a.expr_span(e);
        self.look(span);
        let node = match self.a[e] {
            Expr::Bad => HExpr::Var(VarId::NONE),
            Expr::Var(n) | Expr::Con(n) if self.only_type(n) => {
                let t = match self.tyname(n, span) {
                    Some(Ty::Con(c)) => HTy::Con(c),
                    Some(Ty::Class(c)) => HTy::Class(c),
                    None => HTy::Hole,
                };
                let t = self.t(t, span);
                return self.type_as_expr(t, span);
            }
            Expr::Paren(x) if self.required && matches!(self.a[x], Expr::TyArg(_)) => {
                let Expr::TyArg(t) = self.a[x] else { unreachable!() };
                let t = self.ty(t);
                return self.type_as_expr(t, span);
            }
            Expr::Paren(x) if self.required && matches!(self.a[x], Expr::View(..)) && self.a.view_types.iter().any(|v| v.0 == e.0) => {
                let t = self.a.view_types.iter().find(|v| v.0 == e.0).unwrap().1;
                let t = self.ty(TypeId(t));
                return self.type_as_expr(t, span);
            }
            Expr::Wild if self.required => {
                let t = self.t(HTy::Hole, span);
                return self.type_as_expr(t, span);
            }
            Expr::Con(n) => match self.global(n, span, "data constructor") {
                Some(Val::Con(_)) => self.dcon(n, span).map_or(HExpr::Var(VarId::NONE), HExpr::Con),
                // A pattern synonym or a constant of a C header.
                Some(Val::Var(v)) => {
                    if let Some(s) = self.h.syn_of.get(&v) {
                        if !self.h.syns[*s as usize].both {
                            self.one_way(v, span);
                        }
                        self.uses.push(v);
                    }
                    self.note(span, Ref::Val(Val::Var(v)));
                    HExpr::Var(v)
                }
                None => HExpr::Var(VarId::NONE),
            },
            // A type variable, if the type checker knows it.
            Expr::Var(n) if self.required && n.q == Sym(0) && !self.local.contains_key(&n.n) && self.find_val(n).is_empty() && !self.excused(n) => {
                let t = self.t(HTy::Var(n.n), span);
                return self.type_as_expr(t, span);
            }
            Expr::Var(n) => self.var(n, span),
            Expr::Lit(l) => return self.lit_expr(l, span),
            Expr::Paren(e) => return self.expr(e),
            Expr::App(f, args) => {
                let mut f = self.expr(f);
                let mut run = Vec::new();
                let v: Vec<ExprId> = self.a.list(args).collect();
                for a in v {
                    if let Expr::TyArg(t) = self.a[a] {
                        if !run.is_empty() {
                            f = self.app(f, &std::mem::take(&mut run), span);
                        }
                        let t = self.ty(t);
                        f = self.e(HExpr::TyApp(f, t), span);
                    } else {
                        run.push(self.expr(a));
                    }
                }
                if run.is_empty() {
                    return f;
                }
                HExpr::App(f, self.mk(run))
            }
            Expr::Ops(l) => {
                let v: Vec<ExprId> = self.a.list(l).collect();
                let mut toks = Vec::with_capacity(v.len());
                let mut operand = true;
                for x in v {
                    if let Expr::NegMark = self.a[x] {
                        toks.push(OpTok::Neg(self.a.expr_span(x)));
                        continue;
                    }
                    let e = self.expr(x);
                    toks.push(if operand {
                        OpTok::Operand(e.0)
                    } else {
                        OpTok::Op(e.0, self.op_fixity(e))
                    });
                    operand = !operand;
                }
                return EId(self.resolve(toks, span, |r, op, a, b| r.binary(EId(op), EId(a), EId(b)).0));
            }
            Expr::Lam(ps, b) => {
                let mark = self.undo.len();
                let ps = self.bind_pats(ps);
                let b = self.expr(b);
                self.restore(mark);
                HExpr::Lam(self.mk(ps), b)
            }
            Expr::Let(ds, b) => {
                let mark = self.undo.len();
                let g = self.local_binds(ds);
                let b = self.expr(b);
                self.restore(mark);
                if g.is_empty() {
                    return b;
                }
                HExpr::Let(g, b)
            }
            Expr::If(c, t, f) => {
                let c = self.expr(c);
                let t = self.expr(t);
                let f = self.expr(f);
                let own = Name::unqual(self.names.intern("ifThenElse"));
                if self.rebind && (self.local.contains_key(&own.n) || !self.find_val(own).is_empty()) {
                    let g = self.var(own, span);
                    let g = self.e(g, span);
                    return self.app(g, &[c, t, f], span);
                }
                HExpr::If(c, t, f)
            }
            Expr::MultiIf(r) => HExpr::Guarded(self.rhs(r)),
            Expr::Case(s, alts) => {
                let s = self.expr(s);
                HExpr::Case(s, self.alts(alts))
            }
            Expr::LamCase(alts) => {
                let v = self.fresh(self.s_v, span);
                let s = self.evar(v, span);
                let alts = self.alts(alts);
                let c = self.e(HExpr::Case(s, alts), span);
                let p = self.p(HPat::Var(v), span);
                HExpr::Lam(self.mk([p]), c)
            }
            Expr::Do(ss) => {
                let v: Vec<StmtId> = self.a.list(ss).collect();
                let mark = self.undo.len();
                let from = self.a.do_from.iter().find(|d| d.0 == e).map_or(Sym(0), |d| d.1);
                let around = std::mem::replace(&mut self.do_from, from);
                let e = self.do_stmts(&v, span);
                self.do_from = around;
                self.restore(mark);
                return e;
            }
            Expr::Sum(x, i, n) => {
                let arg = self.expr(x);
                match self.known_con(&Self::sum_con(i, n)) {
                    Some(c) => return self.con_app(c, &[arg], span),
                    None => {
                        self.err(span, format!("unboxed sums have at most {MAX_SUM} alternatives"));
                        HExpr::Var(VarId::NONE)
                    }
                }
            }
            Expr::Unboxed(l) => {
                let c = self.known_con(&Self::unboxed(l.len));
                let args = self.exprs(l);
                match c {
                    Some(c) if args.is_empty() => HExpr::Con(c),
                    Some(c) => return self.con_app(c, &args, span),
                    None => HExpr::Var(VarId::NONE),
                }
            }
            Expr::LamCases(ds) => {
                let clauses: Vec<DeclId> = self.a.list(ds).collect();
                let f = self.fresh(self.s_go, span);
                let b = self.fun_bind(f, self.s_go, &clauses);
                let g = self.single_group(b, false);
                let body = self.evar(f, span);
                HExpr::Let(self.mk([g]), body)
            }
            Expr::Tuple(l) => {
                let args = self.exprs(l);
                match self.tuple_con(l.len, span) {
                    Some(c) => return self.con_app(c, &args, span),
                    None => HExpr::Var(VarId::NONE),
                }
            }
            Expr::TupleSection(l) => {
                let Some(c) = self.tuple_con(l.len, span) else {
                    return self.e(HExpr::Var(VarId::NONE), span);
                };
                let mut ps = Vec::new();
                let mut args = Vec::new();
                let v: Vec<ExprId> = self.a.list(l).collect();
                for x in v {
                    if let Expr::Wild = self.a[x] {
                        let v = self.fresh(self.s_v, span);
                        ps.push(self.p(HPat::Var(v), span));
                        args.push(self.evar(v, span));
                    } else {
                        args.push(self.expr(x));
                    }
                }
                let b = self.con_app(c, &args, span);
                HExpr::Lam(self.mk(ps), b)
            }
            Expr::List(l) => {
                let args = self.exprs(l);
                let mut e = self.e(HExpr::Con(self.h.known.nil), span);
                for a in args.into_iter().rev() {
                    let sp = self.h.espans[a.0 as usize];
                    e = self.con_app(self.h.known.cons, &[a, e], sp);
                }
                if let Some([from_list_n, ..]) = self.lists {
                    self.h.lits.push(Lit::Int(l.len as u64));
                    let n = self.e(HExpr::Lit(self.h.lits.len() as u32 - 1), span);
                    return self.meant(from_list_n, &[n, e], span);
                }
                return e;
            }
            Expr::Seq(a, b, c) => {
                let k = &self.h.known;
                let f = match (b.0 == NONE, c.0 == NONE) {
                    (true, true) => k.enum_from,
                    (false, true) => k.enum_from_then,
                    (true, false) => k.enum_from_to,
                    (false, false) => k.enum_from_then_to,
                };
                let args: Vec<EId> =
                    [a, b, c].into_iter().filter(|e| e.0 != NONE).map(|e| self.expr(e)).collect();
                let e = self.meant(f, &args, span);
                return match self.lists {
                    Some([_, from_list, _]) => self.meant(from_list, &[e], span),
                    None => e,
                };
            }
            Expr::ListComp(e, ss) => {
                let v: Vec<StmtId> = self.a.list(ss).collect();
                let mark = self.undo.len();
                let e = self.comprehension(e, &v, Tail::Nil, span);
                self.restore(mark);
                return e;
            }
            Expr::SectionL(a, op) => {
                let a = self.expr(a);
                let op = self.expr(op);
                let postfix = self.mods[self.m].ast.exts.iter().any(|e| self.names.str(*e) == "PostfixOperators");
                if postfix || matches!(self.h.exprs[op.0 as usize], HExpr::Con(_)) {
                    return self.app(op, &[a], span);
                }
                // `\x -> a op x`, a function even when `a op` fails.
                let (v, w) = (self.fresh(self.s_v, span), self.fresh(self.s_v, span));
                let (x, y) = (self.evar(v, span), self.evar(w, span));
                let (p, q) = (self.p(HPat::Var(v), span), self.p(HPat::Var(w), span));
                let body = self.app(op, &[y, x], span);
                let ps = self.mk([q, p]);
                let f = self.e(HExpr::Lam(ps, body), span);
                return self.app(f, &[a], span);
            }
            Expr::SectionR(op, b) => {
                let op = self.expr(op);
                let b = self.expr(b);
                let v = self.fresh(self.s_v, span);
                let x = self.evar(v, span);
                let p = self.p(HPat::Var(v), span);
                if matches!(self.h.exprs[b.0 as usize], HExpr::Var(_) | HExpr::Lit(_) | HExpr::Con(_)) {
                    let body = self.app(op, &[x, b], span);
                    HExpr::Lam(self.mk([p]), body)
                } else {
                    // The operand is evaluated once for all uses of the section.
                    let w = self.fresh(self.s_v, span);
                    let y = self.evar(w, span);
                    let q = self.p(HPat::Var(w), span);
                    let body = self.app(op, &[x, y], span);
                    let ps = self.mk([q, p]);
                    let f = self.e(HExpr::Lam(ps, body), span);
                    return self.app(f, &[b], span);
                }
            }
            Expr::RecCon(n, fs) => return self.record_con(n, fs, span),
            Expr::RecUpd(e, fs) => return self.record_update(e, fs, span),
            Expr::Sig(e, t) => {
                let e = self.expr(e);
                HExpr::Sig(e, self.ty(t))
            }
            Expr::Quote(q, l) => return self.quote(q, l, span),
            Expr::NameOf(n, t) => return self.name_of(n, t, span),
            Expr::Splice(e, t) => return self.splice(e, t, span),
            Expr::Quasi(..) => {
                self.unrun(e);
                HExpr::Var(VarId::NONE)
            }
            Expr::Wild => {
                self.err(span, "found hole: `_'");
                HExpr::Var(VarId::NONE)
            }
            Expr::NegMark | Expr::TyArg(_) | Expr::As(..) | Expr::Lazy(_) | Expr::Bang(_)
            | Expr::View(..) => {
                self.err(span, "pattern syntax in an expression");
                HExpr::Var(VarId::NONE)
            }
        };
        self.e(node, span)
    }

    fn alts(&mut self, l: List<AltId>) -> List<MatchId> {
        let v: Vec<AltId> = self.a.list(l).collect();
        let mut out = Vec::new();
        for a in v {
            let span = self.a.alt_span(a);
            let a = self.a[a];
            let mark = self.undo.len();
            let p = self.bind_pat(a.pat);
            let r = self.rhs(a.rhs);
            self.restore(mark);
            out.push(self.mtch(&[p], r, span));
        }
        self.mk(out)
    }

    fn do_stmts(&mut self, ss: &[StmtId], span: Span) -> EId {
        let Some((first, rest)) = ss.split_first() else {
            self.err(span, "empty `do' block");
            return self.e(HExpr::Var(VarId::NONE), span);
        };
        let sp = self.a.stmt_span(*first);
        if rest.is_empty() {
            return match self.a[*first] {
                Stmt::Expr(e) => self.expr(e),
                _ => {
                    self.err(sp, "the last statement in a `do' block must be an expression");
                    self.e(HExpr::Var(VarId::NONE), sp)
                }
            };
        }
        match self.a[*first] {
            Stmt::Expr(e) => {
                let e = self.expr(e);
                let r = self.do_stmts(rest, span);
                self.step(self.h.known.then, &[e, r], sp)
            }
            Stmt::Let(ds) => {
                let g = self.local_binds(ds);
                let r = self.do_stmts(rest, span);
                if g.is_empty() { r } else { self.e(HExpr::Let(g, r), sp) }
            }
            Stmt::Bind(p, e) => {
                let e = self.expr(e);
                let pspan = self.a.pat_span(p);
                let p = self.bind_pat(p);
                let r = self.do_stmts(rest, span);
                let ok = self.irrefutable(p);
                let f = if ok {
                    let ps = self.mk([p]);
                    self.e(HExpr::Lam(ps, r), sp)
                } else {
                    let v = self.fresh(self.s_v, sp);
                    let x = self.evar(v, sp);
                    let loc = self.location(pspan);
                    let what = if self.at_prompt(rest) { "interactive SHSCi command" } else { "do expression" };
                    let s = self.string(&format!("Pattern match failure in {what} at {loc}"), sp);
                    let fail = self.step(self.h.known.fail, &[s], sp);
                    let w = self.p(HPat::Wild, sp);
                    let arms = [self.arm(&[p], r, sp), self.arm(&[w], fail, sp)];
                    let arms = self.mk(arms);
                    let c = self.e(HExpr::Case(x, arms), sp);
                    let q = self.p(HPat::Var(v), sp);
                    let ps = self.mk([q]);
                    self.e(HExpr::Lam(ps, c), sp)
                };
                self.step(self.h.known.bind, &[e, f], sp)
            }
        }
    }

    /// Whether these statements are what the prompt adds after its input.
    fn at_prompt(&self, rest: &[StmtId]) -> bool {
        let [s] = rest else { return false };
        let Stmt::Expr(e) = self.a[*s] else { return false };
        let Expr::App(f, _) = self.a[e] else { return false };
        matches!(self.a[f], Expr::Var(n) if self.names.str(n.q) == PROMPT_QUAL)
    }
    /// `file:line:col-col` as GHC prints it.
    fn location(&self, span: Span) -> String {
        location(&self.mods[self.m].file, &self.mods[self.m].src, span)
    }

    /// Comprehensions become local recursive functions, one for each
    /// generator, so no intermediate lists are built.
    fn comprehension(&mut self, e: ExprId, ss: &[StmtId], tail: Tail, span: Span) -> EId {
        let Some((first, rest)) = ss.split_first() else {
            let e = self.expr(e);
            let t = self.tail(tail, span);
            return self.con_app(self.h.known.cons, &[e, t], span);
        };
        let sp = self.a.stmt_span(*first);
        match self.a[*first] {
            Stmt::Expr(g) => {
                let g = self.expr(g);
                let a = self.comprehension(e, rest, tail, span);
                let b = self.tail(tail, span);
                self.e(HExpr::If(g, a, b), sp)
            }
            Stmt::Let(ds) => {
                let g = self.local_binds(ds);
                let b = self.comprehension(e, rest, tail, span);
                if g.is_empty() { b } else { self.e(HExpr::Let(g, b), sp) }
            }
            Stmt::Bind(p, l) => {
                let l = self.expr(l);
                let go = self.fresh(self.s_go, sp);
                let us = self.fresh(self.s_v, sp);
                let cons = self.h.known.cons;
                let nil = self.p(HPat::Con(self.h.known.nil, List::empty()), sp);
                let end = self.tail(tail, span);
                let mut arms = vec![self.arm(&[nil], end, sp)];
                let mark = self.undo.len();
                let p = self.bind_pat(p);
                let body = self.comprehension(e, rest, Tail::Go(go, us), span);
                self.restore(mark);
                let usp = self.p(HPat::Var(us), sp);
                let l1 = self.mk([p, usp]);
                let p1 = self.p(HPat::Con(cons, l1), sp);
                arms.push(self.arm(&[p1], body, sp));
                if !self.irrefutable(p) {
                    let us = self.fresh(self.s_v, sp);
                    let w = self.p(HPat::Wild, sp);
                    let usp = self.p(HPat::Var(us), sp);
                    let l2 = self.mk([w, usp]);
                    let p2 = self.p(HPat::Con(cons, l2), sp);
                    let skip = self.tail(Tail::Go(go, us), sp);
                    arms.push(self.arm(&[p2], skip, sp));
                }
                let arms = self.mk(arms);
                let b = self.new_bind(BindKind::Fun(go, arms));
                // Nobody wrote it, so it is no `let` whose type is generalised.
                self.h.mono.insert(b);
                let g = self.single_group(b, true);
                let call = self.call(go, &[l], sp);
                let gs = self.mk([g]);
                self.e(HExpr::Let(gs, call), sp)
            }
        }
    }
    fn tail(&mut self, t: Tail, span: Span) -> EId {
        match t {
            Tail::Nil => self.e(HExpr::Con(self.h.known.nil), span),
            Tail::Go(f, x) => {
                let x = self.evar(x, span);
                self.call(f, &[x], span)
            }
        }
    }

    // ----- records -----

    fn is_field(&self, v: Val) -> bool {
        let of_syn = |v: &VarId| self.h.syn_of.contains_key(v) && self.names.str(self.h.var(*v).name).starts_with(|c: char| c == '_' || c.is_lowercase());
        matches!(v, Val::Var(v) if matches!(self.h.var(v).kind, VarKind::Selector(_)) || of_syn(&v))
    }
    /// A field that is no function: its module has NoFieldSelectors.
    fn apart(&self, v: Val) -> bool {
        let Val::Var(w) = v else { return false };
        self.is_field(v) && self.mods[self.h.var(w).module.0 as usize].ast.exts.iter().any(|e| self.names.str(*e) == "NoFieldSelectors")
    }
    /// The fields of a name, when there are several.
    fn fields_of(&self, n: Name) -> Vec<VarId> {
        let l = self.find_val(n);
        let l: Vec<VarId> = l.into_iter().filter(|v| self.is_field(*v)).filter_map(|v| if let Val::Var(v) = v { Some(v) } else { None }).collect();
        if l.len() > 1 { l } else { vec![] }
    }
    fn field_var(&mut self, n: Name, span: Span) -> Option<VarId> {
        let l = self.find_val(n);
        let mut fields = l.iter().filter_map(|v| if let Val::Var(w) = v { self.is_field(*v).then_some(*w) } else { None });
        if let (Some(v), None) = (fields.next(), fields.next()) {
            self.note(span, Ref::Val(Val::Var(v)));
            return Some(v);
        }
        match self.global(n, span, "record field")? {
            Val::Var(v) if matches!(self.h.var(v).kind, VarKind::Selector(_)) || self.is_syn(Val::Var(v)) => {
                self.note(span, Ref::Val(Val::Var(v)));
                Some(v)
            }
            _ => {
                self.err(span, format!("`{}' is not a record field", self.show_name(n)));
                None
            }
        }
    }
    fn field_index(&mut self, c: DConId, n: Name, span: Span) -> Option<usize> {
        let among = self.fields_of(n).into_iter().find_map(|v| Some((v, self.h.con(c).fields.iter().position(|f| *f == v)?)));
        if let Some((v, at)) = among {
            self.note(span, Ref::Val(Val::Var(v)));
            return Some(at);
        }
        // The constructor says which field is meant, also if that is only in scope
        // with a qualifier.
        if n.q == self.empty {
            if let Some(at) = self.h.con(c).fields.iter().position(|f| self.h.var(*f).name == n.n) {
                let v = self.h.con(c).fields[at];
                self.note(span, Ref::Val(Val::Var(v)));
                return Some(at);
            }
        }
        let v = self.field_var(n, span)?;
        let at = self.h.con(c).fields.iter().position(|f| *f == v);
        if at.is_none() {
            let m = format!(
                "constructor `{}' does not have field `{}'",
                self.names.str(self.h.con(c).name),
                self.show_name(n)
            );
            self.err(span, m);
        }
        at
    }

    fn record_con(&mut self, n: Name, fs: List<FieldId>, span: Span) -> EId {
        let Some(c) = self.syn_or_con(n, span) else { return self.e(HExpr::Var(VarId::NONE), span) };
        let arity = self.h.con(c).strict.len();
        let mut args: Vec<Option<EId>> = vec![None; arity];
        let v: Vec<FieldId> = self.a.list(fs).collect();
        for f in v {
            let fspan = self.a.field_span(f);
            let f = self.a[f];
            if f.name.n == self.empty {
                for (s, at) in self.wildcard_fields(n, fs) {
                    // Only fields with a local or otherwise shadowing variable.
                    if let Some(v) = self.local.get(&s).copied() {
                        args[at] = Some(self.evar(v, fspan));
                    }
                }
                continue;
            }
            let Some(at) = self.field_index(c, f.name, fspan) else { continue };
            let e = if f.val == NONE {
                let node = self.var(Name::unqual(f.name.n), fspan);
                self.e(node, fspan)
            } else {
                self.expr(ExprId(f.val))
            };
            if args[at].replace(e).is_some() {
                self.err(fspan, "duplicate field in record construction");
            }
        }
        let mut out = Vec::new();
        for (i, a) in args.into_iter().enumerate() {
            out.push(match a {
                Some(a) => a,
                None => {
                    if self.h.con(c).strict[i] {
                        self.err(span, "missing strict field in record construction");
                    }
                    let fname = self.h.con(c).fields.get(i).map_or("", |f| self.names.str(self.h.var(*f).name));
                    let loc = self.location(span);
                    let s = self.string(&format!("{loc}: Missing field in record construction {fname}"), span);
                    self.call(self.h.known.con_error, &[s], span)
                }
            });
        }
        self.build(c, &out, span)
    }

    /// `e { f = x }` becomes a case over the constructors that have every
    /// updated field.
    fn record_update(&mut self, e: ExprId, fs: List<FieldId>, span: Span) -> EId {
        let e = self.expr(e);
        let v: Vec<FieldId> = self.a.list(fs).collect();
        let mut ups: Vec<(VarId, EId)> = Vec::new();
        // With fields of the same name, all of them together say which type is meant.
        let names: Vec<Vec<VarId>> = v.iter().map(|f| self.fields_of(self.a[*f].name)).collect();
        let several = names.iter().find(|l| !l.is_empty()).and_then(|l| {
            let of = |v: &VarId| match self.h.var(*v).kind {
                VarKind::Selector(tc) => Some(self.h.tycon(tc).cons.clone()),
                _ => self.h.syn_of.get(v).map(|s| vec![self.h.syns[*s as usize].con]),
            };
            let has = |c: &DConId| v.iter().all(|f| self.h.con(*c).fields.iter().any(|g| self.h.var(*g).name == self.a[*f].name.n));
            let mut fit = l.iter().filter_map(of).filter(|cons| cons.iter().any(has));
            fit.next().filter(|_| fit.next().is_none())
        });
        for f in v {
            let fspan = self.a.field_span(f);
            let f = self.a[f];
            let s = match &several {
                Some(cons) => {
                    let s = self.fields_of(f.name).into_iter().find(|v| cons.iter().any(|c| self.h.con(*c).fields.contains(v)));
                    if let Some(v) = s {
                        self.note(fspan, Ref::Val(Val::Var(v)));
                    }
                    s
                }
                None => None,
            };
            let Some(s) = s.or_else(|| self.field_var(f.name, fspan)) else { continue };
            let x = if f.val == NONE {
                let node = self.var(Name::unqual(f.name.n), fspan);
                self.e(node, fspan)
            } else {
                self.expr(ExprId(f.val))
            };
            ups.push((s, x));
        }
        let Some((first, _)) = ups.first() else {
            self.err(span, "empty record update");
            return e;
        };
        let all = match self.h.var(*first).kind {
            VarKind::Selector(tc) => self.h.tycon(tc).cons.clone(),
            _ => vec![self.h.syns[self.h.syn_of[first] as usize].con],
        };
        let cons: Vec<DConId> = all
            .iter()
            .copied()
            .filter(|c| ups.iter().all(|(f, _)| self.h.con(*c).fields.contains(f)))
            .collect();
        if cons.is_empty() {
            self.err(span, "no constructor has all these fields");
            return e;
        }
        // Several constructors would copy the new values, so name them first.
        let mut outer = None;
        if cons.len() > 1 {
            let vars: Vec<VarId> = ups.iter().map(|_| self.fresh(self.s_v, span)).collect();
            let args: Vec<EId> = ups.iter().map(|(_, x)| *x).collect();
            outer = Some((vars.clone(), args));
        }
        let mut arms = Vec::new();
        for c in &cons {
            let fields = self.h.con(*c).fields.clone();
            let mut ps = Vec::new();
            let mut args = Vec::new();
            for f in fields {
                if let Some(i) = ups.iter().position(|(g, _)| *g == f) {
                    ps.push(self.p(HPat::Wild, span));
                    args.push(match &outer {
                        Some((vs, _)) => self.evar(vs[i], span),
                        None => ups[i].1,
                    });
                } else {
                    let v = self.fresh(self.s_v, span);
                    ps.push(self.p(HPat::Var(v), span));
                    args.push(self.evar(v, span));
                }
            }
            let p = self.con_pat(*c, ps, span);
            let p = self.p(p, span);
            let b = self.build(*c, &args, span);
            arms.push(self.arm(&[p], b, span));
        }
        let arms = self.mk(arms);
        let case = self.e(HExpr::Case(e, arms), span);
        match outer {
            None => case,
            Some((vs, args)) => {
                let ps: Vec<PId> = vs.iter().map(|v| self.p(HPat::Var(*v), span)).collect();
                let ps = self.mk(ps);
                let f = self.e(HExpr::Lam(ps, case), span);
                self.app(f, &args, span)
            }
        }
    }
}

/// `file:line:col-col`, or `file:(l,c)-(l,c)` over several lines, like GHC.
pub fn location(file: &str, src: &str, span: Span) -> String {
    let (l1, c1) = syntax::span::line_col(src, span.lo);
    let (l2, c2) = syntax::span::line_col(src, span.hi);
    let c2 = c2.saturating_sub(1);
    if l1 != l2 {
        format!("{file}:({l1},{c1})-({l2},{c2})")
    } else if c1 >= c2 {
        format!("{file}:{l1}:{c1}")
    } else {
        format!("{file}:{l1}:{c1}-{c2}")
    }
}

/// Tarjan's algorithm over the nodes in `only`; components come out with
/// dependencies first, and each lists its nodes in source order.
pub fn scc(edges: &[Vec<usize>], only: &[usize]) -> Vec<Vec<usize>> {
    const NEW: u32 = u32::MAX;
    let mut index = vec![NEW; edges.len()];
    let mut low = vec![0u32; edges.len()];
    let mut on = vec![false; edges.len()];
    let mut inside = vec![false; edges.len()];
    for i in only {
        inside[*i] = true;
    }
    let mut stack = Vec::new();
    let mut out = Vec::new();
    let mut next = 0;
    let mut work: Vec<(usize, usize)> = Vec::new();
    for root in only {
        if index[*root] != NEW {
            continue;
        }
        work.push((*root, 0));
        while let Some((v, i)) = work.pop() {
            if i == 0 {
                index[v] = next;
                low[v] = next;
                next += 1;
                stack.push(v);
                on[v] = true;
            }
            if let Some(w) = edges[v].get(i).copied() {
                work.push((v, i + 1));
                if inside[w] && index[w] == NEW {
                    work.push((w, 0));
                } else if inside[w] && on[w] {
                    low[v] = low[v].min(index[w]);
                }
                continue;
            }
            if low[v] == index[v] {
                let mut comp = Vec::new();
                loop {
                    let w = stack.pop().unwrap();
                    on[w] = false;
                    comp.push(w);
                    if w == v {
                        break;
                    }
                }
                comp.sort_unstable();
                out.push(comp);
            }
            if let Some((p, _)) = work.last() {
                low[*p] = low[*p].min(low[v]);
            }
        }
    }
    out
}

#[test]
fn scc_orders_dependencies_first() {
    let e = vec![vec![1], vec![2, 3], vec![1], vec![], vec![0, 4]];
    assert_eq!(scc(&e, &[0, 1, 2, 3, 4]), vec![vec![3], vec![1, 2], vec![0], vec![4]]);
    assert_eq!(scc(&e, &[1, 3]), vec![vec![3], vec![1]]);
}

/// What a foreign import refers to: `wrapper`, `*` for "dynamic", `&name` for
/// an address, or the name of a function. The header is of no use without a
/// C compiler, and the standard makes it optional.
/// `capi:HEADER:NAME` or `capi:HEADER:=NAME` for what only C can call or read: macros,
/// constants and functions whose types only the header knows.
fn capi_entity(s: &str, name: &str) -> String {
    let words: Vec<&str> = s.split_whitespace().filter(|w| *w != "static").collect();
    let header = words.iter().find(|w| w.ends_with(".h")).copied().unwrap_or("");
    let rest: Vec<&str> = words.iter().copied().filter(|w| !w.ends_with(".h")).collect();
    match rest[..] {
        [] if !header.is_empty() => format!("capi:{header}:{name}"),
        ["value", n] => format!("capi:{header}:={n}"),
        [n] if !header.is_empty() && !n.starts_with('&') && !matches!(n, "dynamic" | "wrapper") => format!("capi:{header}:{n}"),
        _ => c_entity(s, name),
    }
}

fn c_entity(s: &str, name: &str) -> String {
    let mut words: Vec<&str> = s.split_whitespace().collect();
    if words.first() == Some(&"static") {
        words.remove(0);
    }
    // A file may stand before the name, and need not be a header.
    words.retain(|w| !w.contains('.'));
    match words[..] {
        [] => name.to_string(),
        ["dynamic"] => "*".into(),
        ["&"] => format!("&{name}"),
        ["&", n] => format!("&{n}"),
        [n, ..] => n.to_string(),
    }
}

syntax::save_plain!(Val, Ty);
syntax::save_enum! { Filter { 0 All, 1 Only(a), 2 Hiding(a, b) } }
syntax::save_struct! {
    Names { vals, types, more }
    Imp { dep, qual, qualified, filter }
    Scope { tops, exports, imports }
    More { hidden, promoted, ty_lits, bundles, assoc, fam_reps }
}
