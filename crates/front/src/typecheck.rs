//! Type inference and elaboration tables.
//!
//! Bidirectional inference with levels for generalisation. The HIR is not
//! changed: what the desugarer needs (instantiations, dictionary evidence,
//! abstractions, types) goes into the tables of `Typed`.
use crate::foreign::Reader;
use crate::hir::*;
use crate::solve::{InstTy, Scope, Wanted};
use crate::families::{Equation, Family};
use crate::types::*;
use syntax::ast::List;
use syntax::intern::{FxMap, FxSet, Interner, Sym};
use syntax::lexer::{Lit, Tok};
use syntax::span::{Diag, Span};

macro_rules! ids {
    ($($n:ident),*) => {$(
        #[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
        pub struct $n(pub u32);
    )*};
}
ids!(EvId, DictVar, ScopeId);

/// Evidence for a class constraint.
#[derive(Clone, Debug)]
pub enum Ev {
    Unsolved,
    /// A dictionary parameter.
    Given(DictVar),
    /// The n-th superclass of another dictionary.
    Super(EvId, u32),
    Inst(InstId, Vec<Ty>, Vec<EvId>),
    /// `Typeable` of a constructor applied to arguments with their evidence.
    Typeable(TyConId, Vec<EvId>),
    /// `Typeable` of a constraint.
    TypeableClass(ClassId, Vec<EvId>),
    /// `Typeable` of an application, from both parts.
    TypeableApp(EvId, EvId),
    /// `Typeable` of an unknown literal, from its `KnownNat` or the like.
    TypeableKnown(EvId, Ty),
    /// `KnownNat` and the like of a literal, or `Typeable` of one.
    Lit(Ty),
    /// `WithDict`, made from the class of its first argument.
    WithDict(Ty),
    /// `HasField` of a field: its selector at these types.
    Field(VarId, Vec<Ty>, Ty),
    /// For `forall tvs. ctx => p`.
    Abs(Ty, Abs, EvId),
    /// Such evidence applied, and what that proves.
    App(EvId, Vec<Ty>, Vec<EvId>, Ty),
    /// The same constraint written in another way.
    Cast(EvId, Ty),
    /// `Coercible`: nothing at run time.
    Coercible(Ty),
    Same(EvId),
}

/// Type and dictionary parameters.
#[derive(Clone, Debug, Default)]
pub struct Abs {
    pub tvs: Vec<TvId>,
    pub dicts: Vec<DictVar>,
}

/// One instantiation step: type arguments, then dictionary arguments.
#[derive(Clone, Debug)]
pub struct Step {
    pub tys: Vec<Ty>,
    pub evs: Vec<EvId>,
}

#[derive(Clone)]
pub struct ConTy {
    /// Parameters of the data type.
    pub univ: Vec<TvId>,
    pub ex: Vec<TvId>,
    pub ctx: Vec<Ty>,
    pub fields: Vec<Ty>,
    pub result: Ty,
    /// Type of the constructor as a function.
    pub sigma: Ty,
}

#[derive(Clone)]
pub struct ClassTy {
    pub tvs: Vec<TvId>,
    pub supers: Vec<Ty>,
    /// Equalities among the superclasses.
    pub eqs: Vec<Ty>,
    /// Types of defaults with a signature of their own.
    pub defaults: Vec<Option<Ty>>,
    /// Method types without the class's own quantifier.
    pub methods: Vec<Ty>,
}

#[derive(Clone)]
pub struct Typed {
    pub tys: Types,
    /// Type scheme of each variable.
    pub var_ty: Vec<Ty>,
    /// Type of each expression after instantiation.
    pub expr_ty: Vec<Ty>,
    pub pat_ty: Vec<Ty>,
    /// Instantiation of an expression's polymorphic type.
    pub insts: FxMap<EId, Vec<Step>>,
    /// Arguments of a function that get polymorphic values but want plain ones: their
    /// types, and how each is instantiated.
    pub etas: FxMap<EId, Vec<(Ty, Vec<Step>)>>,
    /// `f x @t y`: what the function is applied to before one of the arguments.
    pub app_steps: FxMap<EId, Vec<(u32, Vec<Step>)>>,
    /// What the result of such a function is applied to.
    pub eta_ends: FxMap<EId, Vec<Step>>,
    /// Abstraction around an expression checked against a polymorphic type.
    pub gens: FxMap<EId, Abs>,
    /// Abstractions of a binding, outermost first.
    pub abs: FxMap<BindId, Vec<Abs>>,
    /// Types a constructor pattern's parameters were instantiated at, its
    /// existential variables and its dictionaries.
    pub con_pats: FxMap<PId, (Vec<Ty>, Abs)>,
    /// Types that a view's result is a function of.
    pub view_tvs: FxMap<PId, Vec<TvId>>,
    /// Evidence of overloaded literals: (Num, Fractional or IsString; Eq).
    pub lit_ev: FxMap<EId, EvId>,
    pub pat_ev: FxMap<PId, (EvId, EvId)>,
    /// Patterns that take a polymorphic value apart: how it is used, and its type then.
    pub pat_insts: FxMap<PId, (Vec<Step>, Ty)>,
    pub evs: Vec<Ev>,
    pub dict_ty: Vec<Ty>,
    pub cons: Vec<ConTy>,
    pub classes: Vec<ClassTy>,
    pub inst_tys: Vec<InstTy>,
    pub metas: Vec<Meta>,
}

#[derive(Clone, Copy)]
pub struct Meta {
    pub sol: Option<Ty>,
    pub level: u32,
}

pub struct Checker<'a> {
    pub h: &'a Hir,
    pub names: &'a mut Interner,
    pub t: Typed,
    pub level: u32,
    pub tv_level: Vec<u32>,
    /// Bound variables whose kinds are not all known yet.
    pub open_kinds: Vec<TvId>,
    /// Kind variables by name, of the signature that is looked at.
    pub kind_scope: Vec<(Sym, TvId)>,
    /// Those that are written.
    pub kind_names: FxSet<TvId>,
    /// What `kind_args` became for an unknown type.
    pub step_kinds: FxMap<u32, Vec<Ty>>,
    /// Unknown types that stand for variables in braces.
    pub step_hidden: FxSet<u32>,
    /// Kinds of a wanted constraint's arguments that were not known when it was made.
    pub want_kinds: FxMap<u32, Vec<(u32, Ty)>>,
    /// What a skolem equals in the current scope, from a given equality.
    pub tv_is: Vec<Option<Ty>>,
    pub active: Vec<TvId>,
    /// What stuck family applications equal in the current scope.
    pub fam_is: Vec<(Ty, Ty)>,
    /// The same for types that can never be equal: see `Scope::never`.
    pub never: Vec<(Ty, Ty)>,
    /// Where the types that are being compared come from.
    pub span: Span,
    /// Converting the left side of an equation: `_` is any type.
    wild: bool,
    pub scope: ScopeId,
    pub scopes: Vec<Scope>,
    pub wanted: Vec<Wanted>,
    pub depth: u32,
    /// Constraints without unknowns that instances solved, where, and what needed them.
    pub chain: Vec<(Ty, EvId, ScopeId, u32)>,
    pub up: u32,
    pub guessing: bool,
    /// See `resume_splices`.
    pub runs: Option<VarId>,
    pub fixed: Vec<(u32, Ty)>,
    /// Some constraint led to too many others.
    pub too_deep: bool,
    /// Whether something was given that is a constraint nobody knew yet.
    pub any_open: bool,
    /// See `Scope::late`: new ones, and whether there ever were any.
    pub late: Vec<(Ty, Ty)>,
    pub any_late: bool,
    /// Comparing the heads of two instances.
    pub heads: bool,
    pub closed: FxMap<Ty, EvId>,
    /// Modules that do not know of each other have the same instance.
    pub twins: bool,
    pub by_class: Vec<Vec<InstId>>,
    pub eq_classes: Vec<bool>,
    /// Type variables in scope by name, innermost last.
    pub tvs: Vec<(Sym, TvId)>,
    /// Type variables that patterns bind, with what they stand for.
    tv_alias: Vec<(TvId, Ty)>,
    /// Parameters of synonyms that stand for another synonym with too few arguments.
    syn_alias: Vec<(TvId, TyConId, Vec<Ty>)>,
    synonyms: FxMap<TyConId, (Vec<TvId>, Ty)>,
    pub module: ModId,
    pub errors: Vec<(ModId, Diag)>,
    pub k: Tcs,
    s_t: Sym,
}

/// Types that come up all the time.
#[derive(Clone, Copy)]
pub struct Tcs {
    pub int: Ty,
    pub integer: Ty,
    pub char: Ty,
    pub double: Ty,
    pub float: Ty,
    pub word: Ty,
    pub bool: Ty,
    pub string: Ty,
    pub unit: Ty,
    pub int_h: Ty,
    pub word_h: Ty,
    pub double_h: Ty,
    pub float_h: Ty,
    pub char_h: Ty,
    pub addr_h: Ty,
}

/// The result for the first `modules` modules, from which `resume` can go on.
#[derive(Clone)]
pub struct Checked {
    pub t: Typed,
    pub errors: Vec<(ModId, Diag)>,
    pub modules: usize,
    pub tv_level: Vec<u32>,
    pub by_class: Vec<Vec<InstId>>,
    pub twins: bool,
    /// See `resume_splices`.
    pub fixed: Vec<(u32, Ty)>,
}

pub fn check(h: &Hir, names: &mut Interner, main: Option<VarId>) -> (Typed, Vec<(ModId, Diag)>) {
    let c = resume(None, h, names, main, h.modules.len());
    (c.t, c.errors)
}

/// Checks the modules after those that are done, up to `to`. Instances and families of
/// the new ones do not change what was checked before.
pub fn resume(done: Option<Checked>, h: &Hir, names: &mut Interner, main: Option<VarId>, to: usize) -> Checked {
    resume_splices(done, h, names, main, to, None)
}
/// The same, and `fixed` gets the types that `runs`, the function that runs typed splices,
/// is used at, with the places where the uses begin. Those that only defaulting would tell
/// are left out: the place of the splice decides about them.
pub fn resume_splices(done: Option<Checked>, h: &Hir, names: &mut Interner, main: Option<VarId>, to: usize, runs: Option<VarId>) -> Checked {
    let done = done.unwrap_or_else(|| start(h));
    let from = done.modules;
    let mut t = done.t;
    let mut c = |c: TyConId| t.tys.con(c, &[]);
    let kn = &h.known;
    let mut k = Tcs {
        int: c(kn.int),
        integer: c(kn.integer),
        char: c(kn.char),
        double: c(kn.double),
        float: c(kn.float),
        word: c(kn.word),
        bool: c(kn.bool),
        unit: c(kn.t_unit),
        int_h: c(kn.int_h),
        word_h: c(kn.word_h),
        double_h: c(kn.double_h),
        float_h: c(kn.float_h),
        char_h: c(kn.char_h),
        addr_h: c(kn.addr_h),
        string: Ty(0),
    };
    k.string = t.tys.con(kn.list, &[k.char]);
    let (none, end) = (Ty(NO_TY), h.mark(to));
    t.var_ty.resize(end.vars as usize, none);
    t.expr_ty.resize(end.exprs as usize, none);
    t.pat_ty.resize(end.pats as usize, none);
    let mut by_class = done.by_class;
    by_class.resize(end.classes as usize, Vec::new());
    let tv_is = vec![None; done.tv_level.len()];
    let s_t = names.intern("t");
    let mut c = Checker {
        h,
        names,
        t,
        level: 0,
        tv_level: done.tv_level,
        tv_is,
        open_kinds: vec![],
        kind_scope: vec![],
        kind_names: FxSet::default(),
        step_kinds: FxMap::default(),
        step_hidden: FxSet::default(),
        want_kinds: FxMap::default(),
        active: Vec::new(),
        fam_is: Vec::new(),
        never: Vec::new(),
        span: Span::default(),
        wild: false,
        scope: ScopeId(0),
        scopes: vec![Scope { parent: ScopeId(0), givens: Vec::new(), eqs: Vec::new(), fams: Vec::new(), closed_to: 0, maybe: 0, any_eq: false, open: false, quantified: false, local: false, late: Vec::new(), never: Vec::new() }],
        late: Vec::new(),
        any_late: false,
        heads: false,
        wanted: Vec::new(),
        depth: 0,
        chain: Vec::new(),
        up: 0,
        guessing: false,
        runs,
        fixed: Vec::new(),
        too_deep: false,
        any_open: false,
        closed: FxMap::default(),
        twins: done.twins,
        by_class,
        eq_classes: Vec::new(),
        tvs: Vec::new(),
        tv_alias: Vec::new(),
        syn_alias: Vec::new(),
        synonyms: FxMap::default(),
        module: ModId(0),
        errors: Vec::new(),
        k,
        s_t,
    };
    c.errors = done.errors;
    if from < to {
        c.program(main, from, to);
    }
    Checked { t: c.t, errors: c.errors, modules: to, tv_level: c.tv_level, by_class: c.by_class, twins: c.twins, fixed: c.fixed }
}

/// Nothing checked yet.
fn start(h: &Hir) -> Checked {
    let mut tys = Types::default();
    tys.fun = h.known.fun.0;
    (tys.world, tys.ret, tys.pair) = (h.known.world.0, h.known.ret.0, h.known.pair_h.0);
    let kn = &h.known;
    (tys.ev, tys.tuples, tys.cunit, tys.cpair) = (kn.ev_h.0, (kn.t_unit.0, kn.list.0), kn.c_unit, kn.c_pair);
    use crate::families::Builtin as B;
    tys.fams.builtin = [
        (kn.f_add, B::Add), (kn.f_sub, B::Sub), (kn.f_mul, B::Mul), (kn.f_pow, B::Pow), (kn.f_div, B::Div),
        (kn.f_mod, B::Mod), (kn.f_log2, B::Log2), (kn.f_cmp, B::Cmp), (kn.f_append, B::Append), (kn.f_cons, B::Cons),
        (kn.f_head, B::Head), (kn.f_tail, B::Tail), (kn.f_ord, B::Ord), (kn.f_chr, B::Chr),
    ]
    .into_iter()
    .collect();
    let t = Typed {
        tys,
        var_ty: Vec::new(),
        expr_ty: Vec::new(),
        pat_ty: Vec::new(),
        insts: FxMap::default(),
        etas: FxMap::default(),
        eta_ends: FxMap::default(),
        app_steps: FxMap::default(),
        gens: FxMap::default(),
        abs: FxMap::default(),
        con_pats: FxMap::default(),
        view_tvs: FxMap::default(),
        lit_ev: FxMap::default(),
        pat_ev: FxMap::default(),
        pat_insts: FxMap::default(),
        evs: Vec::new(),
        dict_ty: Vec::new(),
        cons: Vec::new(),
        classes: Vec::new(),
        inst_tys: Vec::new(),
        metas: Vec::new(),
    };
    Checked { t, errors: Vec::new(), modules: 0, tv_level: Vec::new(), by_class: Vec::new(), twins: false, fixed: Vec::new() }
}

pub const NO_TY: u32 = u32::MAX;

impl<'a> Checker<'a> {
    pub fn err(&mut self, span: Span, msg: impl Into<String>) {
        // One error per place; the first is the useful one.
        let m = self.module;
        if !self.errors.iter().any(|(n, d)| *n == m && d.span == span) {
            self.errors.push((m, Diag::new(span, msg)));
        }
    }
    pub fn show(&mut self, t: Ty) -> String {
        let t = self.zonk(t);
        TyPrinter::new(&self.t.tys, self.h, self.names).show(t)
    }

    // ----- metavariables -----

    pub fn fresh(&mut self) -> Ty {
        self.t.metas.push(Meta { sol: None, level: self.level });
        self.t.tys.meta(self.t.metas.len() as u32 - 1)
    }
    pub fn new_tv(&mut self, name: Sym) -> TvId {
        self.tv_level.push(self.level);
        self.tv_is.push(None);
        self.t.tys.new_tv(name)
    }
    /// A variable like `v`.
    pub fn copy_tv(&mut self, v: TvId) -> TvId {
        let w = self.new_tv(self.t.tys.tv_names[v.0 as usize]);
        if let Some(k) = self.t.tys.tv_kinds.get(&v).copied() {
            self.t.tys.tv_kinds.insert(w, k);
        }
        if self.t.tys.tokens.contains(&v) {
            self.t.tys.tokens.insert(w);
        }
        if let Some(n) = self.t.tys.behind.get(&v).copied() {
            self.t.tys.behind.insert(w, n);
        }
        if self.t.tys.inferred.contains(&v) {
            self.t.tys.inferred.insert(w);
        }
        w
    }
    /// Follows solved metavariables and given equalities at the root.
    #[inline]
    pub fn head(&self, mut t: Ty) -> Ty {
        loop {
            t = match self.t.tys.node(t) {
                TyNode::Meta(m) => match self.t.metas[m as usize].sol {
                    Some(s) => s,
                    None => return t,
                },
                TyNode::Var(v) => match self.tv_is[v.0 as usize] {
                    Some(s) => s,
                    None => return t,
                },
                _ => return t,
            }
        }
    }
    /// Whether the current scope has equalities.
    pub fn given_eqs(&self) -> bool {
        !self.active.is_empty() || !self.fam_is.is_empty()
    }
    /// `zonk`, and given equalities applied everywhere.
    pub fn norm(&mut self, t: Ty) -> Ty {
        if self.fam_is.is_empty() || !self.t.tys.has_fam(t) && self.active.is_empty() && !self.t.tys.has_meta(t) {
            return self.norm_vars(t);
        }
        let mut t = self.norm_vars(t);
        if !self.t.tys.has_fam(t) {
            return t;
        }
        let mut givens: Vec<(Ty, Ty)> = Vec::new();
        for (a, b) in self.fam_is.clone() {
            givens.push((self.norm_vars(a), b));
        }
        // An equality may apply within the left side of another one.
        for i in 0..givens.len() {
            let rest = [&givens[..i], &givens[i + 1..]].concat();
            for _ in 0..8 {
                let u = rewrite(&mut self.t.tys, &rest, givens[i].0);
                if u == std::mem::replace(&mut givens[i].0, u) {
                    break;
                }
            }
        }
        for _ in 0..8 {
            let u = rewrite(&mut self.t.tys, &givens, t);
            let u = self.norm_vars(u);
            if u == t {
                break;
            }
            t = u;
        }
        t
    }
    pub fn norm_vars(&mut self, t: Ty) -> Ty {
        let mut t = self.zonk(t);
        if self.active.is_empty() {
            return t;
        }
        let s: Vec<(TvId, Ty)> = self.active.iter().map(|v| (*v, self.tv_is[v.0 as usize].unwrap())).collect();
        for _ in 0..s.len() {
            t = self.t.tys.subst(t, &s);
        }
        self.zonk(t)
    }
    pub fn zonk(&mut self, t: Ty) -> Ty {
        if !self.t.tys.has_meta(t) {
            return t;
        }
        zonk(&mut self.t.tys, &mut self.t.metas, t)
    }
    /// Resolved node: a solved head inside an application is normalised.
    pub fn shape(&mut self, t: Ty) -> (Ty, TyNode) {
        let t = self.head(t);
        match self.t.tys.node(t) {
            TyNode::Fam(..) if self.t.tys.has_meta(t) || self.given_eqs() => {
                let u = self.norm(t);
                if u == t {
                    return (t, self.t.tys.node(t));
                }
                self.shape(u)
            }
            TyNode::App(f, a) if self.t.tys.has_meta(f) || self.given_eqs() => {
                let f2 = self.shape(f).0;
                if f2 == f {
                    return (t, TyNode::App(f, a));
                }
                let t = self.t.tys.app(f2, a);
                (t, self.t.tys.node(t))
            }
            n => (t, n),
        }
    }

    // ----- unification -----

    pub fn unify(&mut self, a: Ty, b: Ty) -> bool {
        if a == b {
            return true;
        }
        let (a0, b0) = (a, b);
        let ((a, na), (b, nb)) = (self.shape(a), self.shape(b));
        // Kinds that are used as types and are not known fit.
        if a == b || [Some(a), Some(b)].contains(&self.t.tys.any) {
            return true;
        }
        match (na, nb) {
            // The unreduced side: a given equality ends with its scope.
            (TyNode::Meta(m), TyNode::Meta(n)) => match (self.closed_to(m), self.closed_to(n)) {
                (false, _) => self.solve_meta(m, b),
                (true, false) => self.solve_meta(n, a),
                (true, true) => self.defer(a0, b0),
            },
            (TyNode::Meta(m), _) | (_, TyNode::Meta(m)) => {
                let right = matches!(na, TyNode::Meta(_));
                if self.closed_to(m) {
                    return self.defer(a0, b0);
                }
                let (t, t0) = if right { (b, b0) } else { (a, a0) };
                // A family may lose what is in the way when it is reduced.
                self.solve_meta(m, if self.given_eqs() { t0 } else { t }) || {
                    let t = self.zonk(t);
                    self.t.tys.has_fam(t) && self.solve_around(m, t, a, b)
                }
            }
            (TyNode::Fam(c, xs), TyNode::Fam(d, ys)) if c == d && xs.len == ys.len && self.t.tys.is_data_fam(c) => {
                let (xs, ys) = (self.t.tys.vec(xs), self.t.tys.vec(ys));
                xs.into_iter().zip(ys).all(|(x, y)| self.unify(x, y))
            }
            (TyNode::Fam(c, _), n) | (n, TyNode::Fam(c, _)) if self.t.tys.is_data_fam(c) => {
                let (f, t) = if matches!(na, TyNode::Fam(d, _) if d == c) { (a, b) } else { (b, a) };
                match n {
                    TyNode::Con(r, l) => {
                        let l = self.t.tys.vec(l);
                        self.t.tys.unrep(r, &l).is_some_and(|(d, xs)| {
                            // The same family, stuck for its variables only.
                            let TyNode::Fam(_, ys) = self.t.tys.node(f) else { unreachable!() };
                            let ys = self.t.tys.vec(ys);
                            c == d && xs.len() == ys.len() && xs.into_iter().zip(ys).all(|(x, y)| self.unify(x, y))
                        })
                    }
                    TyNode::App(g, x) => {
                        let TyNode::Fam(_, ys) = self.t.tys.node(f) else { unreachable!() };
                        let ys = self.t.tys.vec(ys);
                        let Some((y, init)) = ys.split_last() else { return false };
                        let h = self.t.tys.fam(c, init);
                        self.unify(g, h) && self.unify(x, *y)
                    }
                    TyNode::Fam(d, _) if !self.t.tys.is_data_fam(d) => {
                        (self.t.tys.has_meta(f) || self.t.tys.has_meta(t) || self.waits()) && self.defer(a, b)
                    }
                    _ => false,
                }
            }
            (TyNode::Fam(..), _) | (_, TyNode::Fam(..)) => {
                if let Some((x, y)) = self.sums(a, b).or_else(|| self.sums(b, a)) {
                    return y.is_some_and(|y| self.unify(x, y));
                }
                for (x, y) in [(a, b), (b, a)] {
                    match self.inject(x, y) {
                        None => return false,
                        Some(true) => return self.unify(a, b),
                        _ => {}
                    }
                }
                (self.t.tys.has_meta(a) || self.t.tys.has_meta(b) || self.waits()) && self.defer(a, b)
            }
            (TyNode::Con(c, xs), TyNode::Con(d, ys)) if c != d && xs.len + ys.len == 3 => {
                let (pair, ret, l, r) = if xs.len == 2 { (c, d, xs, ys) } else { (d, c, ys, xs) };
                let (l, r) = (self.t.tys.vec(l), self.t.tys.vec(r));
                pair.0 == self.t.tys.pair && ret.0 == self.t.tys.ret && {
                    let w = self.t.tys.con(TyConId(self.t.tys.world), &[]);
                    self.unify(l[0], w) && self.unify(l[1], r[0])
                }
            }
            (TyNode::Con(c, _), TyNode::Con(d, _)) if c != d => self.said(a, b) || self.waits() && self.defer(a, b),
            (TyNode::Con(_, xs), TyNode::Con(_, ys)) => {
                xs.len == ys.len && {
                    let (xs, ys) = (self.t.tys.vec(xs), self.t.tys.vec(ys));
                    xs.into_iter().zip(ys).all(|(x, y)| self.unify(x, y))
                }
            }
            // The argument's kind may say what the family is.
            (TyNode::App(..), TyNode::Con(..) | TyNode::App(..)) | (TyNode::Con(..), TyNode::App(..)) if self.t.tys.by_kind(a) || self.t.tys.by_kind(b) => {
                let (Some((f, x)), Some((g, y))) = (self.t.tys.split_app(a), self.t.tys.split_app(b)) else { return false };
                self.unify(x, y) && {
                    let (c, d) = (self.zonk(a), self.zonk(b));
                    if (c, d) != (a, b) {
                        self.unify(c, d)
                    } else if f != g && (self.t.tys.has_meta(x) || self.t.tys.has_meta(y)) {
                        self.defer(a, b)
                    } else {
                        self.t.tys.kind_may_tell(f, g, x) || self.t.tys.kind_may_tell(g, f, y) || self.unify(f, g)
                    }
                }
            }
            (TyNode::App(f, x), TyNode::App(g, y)) => self.unify(f, g) && self.unify(x, y),
            (TyNode::App(f, x), TyNode::Con(..) | TyNode::Dict(..))
            | (TyNode::Con(..) | TyNode::Dict(..), TyNode::App(f, x)) => {
                let t = if matches!(na, TyNode::App(..)) { b } else { a };
                self.t
                    .tys
                    .split_app(t)
                    .is_some_and(|(g, y)| self.unify(f, g) && self.unify(x, y))
            }
            (TyNode::Dict(c, xs), TyNode::Dict(d, ys)) => {
                c == d && {
                    let (xs, ys) = (self.t.tys.vec(xs), self.t.tys.vec(ys));
                    xs.into_iter().zip(ys).all(|(x, y)| self.unify(x, y))
                }
            }
            (TyNode::Eq(a, b), TyNode::Eq(c, d)) => self.unify(a, c) && self.unify(b, d),
            (TyNode::Forall(vs, ps, x), TyNode::Forall(ws, qs, y)) => {
                if vs.len != ws.len || ps.len != qs.len {
                    return false;
                }
                let (vs, ws): (Vec<TvId>, Vec<TvId>) = (self.t.tys.vec(vs), self.t.tys.vec(ws));
                self.level += 1;
                let mut s1 = Vec::new();
                let mut s2 = Vec::new();
                for (v, w) in vs.iter().zip(&ws) {
                    let sk = self.copy_tv(*v);
                    let sk = self.t.tys.var(sk);
                    s1.push((*v, sk));
                    s2.push((*w, sk));
                }
                let mut ok = true;
                let (ps, qs) = (self.t.tys.vec(ps), self.t.tys.vec(qs));
                for (p, q) in ps.into_iter().chain([x]).zip(qs.into_iter().chain([y])) {
                    let (p, q) = (self.t.tys.subst(p, &s1), self.t.tys.subst(q, &s2));
                    ok = ok && self.unify(p, q);
                }
                self.level -= 1;
                ok
            }
            _ => self.said(a, b) || self.waits() && self.defer(a, b),
        }
    }
    /// Whether a pattern around says that these two are equal, which they never are.
    fn said(&mut self, a: Ty, b: Ty) -> bool {
        self.never.clone().into_iter().any(|(x, y)| {
            let (x, y) = (self.norm(x), self.norm(y));
            [(x, y), (y, x)].contains(&(self.norm(a), self.norm(b)))
        })
    }

    /// `x + 2 ~ 5` says what `x` is, and `x + z ~ y + z` that `x` is `y`.
    fn sums(&mut self, a: Ty, b: Ty) -> Option<(Ty, Option<Ty>)> {
        use crate::families::Builtin;
        let parts = |me: &Self, t: Ty| match me.t.tys.node(t) {
            TyNode::Fam(c, l) if me.t.tys.fams.builtin.get(&c) == Some(&Builtin::Add) => {
                let l = me.t.tys.vec(l);
                Some((l[0], l[1]))
            }
            _ => None,
        };
        let (x, y) = parts(self, a)?;
        if let Some(n) = self.t.tys.as_num(b) {
            for (x, k) in [(x, y), (y, x)] {
                if let Some(k) = self.t.tys.as_num(k) {
                    return Some((x, n.checked_sub(k).map(|n| self.t.tys.lit(TyLit::Num(n)))));
                }
            }
        }
        let (z, w) = parts(self, b)?;
        for (x, y, z, w) in [(x, y, z, w), (x, y, w, z), (y, x, z, w), (y, x, w, z)] {
            if y == w && !self.t.tys.has_meta(y) {
                return Some((x, Some(z)));
            }
        }
        None
    }

    /// `?m ~ T (F ?m)` is `?m ~ T ?n` and `F ?m ~ ?n`.
    fn solve_around(&mut self, m: u32, t: Ty, a: Ty, b: Ty) -> bool {
        let t = self.zonk(t);
        if matches!(self.t.tys.node(t), TyNode::Fam(..)) {
            return self.defer(a, b);
        }
        let mut out = Vec::new();
        let u = self.pull_fams(m, t, &mut out);
        if out.is_empty() || !self.solve_meta(m, u) {
            return self.defer(a, b);
        }
        for (f, n) in out {
            self.defer(f, n);
        }
        true
    }
    fn pull_fams(&mut self, m: u32, t: Ty, out: &mut Vec<(Ty, Ty)>) -> Ty {
        let mut ms = Vec::new();
        self.free_metas(t, &mut ms);
        if !ms.contains(&m) || !self.t.tys.has_fam(t) {
            return t;
        }
        match self.t.tys.node(t) {
            TyNode::Fam(..) => {
                let n = self.fresh();
                out.push((t, n));
                n
            }
            TyNode::Con(c, l) => {
                let l: Vec<Ty> = self.t.tys.vec(l).into_iter().map(|x| self.pull_fams(m, x, out)).collect();
                self.t.tys.con(c, &l)
            }
            TyNode::App(f, x) => {
                let (f, x) = (self.pull_fams(m, f, out), self.pull_fams(m, x, out));
                self.t.tys.app(f, x)
            }
            _ => t,
        }
    }
    /// Leaves an equality for when more is known.
    fn defer(&mut self, a: Ty, b: Ty) -> bool {
        let p = self.t.tys.eq(a, b);
        self.want(p, self.span);
        true
    }
    fn solve_meta(&mut self, m: u32, t: Ty) -> bool {
        let level = self.t.metas[m as usize].level;
        if !self.adjust(m, level, t) {
            return false;
        }
        let t = if self.active.is_empty() { t } else { self.outward(level, t) };
        self.t.metas[m as usize].sol = Some(t);
        if !self.t.tys.meta_kinds.is_empty() {
            self.kind_solved(m, t);
        }
        true
    }
    /// `t` without the variables of a pattern that are the same as something from further
    /// out, which they are only in its scope.
    fn outward(&mut self, level: u32, t: Ty) -> Ty {
        if !self.t.tys.has_meta(t) && !self.t.tys.has_var(t) {
            return t;
        }
        match self.t.tys.node(t) {
            TyNode::Meta(m) => match self.t.metas[m as usize].sol {
                Some(s) => self.outward(level, s),
                None => t,
            },
            TyNode::Var(v) => match self.tv_is[v.0 as usize] {
                Some(s) if self.tv_level[v.0 as usize] > level => self.outward(level, s),
                _ => t,
            },
            TyNode::Forall(..) => t,
            _ => {
                let mut l = Vec::new();
                self.t.tys.map_children(t, &mut |_, c| {
                    l.push(c);
                    c
                });
                let l: Vec<Ty> = l.into_iter().map(|c| self.outward(level, c)).collect();
                let mut l = l.into_iter();
                self.t.tys.map_children(t, &mut |_, _| l.next().unwrap())
            }
        }
    }
    /// Occurs check, skolem escape check and level update in one walk.
    fn adjust(&mut self, m: u32, level: u32, t: Ty) -> bool {
        if !self.t.tys.has_meta(t) && !self.t.tys.has_var(t) {
            return true;
        }
        match self.t.tys.node(t) {
            TyNode::Meta(n) => {
                if let Some(s) = self.t.metas[n as usize].sol {
                    return self.adjust(m, level, s);
                }
                let l = &mut self.t.metas[n as usize].level;
                *l = (*l).min(level);
                n != m
            }
            TyNode::Var(v) => {
                self.tv_level[v.0 as usize] <= level
                    || self.tv_is[v.0 as usize].is_some_and(|s| self.adjust(m, level, s))
            }
            TyNode::Con(_, l) | TyNode::Dict(_, l) | TyNode::Fam(_, l) => {
                (0..l.len).all(|i| {
                    let c = self.t.tys.list(l).nth(i as usize).unwrap();
                    self.adjust(m, level, c)
                })
            }
            TyNode::App(a, b) | TyNode::Eq(a, b) => self.adjust(m, level, a) && self.adjust(m, level, b),
            TyNode::Forall(vs, ps, b) => {
                // Bound variables are not skolems.
                for v in self.t.tys.vec(vs) {
                    self.tv_level[v.0 as usize] = 0;
                }
                self.t.tys.vec(ps).into_iter().chain([b]).all(|p| self.adjust(m, level, p))
            }
            TyNode::Lit(_) => true,
        }
    }

    fn expect(&mut self, got: Ty, want: Ty, span: Span) {
        self.span = span;
        if !self.unify(got, want) {
            let (g, w) = (self.show(got), self.show(want));
            self.err(span, format!("couldn't match expected type `{w}' with actual type `{g}'"));
        }
    }

    // ----- converting declared types -----

    fn tv_named(&self, s: Sym) -> Option<TvId> {
        self.tvs.iter().rev().find(|(n, _)| *n == s).map(|(_, v)| *v)
    }
    pub fn free_names(&self, t: TId, bound: &mut Vec<Sym>, out: &mut Vec<Sym>) {
        match self.h.tys[t.0 as usize] {
            HTy::Var(s) => {
                if !bound.contains(&s) && !out.contains(&s) && self.tv_named(s).is_none() {
                    out.push(s);
                }
            }
            HTy::App(f, l) => {
                self.free_names(f, bound, out);
                self.h.list(l).for_each(|t| self.free_names(t, bound, out));
            }
            HTy::Fun(a, b) | HTy::Equal(a, b) => {
                self.free_names(a, bound, out);
                self.free_names(b, bound, out);
            }
            HTy::Forall(vs, t) => {
                let n = bound.len();
                bound.extend(self.h.list(vs));
                self.free_names(t, bound, out);
                bound.truncate(n);
            }
            HTy::Qual(ps, t) => {
                self.h.list(ps).for_each(|t| self.free_names(t, bound, out));
                self.free_names(t, bound, out);
            }
            HTy::Con(_) | HTy::Class(_) | HTy::Star | HTy::Hole => {}
        }
    }

    /// A signature: free variables are quantified. The second result says
    /// whether the outer variables scope over the binding.
    fn sigma(&mut self, t: TId) -> (Ty, bool) {
        let mut free = Vec::new();
        self.free_names(t, &mut Vec::new(), &mut free);
        let mark = self.tvs.len();
        let tvs: Vec<TvId> = free
            .into_iter()
            .map(|s| {
                let v = self.new_tv(s);
                self.tvs.push((s, v));
                v
            })
            .collect();
        self.kind_scope.clear();
        let r = self.ty(t);
        self.tvs.truncate(mark);
        let explicit = matches!(self.h.tys[t.0 as usize], HTy::Forall(..));
        let r = self.quantify(tvs, vec![], r);
        if !self.kind_scope.is_empty() {
            let ks: Vec<TvId> = std::mem::take(&mut self.kind_scope).into_iter().map(|k| k.1).collect();
            self.kinds_first(r, &ks, explicit);
        }
        if self.t.tys.has_fam(r) {
            self.sigma_kinds(r);
            // The kinds may be what an equation waited for.
            return (self.t.tys.fams_again(r), explicit);
        }
        (r, explicit)
    }
    /// Joins directly nested quantifiers.
    fn quantify(&mut self, mut tvs: Vec<TvId>, mut preds: Vec<Ty>, body: Ty) -> Ty {
        if tvs.is_empty() && preds.is_empty() {
            return body;
        }
        let mut b = body;
        if let TyNode::Forall(vs, ps, inner) = self.t.tys.node(body) {
            tvs.extend(self.t.tys.list(vs));
            preds.extend(self.t.tys.list(ps));
            b = inner;
        }
        self.t.tys.forall(&tvs, &preds, b)
    }

    pub(crate) fn ty(&mut self, t: TId) -> Ty {
        let span = self.h.tspans[t.0 as usize];
        match self.h.tys[t.0 as usize] {
            HTy::Var(s) => match self.tv_named(s) {
                Some(v) => {
                    if !self.h.tokens.is_empty() && self.h.tokens.contains(&t.0) {
                        self.t.tys.tokens.insert(v);
                    }
                    self.note_kind(t, s, v);
                    match self.tv_alias.iter().rev().find(|a| a.0 == v) {
                        Some(a) => a.1,
                        None => self.t.tys.var(v),
                    }
                }
                None => {
                    let m = format!("type variable not in scope: `{}'", self.names.str(s));
                    self.err(span, m);
                    self.fresh()
                }
            },
            HTy::Con(c) => self.con_ty(c, vec![], span),
            HTy::App(f, l) => {
                if let HTy::Con(c) = self.h.tys[f.0 as usize] {
                    if let Some(t) = self.liberal(c, l, span) {
                        return t;
                    }
                }
                let args: Vec<Ty> = self.h.list(l).map(|a| self.ty(a)).collect();
                self.span = span;
                if let HTy::Var(s) = self.h.tys[f.0 as usize] {
                    let alias = self.tv_named(s).and_then(|v| self.syn_alias.iter().rev().find(|a| a.0 == v).cloned());
                    if let Some((_, c, mut all)) = alias {
                        all.extend(args);
                        return self.con_ty(c, all, span);
                    }
                }
                match self.h.tys[f.0 as usize] {
                    HTy::Con(c) => self.con_ty(c, args, span),
                    HTy::Class(c) => self.dict_ty(c, args, span),
                    _ => {
                        let f = self.ty(f);
                        self.t.tys.apps(f, &args)
                    }
                }
            }
            HTy::Fun(a, b) => {
                let a = self.ty(a);
                let b = self.ty(b);
                // Quantifiers of a result move to the front, so that a type
                // has them in one place only: `a -> forall f. ..` is
                // `forall f. a -> ..`.
                self.func_to(a, b)
            }
            HTy::Forall(vs, b) => {
                let mark = self.tvs.len();
                let mut tvs = Vec::new();
                for s in self.h.list(vs) {
                    let v = self.new_tv(s);
                    self.tvs.push((s, v));
                    tvs.push(v);
                    if self.h.inferred.contains(&(t.0, s)) {
                        self.t.tys.inferred.insert(v);
                    }
                    self.note_kind(t, s, v);
                }
                let b = self.ty(b);
                self.tvs.truncate(mark);
                self.quantify(tvs, vec![], b)
            }
            HTy::Qual(ps, b) => {
                let ps: Vec<Ty> = self.h.list(ps).map(|p| self.ty(p)).collect();
                let ps = self.flatten(ps);
                let b = self.ty(b);
                self.quantify(vec![], ps, b)
            }
            HTy::Class(c) => self.dict_ty(c, vec![], span),
            // `flatten` turns it into an equality where it is a constraint.
            HTy::Equal(a, b) => {
                let a = self.ty(a);
                let b = self.ty(b);
                self.t.tys.dict(self.h.known.c_equal, &[a, b])
            }
            HTy::Star => {
                // As in `Proxy (a * b)`, which is `a` applied to `*` and `b`.
                let k = self.type_kind();
                if Some(k) == self.t.tys.any { self.con_ty(self.h.known.any, vec![], span) } else { k }
            }
            HTy::Hole if self.wild => {
                let v = self.new_tv(self.s_t);
                self.t.tys.var(v)
            }
            HTy::Hole => self.fresh(),
        }
    }
    /// Constraints that a synonym joined in a tuple.
    fn flatten(&mut self, ps: Vec<Ty>) -> Vec<Ty> {
        let kn = &self.h.known;
        let mut out = Vec::with_capacity(ps.len());
        for p in ps {
            match self.t.tys.node(p) {
                TyNode::Con(c, l) if c >= kn.t_unit && c < kn.list => {
                    let l = self.t.tys.vec(l);
                    out.extend(self.flatten(l));
                }
                TyNode::Dict(c, l) if c == kn.c_equal && l.len == 2 => {
                    let l = self.t.tys.vec(l);
                    out.push(self.t.tys.eq(l[0], l[1]));
                }
                TyNode::Dict(c, l) if self.h.class(c).vars.len() > l.len as usize => {
                    let m = format!("wrong number of arguments for class `{}'", self.names.str(self.h.class(c).name));
                    self.err(self.span, m);
                }
                _ => out.push(p),
            }
        }
        out
    }
    fn context(&mut self, l: &[TId]) -> Vec<Ty> {
        let v = l.iter().map(|t| self.ty(*t)).collect();
        self.flatten(v)
    }
    fn too_deep(&mut self, span: Span) {
        if std::mem::take(&mut self.t.tys.fams.too_deep) {
            self.err(span, "a type family does not stop reducing");
        }
    }
    fn dict_ty(&mut self, c: ClassId, args: Vec<Ty>, span: Span) -> Ty {
        // Fewer are fine for a constraint as a type.
        if self.h.class(c).vars.len() < args.len() {
            let m = format!("wrong number of arguments for class `{}'", self.names.str(self.h.class(c).name));
            self.err(span, m);
        }
        self.t.tys.dict(c, &args)
    }
    fn ty_lit(&self, l: &syntax::lexer::Lit) -> Option<TyLit> {
        use syntax::lexer::Lit;
        Some(match l {
            Lit::Int(n) => TyLit::Num(*n as u128),
            Lit::BigInt(s) => TyLit::Num(u128::from_str_radix(self.names.str(*s), 16).ok()?),
            Lit::Str(s) => TyLit::Str(s.to_vec()),
            Lit::Char(c) => TyLit::Char(*c),
            _ => return None,
        })
    }
    /// The synonym `d` in `d` or `d a b`, when it needs more arguments.
    fn partial(&self, t: TId) -> Option<(TyConId, List<TId>)> {
        let (d, l) = match self.h.tys[t.0 as usize] {
            HTy::Con(d) => (d, List::empty()),
            HTy::App(f, l) => match self.h.tys[f.0 as usize] {
                HTy::Con(d) => (d, l),
                _ => return None,
            },
            _ => return None,
        };
        let tc = self.h.tycon(d);
        (tc.synonym.is_some() && (l.len as usize) < tc.vars.len()).then_some((d, l))
    }
    /// `T S` with synonyms `T` and `S`, where `S` gets its arguments inside of `T`.
    fn liberal(&mut self, c: TyConId, l: List<TId>, span: Span) -> Option<Ty> {
        let h = self.h;
        let body = h.tycon(c).synonym?;
        let vars = &h.tycon(c).vars;
        if (l.len as usize) < vars.len() || self.syn_alias.len() > 50 || !h.list(l).any(|a| self.partial(a).is_some()) {
            return None;
        }
        let (marks, mut own) = ((self.tv_alias.len(), self.syn_alias.len()), Vec::new());
        let (mut plain, mut late) = (Vec::new(), Vec::new());
        for (s, a) in vars.iter().zip(h.list(l)) {
            let v = self.new_tv(*s);
            own.push((*s, v));
            match self.partial(a) {
                Some((d, given)) => {
                    let given = h.list(given).map(|t| self.ty(t)).collect();
                    late.push((v, d, given));
                }
                None => plain.push((v, self.ty(a))),
            }
        }
        let rest: Vec<Ty> = h.list(l).skip(vars.len()).map(|a| self.ty(a)).collect();
        self.tv_alias.extend(plain);
        self.syn_alias.extend(late);
        let saved = std::mem::replace(&mut self.tvs, own);
        let r = self.ty(body);
        self.tvs = saved;
        self.tv_alias.truncate(marks.0);
        self.syn_alias.truncate(marks.1);
        self.span = span;
        Some(self.t.tys.apps(r, &rest))
    }
    fn con_ty(&mut self, c: TyConId, args: Vec<Ty>, span: Span) -> Ty {
        let tc = self.h.tycon(c);
        let n = tc.vars.len();
        if tc.kinds.contains(&Kind::Token) {
            for (t, _) in args.iter().zip(&tc.kinds).filter(|x| *x.1 == Kind::Token) {
                if let TyNode::Var(v) = self.t.tys.node(*t) {
                    self.t.tys.tokens.insert(v);
                }
            }
        }
        if let Some(f) = tc.family {
            if !f.data && args.len() < n {
                let m = format!("type family `{}' should have {n} arguments", self.names.str(tc.name));
                self.err(span, m);
                return self.fresh();
            }
            if self.wild && !f.data {
                self.err(
                    span,
                    "a type family cannot be used in the head of an equation",
                );
            }
            let t = self.t.tys.fam(c, &args);
            self.too_deep(span);
            return t;
        }
        let Some(body) = tc.synonym else {
            if let Some(l) = tc.lit.as_ref().and_then(|l| self.ty_lit(l)) {
                return self.t.tys.lit(l);
            }
            // Primitive types may take fewer parameters than declared.
            if args.len() > n && !tc.cons.is_empty() {
                let last = self.h.con(tc.cons[0]).result.is_some();
                if !last {
                    let m = format!("type `{}' is applied to too many arguments", self.names.str(tc.name));
                    self.err(span, m);
                }
            }
            return self.t.tys.con(c, &args);
        };
        if !self.synonyms.contains_key(&c) {
            // Its own scope: only the parameters are visible.
            let saved = std::mem::take(&mut self.tvs);
            let mut tvs = Vec::new();
            for s in &self.h.tycon(c).vars {
                let v = self.new_tv(*s);
                self.tvs.push((*s, v));
                tvs.push(v);
            }
            // A cyclic synonym finds this placeholder.
            let hole = self.k.unit;
            self.synonyms.insert(c, (tvs.clone(), hole));
            let b = self.ty(body);
            self.tvs = saved;
            self.synonyms.insert(c, (tvs, b));
        }
        if args.len() < n {
            let m = format!("type synonym `{}' should have {n} arguments", self.names.str(self.h.tycon(c).name));
            self.err(span, m);
            return self.fresh();
        }
        let (tvs, b) = &self.synonyms[&c];
        let s: Vec<(TvId, Ty)> = tvs.iter().copied().zip(args.iter().copied()).collect();
        let b = *b;
        let mut r = self.t.tys.subst(b, &s);
        if s.iter().any(|x| matches!(self.t.tys.node(x.1), TyNode::Forall(..))) {
            r = self.float(r);
        }
        // Each use has variables of its own: one can be inside of another's scope.
        let r = self.freshen(r);
        self.t.tys.apps(r, &args[n..])
    }
    /// `a -> b` with the quantifiers of `b` in front.
    fn func_to(&mut self, a: Ty, b: Ty) -> Ty {
        if let TyNode::Forall(..) = self.t.tys.node(b) {
            let b = self.freshen(b);
            let TyNode::Forall(vs, ps, r) = self.t.tys.node(b) else { unreachable!() };
            let (vs, ps) = (self.t.tys.vec(vs), self.t.tys.vec(ps));
            vs.iter().for_each(|v| *self.t.tys.behind.entry(*v).or_default() += 1);
            let r = self.t.tys.func(a, r);
            return self.t.tys.forall(&vs, &ps, r);
        }
        self.t.tys.func(a, b)
    }
    /// Moves quantifiers of results to the front where a synonym's argument put one.
    fn float(&mut self, t: Ty) -> Ty {
        if let Some((a, b)) = self.t.tys.as_fun(t) {
            let (a, b) = (self.float(a), self.float(b));
            return self.func_to(a, b);
        }
        if let TyNode::Forall(vs, ps, b) = self.t.tys.node(t) {
            let (vs, ps) = (self.t.tys.vec(vs), self.t.tys.vec(ps));
            let b = self.float(b);
            return self.quantify(vs, ps, b);
        }
        t
    }

    // ----- declarations -----

    /// Equations of type families, and data family instances as equations.
    fn families(&mut self, a: Mark, z: Mark) {
        let h = self.h;
        for i in a.tycons..z.tycons {
            let c = &h.tycons[i as usize];
            if let Some(f) = c.family {
                let f = Family { data: f.data, arity: c.vars.len(), closed: f.closed, eqs: vec![], inj: f.inj };
                self.t.tys.fams.map.insert(TyConId(i), f);
            }
        }
        self.decl_kinds();
        // Classes of earlier modules may have defaults for new instances.
        let (old, new) = h.eqns[..z.eqns as usize].split_at(a.eqns as usize);
        let late = |e: &&TyEqn| {
            let class = h.tycon(e.fam).family.map(|f| f.class);
            e.default && h.insts[a.insts as usize..z.insts as usize].iter().any(|i| Some(i.class) == class)
        };
        let old: Vec<&TyEqn> = old.iter().filter(late).collect();
        if self.t.tys.fams.map.is_empty() || a.eqns > 0 && old.is_empty() && new.is_empty() {
            return;
        }
        self.t.tys.fams.ready = false;
        let known: FxMap<TyConId, usize> = self.t.tys.fams.map.iter().map(|(c, f)| (*c, f.eqs.len())).collect();
        let mut spans: FxMap<(TyConId, usize), (ModId, Span)> = FxMap::default();
        for e in old.into_iter().chain(new) {
            self.module = e.module;
            let mut free = Vec::new();
            for t in &e.lhs {
                self.free_names(*t, &mut Vec::new(), &mut free);
            }
            let mut tvs = Vec::new();
            for s in free {
                let v = self.new_tv(s);
                self.tvs.push((s, v));
                tvs.push(v);
            }
            self.wild = true;
            self.kind_scope.clear();
            let mut lhs: Vec<Ty> = e.lhs.iter().map(|t| self.ty(*t)).collect();
            self.wild = false;
            // Something in it is not in scope, which was reported.
            if matches!(e.rhs, EqnRhs::Ty(_)) && lhs.iter().any(|t| self.t.tys.has_meta(*t)) {
                self.tvs.clear();
                continue;
            }
            // The right side may use what is only in a kind on the left.
            let mut kvars = self.annotate(&e.kinds, &[], &tvs);
            if let Some(i) = e.inst {
                let i = &h.insts[i.0 as usize];
                kvars = self.annotate(&i.kinds, &i.ctx, &tvs);
            }
            let n = self.tvs.len();
            self.tvs.splice(0..0, kvars.iter().rev().copied());
            debug_assert!(self.tvs.len() == n + kvars.len());
            let rhs = match e.rhs {
                EqnRhs::Ty(t) => self.ty(t),
                EqnRhs::Data(c) => {
                    // `D Int a = R a` is `D Int = R`, which also covers the
                    // family without its last arguments.
                    while let Some(v) = tvs.last() {
                        let v = self.t.tys.var(*v);
                        let Some((last, rest)) = lhs.split_last() else { break };
                        let mut free = Vec::new();
                        rest.iter().for_each(|t| self.t.tys.free_vars(*t, &mut free));
                        if *last != v || free.iter().any(|w| self.t.tys.var(*w) == v) {
                            break;
                        }
                        lhs.pop();
                        tvs.pop();
                    }
                    let vs: Vec<Ty> = tvs.iter().map(|v| self.t.tys.var(*v)).collect();
                    let n = self.t.tys.fams.map[&e.fam].eqs.len() as u32;
                    self.t.tys.fams.reps.insert(c, (e.fam, n));
                    self.t.tys.con(c, &vs)
                }
            };
            let more = match e.rhs {
                EqnRhs::Ty(t) => self.equation_kinds(e.fam, &lhs, t, &e.kind_args, &kvars),
                EqnRhs::Data(_) => vec![],
            };
            self.tvs.clear();
            if e.default {
                self.default_type(e, tvs, lhs, rhs, &mut spans, a.insts..z.insts);
                continue;
            }
            let f = self.t.tys.fams.map.get_mut(&e.fam).unwrap();
            spans.insert((e.fam, f.eqs.len()), (e.module, e.span));
            let kvars = self.used_kinds(&kvars, rhs);
            let f = self.t.tys.fams.map.get_mut(&e.fam).unwrap();
            f.eqs.push(Equation { tvs, lhs, rhs, after: vec![], kvars, more });
        }
        // Synonyms were expanded with families that had no equations.
        self.synonyms.clear();
        for (c, i) in self.t.tys.families_ready(&known) {
            let (m, span) = spans[&(c, i)];
            self.module = m;
            let m = format!("conflicting instances of the family `{}'", self.names.str(h.tycon(c).name));
            self.err(span, m);
        }
    }
    fn used_kinds(&self, kvars: &[(Sym, TvId)], rhs: Ty) -> Vec<TvId> {
        let mut free = Vec::new();
        if !kvars.is_empty() {
            self.t.tys.free_vars(rhs, &mut free);
        }
        kvars.iter().map(|k| k.1).filter(|k| free.contains(k)).collect()
    }
    /// An equation from a class, for the instances without one of their own.
    fn default_type(
        &mut self,
        e: &TyEqn,
        tvs: Vec<TvId>,
        lhs: Vec<Ty>,
        rhs: Ty,
        spans: &mut FxMap<(TyConId, usize), (ModId, Span)>,
        new: std::ops::Range<u32>,
    ) {
        let h = self.h;
        let fam = h.tycon(e.fam);
        let class = fam.family.unwrap().class;
        for i in new {
            let inst = &h.insts[i as usize];
            let own = |x: &TyEqn| x.inst == Some(InstId(i)) && x.fam == e.fam;
            if inst.class != class || inst.args.len() != h.class(class).vars.len() || h.eqns.iter().any(own) {
                continue;
            }
            self.module = inst.module;
            let mut free = Vec::new();
            for t in &inst.args {
                self.free_names(*t, &mut Vec::new(), &mut free);
            }
            let mut new = Vec::new();
            for s in free {
                let v = self.new_tv(s);
                self.tvs.push((s, v));
                new.push(v);
            }
            let args: Vec<Ty> = inst.args.iter().map(|t| self.ty(*t)).collect();
            self.tvs.clear();
            let mut s: Vec<(TvId, Ty)> = Vec::new();
            for (x, name) in lhs.iter().zip(&fam.vars) {
                let TyNode::Var(v) = self.t.tys.node(*x) else { continue };
                if let Some(j) = h.class(class).vars.iter().position(|c| c == name) {
                    s.push((v, args[j]));
                }
            }
            for v in &tvs {
                if !s.iter().any(|x| x.0 == *v) {
                    let w = self.copy_tv(*v);
                    new.push(w);
                    s.push((*v, self.t.tys.var(w)));
                }
            }
            let l: Vec<Ty> = lhs.iter().map(|t| self.t.tys.subst(*t, &s)).collect();
            let r = self.t.tys.subst(rhs, &s);
            let f = self.t.tys.fams.map.get_mut(&e.fam).unwrap();
            spans.insert((e.fam, f.eqs.len()), (inst.module, inst.span));
            f.eqs.push(Equation { tvs: new, lhs: l, rhs: r, after: vec![], kvars: vec![], more: vec![] });
        }
    }

    /// Checks modules `from..to`.
    fn program(&mut self, main: Option<VarId>, from: usize, to: usize) {
        let (a, z) = (self.h.mark(from), self.h.mark(to));
        self.families(a, z);
        self.check_kinds(from, to);
        self.data_types(a.cons..z.cons);
        self.class_types(a.classes..z.classes);
        self.find_eq_classes();
        self.instance_heads(a.insts..z.insts);
        let new = |v: &VarId| (a.vars..z.vars).contains(&v.0);
        let mut order: Vec<_> = self.h.sigs.iter().filter(|x| new(x.0)).map(|(v, t)| (*v, *t)).collect();
        order.sort_unstable_by_key(|(v, _)| *v);
        for (v, t) in order {
            // Local signatures may mention scoped variables; see `group`.
            if self.h.var(v).kind != VarKind::Local {
                self.module = self.h.var(v).module;
                let (s, _) = self.sigma(t);
                self.t.var_ty[v.0 as usize] = s;
            }
        }
        self.derived_contexts(a.insts..z.insts);
        self.foreign_types(a.foreigns as usize..z.foreigns as usize);
        let mut by_mod: Vec<Vec<GroupId>> = vec![Vec::new(); to];
        for g in &self.h.top[a.top as usize..z.top as usize] {
            let b = self.h.parts(*g)[0][0];
            by_mod[self.h.bind(b).module.0 as usize].push(*g);
        }
        let mut insts: Vec<Vec<InstId>> = vec![Vec::new(); to];
        for i in a.insts..z.insts {
            let inst = &self.h.insts[i as usize];
            if inst.class != ClassId::NONE {
                insts[inst.module.0 as usize].push(InstId(i));
            }
        }
        for m in from..to {
            self.module = ModId(m as u32);
            if self.twins {
                self.closed.clear();
            }
            for g in &by_mod[m] {
                self.group(*g);
            }
            for c in self.h.mark(m).classes..self.h.mark(m + 1).classes {
                self.default_methods(ClassId(c));
            }
            for i in &insts[m] {
                self.instance(*i);
            }
            if m + 1 == self.h.modules.len() {
                if let Some(v) = main {
                    // `main :: IO t`
                    let a = self.fresh();
                    let io = self.t.tys.con(self.h.known.io, &[a]);
                    let ty = self.t.var_ty[v.0 as usize];
                    let span = self.h.var(v).span;
                    let ty = match self.t.tys.node(ty) {
                        TyNode::Forall(vs, ps, b) if ps.len == 0 => {
                            let s: Vec<(TvId, Ty)> =
                                self.t.tys.list(vs).collect::<Vec<_>>().into_iter().map(|v| (v, self.fresh())).collect();
                            self.t.tys.subst(b, &s)
                        }
                        _ => ty,
                    };
                    if !matches!(self.t.tys.node(ty), TyNode::Forall(..)) {
                        self.expect(ty, io, span);
                    }
                }
            }
            self.finish_module();
            self.too_deep(Span::default());
        }
        self.one_way_types(a.syns as usize..z.syns as usize);
    }

    /// Only types that C understands can cross over to it.
    fn foreign_types(&mut self, new: std::ops::Range<usize>) {
        let h = self.h;
        for f in h.foreigns[new].iter().filter(|f| !f.prim) {
            let ty = self.t.var_ty[f.var.0 as usize];
            if ty.0 == NO_TY {
                continue;
            }
            let mut r = Reader { h, cons: &self.t.cons, tys: &mut self.t.tys, names: self.names };
            let bad = match f.entity.as_str() {
                "wrapper" => match r.wrapper(ty) {
                    Some(t) => r.signature(t).err(),
                    None => Some(ty),
                },
                _ => r.signature(ty).err(),
            };
            if let Some(t) = bad {
                self.module = h.var(f.var).module;
                let (t, span) = (self.show(t), h.var(f.var).span);
                self.err(span, format!("C cannot take or return a value of type `{t}'"));
            }
        }
    }

    /// The types of synonyms that are only patterns, as if they could build.
    fn one_way_types(&mut self, new: std::ops::Range<usize>) {
        for s in &self.h.syns[new] {
            if s.both || self.t.var_ty[s.matcher.0 as usize].0 == NO_TY {
                continue;
            }
            let t = self.zonk(self.t.var_ty[s.matcher.0 as usize]);
            let (mut vs, mut ps, body) = match self.t.tys.node(t) {
                TyNode::Forall(vs, ps, b) => (self.t.tys.list(vs).collect::<Vec<TvId>>(), self.t.tys.vec(ps), b),
                _ => (vec![], vec![], t),
            };
            let Some((scrut, r)) = self.t.tys.as_fun(body) else { continue };
            let TyNode::Con(_, args) = self.t.tys.node(r) else { continue };
            let args = self.t.tys.vec(args);
            let ct = &self.t.cons[s.con.0 as usize];
            let (sub, ex, ctx, fields) =
                (ct.univ.iter().copied().zip(args).collect::<Vec<_>>(), ct.ex.clone(), ct.ctx.clone(), ct.fields.clone());
            let fields: Vec<Ty> = fields.into_iter().map(|f| self.t.tys.subst(f, &sub)).collect();
            ps.extend(ctx.into_iter().map(|p| self.t.tys.subst(p, &sub)).collect::<Vec<_>>());
            vs.extend(ex);
            let f = self.t.tys.funcs(&fields, scrut);
            self.t.var_ty[s.builder.0 as usize] =
                if vs.is_empty() && ps.is_empty() { f } else { self.t.tys.forall(&vs, &ps, f) };
        }
    }

    fn data_types(&mut self, new: std::ops::Range<u32>) {
        for i in new {
            let c = &self.h.cons[i as usize];
            self.module = c.module;
            let tc = self.h.tycon(c.tycon);
            let mark = self.tvs.len();
            let mut univ = Vec::new();
            for s in &tc.vars {
                let v = self.new_tv(*s);
                self.tvs.push((*s, v));
                univ.push(v);
            }
            let mut ex_names = c.ex_vars.clone();
            if c.result.is_some() {
                // GADT signatures have variables of their own.
                self.tvs.truncate(mark);
                if ex_names.is_empty() {
                    for t in c.args.iter().chain(&c.ctx).chain(&c.result) {
                        self.free_names(*t, &mut Vec::new(), &mut ex_names);
                    }
                }
            }
            let mut ex = Vec::new();
            for s in ex_names {
                let v = self.new_tv(s);
                self.tvs.push((s, v));
                ex.push(v);
            }
            self.kind_scope.clear();
            if !c.kinds.is_empty() {
                let all: Vec<TvId> = self.tvs[mark..].iter().map(|x| x.1).collect();
                self.annotate(&c.kinds, &[], &all);
            }
            let fields: Vec<Ty> = c
                .args
                .iter()
                .map(|t| {
                    // `C :: (forall a. ...)` fields keep their quantifier.
                    self.ty(*t)
                })
                .collect();
            let mut ctx: Vec<Ty> = self.context(&c.ctx);
            let result = match c.result {
                None => {
                    let vs: Vec<Ty> = univ.iter().map(|v| self.t.tys.var(*v)).collect();
                    self.t.tys.con(c.tycon, &vs)
                }
                Some(r) => self.ty(r),
            };
            let mut fields = fields;
            let mut result = result;
            if c.result.is_some() {
                // Results that only use distinct variables are ordinary
                // constructors; rename those variables to the parameters.
                let args = match self.t.tys.node(result) {
                    TyNode::Con(_, l) => self.t.tys.vec(l),
                    _ => vec![],
                };
                while univ.len() < args.len() {
                    let v = self.new_tv(self.s_t);
                    univ.push(v);
                }
                let mut s = Vec::new();
                for (a, u) in args.iter().zip(&univ) {
                    let uv = self.t.tys.var(*u);
                    match self.t.tys.node(*a) {
                        TyNode::Var(v) if ex.contains(&v) && !s.iter().any(|(w, _)| *w == v) => {
                            s.push((v, uv));
                        }
                        _ => ctx.push(self.t.tys.eq(uv, *a)),
                    }
                }
                ex.retain(|v| !s.iter().any(|(w, _)| w == v));
                for f in fields.iter_mut().chain(&mut ctx) {
                    *f = self.t.tys.subst(*f, &s);
                }
                if !self.t.tys.tv_kinds.is_empty() {
                    for (v, u) in s.iter().map(|x| (x.0, Some(x.1))).chain(ex.iter().map(|v| (*v, None))) {
                        let Some(k) = self.t.tys.tv_kinds.get(&v).copied() else { continue };
                        let k = self.t.tys.subst(k, &s);
                        let w = match u.map(|u| self.t.tys.node(u)) {
                            Some(TyNode::Var(w)) => w,
                            _ => v,
                        };
                        self.t.tys.tv_kinds.insert(w, k);
                    }
                }
                let vs: Vec<Ty> = univ.iter().map(|v| self.t.tys.var(*v)).collect();
                result = self.t.tys.con(c.tycon, &vs);
            }
            self.tvs.truncate(mark);
            let f = self.t.tys.funcs(&fields, result);
            let all: Vec<TvId> = univ.iter().chain(&ex).copied().collect();
            let sigma = self.t.tys.forall(&all, &ctx, f);
            self.t.cons.push(ConTy { univ, ex, ctx, fields, result, sigma });
        }
    }

    /// The kinds of the types and classes that are new.
    fn decl_kinds(&mut self) {
        let h = self.h;
        if self.t.tys.any.is_none() {
            // Made here, as the checker keeps notes on every variable.
            let v = self.new_tv(self.s_t);
            self.t.tys.loose[v.0 as usize] = true;
            self.t.tys.any = Some(self.t.tys.var(v));
        }
        self.t.tys.lit_kinds = Some([h.known.natural, h.known.symbol].map(|c| self.t.tys.con(c, &[])).into());
        let (tycons, classes) = (self.t.tys.con_kinds.len(), self.t.tys.class_kinds.len());
        for i in self.t.tys.con_kinds.len()..h.tycons.len() {
            let c = &h.tycons[i];
            self.module = c.module;
            let mut own = Vec::new();
            let mut ps: Vec<Ty> = c.kinds.iter().map(|k| self.kind(*k, &mut own)).collect();
            if ps.len() < c.vars.len() {
                let any = self.t.tys.any();
                ps.resize(c.vars.len(), any);
            }
            let r = self.kind(c.kind, &mut own);
            self.t.tys.con_kinds.push((ps, r));
        }
        for i in self.t.tys.class_kinds.len()..h.classes.len() {
            let c = &h.classes[i];
            self.module = c.module;
            let mut own = Vec::new();
            let ps = c.kinds.iter().map(|k| self.kind(*k, &mut own)).collect();
            let r = self.constraint_kind();
            self.t.tys.class_kinds.push((ps, r));
        }
        for i in tycons..h.tycons.len() {
            if let Kind::Data(d) = h.tycons[i].kind {
                self.promoted_kind(i, d);
            }
        }
        self.infer_kinds(tycons, classes);
    }
    /// `':` is of kind `a -> [a] -> [a]`.
    fn promoted_kind(&mut self, i: usize, d: TyConId) {
        let h = self.h;
        let name = self.names.str(h.tycons[i].name).trim_start_matches('\'');
        let d = h.tycon(d);
        let Some(c) = d.cons.iter().map(|c| h.con(*c)).find(|c| self.names.str(c.name) == name) else { return };
        // The signature of a GADT's constructor has variables of its own.
        let mut names = if c.result.is_some() { vec![] } else { d.vars.clone() };
        names.extend(&c.ex_vars);
        if c.ex_vars.is_empty() && c.result.is_some() {
            c.args.iter().chain(&c.result).for_each(|t| self.free_names(*t, &mut Vec::new(), &mut names));
        }
        let own: Vec<(Sym, TvId)> = names.into_iter().map(|v| (v, self.new_tv(v))).collect();
        let (n, saved) = (self.errors.len(), std::mem::replace(&mut self.tvs, own.clone()));
        let ps: Vec<Ty> = c.args.iter().map(|t| self.ty(*t)).collect();
        let result = c.result.map(|t| self.ty(t));
        self.tvs = saved;
        if self.errors.len() > n || ps.iter().chain(&result).any(|p| self.t.tys.has_meta(*p)) {
            self.errors.truncate(n);
            return;
        }
        let ps = ps.into_iter().map(|p| self.plain_kind(p)).collect();
        let vs: Vec<Ty> = own.iter().take(d.vars.len()).map(|v| self.t.tys.var(v.1)).collect();
        let r = match result {
            Some(r) => self.plain_kind(r),
            None => self.t.tys.con(c.tycon, &vs),
        };
        self.t.tys.con_kinds[i] = (ps, r);
    }
    /// A type of `Data.Kind`, if that is there.
    fn kind_con(&mut self, name: &str) -> Ty {
        let is = |m: ModId| self.names.str(self.h.modules[m.0 as usize].name) == "Data.Kind";
        match self.h.tycons.iter().position(|c| self.names.str(c.name) == name && is(c.module)) {
            Some(c) => self.t.tys.con(TyConId(c as u32), &[]),
            None => self.t.tys.any(),
        }
    }
    pub fn type_kind(&mut self) -> Ty {
        if let Some(k) = self.t.tys.type_kind {
            return k;
        }
        let k = self.kind_con("Type");
        if Some(k) != self.t.tys.any {
            self.t.tys.type_kind = Some(k);
        }
        k
    }
    pub fn constraint_kind(&mut self) -> Ty {
        self.kind_con("Constraint")
    }
    /// The kind that a variable has where it is written.
    fn note_kind(&mut self, at: TId, s: Sym, v: TvId) {
        if self.h.var_kinds.is_empty() {
            return;
        }
        let Some(k) = self.h.var_kinds.get(&(at.0, s)).copied() else { return };
        if !self.t.tys.tv_kinds.contains_key(&v) {
            let n = self.tvs.len();
            let mut own = self.tvs.clone();
            own.append(&mut self.kind_scope);
            let k = self.kind(k, &mut own);
            self.kind_scope = own.split_off(n);
            if self.t.tys.any != Some(k) {
                self.t.tys.tv_kinds.insert(v, k);
            }
        }
    }
    /// A kind as a type. `own` are the kind variables that belong together.
    pub fn kind(&mut self, k: Kind, own: &mut Vec<(Sym, TvId)>) -> Ty {
        let t = match k {
            Kind::Unknown | Kind::Token => return self.t.tys.any(),
            Kind::Type => return self.type_kind(),
            Kind::Data(c) => {
                let any = self.t.tys.any();
                return self.t.tys.con(c, &vec![any; self.h.tycon(c).vars.len()]);
            }
            Kind::Rep(s) => return self.rep_kind(s),
            Kind::Of(t) => t,
        };
        let mut free = Vec::new();
        self.free_names(t, &mut Vec::new(), &mut free);
        for s in free {
            if !own.iter().any(|x| x.0 == s) {
                let v = self.new_tv(s);
                self.kind_names.insert(v);
                if self.h.inferred.contains(&(t.0, s)) {
                    self.t.tys.inferred.insert(v);
                }
                own.push((s, v));
            }
        }
        let (n, saved) = (self.errors.len(), std::mem::replace(&mut self.tvs, own.clone()));
        let k = self.ty(t);
        self.tvs = saved;
        if self.errors.len() > n || self.t.tys.has_meta(k) {
            self.errors.truncate(n);
            return self.t.tys.any();
        }
        self.plain_kind(k)
    }
    /// `TYPE r` for another `r` than `LiftedRep`, by the name of `r`. Such a kind is
    /// a literal, which no other kind is.
    fn rep_kind(&mut self, rep: Sym) -> Ty {
        let s = self.names.str(rep).chars().map(u32::from).collect();
        self.t.tys.lit(TyLit::Str(s))
    }
    /// `TYPE r` as `Type`, as one of the other representations or as unknown.
    fn plain_kind(&mut self, k: Ty) -> Ty {
        if let TyNode::Con(c, l) = self.t.tys.node(k) {
            match self.names.str(self.h.tycon(c).name) {
                "TYPE" if l.len == 1 => {
                    let mut r = self.t.tys.vec(l)[0];
                    if let TyNode::Con(_, l) = self.t.tys.node(r) {
                        if l.len == 1 {
                            r = self.t.tys.vec(l)[0];
                        }
                    }
                    let TyNode::Con(c, l) = self.t.tys.node(r) else { return self.t.tys.any() };
                    if l.len > 0 {
                        return self.t.tys.any();
                    }
                    return match self.names.str(self.h.tycon(c).name).trim_start_matches('\'') {
                        "Lifted" => self.type_kind(),
                        "Unlifted" => {
                            let s = self.names.intern("UnliftedRep");
                            self.rep_kind(s)
                        }
                        s => {
                            let s = s.to_string();
                            let s = self.names.intern(&s);
                            self.rep_kind(s)
                        }
                    };
                }
                "TYPE" | "CONSTRAINT" => return self.t.tys.any(),
                _ => {}
            }
        }
        let mut l = Vec::new();
        self.t.tys.map_children(k, &mut |_, c| {
            l.push(c);
            c
        });
        let l: Vec<(Ty, Ty)> = l.into_iter().map(|c| (c, self.plain_kind(c))).collect();
        let mut l = l.into_iter();
        self.t.tys.map_children(k, &mut |_, c| l.next().map_or(c, |x| x.1))
    }
    /// Notes the kinds of an instance's variables: those that are written and
    /// those that follow from classes in the context.
    fn annotate(&mut self, kinds: &[(Sym, Kind)], ctx: &[TId], tvs: &[TvId]) -> Vec<(Sym, TvId)> {
        let h = self.h;
        let mut own: Vec<(Sym, TvId)> = tvs.iter().map(|v| (self.t.tys.tv_names[v.0 as usize], *v)).collect();
        own.append(&mut self.kind_scope);
        let set = |me: &mut Self, s: Sym, k: Ty| {
            let v = tvs.iter().find(|v| me.t.tys.tv_names[v.0 as usize] == s);
            if let (Some(v), false) = (v, me.t.tys.any == Some(k)) {
                me.t.tys.tv_kinds.entry(*v).or_insert(k);
            }
        };
        for (s, k) in kinds {
            let k = self.kind(*k, &mut own);
            set(self, *s, k);
        }
        for t in ctx {
            let HTy::App(f, l) = h.tys[t.0 as usize] else { continue };
            let HTy::Class(c) = h.tys[f.0 as usize] else { continue };
            let ps = self.t.tys.class_kinds[c.0 as usize].0.clone();
            for (a, k) in h.list(l).zip(ps) {
                if let HTy::Var(s) = h.tys[a.0 as usize] {
                    set(self, s, k);
                }
            }
        }
        self.kind_scope = own.split_off(tvs.len());
        self.kind_scope.clone()
    }

    fn class_types(&mut self, new: std::ops::Range<u32>) {
        for i in new {
            let c = &self.h.classes[i as usize];
            self.module = c.module;
            let mut tvs = Vec::new();
            for s in &c.vars {
                let v = self.new_tv(*s);
                self.tvs.push((*s, v));
                tvs.push(v);
            }
            let kinds = self.t.tys.class_kinds[i as usize].0.clone();
            for (v, k) in tvs.iter().zip(kinds) {
                if self.t.tys.any != Some(k) {
                    self.t.tys.tv_kinds.insert(*v, k);
                }
            }
            let mut ks = Vec::new();
            for k in self.t.tys.class_kinds[i as usize].0.clone() {
                self.t.tys.free_vars(k, &mut ks);
            }
            ks.retain(|k| self.kind_names.contains(k));
            // In `class C (a :: k)` the `k` of a method is that of the class.
            let named = self.named(&ks);
            self.tvs.splice(0..0, named);
            let supers: Vec<Ty> = self.context(&c.supers);
            let (eqs, supers) = supers.into_iter().partition(|p| matches!(self.t.tys.node(*p), TyNode::Eq(..)));
            let methods: Vec<Ty> = c.sigs.iter().map(|t| self.sigma(*t).0).collect();
            // What an instance is for may say the kinds in its methods.
            if tvs.iter().any(|v| self.t.tys.tv_kinds.get(v).is_some_and(|k| self.t.tys.has_var(*k))) {
                methods.iter().for_each(|m| self.sigma_kinds(*m));
            }
            let defaults: Vec<Option<Ty>> = c.default_sigs.iter().map(|t| t.map(|t| self.sigma(t).0)).collect();
            self.tvs.clear();
            if let (Some(v), false) = (tvs.first(), ks.is_empty()) {
                self.t.tys.kind_args.insert(*v, ks);
            }
            let vs: Vec<Ty> = tvs.iter().map(|v| self.t.tys.var(*v)).collect();
            let pred = self.t.tys.dict(ClassId(i), &vs);
            for (m, t) in c.methods.iter().zip(&methods) {
                // Not joined with the method's own quantifier: the dictionary
                // argument comes between the two.
                let s = self.t.tys.forall(&tvs, &[pred], *t);
                self.t.var_ty[m.0 as usize] = s;
            }
            for (b, t) in c.defaults.iter().zip(&defaults) {
                if let (Some(b), Some(t)) = (b, t) {
                    let BindKind::Fun(v, _) = self.h.bind(*b).kind else { unreachable!() };
                    self.t.var_ty[v.0 as usize] = self.t.tys.forall(&tvs, &[pred], *t);
                }
            }
            self.t.classes.push(ClassTy { tvs, supers, eqs, defaults, methods });
        }
    }

    fn instance_heads(&mut self, new: std::ops::Range<u32>) {
        for i in new {
            let inst = &self.h.insts[i as usize];
            self.module = inst.module;
            let mut free = Vec::new();
            for t in inst.args.iter().chain(&inst.ctx) {
                self.free_names(*t, &mut Vec::new(), &mut free);
            }
            let mut tvs = Vec::new();
            for s in free {
                let v = self.new_tv(s);
                self.tvs.push((s, v));
                tvs.push(v);
            }
            self.kind_scope.clear();
            let args: Vec<Ty> = inst.args.iter().map(|t| self.ty(*t)).collect();
            self.span = inst.span;
            let ctx: Vec<Ty> = self.context(&inst.ctx);
            let kvars = self.annotate(&inst.kinds, &inst.ctx, &tvs);
            let mut own: Vec<(Sym, TvId)> = self.tvs.iter().chain(&kvars).copied().collect();
            let kinds: Vec<(u32, Ty)> = inst.head_kinds.iter().map(|(i, k)| (*i, self.kind(*k, &mut own))).collect();
            let via = inst.via.map(|t| self.ty(t));
            self.tvs.clear();
            let dicts = self.dict_vars(&ctx);
            self.t.inst_tys.push(InstTy { tvs, ctx, args, dicts, supers: vec![], rep: None, via, kinds });
            if inst.class != ClassId::NONE {
                let want = self.h.class(inst.class).vars.len();
                if want != inst.args.len() {
                    self.err(inst.span, "wrong number of arguments in instance head");
                } else {
                    self.add_instance(InstId(i));
                }
            }
        }
    }

    /// Dictionary parameters for the constraints that have evidence.
    pub fn dict_vars(&mut self, preds: &[Ty]) -> Vec<DictVar> {
        let mut out = Vec::new();
        for p in preds {
            if self.t.tys.has_ev(*p) {
                self.t.dict_ty.push(*p);
                out.push(DictVar(self.t.dict_ty.len() as u32 - 1));
            }
        }
        out
    }

    /// Class variables replaced by the instance's types.
    pub fn class_subst(&self, i: InstId) -> Vec<(TvId, Ty)> {
        let tvs = &self.t.classes[self.h.insts[i.0 as usize].class.0 as usize].tvs;
        tvs.iter().copied().zip(self.t.inst_tys[i.0 as usize].args.iter().copied()).collect()
    }

    /// The variables of a signature by name. Quantifiers inside of synonyms come after
    /// those that are written, and may have the same names.
    fn named(&self, tvs: &[TvId]) -> Vec<(Sym, TvId)> {
        tvs.iter().rev().map(|v| (self.t.tys.tv_names[v.0 as usize], *v)).collect()
    }

    fn default_methods(&mut self, c: ClassId) {
        for (i, b) in self.h.class(c).defaults.iter().enumerate() {
            let Some(b) = b else { continue };
            let ct = &self.t.classes[c.0 as usize];
            let (tvs, m) = (ct.tvs.clone(), ct.defaults[i].unwrap_or(ct.methods[i]));
            let pred = self.class_pred(c);
            let dicts = self.dict_vars(&[pred]);
            self.method(*b, Abs { tvs, dicts }, &[pred], m);
        }
    }
    pub fn class_pred(&mut self, c: ClassId) -> Ty {
        let vs: Vec<Ty> =
            self.t.classes[c.0 as usize].tvs.clone().iter().map(|v| self.t.tys.var(*v)).collect();
        self.t.tys.dict(c, &vs)
    }

    fn instance(&mut self, i: InstId) {
        let inst = &self.h.insts[i.0 as usize];
        let it = &self.t.inst_tys[i.0 as usize];
        let (tvs, dicts, ctx) = (it.tvs.clone(), it.dicts.clone(), it.ctx.clone());
        // Superclasses, and the represented type's dictionary.
        let s = self.class_subst(i);
        let saved = self.enter(&tvs, &dicts, &ctx);
        let ct = &self.t.classes[inst.class.0 as usize];
        let (supers, eqs) = (ct.supers.clone(), ct.eqs.clone());
        for p in eqs {
            let p = self.t.tys.subst(p, &s);
            self.want(p, inst.span);
        }
        let mut evs = Vec::new();
        for p in supers {
            let p = self.t.tys.subst(p, &s);
            evs.push(self.want(p, inst.span));
        }
        self.t.inst_tys[i.0 as usize].supers = evs;
        if inst.via_newtype {
            if let Some(p) = self.rep_pred(i) {
                let ev = self.want(p, inst.span);
                self.t.inst_tys[i.0 as usize].rep = Some((p, ev));
            }
            if let Some(via) = self.t.inst_tys[i.0 as usize].via {
                self.want_via(i, via, inst.span);
            }
        }
        self.leave(saved);
        for (k, b) in inst.methods.iter().enumerate() {
            let Some(b) = b else { continue };
            let m = self.t.classes[inst.class.0 as usize].methods[k];
            let m = self.with_head_kinds(m, &s, &self.t.inst_tys[i.0 as usize].kinds.clone());
            let m = self.t.tys.subst(m, &s);
            let abs = Abs { tvs: tvs.clone(), dicts: dicts.clone() };
            self.method(*b, abs, &ctx, m);
        }
    }

    /// Checks a method body: `outer` is the class or instance abstraction.
    fn method(&mut self, b: BindId, outer: Abs, preds: &[Ty], sigma: Ty) {
        let BindKind::Fun(v, ms) = self.h.bind(b).kind else { unreachable!() };
        let saved = self.enter(&outer.tvs, &outer.dicts, preds);
        let mark = self.tvs.len();
        self.tvs.extend(self.named(&outer.tvs));
        // The same method type is checked once for each instance, so its
        // variables have to be fresh.
        let sigma = self.freshen(sigma);
        let inner = self.fun_sigma(ms, sigma, false, self.h.var(v).span);
        self.tvs.truncate(mark);
        self.leave(saved);
        self.t.abs.insert(b, vec![outer, inner]);
        let tvs = self.t.abs[&b][0].tvs.clone();
        self.t.var_ty[v.0 as usize] = self.t.tys.forall(&tvs, preds, sigma);
    }
    /// In `(f -> v)` with `f :: T -> forall a. U a` the variable is polymorphic. Results
    /// have their quantifiers in front, so those that nothing settled are put back.
    fn view_result(&mut self, e: EId, p: PId, scrutinee: Ty, r: Ty) -> Ty {
        let (HExpr::Var(f), HPat::Var(_)) = (self.h.exprs[e.0 as usize], self.h.pats[p.0 as usize]) else { return r };
        let Some(sigma) = self.t.var_ty.get(f.0 as usize).copied().filter(|t| t.0 != NO_TY) else { return r };
        let TyNode::Forall(vs, ..) = self.t.tys.node(sigma) else { return r };
        let vs = self.t.tys.vec(vs);
        let steps = match self.t.insts.get(&e) {
            Some(l) if l.iter().all(|s| s.evs.is_empty()) => l,
            _ => return r,
        };
        let behind = |v: &TvId| self.t.tys.behind.get(v).is_some_and(|n| *n > 0);
        let late: Vec<(Ty, TvId)> = steps[0].tys.iter().copied().zip(vs).filter(|x| behind(&x.1)).collect();
        let mut outer = Vec::new();
        self.free_metas(scrutinee, &mut outer);
        let mut tvs = Vec::new();
        for (t, v) in late {
            let t = self.zonk(t);
            let TyNode::Meta(m) = self.t.tys.node(t) else { continue };
            if outer.contains(&m) {
                continue;
            }
            let w = self.copy_tv(v);
            self.t.tys.behind.remove(&w);
            if let Some(k) = self.t.tys.meta_kinds.get(&m).copied() {
                let k = self.zonk(k);
                self.t.tys.tv_kinds.insert(w, k);
                if self.t.tys.has_meta(k) {
                    self.open_kinds.push(w);
                }
            }
            self.tv_level[w.0 as usize] = self.level + 1;
            self.t.metas[m as usize].sol = Some(self.t.tys.var(w));
            tvs.push(w);
        }
        if tvs.is_empty() {
            return r;
        }
        let r = self.zonk(r);
        self.t.view_tvs.insert(p, tvs.clone());
        self.quantify(tvs, vec![], r)
    }
    fn freshen(&mut self, sigma: Ty) -> Ty {
        let TyNode::Forall(vs, ps, b) = self.t.tys.node(sigma) else { return sigma };
        let vs = self.t.tys.vec(vs);
        let mut s = Vec::new();
        let mut ws = Vec::new();
        for v in vs {
            let w = self.copy_tv(v);
            s.push((v, self.t.tys.var(w)));
            ws.push(w);
        }
        let ps: Vec<Ty> = self.t.tys.vec(ps).into_iter().map(|p| self.t.tys.subst(p, &s)).collect();
        let b = self.t.tys.subst(b, &s);
        self.t.tys.forall(&ws, &ps, b)
    }

    /// Makes `tvs` skolems of a new level with `preds` as givens.
    pub fn enter(&mut self, tvs: &[TvId], dicts: &[DictVar], preds: &[Ty]) -> ScopeId {
        self.level += 1;
        for v in tvs {
            self.tv_level[v.0 as usize] = self.level;
        }
        let saved = self.scope;
        self.push_givens(dicts, preds);
        saved
    }
    pub fn leave(&mut self, saved: ScopeId) {
        self.level -= 1;
        self.set_scope(saved);
    }

    /// Checks equations against a polymorphic type, whose own variables become
    /// the skolems.
    fn fun_sigma(&mut self, ms: List<MatchId>, sigma: Ty, scoped: bool, span: Span) -> Abs {
        let (tvs, preds, body) = match self.t.tys.node(sigma) {
            TyNode::Forall(vs, ps, b) => (self.t.tys.vec(vs), self.t.tys.vec(ps), b),
            _ => (vec![], vec![], sigma),
        };
        let dicts = self.dict_vars(&preds);
        let mark = self.wanted.len();
        let saved = self.enter(&tvs, &dicts, &preds);
        let names = self.tvs.len();
        if scoped {
            self.tvs.extend(self.named(&tvs));
        }
        self.fun(ms, Some(body), span);
        self.tvs.truncate(names);
        self.leave(saved);
        self.solve_from(mark);
        Abs { tvs, dicts }
    }

    // ----- bindings -----

    fn group(&mut self, g: GroupId) {
        let parts = self.h.parts(g);
        let mut scoped = Vec::new();
        for b in parts.iter().flatten() {
            let mut vs = Vec::new();
            match self.h.bind(*b).kind {
                BindKind::Fun(v, _) => vs.push(v),
                BindKind::Pat(p, _) => self.pat_vars(p, &mut vs),
            }
            for v in vs {
                let Some(t) = self.h.sigs.get(&v) else { continue };
                if self.t.var_ty[v.0 as usize].0 == NO_TY {
                    let (s, _) = self.sigma(*t);
                    self.t.var_ty[v.0 as usize] = s;
                }
                if matches!(self.h.tys[t.0 as usize], HTy::Forall(..)) {
                    scoped.push(v);
                }
            }
        }
        for part in &parts {
            if let [b] = part[..] {
                if let BindKind::Fun(v, ms) = self.h.bind(b).kind {
                    let s = self.t.var_ty[v.0 as usize];
                    if s.0 != NO_TY {
                        let abs = self.fun_sigma(ms, s, scoped.contains(&v), self.h.var(v).span);
                        self.t.abs.insert(b, vec![abs]);
                        continue;
                    }
                }
            }
            self.infer_part(part);
            part.iter().for_each(|b| self.selector_type(*b));
        }
    }

    fn pat_vars(&self, p: PId, out: &mut Vec<VarId>) {
        match self.h.pats[p.0 as usize] {
            HPat::Var(v) => out.push(v),
            HPat::As(v, p) => {
                out.push(v);
                self.pat_vars(p, out);
            }
            HPat::Con(_, l) => self.h.list(l).for_each(|p| self.pat_vars(p, out)),
            HPat::Lazy(p) | HPat::Bang(p) | HPat::Sig(p, _) | HPat::View(_, p) => self.pat_vars(p, out),
            HPat::Wild | HPat::Lit(..) => {}
        }
    }

    /// The selector of a field with a type that has quantifiers: these come in the order in
    /// which they are written, as the code that is made for it has them.
    fn selector_type(&mut self, b: BindId) {
        let h = self.h;
        let BindKind::Fun(v, _) = h.bind(b).kind else { return };
        let VarKind::Selector(tc) = h.var(v).kind else { return };
        let at = h.tycon(tc).cons.iter().find_map(|c| Some((*c, h.con(*c).fields.iter().position(|f| *f == v)?)));
        let Some((c, i)) = at else { return };
        let ct = &self.t.cons[c.0 as usize];
        let (tvs, result, field) = (ct.univ.clone(), ct.result, ct.fields[i]);
        if let TyNode::Forall(..) = self.t.tys.node(field) {
            let t = self.func_to(result, field);
            self.t.var_ty[v.0 as usize] = self.quantify(tvs, vec![], t);
        }
    }

    fn infer_part(&mut self, part: &[BindId]) {
        let mark = self.wanted.len();
        self.level += 1;
        let mut binders = Vec::new();
        let mut restricted = false;
        for b in part {
            match self.h.bind(*b).kind {
                BindKind::Fun(v, ms) => {
                    if self.t.var_ty[v.0 as usize].0 == NO_TY {
                        self.t.var_ty[v.0 as usize] = self.fresh();
                        binders.push(v);
                    }
                    // One with errors may have no equations.
                    restricted |= ms.len > 0 && !self.h.syn_of.contains_key(&v) && self.h.matches[self.h.nth(ms, 0).0 as usize].pats.is_empty();
                }
                BindKind::Pat(p, _) => {
                    let mut vs = Vec::new();
                    self.pat_vars(p, &mut vs);
                    for v in vs {
                        if self.t.var_ty[v.0 as usize].0 == NO_TY {
                            self.t.var_ty[v.0 as usize] = self.fresh();
                        }
                    }
                }
            }
        }
        let has_pat = part.iter().any(|b| matches!(self.h.bind(*b).kind, BindKind::Pat(..)));
        for b in part {
            match self.h.bind(*b).kind {
                BindKind::Fun(v, ms) => {
                    let t = self.t.var_ty[v.0 as usize];
                    self.fun(ms, Some(t), self.h.var(v).span);
                }
                BindKind::Pat(p, r) => {
                    let mut inner = p;
                    while let HPat::Bang(q) = self.h.pats[inner.0 as usize] {
                        inner = q;
                    }
                    if let HPat::Var(v) = self.h.pats[inner.0 as usize] {
                        let t = self.t.var_ty[v.0 as usize];
                        if matches!(self.t.tys.node(t), TyNode::Forall(..)) {
                            self.t.pat_ty[p.0 as usize] = t;
                            self.rhs(r, t);
                            continue;
                        }
                    }
                    let t = self.fresh();
                    self.pat(p, t);
                    self.rhs(r, t);
                }
            }
        }
        self.level -= 1;
        self.solve_from(mark);
        if self.level == 0 {
            while self.guess(mark) {
                self.solve_from(mark);
            }
        } else {
            // What uses it may tell more about the types that patterns inside left open.
            for i in mark..self.wanted.len() {
                let w = &self.wanted[i];
                if self.closed_level(w.scope) > self.level && matches!(self.t.tys.node(w.pred), TyNode::Eq(..)) {
                    self.demote_wanted(w.pred);
                }
            }
        }
        if let ([b], true) = (part, has_pat) {
            self.pattern_parts(*b, mark);
        }
        if has_pat || part.iter().any(|b| self.h.mono.contains(b)) {
            // Pattern bindings stay monomorphic, and with MonoLocalBinds also
            // functions that use variables from outside.
            for b in part {
                let mut vs = Vec::new();
                match self.h.bind(*b).kind {
                    BindKind::Fun(v, _) => vs.push(v),
                    BindKind::Pat(p, _) => self.pat_vars(p, &mut vs),
                }
                for v in vs {
                    self.demote(self.t.var_ty[v.0 as usize]);
                }
            }
            for i in mark..self.wanted.len() {
                self.demote_wanted(self.wanted[i].pred);
            }
            return;
        }
        // The prompt has no monomorphism restriction.
        let module = &self.h.modules[self.module.0 as usize];
        restricted &= !module.repl && !module.general;
        if restricted {
            for i in mark..self.wanted.len() {
                self.demote_wanted(self.wanted[i].pred);
            }
        }
        // Generalise over what is only reachable from here.
        let mut metas = Vec::new();
        for v in &binders {
            let t = self.zonk(self.t.var_ty[v.0 as usize]);
            self.t.var_ty[v.0 as usize] = t;
            self.free_metas(t, &mut metas);
        }
        metas.retain(|m| self.t.metas[*m as usize].level > self.level);
        let mut preds = Vec::new();
        let mut rest = Vec::new();
        if !restricted {
            // A constraint of several types ties their variables together.
            loop {
                let n = metas.len();
                for i in mark..self.wanted.len() {
                    let p = self.zonk(self.wanted[i].pred);
                    let mut ms = Vec::new();
                    self.free_metas(p, &mut ms);
                    if ms.len() > 1 && ms.iter().any(|m| metas.contains(m)) {
                        ms.retain(|m| self.t.metas[*m as usize].level > self.level && !metas.contains(m));
                        metas.extend(ms);
                    }
                }
                if metas.len() == n {
                    break;
                }
            }
            for w in self.wanted.split_off(mark) {
                let p = self.zonk(w.pred);
                let mut ms = Vec::new();
                self.free_metas(p, &mut ms);
                if ms.iter().any(|m| metas.contains(m)) {
                    preds.push((p, w));
                } else {
                    // Not determined by the type: outer uses or defaulting decide.
                    self.demote_wanted(p);
                    rest.push(w);
                }
            }
        }
        if metas.is_empty() && preds.is_empty() {
            self.wanted.extend(rest);
            return;
        }
        let mut tvs = Vec::new();
        for (i, m) in metas.iter().enumerate() {
            let name = self.letter(i);
            let v = self.new_tv(name);
            self.tv_level[v.0 as usize] = self.level + 1;
            let t = self.t.tys.var(v);
            self.t.metas[*m as usize].sol = Some(t);
            tvs.push(v);
        }
        for (p, _) in preds.iter_mut() {
            *p = self.zonk(*p);
        }
        let quantified = self.minimal(preds.iter().map(|p| p.0).collect());
        let dicts = self.dict_vars(&quantified);
        let saved = self.scope;
        self.push_givens(&dicts, &quantified);
        for (p, w) in preds {
            match self.by_given(p) {
                // An equality is given as it is, and leaves no evidence.
                None if matches!(self.t.tys.node(p), TyNode::Eq(..)) => {}
                Some(ev) => self.t.evs[w.ev.0 as usize] = Ev::Same(ev),
                None => rest.push(w),
            }
        }
        self.set_scope(saved);
        for v in &binders {
            let t = self.zonk(self.t.var_ty[v.0 as usize]);
            self.t.var_ty[v.0 as usize] = self.t.tys.forall(&tvs, &quantified, t);
        }
        for b in part {
            self.t.abs.insert(*b, vec![Abs { tvs: tvs.clone(), dicts: dicts.clone() }]);
        }
        self.wanted.extend(rest);
    }

    /// `(x, n) = e`: types in `x` that nothing says anything about are left to the uses of
    /// `x`, as in `x = fst e`. Those with constraints stay as they are.
    fn pattern_parts(&mut self, b: BindId, mark: usize) {
        let BindKind::Pat(p, _) = self.h.bind(b).kind else { return };
        if matches!(self.h.pats[p.0 as usize], HPat::Var(_) | HPat::Bang(_) | HPat::Lazy(_) | HPat::Sig(..)) {
            return;
        }
        // `ghci'r@(Results x) = run action`: an action was run, so `x` has one type only.
        if self.h.modules[self.module.0 as usize].repl && matches!(self.h.pats[p.0 as usize], HPat::As(..)) {
            return;
        }
        let (mut metas, mut tied, mut vs) = (Vec::new(), Vec::new(), Vec::new());
        self.free_metas(self.t.pat_ty[p.0 as usize], &mut metas);
        metas.retain(|m| self.t.metas[*m as usize].level > self.level);
        if metas.is_empty() {
            return;
        }
        for i in mark..self.wanted.len() {
            self.free_metas(self.wanted[i].pred, &mut tied);
        }
        self.pat_vars(p, &mut vs);
        let mut used = Vec::new();
        for v in &vs {
            let t = self.zonk(self.t.var_ty[v.0 as usize]);
            if matches!(self.t.tys.node(t), TyNode::Forall(..)) {
                return;
            }
            self.free_metas(t, &mut used);
        }
        metas.retain(|m| used.contains(m) && !tied.contains(m));
        if metas.is_empty() {
            return;
        }
        let mut tvs = Vec::new();
        for (i, m) in metas.iter().enumerate() {
            let name = self.letter(i);
            let v = self.new_tv(name);
            self.tv_level[v.0 as usize] = self.level + 1;
            self.t.metas[*m as usize].sol = Some(self.t.tys.var(v));
            tvs.push(v);
        }
        for v in &vs {
            let t = self.zonk(self.t.var_ty[v.0 as usize]);
            self.t.var_ty[v.0 as usize] = self.t.tys.forall(&tvs, &[], t);
        }
        self.t.abs.insert(b, vec![Abs { tvs, dicts: Vec::new() }]);
    }

    pub fn letter(&mut self, i: usize) -> Sym {
        let c = (b'a' + (i % 26) as u8) as char;
        let s = if i < 26 { c.to_string() } else { format!("{c}{}", i / 26) };
        self.names.intern(&s)
    }
    /// Moves a type's metavariables to the current level, so that they are not
    /// generalised here.
    fn demote(&mut self, t: Ty) {
        let mut ms = Vec::new();
        self.free_metas(t, &mut ms);
        for m in ms {
            let l = &mut self.t.metas[m as usize].level;
            *l = (*l).min(self.level);
        }
    }
    /// The same for a constraint. An unknown type next to the `a` of a `forall a` around the
    /// place stays inside, as it may be `a`.
    fn demote_wanted(&mut self, p: Ty) {
        let p = self.zonk(p);
        let (mut ms, mut vs) = (Vec::new(), Vec::new());
        self.free_metas(p, &mut ms);
        if ms.is_empty() {
            return;
        }
        self.t.tys.free_vars(p, &mut vs);
        let level = vs.iter().map(|v| self.tv_level[v.0 as usize]).max().unwrap_or(0).max(self.level);
        for m in ms {
            let l = &mut self.t.metas[m as usize].level;
            *l = (*l).min(level);
        }
    }
    pub fn free_metas(&self, t: Ty, out: &mut Vec<u32>) {
        if !self.t.tys.has_meta(t) {
            return;
        }
        match self.t.tys.node(t) {
            TyNode::Meta(m) => match self.t.metas[m as usize].sol {
                Some(s) => self.free_metas(s, out),
                None if !out.contains(&m) => out.push(m),
                None => {}
            },
            TyNode::Con(_, l) | TyNode::Dict(_, l) | TyNode::Fam(_, l) => self.t.tys.list(l).for_each(|t| self.free_metas(t, out)),
            TyNode::App(a, b) | TyNode::Eq(a, b) => {
                self.free_metas(a, out);
                self.free_metas(b, out);
            }
            TyNode::Forall(_, ps, b) => {
                self.t.tys.list(ps).for_each(|t| self.free_metas(t, out));
                self.free_metas(b, out);
            }
            TyNode::Var(_) | TyNode::Lit(_) => {}
        }
    }

    // ----- functions and alternatives -----

    /// Splits a function type, inventing parts that are not known yet.
    fn split_fun(&mut self, t: Ty, span: Span) -> Option<(Ty, Ty)> {
        let t = self.head(t);
        if let Some(r) = self.t.tys.as_fun(t) {
            return Some(r);
        }
        match self.shape(t).1 {
            TyNode::Con(..) | TyNode::Var(_) | TyNode::Forall(..) | TyNode::Dict(..) | TyNode::Eq(..) | TyNode::Lit(_) => {
                let t = self.shape(t).0;
                self.t.tys.as_fun(t)
            }
            TyNode::Meta(_) | TyNode::App(..) | TyNode::Fam(..) => {
                let (a, b) = (self.fresh(), self.fresh());
                let f = self.t.tys.func(a, b);
                self.span = span;
                self.unify(t, f).then_some((a, b))
            }
        }
    }

    fn fun(&mut self, ms: List<MatchId>, want: Option<Ty>, span: Span) {
        let Some(first) = self.h.list(ms).next() else { return };
        self.span = span;
        let n = self.h.matches[first.0 as usize].pats.len;
        let mut t = want.unwrap_or_else(|| self.fresh());
        let mut args = Vec::new();
        for _ in 0..n {
            match self.split_fun(t, span) {
                Some((a, r)) => {
                    args.push(a);
                    t = r;
                }
                None => {
                    let s = self.show(t);
                    let m = format!("the equations have {n} arguments, but the type `{s}' has only {}", args.len());
                    return self.err(span, m);
                }
            }
        }
        for m in self.h.list(ms) {
            self.match_(m, &args, t);
        }
    }

    fn match_(&mut self, m: MatchId, args: &[Ty], res: Ty) {
        let m = self.h.matches[m.0 as usize];
        let (scope, level) = (self.scope, self.level);
        let mark = self.tvs.len();
        for (p, a) in self.h.list(m.pats).zip(args) {
            self.pat(p, *a);
        }
        self.rhs(m.rhs, res);
        self.tvs.truncate(mark);
        self.set_scope(scope);
        self.level = level;
    }

    fn rhs(&mut self, r: RId, res: Ty) {
        let r = self.h.rhss[r.0 as usize];
        for g in self.h.list(r.wheres) {
            self.group(g);
        }
        for (g, e) in self.h.guards(r) {
            let (scope, level) = (self.scope, self.level);
            let mark = self.tvs.len();
            for s in self.h.list(g) {
                match self.h.stmts[s.0 as usize] {
                    HStmt::Guard(e) => {
                        self.expr(e, Some(self.k.bool));
                    }
                    HStmt::Let(gs) => self.h.list(gs).for_each(|g| self.group(g)),
                    HStmt::Bind(p, e) => {
                        let t = self.expr(e, None);
                        self.pat(p, t);
                    }
                }
            }
            self.check_sigma(e, res);
            self.tvs.truncate(mark);
            self.set_scope(scope);
            self.level = level;
        }
    }

    // ----- patterns -----

    fn pat(&mut self, p: PId, mut t: Ty) {
        self.t.pat_ty[p.0 as usize] = t;
        let (whole, span) = (p, self.h.pspans[p.0 as usize]);
        if let Some(a) = self.asked(t) {
            self.t.pat_ty[p.0 as usize] = self.t.tys.con(self.h.known.t_required, &[a]);
            let have = self.type_pat(p, a);
            return self.expect(have, a, span);
        }
        if self.h.pat_types.contains_key(&p) {
            return self.err(span, "a type is matched here, but the argument is a value");
        }
        if matches!(self.h.pats[p.0 as usize], HPat::Con(..) | HPat::Lit(..)) {
            let h = self.head(t);
            if let TyNode::Forall(..) = self.t.tys.node(h) {
                let mut steps = Vec::new();
                t = self.steps(h, span, &mut steps);
                self.t.pat_insts.insert(p, (steps, t));
            }
        }
        match self.h.pats[p.0 as usize] {
            HPat::Wild => {}
            HPat::Var(v) => self.bind_var(v, t, span),
            HPat::As(v, p) => {
                self.bind_var(v, t, span);
                self.pat(p, t);
            }
            HPat::Lazy(p) | HPat::Bang(p) => self.pat(p, t),
            HPat::Sig(p, s) => {
                self.bind_types(s);
                let s = self.ty(s);
                let h = self.head(t);
                // `\(f :: Int -> Int) -> ...` for an argument that is `forall a. a -> a`.
                if matches!(self.t.tys.node(h), TyNode::Forall(..)) && !matches!(self.t.tys.node(s), TyNode::Forall(..)) {
                    let mut steps = Vec::new();
                    t = self.steps(h, span, &mut steps);
                    self.t.pat_insts.insert(whole, (steps, t));
                }
                self.expect(t, s, span);
                self.pat(p, s);
            }
            HPat::View(e, p) => {
                let f = self.expr(e, None);
                match self.split_fun(f, span) {
                    Some((a, r)) => {
                        self.expect(t, a, span);
                        let r = self.view_result(e, p, t, r);
                        self.pat(p, r);
                    }
                    None => self.err(span, "a view pattern needs a function"),
                }
            }
            HPat::Lit(l, _) => {
                let kind = self.lit_kind(l);
                match kind {
                    LitKind::Mono(k) => self.expect(k, t, span),
                    LitKind::Over(c) if c == self.h.known.c_is_string && self.is_list(t) => self.expect(self.k.string, t, span),
                    LitKind::Over(cls) => {
                        let num = self.want_class(cls, t, span);
                        let eq = self.want_class(self.h.known.c_eq, t, span);
                        self.t.pat_ev.insert(p, (num, eq));
                    }
                }
            }
            HPat::Con(c, l) => {
                let ct = &self.t.cons[c.0 as usize];
                let (univ, ex, ctx, fields, result) =
                    (ct.univ.clone(), ct.ex.clone(), ct.ctx.clone(), ct.fields.clone(), ct.result);
                let mut s: Vec<(TvId, Ty)> = Vec::with_capacity(univ.len() + ex.len());
                for u in univ {
                    s.push((u, self.fresh()));
                }
                let inst: Vec<Ty> = s.iter().map(|x| x.1).collect();
                let r = self.t.tys.subst(result, &s);
                self.expect(r, t, span);
                let mut abs = Abs::default();
                if !ex.is_empty() || !ctx.is_empty() {
                    // The rest of the alternative sees the hidden types.
                    self.level += 1;
                    for v in ex {
                        let w = self.copy_tv(v);
                        s.push((v, self.t.tys.var(w)));
                        abs.tvs.push(w);
                    }
                    let mut ctx: Vec<Ty> = ctx.into_iter().map(|p| self.t.tys.subst(p, &s)).collect();
                    if !self.t.tys.tv_kinds.is_empty() {
                        self.hidden_in_kinds(&s, abs.tvs.len(), &mut ctx);
                    }
                    abs.dicts = self.dict_vars(&ctx);
                    self.push_givens(&abs.dicts, &ctx);
                }
                if let Some(ts) = self.h.pat_tys.get(&p) {
                    if ts.len() > s.len() {
                        self.err(span, "too many type arguments for the constructor");
                    }
                    for (t, (_, have)) in ts.iter().zip(s.clone()) {
                        self.bind_types(*t);
                        let t = self.ty(*t);
                        self.expect(have, t, span);
                    }
                }
                self.t.con_pats.insert(p, (inst, abs));
                for (q, f) in self.h.list(l).zip(fields) {
                    let f = self.t.tys.subst(f, &s);
                    self.pat(q, f);
                }
            }
        }
    }
    /// Unknown type variables in a pattern name whatever they match.
    /// The type that an argument for `forall a ->` stands for.
    fn asked(&mut self, t: Ty) -> Option<Ty> {
        if !self.h.uses_required {
            return None;
        }
        let t = self.head(t);
        match self.t.tys.node(t) {
            TyNode::Con(c, l) if c == self.h.known.t_required && l.len == 1 => Some(self.t.tys.vec(l)[0]),
            _ => None,
        }
    }
    /// A name in a type pattern, which hides others of that name.
    fn bind_type(&mut self, s: Sym) -> Ty {
        let v = self.new_tv(s);
        self.tv_level[v.0 as usize] = 0;
        let t = self.fresh();
        self.tvs.push((s, v));
        self.tv_alias.push((v, t));
        t
    }
    /// The type that is a pattern for an argument of `forall a ->`.
    fn type_pat(&mut self, p: PId, a: Ty) -> Ty {
        let span = self.h.pspans[p.0 as usize];
        if let Some(t) = self.h.pat_types.get(&p).copied() {
            let outer = std::mem::take(&mut self.tvs);
            let mut names = Vec::new();
            self.free_names(t, &mut Vec::new(), &mut names);
            self.tvs = outer;
            for s in names {
                self.bind_type(s);
            }
            return self.ty(t);
        }
        match self.h.pats[p.0 as usize] {
            HPat::Wild => self.fresh(),
            HPat::Var(v) => {
                let t = self.bind_type(self.h.var(v).name);
                self.t.var_ty[v.0 as usize] = self.t.tys.con(self.h.known.t_required, &[t]);
                t
            }
            HPat::Sig(p, k) => {
                self.bind_types(k);
                let k = self.ty(k);
                let a = self.zonk(a);
                let have = self.t.tys.kind_of(a);
                self.unify(have, k);
                self.type_pat(p, a)
            }
            HPat::Con(c, l) if self.h.con_types.contains_key(&c) => {
                let l: Vec<PId> = self.h.list(l).collect();
                let l: Vec<Ty> = l
                    .into_iter()
                    .map(|p| {
                        let a = self.fresh();
                        self.type_pat(p, a)
                    })
                    .collect();
                self.applied_type(self.h.con_types[&c], l, span)
            }
            HPat::Lit(l, false) if self.h.lit_types.contains_key(&l) => self.ty(self.h.lit_types[&l]),
            _ => {
                self.err(span, "this pattern cannot match a type");
                self.fresh()
            }
        }
    }
    fn applied_type(&mut self, f: TId, args: Vec<Ty>, span: Span) -> Ty {
        match self.h.tys[f.0 as usize] {
            HTy::Con(c) => self.con_ty(c, args, span),
            HTy::Class(c) => self.dict_ty(c, args, span),
            _ => {
                let f = self.ty(f);
                self.t.tys.apps(f, &args)
            }
        }
    }
    /// An expression that is a type, as an argument for `forall a ->`.
    fn term_type(&mut self, e: EId) -> Ty {
        let span = self.h.espans[e.0 as usize];
        if let Some(t) = self.h.expr_types.get(&e) {
            return self.ty(*t);
        }
        match self.h.exprs[e.0 as usize] {
            HExpr::Var(VarId::NONE) => self.fresh(),
            HExpr::Var(v) => {
                let (t, name) = (self.t.var_ty[v.0 as usize], self.h.var(v).name);
                if t.0 != NO_TY {
                    if let Some(t) = self.asked(t) {
                        return t;
                    }
                } else if let Some(v) = self.tv_named(name) {
                    let v = self.t.tys.var(v);
                    return self.tv_alias.iter().rev().find(|a| self.t.tys.var(a.0) == v).map_or(v, |a| a.1);
                }
                self.err(span, format!("`{}' is a value, but a type is needed here", self.names.str(name)));
                self.fresh()
            }
            HExpr::Con(c) if self.h.con_types.contains_key(&c) => self.ty(self.h.con_types[&c]),
            HExpr::Lit(l) if self.h.lit_types.contains_key(&l) => self.ty(self.h.lit_types[&l]),
            HExpr::App(f, l) => {
                let l: Vec<EId> = self.h.list(l).collect();
                // OverloadedLists put a function around the list.
                if matches!(self.h.exprs[f.0 as usize], HExpr::Var(v) if v != VarId::NONE && self.names.str(self.h.var(v).name) == "fromListN") {
                    return self.term_type(*l.last().unwrap());
                }
                let l: Vec<Ty> = l.into_iter().map(|e| self.term_type(e)).collect();
                let f_ty = match self.h.exprs[f.0 as usize] {
                    HExpr::Con(c) => self.h.con_types.get(&c),
                    _ => self.h.expr_types.get(&f),
                };
                match f_ty {
                    Some(t) => self.applied_type(*t, l, span),
                    None => {
                        let f = self.term_type(f);
                        self.t.tys.apps(f, &l)
                    }
                }
            }
            // Kinds are not checked here.
            HExpr::Sig(x, k) => {
                let mut free = Vec::new();
                self.free_names(k, &mut Vec::new(), &mut free);
                for s in free {
                    self.err(span, format!("type variable not in scope: `{}'", self.names.str(s)));
                }
                self.term_type(x)
            }
            HExpr::TyApp(x, _) => self.term_type(x),
            _ => {
                self.err(span, "this expression cannot be used as a type");
                self.fresh()
            }
        }
    }
    fn bind_types(&mut self, t: TId) {
        let mut free = Vec::new();
        self.free_names(t, &mut Vec::new(), &mut free);
        for s in free {
            let v = self.new_tv(s);
            self.tv_level[v.0 as usize] = 0;
            let t = self.fresh();
            self.tvs.push((s, v));
            self.tv_alias.push((v, t));
        }
    }
    fn bind_var(&mut self, v: VarId, t: Ty, span: Span) {
        let old = self.t.var_ty[v.0 as usize];
        if old.0 == NO_TY {
            self.t.var_ty[v.0 as usize] = t;
        } else if !matches!(self.t.tys.node(old), TyNode::Forall(..)) {
            self.expect(t, old, span);
        } else {
            self.err(span, "a pattern-bound variable cannot have a polymorphic signature");
        }
    }

    // ----- expressions -----

    fn is_list(&mut self, t: Ty) -> bool {
        let t = self.head(t);
        matches!(self.t.tys.node(t), TyNode::Con(c, _) if c == self.h.known.list)
    }
    fn lit_kind(&self, l: u32) -> LitKind {
        let k = &self.k;
        match &self.h.lits[l as usize] {
            Lit::Int(_) | Lit::BigInt(_) => LitKind::Over(self.h.known.c_num),
            Lit::Frac(_) => LitKind::Over(self.h.known.c_fractional),
            Lit::Char(_) => LitKind::Mono(k.char),
            Lit::Str(_) if self.h.over_strs.contains(&l) => LitKind::Over(self.h.known.c_is_string),
            Lit::Str(_) => LitKind::Mono(k.string),
            Lit::Prim(t, _) => LitKind::Mono(match t {
                Tok::IntHash => k.int_h,
                Tok::WordHash => k.word_h,
                Tok::DoubleHash => k.double_h,
                Tok::FloatHash => k.float_h,
                Tok::CharHash => k.char_h,
                _ => k.addr_h,
            }),
        }
    }

    pub fn want_class(&mut self, c: ClassId, t: Ty, span: Span) -> EvId {
        let p = self.t.tys.dict(c, &[t]);
        self.want(p, span)
    }

    /// Replaces outer quantifiers by fresh metavariables and records it on `e`.
    fn instantiate(&mut self, e: EId, t: Ty, span: Span) -> Ty {
        let mut steps = Vec::new();
        let t = self.steps(t, span, &mut steps);
        if !steps.is_empty() {
            self.t.insts.entry(e).or_default().extend(steps);
        }
        t
    }
    fn steps(&mut self, mut t: Ty, span: Span, out: &mut Vec<Step>) -> Ty {
        while let TyNode::Forall(vs, ps, mut b) = {
            t = self.head(t);
            self.t.tys.node(t)
        } {
            let vs = self.t.tys.vec(vs);
            let ps = self.t.tys.vec(ps);
            let mut s: Vec<(TvId, Ty)> = vs.into_iter().map(|v| (v, self.fresh())).collect();
            if !self.t.tys.tv_kinds.is_empty() {
                b = self.meta_kinds(&mut s, b);
            }
            if !self.t.tys.inferred.is_empty() {
                for (v, m) in &s {
                    if let (true, TyNode::Meta(m)) = (self.t.tys.inferred.contains(v), self.t.tys.node(*m)) {
                        self.step_hidden.insert(m);
                    }
                }
            }
            let mut evs = Vec::new();
            for p in ps {
                let p = self.t.tys.subst(p, &s);
                if let TyNode::Eq(a, b) = self.t.tys.node(p) {
                    self.expect(a, b, span);
                } else {
                    evs.push(self.want(p, span));
                }
            }
            let tys = s.iter().map(|x| x.1).collect();
            out.push(Step { tys, evs });
            // In a method's type the class's parameters can be kinds of what it binds itself.
            if matches!(self.t.tys.node(b), TyNode::Forall(..)) && !self.t.tys.tv_kinds.is_empty() {
                b = self.rebind(b, &s);
            }
            t = self.t.tys.subst(b, &s);
        }
        t
    }

    /// Checks against a possibly polymorphic type.
    fn check_sigma(&mut self, e: EId, t: Ty) {
        self.check_scoped(e, t, false);
    }
    /// With the flag, `e` can name the type's variables.
    fn check_scoped(&mut self, e: EId, t: Ty, scoped: bool) {
        let t = self.head(t);
        let TyNode::Forall(vs, ps, b) = self.t.tys.node(t) else {
            self.expr(e, Some(t));
            return;
        };
        let vs = self.t.tys.vec(vs);
        let ps = self.t.tys.vec(ps);
        self.level += 1;
        let mut s = Vec::new();
        let mut tvs = Vec::new();
        for v in vs {
            let w = self.copy_tv(v);
            s.push((v, self.t.tys.var(w)));
            tvs.push(w);
        }
        let ps: Vec<Ty> = ps.into_iter().map(|p| self.t.tys.subst(p, &s)).collect();
        let b = self.t.tys.subst(b, &s);
        let dicts = self.dict_vars(&ps);
        let saved = self.scope;
        self.push_givens(&dicts, &ps);
        let mark = self.wanted.len();
        let names = self.tvs.len();
        if scoped {
            self.tvs.extend(self.named(&tvs));
        }
        self.expr(e, Some(b));
        self.tvs.truncate(names);
        self.level -= 1;
        self.set_scope(saved);
        self.solve_from(mark);
        self.t.gens.insert(e, Abs { tvs, dicts });
    }

    /// Infers, or checks when `want` is given. The result is never a `forall`.
    fn expr(&mut self, e: EId, want: Option<Ty>) -> Ty {
        let span = self.h.espans[e.0 as usize];
        if let Some(a) = want.and_then(|w| self.asked(w)) {
            let have = self.term_type(e);
            self.expect(have, a, span);
            self.t.insts.insert(e, vec![Step { tys: vec![a], evs: vec![] }]);
            let t = self.t.tys.con(self.h.known.t_required, &[a]);
            self.t.expr_ty[e.0 as usize] = t;
            return t;
        }
        if let Some(t) = self.h.expr_types.get(&e) {
            if let HTy::Var(s) = self.h.tys[t.0 as usize] {
                self.err(span, format!("variable not in scope: `{}'", self.names.str(s)));
                return want.unwrap_or_else(|| self.fresh());
            }
            self.err(span, "a type is not a value; only an argument for `forall a ->' can be one");
            return want.unwrap_or_else(|| self.fresh());
        }
        let t = match self.h.exprs[e.0 as usize] {
            // Not in scope, or did not parse: reported before, and fits anywhere.
            HExpr::Var(VarId::NONE) => want.unwrap_or_else(|| self.fresh()),
            HExpr::Var(v) => {
                let s = self.t.var_ty[v.0 as usize];
                if s.0 == NO_TY {
                    self.err(span, format!("internal error: no type for `{}'", self.names.str(self.h.var(v).name)));
                    return self.fresh();
                }
                self.instantiate(e, s, span)
            }
            HExpr::Con(c) => {
                let s = self.t.cons[c.0 as usize].sigma;
                self.instantiate(e, s, span)
            }
            HExpr::Lit(l) => match self.lit_kind(l) {
                LitKind::Mono(t) => t,
                LitKind::Over(cls) => {
                    let t = want.unwrap_or_else(|| self.fresh());
                    let t = self.head(t);
                    let k = self.k;
                    if cls == self.h.known.c_is_string && self.is_list(t) {
                        self.expect(k.string, t, span);
                        self.t.expr_ty[e.0 as usize] = k.string;
                        return k.string;
                    }
                    let whole = cls == self.h.known.c_num;
                    let known = t == k.double || t == k.float || whole && (t == k.int || t == k.integer || t == k.word);
                    if !known {
                        let ev = self.want_class(cls, t, span);
                        self.t.lit_ev.insert(e, ev);
                    }
                    self.t.expr_ty[e.0 as usize] = t;
                    return t;
                }
            },
            HExpr::App(f, args) => {
                let mut ft = self.expr(f, None);
                let args: Vec<EId> = self.h.list(args).collect();
                let mut tys = Vec::with_capacity(args.len());
                let impredicative = self.h.modules[self.module.0 as usize].impredicative;
                let mut done = vec![false; args.len()];
                for i in 0..args.len() {
                    if impredicative {
                        // `head ids x`: that this is a function only `ids` tells.
                        for j in 0..i {
                            let h = self.head(ft);
                            if !done[j] && matches!(self.t.tys.node(h), TyNode::Meta(_)) && self.has_inner_forall(args[j]) {
                                self.expr(args[j], Some(tys[j]));
                                done[j] = true;
                            }
                        }
                        let mut steps = Vec::new();
                        ft = self.steps(ft, span, &mut steps);
                        if !steps.is_empty() {
                            self.t.app_steps.entry(e).or_default().push((i as u32, steps));
                        }
                    }
                    match self.split_fun(ft, span) {
                        Some((a, r)) => {
                            tys.push(a);
                            ft = r;
                        }
                        None => {
                            let r = self.head(ft);
                            if matches!(self.t.tys.node(r), TyNode::Forall(..)) {
                                self.err(span, "a function result with its own quantifier is not supported yet");
                                return self.fresh();
                            }
                            let s = self.show(ft);
                            let m = if i == 0 {
                                format!("type `{s}' is not a function, but it is applied to {} arguments", args.len())
                            } else {
                                format!("too many arguments: the function takes {i}, then gives `{s}'")
                            };
                            self.err(span, m);
                            for a in &args[i..] {
                                self.expr(*a, None);
                            }
                            return want.unwrap_or_else(|| self.fresh());
                        }
                    }
                }
                // Types that are arguments say what others are.
                let mut args = args;
                for i in (0..args.len()).rev() {
                    if done[i] {
                        args.remove(i);
                        tys.remove(i);
                    } else if self.asked(tys[i]).is_some() {
                        self.expr(args.remove(i), Some(tys.remove(i)));
                    }
                }
                // `head ids` has a type with quantifiers, which only the argument tells.
                if impredicative {
                    for i in (0..args.len()).rev() {
                        if self.has_inner_forall(args[i]) {
                            self.expr(args.remove(i), Some(tys.remove(i)));
                        }
                    }
                }
                let mut r = self.instantiate(e, ft, span);
                // The result first: it often fixes the types of the arguments.
                if let Some(w) = want {
                    r = self.fit(e, r, w, span);
                }
                // Arguments with a type of their own last: what their contexts
                // are about may come from the others.
                let own = |s: &Self, t: Ty| matches!(s.t.tys.node(s.head(t)), TyNode::Forall(_, ps, _) if ps.len > 0);
                let (late, early): (Vec<_>, Vec<_>) = args.into_iter().zip(tys).partition(|x| own(self, x.1));
                // `\Refl -> x` learns its types from the pattern, so what it
                // matches on should be known first.
                let (gadts, early): (Vec<_>, Vec<_>) = early.into_iter().partition(|x| self.opens_unknown(x.0, x.1));
                for (a, t) in early.into_iter().chain(gadts).chain(late) {
                    self.check_sigma(a, t);
                }
                self.t.expr_ty[e.0 as usize] = r;
                return r;
            }
            HExpr::Lam(ps, b) => {
                let mut t = want.unwrap_or_else(|| self.fresh());
                let whole = t;
                let (scope, level) = (self.scope, self.level);
                let mark = self.tvs.len();
                for p in self.h.list(ps) {
                    match self.split_fun(t, span) {
                        Some((a, r)) => {
                            self.pat(p, a);
                            t = r;
                        }
                        None => {
                            let s = self.show(whole);
                            self.err(span, format!("couldn't match expected type `{s}' with a function"));
                            return whole;
                        }
                    }
                }
                self.check_sigma(b, t);
                self.tvs.truncate(mark);
                self.set_scope(scope);
                self.level = level;
                whole
            }
            HExpr::Let(gs, b) => {
                for g in self.h.list(gs) {
                    self.group(g);
                }
                let t = self.expr(b, want);
                self.t.expr_ty[e.0 as usize] = t;
                return t;
            }
            HExpr::If(c, a, b) => {
                self.expr(c, Some(self.k.bool));
                let t = self.expr(a, want);
                self.expr(b, Some(t));
                self.t.expr_ty[e.0 as usize] = t;
                return t;
            }
            HExpr::Case(s, ms) => {
                let st = self.expr(s, None);
                let t = want.unwrap_or_else(|| self.fresh());
                for m in self.h.list(ms) {
                    self.match_(m, &[st], t);
                }
                self.t.expr_ty[e.0 as usize] = t;
                return t;
            }
            HExpr::Guarded(r) => {
                let t = want.unwrap_or_else(|| self.fresh());
                self.rhs(r, t);
                self.t.expr_ty[e.0 as usize] = t;
                return t;
            }
            HExpr::Sig(x, s) => {
                let (s, scoped) = self.sigma(s);
                self.check_scoped(x, s, scoped);
                self.instantiate(e, s, span)
            }
            HExpr::TyApp(f, s) => self.type_app(e, f, s, span),
        };
        self.t.expr_ty[e.0 as usize] = t;
        if let Some(w) = want {
            let t = self.fit(e, t, w, span);
            self.t.expr_ty[e.0 as usize] = t;
        }
        t
    }

    /// Like `expect`. With DeepSubsumption, `f :: Maybe a -> b` is also a function of
    /// `forall m. Monad m => m a`.
    fn fit(&mut self, e: EId, got: Ty, want: Ty, span: Span) -> Ty {
        let kind = self.h.exprs[e.0 as usize];
        if matches!(kind, HExpr::Var(_) | HExpr::App(..) | HExpr::Sig(..) | HExpr::TyApp(..)) {
            // Without the extension only where nothing else fits.
            let deep = self.h.modules[self.module.0 as usize].deep;
            let (mut g, mut w) = (self.head(got), self.head(want));
            let impredicative = self.h.modules[self.module.0 as usize].impredicative;
            let (mut args, mut plain, mut used) = (Vec::new(), Vec::new(), 0);
            while let (Some((a, r)), Some((b, s))) = (self.t.tys.as_fun(g), self.t.tys.as_fun(w)) {
                let (mut a, b) = (self.head(a), self.head(b));
                let settles = |s: &mut Self| matches!((s.t.tys.node(a), s.t.tys.node(b)), (TyNode::Meta(_), TyNode::Forall(..))) || s.t.tys.as_fun(b).is_none() && s.inner_forall(b);
                if impredicative && settles(self) && self.unify(a, b) {
                    a = b;
                }
                let mut steps = Vec::new();
                let mut p = b;
                let open = match self.t.tys.node(a) {
                    TyNode::Forall(..) => false,
                    TyNode::Meta(_) => deep,
                    _ => true,
                };
                if open && matches!(self.t.tys.node(b), TyNode::Forall(..)) {
                    p = self.steps(b, span, &mut steps);
                    used = args.len() + 1;
                }
                args.push((b, steps));
                plain.push(p);
                (g, w) = (self.head(r), self.head(s));
            }
            // `id :: (forall a. a -> a) -> forall a. a -> a` where the last quantifier
            // is expected in front, as it is in all written types.
            if !args.is_empty() && matches!(self.t.tys.node(g), TyNode::Forall(..)) && !matches!(self.t.tys.node(w), TyNode::Forall(..) | TyNode::Meta(_)) {
                let mut steps = Vec::new();
                let r = self.steps(g, span, &mut steps);
                self.expect(r, w, span);
                let t = plain.into_iter().rev().fold(g, |r, a| self.t.tys.func(a, r));
                self.expect(got, t, span);
                self.t.etas.insert(e, args);
                self.t.eta_ends.insert(e, steps);
                return want;
            }
            if used > 0 {
                let t = plain.into_iter().rev().fold(w, |r, a| self.t.tys.func(a, r));
                self.expect(got, t, span);
                args.truncate(used);
                self.t.etas.insert(e, args);
                return want;
            }
        }
        self.expect(got, want, span);
        got
    }

    /// A variable such as `ids :: [forall a. a -> a]`.
    fn has_inner_forall(&mut self, e: EId) -> bool {
        let HExpr::Var(v) = self.h.exprs[e.0 as usize] else { return false };
        let Some(t) = self.t.var_ty.get(v.0 as usize).copied().filter(|t| t.0 != NO_TY) else { return false };
        self.inner_forall(t)
    }
    fn inner_forall(&mut self, t: Ty) -> bool {
        let t = self.zonk(t);
        match self.t.tys.node(t) {
            TyNode::Con(c, _) if c == self.h.known.fun => {
                let mut t = t;
                while let Some((a, r)) = self.t.tys.as_fun(t) {
                    if matches!(self.t.tys.node(a), TyNode::Forall(..)) {
                        return true;
                    }
                    t = r;
                }
                false
            }
            TyNode::Con(_, l) => self.t.tys.list(l).any(|t: Ty| matches!(self.t.tys.node(t), TyNode::Forall(..))),
            _ => false,
        }
    }

    /// A function whose first pattern brings equalities or contexts, for a
    /// type that is not known yet.
    fn opens_unknown(&mut self, e: EId, t: Ty) -> bool {
        let HExpr::Lam(ps, _) = self.h.exprs[e.0 as usize] else { return false };
        let Some(p) = self.h.list(ps).next() else { return false };
        let HPat::Con(c, _) = self.h.pats[p.0 as usize] else { return false };
        if self.t.cons[c.0 as usize].ctx.is_empty() {
            return false;
        }
        let t = self.head(t);
        let TyNode::Con(_, l) = self.t.tys.node(t) else { return true };
        let Some(a) = self.t.tys.vec(l).first().copied() else { return true };
        let a = self.head(a);
        matches!(self.t.tys.node(a), TyNode::Meta(_))
    }

    /// `f @t`: fixes the first variable that is still open.
    fn type_app(&mut self, _e: EId, f: EId, s: TId, span: Span) -> Ty {
        let arg = self.ty(s);
        let t = self.expr(f, None);
        let mut head = f;
        let mut depth = 0;
        // `f x @t` means a variable whose quantifier stood behind the first argument.
        let mut args = 0;
        loop {
            head = match self.h.exprs[head.0 as usize] {
                HExpr::TyApp(g, _) => {
                    depth += (args == 0) as usize;
                    g
                }
                HExpr::App(g, l) if !self.t.insts.contains_key(&head) => {
                    args += l.len;
                    g
                }
                _ => break,
            }
        }
        if args > 0 {
            if let HExpr::Var(v) = self.h.exprs[head.0 as usize] {
                if let TyNode::Forall(vs, ..) = self.t.tys.node(self.t.var_ty.get(v.0 as usize).copied().unwrap_or(self.k.unit)) {
                    let behind = |v: TvId| self.t.tys.behind.get(&v).copied().unwrap_or(0);
                    depth += self.t.tys.list(vs).take_while(|v| behind(*v) < args).filter(|v| !self.t.tys.inferred.contains(v)).count();
                }
            }
        }
        let steps = self.t.insts.get(&head).map(|v| v.iter().flat_map(|s| s.tys.clone()).collect::<Vec<_>>());
        // An instance passes a default method the types of its head only.
        let default = matches!(self.h.exprs[head.0 as usize], HExpr::Var(v) if self.h.vars.get(v.0 as usize).is_some_and(|v| self.names.str(v.name).starts_with("$dm")));
        let steps = steps.map(|l| self.with_kinds(l, !default));
        match steps.and_then(|v| v.get(depth).copied()) {
            Some(m) => self.expect(m, arg, span),
            None => self.err(span, "cannot apply this expression to a type argument"),
        }
        t
    }
}

enum LitKind {
    Mono(Ty),
    Over(ClassId),
}

/// Replaces stuck families by what they are known to equal.
pub fn rewrite(tys: &mut Types, givens: &[(Ty, Ty)], t: Ty) -> Ty {
    if !tys.has_fam(t) {
        return t;
    }
    let t = tys.map_children(t, &mut |tys, c| rewrite(tys, givens, c));
    givens.iter().find(|g| g.0 == t).map_or(t, |g| g.1)
}

/// Replaces solved metavariables everywhere in `t`.
pub fn zonk(tys: &mut Types, metas: &mut Vec<Meta>, t: Ty) -> Ty {
    if !tys.has_meta(t) {
        return t;
    }
    if let TyNode::Meta(m) = tys.node(t) {
        let Some(s) = metas[m as usize].sol else { return t };
        let z = zonk(tys, metas, s);
        metas[m as usize].sol = Some(z);
        return z;
    }
    tys.map_children(t, &mut |tys, c| zonk(tys, metas, c))
}

/// `name :: type` for every variable of a module, in source order.
pub fn dump(h: &Hir, t: &mut Typed, names: &Interner, m: ModId) -> String {
    let mut out = String::new();
    // Kinds of what the module declares.
    let known = t.tys.type_kind.is_some();
    let types = h.tycons.iter().zip(&t.tys.con_kinds.clone()).filter(|(c, _)| c.module == m && !matches!(c.kind, Kind::Data(_))).map(|(c, k)| ("type", c.name, k.clone())).collect::<Vec<_>>();
    let classes = h.classes.iter().zip(&t.tys.class_kinds.clone()).filter(|(c, _)| c.module == m).map(|(c, k)| ("class", c.name, k.clone())).collect::<Vec<_>>();
    for (what, name, (ps, r)) in types.into_iter().chain(classes).filter(|_| known) {
        let k = t.tys.funcs(&ps, r);
        out += &format!("{what} {} :: {}\n", names.str(name), TyPrinter::new(&t.tys, h, names).show(k));
    }
    for (i, v) in h.vars.iter().enumerate().filter(|(_, v)| v.module == m) {
        if t.var_ty[i].0 == NO_TY {
            continue;
        }
        let ty = zonk(&mut t.tys, &mut t.metas, t.var_ty[i]);
        let pad = if v.kind == VarKind::Local { "  " } else { "" };
        let shown = TyPrinter::new(&t.tys, h, names).show(ty);
        out += &format!("{pad}{} :: {shown}\n", names.str(v.name));
    }
    out
}

syntax::save_plain!(EvId, DictVar, ScopeId, Meta);
syntax::save_enum! {
    Ev {
        0 Unsolved, 1 Given(a), 2 Super(a, b), 3 Inst(a, b, c), 4 Typeable(a, b), 5 TypeableApp(a, b), 6 Lit(a), 7 WithDict(a),
        8 Abs(a, b, c), 9 App(a, b, c, d), 10 Cast(a, b), 11 Coercible(a), 12 Same(a), 13 Field(a, b, c), 14 TypeableKnown(a, b), 15 TypeableClass(a, b),
    }
}
syntax::save_struct! {
    Abs { tvs, dicts }
    Step { tys, evs }
    ConTy { univ, ex, ctx, fields, result, sigma }
    ClassTy { tvs, supers, eqs, defaults, methods }
    Typed {
        tys, var_ty, expr_ty, pat_ty, insts, etas, eta_ends, app_steps, gens, abs, con_pats, view_tvs, lit_ev, pat_ev, pat_insts, evs, dict_ty, cons, classes, inst_tys, metas,
    }
    Checked { t, errors, modules, tv_level, by_class, twins, fixed }
}
