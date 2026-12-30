//! Core: a small, explicitly typed functional language (System F with data
//! types, letrec and join points), held in flat arenas.
//!
//! Newtypes have no runtime form and no node here: their constructors and
//! patterns vanish, and `lint` compares types up to newtype unfolding. The same
//! goes for equalities brought in by GADT constructors.
//!
//! Evaluation: `Case` always evaluates its scrutinee. A `Let` of an unlifted or
//! dictionary type does not exist; it is written as a `Case` with a default.
//! Arguments of unlifted type may be expressions and are evaluated first.
use crate::prim::Op;
use front::hir::{ClassId, DConId, Hir, TyConId};
use front::types::*;
use syntax::ast::{List, NONE};
use syntax::intern::{FxMap, Interner, Sym};

macro_rules! ids {
    ($($(#[$m:meta])* $n:ident),*) => {$(
        $(#[$m])*
        #[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, PartialOrd, Ord)]
        pub struct $n(pub u32);
        impl From<u32> for $n { fn from(i: u32) -> $n { $n(i) } }
        impl From<$n> for u32 { fn from(i: $n) -> u32 { i.0 } }
    )*};
}
ids!(
    /// Variable.
    V,
    /// Expression.
    E,
    /// Data constructor, or the constructor of a class's dictionaries.
    ConId,
    PrimId
);
impl V {
    pub const NONE: V = V(NONE);
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Lit {
    /// Also words (as bits) and characters.
    Int(i64),
    /// Bits of a double. Floats are kept as rounded doubles.
    Double(u64),
    /// Index into `Core::strs`.
    Str(u32),
}

#[derive(Clone, Copy, Debug)]
pub enum CE {
    Var(V),
    Lit(Lit, Ty),
    App(E, List<E>),
    TyApp(E, List<Ty>),
    Lam(List<V>, E),
    TyLam(List<TvId>, E),
    /// Saturated constructor. Strict fields are already evaluated.
    Con(ConId, List<Ty>, List<E>),
    /// Saturated primitive.
    Prim(PrimId, List<Ty>, List<E>),
    Let(V, E, E),
    /// Variables, then right-hand sides at the same positions.
    Rec(List<V>, List<E>, E),
    /// Scrutinee, its name once evaluated, result type.
    Case(E, V, Ty, List<Alt>),
    /// Join point: a local function that is only ever jumped to, from tail
    /// position. The flag allows jumps from its own right-hand side.
    Join(V, List<V>, E, E, bool),
    /// The type is that of the whole expression.
    Jump(V, List<E>, Ty),
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum AltCon {
    Default,
    Con(ConId),
    Lit(Lit),
}
/// The default alternative, if any, is last.
#[derive(Clone, Copy, Debug)]
pub struct Alt {
    pub con: AltCon,
    pub tvs: List<TvId>,
    pub vars: List<V>,
    pub body: E,
}

#[derive(Clone, Copy, Debug)]
pub struct Var {
    pub name: Sym,
    pub ty: Ty,
    pub global: bool,
    /// Defined in the module being compiled, not in a library.
    pub own: bool,
    /// Has an INLINE pragma: one more than how many arguments its equations show.
    pub inline: u8,
}

#[derive(Clone)]
pub struct Con {
    pub name: Sym,
    pub tag: u32,
    /// Number of constructors of the type.
    pub family: u32,
    pub univ: Vec<TvId>,
    pub ex: Vec<TvId>,
    /// Dictionaries of the context come first.
    pub fields: Vec<Ty>,
    pub strict: Vec<bool>,
    /// Those with an UNPACK pragma.
    pub unpack: Vec<bool>,
    pub result: Ty,
    pub newtype: bool,
    pub dict: bool,
    /// Has type equalities in its context.
    pub gadt: bool,
}

/// Where a definition comes from: its module, and a number for variables, instances
/// after them.
#[derive(Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, Debug)]
pub struct Home(pub u32, pub u32);

/// What a definition is once it is compiled.
#[derive(Clone, PartialEq, Debug)]
pub enum Form {
    /// A function with this many parameters.
    Fun(u32),
    /// An object that is there from the start.
    Value,
    /// Is computed when it is first used.
    Late,
    /// The bits of the number.
    Int(u64),
    Double(u64),
    Str(Vec<u8>),
    /// A constructor without fields, see `parts::Tags`.
    Nullary(u64),
}
syntax::save_enum! { Form { 0 Fun(a), 1 Value, 2 Late, 3 Int(a), 4 Double(a), 5 Str(a), 6 Nullary(a) } }

/// What the rest of a program needs to know about a definition besides its body.
#[derive(Clone, PartialEq, Debug)]
pub struct Fact {
    /// Value parameters before a type parameter in between, and all of them.
    pub arity: u32,
    pub full: u32,
    /// Calls with this many arguments never return.
    pub bottom: u32,
    /// Keeps a cycle going, so it is never put in place of its name.
    pub breaker: bool,
    /// Parameters that a call evaluates for sure, and whether it never returns.
    pub strict: Vec<bool>,
    pub never: bool,
    pub form: Form,
}
syntax::save_struct! { Fact { arity, full, bottom, breaker, strict, never, form } }

/// A definition of another part of the program, which is done.
#[derive(Clone)]
pub struct Ext {
    pub v: V,
    /// If it may be put in place of the name.
    pub body: Option<E>,
    pub fact: std::sync::Arc<Fact>,
    /// The constructor of `Form::Nullary`.
    pub con: Option<ConId>,
}

/// A copy of an overloaded function for some types and dictionaries.
#[derive(Clone)]
pub struct Copied {
    pub to: V,
    /// How many of the types each type lambda takes.
    pub layers: Vec<u32>,
    pub dicts: usize,
}

pub struct Prim {
    pub op: Op,
    pub name: Sym,
    pub ty: Ty,
}

/// How a value is held in a register.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Rep {
    /// Pointer that may lead to an unevaluated thunk.
    Lifted,
    /// Pointer to a dictionary, always evaluated when bound to a variable.
    Dict,
    /// Unlifted heap object.
    Ptr,
    /// `Ret# a`: the bare pointer to the possibly unevaluated `a`.
    Ret,
    Int,
    Double,
}

pub struct Core<'a> {
    pub h: &'a Hir,
    pub names: &'a mut Interner,
    pub tys: Types,
    pub vars: Vec<Var>,
    pub exprs: Vec<CE>,
    pub alts: Vec<Alt>,
    pub extra: Vec<u32>,
    pub cons: Vec<Con>,
    pub prims: Vec<Prim>,
    pub cfuns: Vec<String>,
    pub strs: Vec<Vec<u8>>,
    pub tops: Vec<(V, E)>,
    /// `NONE` in a part of a program.
    pub main: V,
    /// Definitions of other parts that `tops` may use.
    pub ext: Vec<Ext>,
    /// Names of definitions that are the same in every build, see `parts`.
    pub labels: FxMap<V, u64>,
    /// Of what the source defines.
    pub homes: FxMap<V, Home>,
    /// Definitions that stay even when `main` does not need them.
    pub keep: Vec<V>,
    /// Copies by function, types and dictionaries, of this part and of others.
    pub specs: FxMap<Box<[u32]>, Copied>,
    /// `assert`, if the program uses it.
    pub assert: Option<V>,
    /// `foreign export`: place in `keep`, name for C, how arguments and result
    /// travel (see `adapter`).
    pub exports: Vec<(usize, String, String)>,
    /// C functions that stand between a `capi` import and what it names, each with the
    /// module of the import and the header.
    pub capi: Vec<(front::hir::ModId, String, String)>,
    /// Representation of types headed by each type constructor.
    pub(crate) tc_rep: Vec<Rep>,
    pub ret_con: ConId,
    str_map: FxMap<Vec<u8>, u32>,
    /// How many expressions there were when none of them was waste.
    pub dense: usize,
}

impl<'a> Core<'a> {
    pub fn new(h: &'a Hir, names: &'a mut Interner, tys: Types) -> Core<'a> {
        let mut tc_rep = Vec::new();
        let mut ret_con = ConId(0);
        for t in &h.tycons {
            let n = names.str(t.name);
            tc_rep.push(match n {
                _ if t.module.0 != 0 || !n.ends_with('#') => Rep::Lifted,
                "Int#" | "Word#" | "Char#" | "Addr#" | "World#" => Rep::Int,
                "Double#" | "Float#" => Rep::Double,
                "Ret#" => {
                    ret_con = ConId(t.cons[0].0);
                    Rep::Ret
                }
                "Ev#" => Rep::Dict,
                _ => Rep::Ptr,
            });
        }
        Core {
            h,
            names,
            tys,
            vars: Vec::new(),
            exprs: Vec::new(),
            alts: Vec::new(),
            extra: Vec::new(),
            cons: Vec::new(),
            prims: Vec::new(),
            cfuns: Vec::new(),
            strs: Vec::new(),
            tops: Vec::new(),
            main: V::NONE,
            ext: Vec::new(),
            labels: FxMap::default(),
            homes: FxMap::default(),
            keep: Vec::new(),
            specs: FxMap::default(),
            assert: None,
            exports: Vec::new(),
            capi: Vec::new(),
            tc_rep,
            ret_con,
            str_map: FxMap::default(),
            dense: 0,
        }
    }

    /// Without definitions, and without anything about types and constructors.
    pub fn empty<'b>(h: &'b Hir, names: &'b mut Interner, tys: Types, cons: usize, tc_rep: Vec<Rep>, ret_con: ConId) -> Core<'b> {
        let none = Con {
            name: Sym(0),
            tag: 0,
            family: 0,
            univ: vec![],
            ex: vec![],
            fields: vec![],
            strict: vec![],
            unpack: vec![],
            result: Ty(NONE),
            newtype: false,
            dict: false,
            gadt: false,
        };
        Core {
            h,
            names,
            tys,
            vars: Vec::new(),
            exprs: Vec::new(),
            alts: Vec::new(),
            extra: Vec::new(),
            cons: vec![none; cons],
            prims: Vec::new(),
            cfuns: Vec::new(),
            strs: Vec::new(),
            tops: Vec::new(),
            main: V::NONE,
            ext: Vec::new(),
            labels: FxMap::default(),
            homes: FxMap::default(),
            keep: Vec::new(),
            specs: FxMap::default(),
            assert: None,
            exports: Vec::new(),
            capi: Vec::new(),
            tc_rep,
            ret_con,
            str_map: FxMap::default(),
            dense: 0,
        }
    }

    pub fn dcon(c: DConId) -> ConId {
        ConId(c.0)
    }
    pub fn dict_con(&self, c: ClassId) -> ConId {
        ConId(self.h.cons.len() as u32 + c.0)
    }
    pub fn con_of(&self, c: ConId) -> &Con {
        &self.cons[c.0 as usize]
    }

    // ----- lists -----

    pub fn mk<T: Copy + Into<u32>>(&mut self, xs: &[T]) -> List<T> {
        let start = self.extra.len() as u32;
        self.extra.extend(xs.iter().map(|x| -> u32 { (*x).into() }));
        List::new(start, xs.len() as u32)
    }
    pub fn mk_tys(&mut self, xs: &[Ty]) -> List<Ty> {
        let start = self.extra.len() as u32;
        self.extra.extend(xs.iter().map(|x| x.0));
        List::new(start, xs.len() as u32)
    }
    pub fn mk_tvs(&mut self, xs: &[TvId]) -> List<TvId> {
        let start = self.extra.len() as u32;
        self.extra.extend(xs.iter().map(|x| x.0));
        List::new(start, xs.len() as u32)
    }
    #[inline]
    pub fn list<T: From<u32>>(&self, l: List<T>) -> impl DoubleEndedIterator<Item = T> + ExactSizeIterator + '_ {
        self.extra[l.start as usize..(l.start + l.len) as usize].iter().map(|i| T::from(*i))
    }
    pub fn vec<T: From<u32>>(&self, l: List<T>) -> Vec<T> {
        self.list(l).collect()
    }
    #[inline]
    pub fn nth<T: From<u32>>(&self, l: List<T>, i: usize) -> T {
        debug_assert!(i < l.len as usize);
        T::from(self.extra[l.start as usize + i])
    }
    pub fn alts(&self, l: List<Alt>) -> &[Alt] {
        &self.alts[l.start as usize..(l.start + l.len) as usize]
    }
    pub fn mk_alts(&mut self, xs: &[Alt]) -> List<Alt> {
        let start = self.alts.len() as u32;
        self.alts.extend_from_slice(xs);
        List::new(start, xs.len() as u32)
    }

    // ----- building -----

    #[inline]
    pub fn at(&self, e: E) -> CE {
        self.exprs[e.0 as usize]
    }
    pub fn set(&mut self, e: E, to: CE) {
        self.exprs[e.0 as usize] = to;
    }
    #[inline]
    pub fn e(&mut self, e: CE) -> E {
        self.exprs.push(e);
        E(self.exprs.len() as u32 - 1)
    }
    pub fn new_var(&mut self, name: Sym, ty: Ty) -> V {
        self.vars.push(Var { name, ty, global: false, own: false, inline: 0 });
        V(self.vars.len() as u32 - 1)
    }
    pub fn fresh(&mut self, name: &str, ty: Ty) -> V {
        let s = self.names.intern(name);
        self.new_var(s, ty)
    }
    pub fn var(&mut self, v: V) -> E {
        self.e(CE::Var(v))
    }
    pub fn int(&mut self, n: i64, ty: Ty) -> E {
        self.e(CE::Lit(Lit::Int(n), ty))
    }
    pub fn str_lit(&mut self, s: &[u8]) -> u32 {
        if let Some(i) = self.str_map.get(s) {
            return *i;
        }
        self.strs.push(s.to_vec());
        self.str_map.insert(s.to_vec(), self.strs.len() as u32 - 1);
        self.strs.len() as u32 - 1
    }
    pub fn app(&mut self, f: E, args: &[E]) -> E {
        if args.is_empty() {
            return f;
        }
        if let CE::App(g, l) = self.at(f) {
            let mut v = self.vec(l);
            v.extend_from_slice(args);
            let l = self.mk(&v);
            return self.e(CE::App(g, l));
        }
        let l = self.mk(args);
        self.e(CE::App(f, l))
    }
    pub fn ty_app(&mut self, f: E, tys: &[Ty]) -> E {
        if tys.is_empty() {
            return f;
        }
        let l = self.mk_tys(tys);
        self.e(CE::TyApp(f, l))
    }
    pub fn lam(&mut self, vs: &[V], b: E) -> E {
        if vs.is_empty() {
            return b;
        }
        if let CE::Lam(ws, c) = self.at(b) {
            let mut v = vs.to_vec();
            v.extend(self.list(ws));
            let l = self.mk(&v);
            return self.e(CE::Lam(l, c));
        }
        let l = self.mk(vs);
        self.e(CE::Lam(l, b))
    }
    pub fn ty_lam(&mut self, vs: &[TvId], b: E) -> E {
        if vs.is_empty() {
            return b;
        }
        let l = self.mk_tvs(vs);
        self.e(CE::TyLam(l, b))
    }
    pub fn case(&mut self, s: E, b: V, ty: Ty, alts: &[Alt]) -> E {
        let l = self.mk_alts(alts);
        self.e(CE::Case(s, b, ty, l))
    }
    /// Evaluates `s` as `v`, then `body`.
    pub fn eval(&mut self, s: E, v: V, ty: Ty, body: E) -> E {
        self.case(s, v, ty, &[Alt { con: AltCon::Default, tvs: List::new(0, 0), vars: List::new(0, 0), body }])
    }
    /// `let v = rhs in body`, strict when the type of `v` calls for it.
    pub fn let_(&mut self, v: V, rhs: E, ty: Ty, body: E) -> E {
        if self.strict_ty(self.vars[v.0 as usize].ty) {
            return self.eval(rhs, v, ty, body);
        }
        // Evaluated right away: no thunk needed.
        if let CE::Case(s, ..) = self.at(body) {
            if matches!(self.at(s), CE::Var(w) if w == v) {
                return self.eval(rhs, v, ty, body);
            }
        }
        self.e(CE::Let(v, rhs, body))
    }

    // ----- types -----

    /// Unfolds newtypes at the head of a type.
    pub fn expose(&mut self, mut t: Ty) -> Ty {
        for _ in 0..50 {
            let TyNode::Con(c, l) = self.tys.node(t) else { return t };
            let tc = self.h.tycon(c);
            if !tc.newtype {
                return t;
            }
            let con = &self.cons[tc.cons[0].0 as usize];
            let args = self.tys.vec(l);
            if args.len() < con.univ.len() {
                return t;
            }
            let s: Vec<(TvId, Ty)> = con.univ.iter().copied().zip(args.iter().copied()).collect();
            let f = con.fields[0];
            let n = con.univ.len();
            let f = self.tys.subst(f, &s);
            t = self.tys.apps(f, &args[n..]);
        }
        t
    }
    pub fn rep(&self, t: Ty) -> Rep {
        match self.tys.node(t) {
            TyNode::Con(TyConId(c), _) => self.tc_rep[c as usize],
            TyNode::Dict(..) => Rep::Dict,
            _ => Rep::Lifted,
        }
    }
    pub fn var_rep(&self, v: V) -> Rep {
        self.rep(self.vars[v.0 as usize].ty)
    }
    /// Variables of this type are always evaluated.
    pub fn strict_ty(&self, t: Ty) -> bool {
        self.rep(t) != Rep::Lifted
    }
    pub fn as_fun(&mut self, t: Ty) -> Option<(Ty, Ty)> {
        if let Some(r) = self.tys.as_fun(t) {
            return Some(r);
        }
        let t = self.expose(t);
        self.tys.as_fun(t)
    }
    /// Instantiates a quantified type.
    pub fn inst_ty(&mut self, t: Ty, args: &[Ty]) -> Ty {
        let t = self.expose(t);
        let TyNode::Forall(vs, _, b) = self.tys.node(t) else { return t };
        let s: Vec<(TvId, Ty)> = self.tys.list(vs).zip(args.iter().copied()).collect();
        self.tys.subst(b, &s)
    }
    pub fn con_subst(&self, c: ConId, tys: &[Ty]) -> Vec<(TvId, Ty)> {
        let c = self.con_of(c);
        c.univ.iter().chain(&c.ex).copied().zip(tys.iter().copied()).collect()
    }

    /// What a copy stands for: the function applied to types and dictionaries.
    pub fn copied(&mut self, key: &[u32], s: &Copied) -> E {
        let (mut e, mut at) = (self.var(V(key[0])), 1);
        for n in &s.layers {
            let l: Vec<Ty> = key[at..at + *n as usize].iter().map(|t| Ty(*t)).collect();
            e = self.ty_app(e, &l);
            at += *n as usize;
        }
        let dicts: Vec<E> = key[at..].iter().map(|d| self.var(V(*d))).collect();
        if dicts.is_empty() { e } else { self.app(e, &dicts) }
    }
    pub fn type_of(&mut self, e: E) -> Ty {
        match self.at(e) {
            CE::Var(v) => self.vars[v.0 as usize].ty,
            CE::Lit(_, t) | CE::Case(_, _, t, _) | CE::Jump(_, _, t) => t,
            CE::App(f, l) => {
                let mut t = self.type_of(f);
                for _ in 0..l.len {
                    match self.as_fun(t) {
                        Some((_, r)) => t = r,
                        None => return t,
                    }
                }
                t
            }
            CE::TyApp(f, l) => {
                let t = self.type_of(f);
                let args = self.vec(l);
                self.inst_ty(t, &args)
            }
            CE::Lam(vs, b) => {
                let r = self.type_of(b);
                let args: Vec<Ty> = self.list(vs).map(|v| self.vars[v.0 as usize].ty).collect();
                self.tys.funcs(&args, r)
            }
            CE::TyLam(vs, b) => {
                let r = self.type_of(b);
                let vs = self.vec(vs);
                self.tys.forall(&vs, &[], r)
            }
            CE::Con(c, tys, _) => {
                let tys = self.vec(tys);
                let s = self.con_subst(c, &tys);
                let r = self.con_of(c).result;
                self.tys.subst(r, &s)
            }
            CE::Prim(p, tys, args) => {
                let mut t = self.prims[p.0 as usize].ty;
                if tys.len > 0 {
                    let tys = self.vec(tys);
                    t = self.inst_ty(t, &tys);
                }
                for _ in 0..args.len {
                    match self.as_fun(t) {
                        Some((_, r)) => t = r,
                        None => return t,
                    }
                }
                t
            }
            CE::Let(_, _, b) | CE::Rec(_, _, b) | CE::Join(_, _, _, b, _) => self.type_of(b),
        }
    }

    /// `e` with `w` in place of `v`.
    pub fn replace(&mut self, e: E, v: V, w: V) -> E {
        let list = |s: &mut Self, l: List<E>| {
            let x: Vec<E> = s.vec(l).into_iter().map(|x| s.replace(x, v, w)).collect();
            s.mk(&x)
        };
        let n = match self.at(e) {
            CE::Var(x) if x == v => CE::Var(w),
            CE::Var(_) | CE::Lit(..) => return e,
            CE::App(f, l) => CE::App(self.replace(f, v, w), list(self, l)),
            CE::TyApp(f, l) => CE::TyApp(self.replace(f, v, w), l),
            CE::Lam(vs, b) => CE::Lam(vs, self.replace(b, v, w)),
            CE::TyLam(vs, b) => CE::TyLam(vs, self.replace(b, v, w)),
            CE::Con(k, t, l) => CE::Con(k, t, list(self, l)),
            CE::Prim(k, t, l) => CE::Prim(k, t, list(self, l)),
            CE::Let(x, r, b) => CE::Let(x, self.replace(r, v, w), self.replace(b, v, w)),
            CE::Rec(vs, rs, b) => CE::Rec(vs, list(self, rs), self.replace(b, v, w)),
            CE::Case(s, b, t, alts) => {
                let s = self.replace(s, v, w);
                let mut out = self.alts(alts).to_vec();
                for a in &mut out {
                    a.body = self.replace(a.body, v, w);
                }
                CE::Case(s, b, t, self.mk_alts(&out))
            }
            CE::Join(j, vs, r, b, rec) => CE::Join(j, vs, self.replace(r, v, w), self.replace(b, v, w), rec),
            CE::Jump(j, l, t) => CE::Jump(j, list(self, l), t),
        };
        self.e(n)
    }

    /// Calls `f` on every direct subexpression.
    pub fn children(&self, e: E, f: &mut impl FnMut(E)) {
        match self.at(e) {
            CE::Var(_) | CE::Lit(..) => {}
            CE::App(g, l) => {
                f(g);
                self.list(l).for_each(f);
            }
            CE::TyApp(b, _) | CE::Lam(_, b) | CE::TyLam(_, b) => f(b),
            CE::Con(_, _, l) | CE::Prim(_, _, l) | CE::Jump(_, l, _) => self.list(l).for_each(f),
            CE::Let(_, a, b) | CE::Join(_, _, a, b, _) => {
                f(a);
                f(b);
            }
            CE::Rec(_, l, b) => {
                self.list(l).for_each(&mut *f);
                f(b);
            }
            CE::Case(s, _, _, alts) => {
                f(s);
                for i in 0..alts.len {
                    f(self.alts[(alts.start + i) as usize].body);
                }
            }
        }
    }
}
