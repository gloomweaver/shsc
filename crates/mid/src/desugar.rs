//! Type-checked HIR to Core. Works on demand from `main`: a definition that is
//! never used is never desugared, so a large library costs nothing here.
mod foreign;
use crate::core::*;
use crate::prim::Op;
use front::hir::*;
use front::typecheck::*;
use front::types::*;
use syntax::ast::{List, NONE};
use syntax::intern::{FxMap, FxSet, Interner, Sym};
use syntax::lexer::Tok;
use syntax::span::{line_col, Span};

/// Constants of an interactive session, which outlive the code that made them.
#[derive(Default)]
pub struct Session {
    /// Those that exist already, with the addresses of their objects.
    pub made: FxMap<VarId, u64>,
    /// Constants of modules from this one on are kept.
    pub from: u32,
    /// The variables that `Core::keep` stands for.
    pub kept: Vec<VarId>,
}

pub fn desugar<'a>(h: &'a Hir, t: Typed, names: &'a mut Interner, main: VarId) -> Core<'a> {
    desugar_part(h, t, names, main, Session { from: u32::MAX, ..Default::default() }).0
}
/// The same for one input of an interactive session.
pub fn desugar_part<'a>(h: &'a Hir, t: Typed, names: &'a mut Interner, main: VarId, session: Session) -> (Core<'a>, Session) {
    let mut t = t;
    let tys = std::mem::take(&mut t.tys);
    let mut d = Ds {
        h,
        t,
        c: Core::new(h, names, tys),
        vmap: vec![V::NONE; h.vars.len()],
        dmap: FxMap::default(),
        tv_map: FxMap::default(),
        memo: Vec::new(),
        tokens: FxSet::default(),
        proxy: None,
        bind_of: FxMap::default(),
        queue: Vec::new(),
        insts: vec![V::NONE; h.insts.len()],
        opened: vec![],
        dicts: FxMap::default(),
        given: FxMap::default(),
        making: Vec::new(),
        module: ModId(0),
        fail: Vec::new(),
        session,
        knots: Vec::new(),
    };
    d.find_tokens();
    d.constructors();
    d.bindings();
    d.wrapper(main);
    if d.session.from == u32::MAX {
        d.exports();
    }
    // For testing the passes on whole packages: nothing is left out.
    if std::env::var_os("SHSC_KEEP").is_some() {
        let mut l: Vec<VarId> = d.bind_of.keys().copied().filter(|v| h.var(*v).kind == VarKind::Top).collect();
        l.sort_by_key(|v| v.0);
        for v in l {
            let g = d.global(v);
            d.c.keep.push(g);
        }
    }
    while let Some(i) = d.queue.pop() {
        d.item(i);
    }
    d.worlds();
    let named = |i: &usize| {
        let v = &h.vars[*i];
        d.vmap[*i] != V::NONE && d.c.names.str(v.name) == "assert" && d.c.names.str(h.modules[v.module.0 as usize].name) == "Control.Exception"
    };
    d.c.assert = (0..h.vars.len()).find(named).map(|i| d.vmap[i]);
    (d.c, d.session)
}

/// Top-level definition still to be translated.
enum Item {
    Bind(BindId),
    Method(VarId, ClassId, u32),
    Selector(VarId, TyConId),
    Foreign(VarId, u32),
    Inst(InstId),
    /// A dictionary without free variables, shared by the whole program.
    Dict(V, EvId),
}

struct Ds<'a> {
    h: &'a Hir,
    t: Typed,
    c: Core<'a>,
    vmap: Vec<V>,
    dmap: FxMap<DictVar, V>,
    /// Existentials of rows merged into one alternative.
    tv_map: FxMap<TvId, Ty>,
    memo: Vec<u32>,
    /// Types of tokens that have no value: all are `World#` in Core.
    tokens: FxSet<Ty>,
    proxy: Option<TyConId>,
    bind_of: FxMap<VarId, BindId>,
    queue: Vec<Item>,
    insts: Vec<V>,
    opened: Vec<PId>,
    dicts: FxMap<Ty, V>,
    given: FxMap<EvId, bool>,
    /// Dictionaries that are being made, with a name if they turned out to need themselves.
    making: Vec<(EvId, Option<V>)>,
    module: ModId,
    /// Where to go when a match falls through, innermost last.
    fail: Vec<Fail>,
    session: Session,
    /// Overloaded constants being translated, what stands for each inside
    /// itself, and whether that was used.
    knots: Vec<(VarId, V, bool)>,
}

struct Fail {
    /// Join point to jump to; `NONE` raises the error instead.
    to: V,
    used: bool,
    what: &'static str,
    span: Span,
}

struct Row {
    pats: Vec<PId>,
    /// Lazily bound variables.
    lets: Vec<(V, E)>,
    tail: Tail,
}
#[derive(Clone, Copy)]
enum Tail {
    Rhs(RId),
    Expr(EId),
    /// Remaining qualifiers of a guard, then the body.
    Stmts(List<SId>, u32, EId),
    /// The value of one variable of the pattern.
    Var(VarId),
}

enum Bnd {
    One(V, E),
    Rec(Vec<(V, E)>),
    Force(V),
}

/// Leading pattern after dropping everything without a runtime effect.
enum Head {
    Wild,
    Con(PId, ConId, List<PId>),
    Lit(PId, u32, bool),
    View(EId, PId),
    /// A polymorphic value that is taken apart at some type.
    Inst(PId),
    Bang,
}

impl Ds<'_> {
    /// `world#` and other names for it become the primitive itself. Passes know by that
    /// that an effect happens where it is used, also in code that does not see what the
    /// name stands for: `newIORef 0 world#` is no constant.
    fn worlds(&mut self) {
        let world = self.c.tys.con(self.h.known.world, &[]);
        let is = |c: &Core, v: V| c.vars[v.0 as usize].global && c.vars[v.0 as usize].ty == world;
        let at: Vec<usize> = (0..self.c.exprs.len()).filter(|i| matches!(self.c.exprs[*i], CE::Var(v) if is(&self.c, v))).collect();
        if at.is_empty() {
            return;
        }
        let name = self.c.names.intern("world#");
        self.c.prims.push(Prim { op: Op::World, name, ty: world });
        let p = PrimId(self.c.prims.len() as u32 - 1);
        let (tys, args) = (self.c.mk_tys(&[]), self.c.mk(&[]));
        for i in at {
            self.c.exprs[i] = CE::Prim(p, tys, args);
        }
    }

    // ----- types -----

    /// The Core form of an inferred type: solved, with constraints as
    /// dictionary arguments.
    fn ty(&mut self, t: Ty) -> Ty {
        let t = self.ty0(t);
        if self.tv_map.is_empty() || !self.c.tys.has_var(t) {
            return t;
        }
        let mut free = Vec::new();
        self.c.tys.free_vars(t, &mut free);
        let s: Vec<(TvId, Ty)> = free.iter().filter_map(|v| self.tv_map.get(v).map(|t| (*v, *t))).collect();
        self.c.tys.subst(t, &s)
    }
    fn ty0(&mut self, t: Ty) -> Ty {
        if self.tokens.is_empty() && !self.c.tys.has_meta(t) && !self.c.tys.has_forall(t) {
            return t;
        }
        if self.tokens.contains(&t) {
            return self.c.tys.con(self.h.known.world, &[]);
        }
        let i = t.0 as usize;
        assert!(t.0 != NO_TY, "something has no type");
        if self.memo.len() <= i {
            self.memo.resize(i + 256, NO_TY);
        }
        if self.memo[i] != NO_TY {
            return Ty(self.memo[i]);
        }
        let r = match self.c.tys.node(t) {
            TyNode::Meta(m) => match self.t.metas[m as usize].sol {
                Some(s) => self.ty0(s),
                None => self.c.tys.con(self.h.known.t_unit, &[]),
            },
            TyNode::Forall(vs, ps, b) => {
                let vs = self.c.tys.vec(vs);
                let ps = self.c.tys.vec(ps);
                let mut r = self.ty0(b);
                for p in ps.into_iter().rev() {
                    if self.c.tys.has_ev(p) {
                        let p = self.pred(p);
                        r = self.c.tys.func(p, r);
                    }
                }
                self.c.tys.forall(&vs, &[], r)
            }
            TyNode::Con(c, l) => {
                let v: Vec<Ty> = self.c.tys.vec(l).into_iter().map(|x| self.ty0(x)).collect();
                self.c.tys.con(c, &v)
            }
            TyNode::Dict(c, l) => {
                let v: Vec<Ty> = self.c.tys.vec(l).into_iter().map(|x| self.ty0(x)).collect();
                self.c.tys.dict(c, &v)
            }
            TyNode::App(a, b) => {
                let (a, b) = (self.ty0(a), self.ty0(b));
                self.c.tys.app(a, b)
            }
            TyNode::Eq(a, b) => {
                let (a, b) = (self.ty0(a), self.ty0(b));
                self.c.tys.eq(a, b)
            }
            TyNode::Fam(c, l) => {
                let v: Vec<Ty> = self.c.tys.vec(l).into_iter().map(|x| self.ty0(x)).collect();
                self.c.tys.fam(c, &v)
            }
            TyNode::Var(_) | TyNode::Lit(_) => t,
        };
        self.memo[i] = r.0;
        r
    }
    /// The type of evidence for a constraint.
    fn pred(&mut self, p: Ty) -> Ty {
        let ev = self.h.known.ev_h;
        let p = self.c.tys.pred(p);
        let TyNode::Forall(vs, ps, h) = self.c.tys.node(p) else {
            let t = self.ty(p);
            return self.c.tys.con(ev, &[t]);
        };
        let (vs, ps) = (self.c.tys.vec(vs), self.c.tys.vec(ps));
        let mut r = self.pred(h);
        // `forall f. (f ~ T) => C f`: an equality leaves nothing in Core, where `f` is then
        // any type.
        let mut vs = vs;
        for p in &ps {
            let TyNode::Eq(a, b) = self.c.tys.node(*p) else { continue };
            for t in [a, b] {
                let TyNode::Var(v) = self.c.tys.node(t) else { continue };
                let Some(i) = vs.iter().position(|w| *w == v) else { continue };
                let w = self.c.tys.new_tv(self.c.tys.tv_names[v.0 as usize]);
                self.c.tys.loose[w.0 as usize] = true;
                let to = self.c.tys.var(w);
                r = self.c.tys.subst(r, &[(v, to)]);
                vs[i] = w;
            }
        }
        for p in ps.into_iter().rev() {
            if self.c.tys.has_ev(p) {
                let p = self.pred(p);
                r = self.c.tys.func(p, r);
            }
        }
        self.c.tys.forall(&vs, &[], r)
    }
    fn ety(&mut self, e: EId) -> Ty {
        // An expression checked against a polymorphic type keeps the type of
        // its body here; `expr` builds the abstraction.
        self.ty(self.t.expr_ty[e.0 as usize])
    }
    fn dict_params(&mut self, ds: &[DictVar]) -> Vec<V> {
        ds.iter()
            .map(|d| {
                let t = self.pred(self.t.dict_ty[d.0 as usize]);
                let n = match self.c.tys.node(t) {
                    TyNode::Dict(c, _) => format!("$d{}", self.c.names.str(self.h.class(c).name)),
                    _ => "$d".into(),
                };
                let v = self.c.fresh(&n, t);
                self.dmap.insert(*d, v);
                v
            })
            .collect()
    }
    /// Wraps `body` in the abstractions of `abs`; `body` runs with its
    /// dictionaries in scope.
    fn abstracted(&mut self, abs: &[Abs], body: impl FnOnce(&mut Self) -> E) -> E {
        let mut params = Vec::new();
        for a in abs {
            params.push(self.dict_params(&a.dicts));
        }
        let mut e = body(self);
        for (a, ds) in abs.iter().zip(params).rev() {
            e = self.c.lam(&ds, e);
            e = self.c.ty_lam(&a.tvs, e);
        }
        e
    }

    // ----- setup -----

    /// Code for any kind of token has to agree with code for one of them:
    /// `(# s, a #)` with a token in front has a form of its own, see `is_ret`.
    fn find_tokens(&mut self) {
        let h = self.h;
        let proxy = h.tycons.iter().position(|t| {
            self.c.names.str(t.name) == "Proxy#" && self.c.names.str(h.modules[t.module.0 as usize].name) == "GHC.Prim"
        });
        let some = h.tycons.iter().any(|t| t.kinds.contains(&Kind::Token));
        if proxy.is_none() && !some && self.c.tys.tokens.is_empty() {
            return;
        }
        let end = |mut t: Ty| {
            while let TyNode::Meta(m) = self.c.tys.node(t) {
                let Some(s) = self.t.metas[m as usize].sol else { break };
                t = s;
            }
            t
        };
        let param = |c: TyConId, i: usize| h.tycon(c).kinds.get(i) == Some(&Kind::Token);
        self.proxy = proxy.map(|c| TyConId(c as u32));
        self.tokens = self.c.tys.token_types(self.proxy, param, end);
    }

    fn constructors(&mut self) {
        let none = self.c.names.intern("");
        for (i, c) in self.h.cons.iter().enumerate() {
            let tc = self.h.tycon(c.tycon);
            let ct = &self.t.cons[i];
            let (univ, ex, ctx, fields, result) =
                (ct.univ.clone(), ct.ex.clone(), ct.ctx.clone(), ct.fields.clone(), ct.result);
            let mut fs = Vec::new();
            let mut gadt = false;
            for p in ctx {
                match self.c.tys.node(p) {
                    TyNode::Eq(..) => gadt = true,
                    _ => fs.push(self.pred(p)),
                }
            }
            let (mut strict, mut unpack) = (vec![false; fs.len()], vec![false; fs.len()]);
            strict.extend(&c.strict);
            unpack.extend(&c.unpack);
            fs.extend(fields.into_iter().map(|t| self.ty(t)));
            strict.resize(fs.len(), false);
            unpack.resize(fs.len(), false);
            self.c.cons.push(Con {
                name: c.name,
                tag: c.tag,
                family: tc.cons.len() as u32,
                univ,
                ex,
                fields: fs,
                strict,
                unpack,
                result,
                newtype: tc.newtype,
                dict: false,
                gadt,
            });
        }
        for (i, c) in self.h.classes.iter().enumerate() {
            let ct = &self.t.classes[i];
            let (univ, supers, methods) = (ct.tvs.clone(), ct.supers.clone(), ct.methods.clone());
            let mut fields = Vec::new();
            for t in supers {
                fields.push(self.pred(t));
            }
            for t in methods {
                fields.push(self.ty(t));
            }
            let vs: Vec<Ty> = univ.iter().map(|v| self.c.tys.var(*v)).collect();
            let result = self.c.tys.dict(ClassId(i as u32), &vs);
            let name = if c.name.0 == NONE { none } else { self.c.names.intern(&format!("D:{}", self.c.names.str(c.name))) };
            let strict = vec![false; fields.len()];
            self.c.cons.push(Con {
                name,
                tag: 0,
                family: 1,
                univ,
                ex: vec![],
                fields,
                strict,
                unpack: vec![],
                result,
                newtype: false,
                dict: true,
                gadt: false,
            });
        }
    }

    fn bindings(&mut self) {
        for (i, b) in self.h.binds.iter().enumerate() {
            let b_id = BindId(i as u32);
            match b.kind {
                BindKind::Fun(v, _) => {
                    self.bind_of.insert(v, b_id);
                }
                BindKind::Pat(p, _) => {
                    for v in self.pat_vars(p) {
                        self.bind_of.insert(v, b_id);
                    }
                }
            }
        }
    }

    /// The program's entry point: `runMainIO main` applied to the world.
    fn wrapper(&mut self, main: VarId) {
        let run = self.global(self.h.known.main_wrapper);
        let m = self.global(main);
        let mt = self.c.vars[m.0 as usize].ty;
        let mut m = self.c.var(m);
        // An overloaded or polymorphic `main` cannot be applied here.
        let arg = match self.c.tys.node(mt) {
            TyNode::Con(_, l) if l.len > 0 => self.c.tys.vec(l)[0],
            TyNode::Forall(vs, ..) => {
                let unit = self.c.tys.con(self.h.known.t_unit, &[]);
                let ts = vec![unit; vs.len as usize];
                m = self.c.ty_app(m, &ts);
                unit
            }
            _ => self.c.tys.con(self.h.known.t_unit, &[]),
        };
        let run = self.c.var(run);
        let e = self.c.ty_app(run, &[arg]);
        let e = self.c.app(e, &[m]);
        let ty = self.c.type_of(e);
        let (wt, rt) = self.c.as_fun(ty).expect("runMainIO returns an action");
        let w = self.c.fresh("w", wt);
        let we = self.c.var(w);
        let e = self.c.app(e, &[we]);
        let e = self.c.lam(&[w], e);
        let ty = self.c.tys.func(wt, rt);
        let v = self.c.fresh("main#", ty);
        self.c.vars[v.0 as usize].global = true;
        self.c.tops.push((v, e));
        self.c.main = v;
    }

    /// The Core variable of a top-level name, asking for its definition.
    fn global(&mut self, v: VarId) -> V {
        let w = self.vmap[v.0 as usize];
        if w != V::NONE {
            return w;
        }
        if let Some(at) = self.session.made.get(&v).copied() {
            return self.made(v, at);
        }
        let kind = self.h.var(v).kind;
        let item = match kind {
            VarKind::Method(c, i) => Item::Method(v, c, i),
            VarKind::Selector(t) => Item::Selector(v, t),
            VarKind::Foreign(f) => Item::Foreign(v, f),
            _ => {
                let b = *self.bind_of.get(&v).unwrap_or_else(|| {
                    let n = self.h.var(v);
                    panic!("no binding for `{}' in {}", self.c.names.str(n.name), self.h.modules[n.module.0 as usize].file)
                });
                if let BindKind::Pat(p, _) = self.h.bind(b).kind {
                    for x in self.pat_vars(p) {
                        self.declare(x, true);
                    }
                    self.queue.push(Item::Bind(b));
                    return self.vmap[v.0 as usize];
                }
                Item::Bind(b)
            }
        };
        self.queue.push(item);
        self.declare(v, true)
    }
    /// A constant that exists already: `case live# of Ret# x -> x`.
    fn made(&mut self, v: VarId, at: u64) -> V {
        let w = self.declare(v, true);
        let mut t = self.c.vars[w.0 as usize].ty;
        let mut tvs = vec![];
        if let TyNode::Forall(vs, _, b) = self.c.tys.node(t) {
            tvs = self.c.tys.vec(vs);
            t = b;
        }
        let ret = self.c.ret_con;
        let ty = self.c.tys.con(self.h.cons[ret.0 as usize].tycon, &[t]);
        let poly = if tvs.is_empty() { ty } else { self.c.tys.forall(&tvs, &[], ty) };
        self.c.prims.push(Prim { op: Op::Live(at), name: self.h.var(v).name, ty: poly });
        let p = PrimId(self.c.prims.len() as u32 - 1);
        let args: Vec<Ty> = tvs.iter().map(|v| self.c.tys.var(*v)).collect();
        let (ts, none) = (self.c.mk_tys(&args), self.c.mk::<E>(&[]));
        let e = self.c.e(CE::Prim(p, ts, none));
        let (b, x) = (self.c.fresh("r", ty), self.c.fresh("x", t));
        let body = self.c.var(x);
        let vars = self.c.mk(&[x]);
        let e = self.c.case(e, b, t, &[Alt { con: AltCon::Con(ret), tvs: List::new(0, 0), vars, body }]);
        let e = self.c.ty_lam(&tvs, e);
        self.top(w, e);
        w
    }
    fn is_own(&self, m: ModId) -> bool {
        m.0 as usize + 1 == self.h.modules.len()
    }
    fn declare(&mut self, v: VarId, global: bool) -> V {
        let t = self.ty(self.t.var_ty[v.0 as usize]);
        let w = self.c.new_var(self.h.var(v).name, t);
        self.c.vars[w.0 as usize].global = global;
        self.c.vars[w.0 as usize].own = global && self.is_own(self.h.var(v).module);
        if global {
            self.c.homes.insert(w, Home(self.h.var(v).module.0, v.0));
        }
        self.vmap[v.0 as usize] = w;
        w
    }

    fn item(&mut self, i: Item) {
        match i {
            Item::Bind(b) => {
                self.module = self.h.bind(b).module;
                let mut out = Vec::new();
                self.bind(b, true, &mut out);
                if self.module.0 >= self.session.from {
                    let vars = match self.h.bind(b).kind {
                        BindKind::Fun(v, _) => vec![v],
                        BindKind::Pat(p, _) => self.pat_vars(p),
                    };
                    for v in vars.into_iter().filter(|v| self.h.var(*v).kind == VarKind::Top) {
                        let w = self.vmap[v.0 as usize];
                        let constant = |b: &Bnd| match b {
                            Bnd::One(x, e) => *x == w && !self.is_fun(*e),
                            Bnd::Rec(bs) => bs.iter().any(|(x, e)| *x == w && !self.is_fun(*e)),
                            Bnd::Force(_) => false,
                        };
                        if out.iter().any(constant) && !self.c.names.str(self.h.var(v).name).starts_with('$') {
                            self.session.kept.push(v);
                            self.c.keep.push(w);
                        }
                    }
                }
                for b in out {
                    match b {
                        Bnd::One(v, e) => self.top(v, e),
                        Bnd::Rec(bs) => bs.into_iter().for_each(|(v, e)| self.top(v, e)),
                        Bnd::Force(_) => {}
                    }
                }
            }
            Item::Method(v, c, i) => {
                let k = self.c.dict_con(c);
                let n = self.t.classes[c.0 as usize].supers.len();
                let tvs = self.t.classes[c.0 as usize].tvs.clone();
                let e = self.selector_fn(&tvs, &[k], |_| Some(n + i as usize), v);
                self.top(self.vmap[v.0 as usize], e);
            }
            Item::Selector(v, tc) => {
                let cons = self.h.tycon(tc).cons.clone();
                if self.h.tycon(tc).newtype {
                    // The field is the value itself.
                    let con = &self.c.cons[cons[0].0 as usize];
                    let (univ, ty, field) = (con.univ.clone(), con.result, con.fields[0]);
                    let x = self.c.fresh("x", ty);
                    let xe = self.c.var(x);
                    let n = self.field_dicts(ConId(cons[0].0), 0);
                    let e = self.selected(&univ, x, field, n, xe);
                    return self.top(self.vmap[v.0 as usize], e);
                }
                let h = self.h;
                let univ = self.c.cons[cons[0].0 as usize].univ.clone();
                let ks: Vec<ConId> = cons.iter().map(|c| ConId(c.0)).collect();
                let pos = |k: ConId| h.cons[k.0 as usize].fields.iter().position(|f| *f == v);
                let e = self.selector_fn(&univ, &ks, pos, v);
                self.top(self.vmap[v.0 as usize], e);
            }
            Item::Foreign(v, f) => self.foreign(v, f),
            Item::Inst(i) => self.instance(i),
            Item::Dict(v, ev) => {
                let e = self.ev_node(ev);
                self.top(v, e);
            }
        }
    }
    fn is_fun(&self, mut e: E) -> bool {
        while let CE::TyLam(_, b) = self.c.at(e) {
            e = b;
        }
        matches!(self.c.at(e), CE::Lam(..))
    }
    fn top(&mut self, v: V, e: E) {
        self.c.tops.push((v, e));
    }

    /// `/\ tvs -> \r -> case r of K .. x .. -> x` over the constructors `ks`,
    /// where `field` gives the position of the selected field.
    fn selector_fn(&mut self, tvs: &[TvId], ks: &[ConId], field: impl Fn(ConId) -> Option<usize>, v: VarId) -> E {
        let args: Vec<Ty> = tvs.iter().map(|v| self.c.tys.var(*v)).collect();
        let s = self.c.con_subst(ks[0], &args);
        let rt = self.c.con_of(ks[0]).result;
        let rt = self.c.tys.subst(rt, &s);
        let r = self.c.fresh("r", rt);
        let family = self.c.con_of(ks[0]).family as usize;
        let mut alts = Vec::new();
        let mut res = None;
        for k in ks {
            let Some(i) = field(*k) else { continue };
            let s = self.c.con_subst(*k, &args);
            let (ex, fields) = (self.c.con_of(*k).ex.clone(), self.c.con_of(*k).fields.clone());
            let skip = fields.len() - self.h.cons.get(k.0 as usize).map_or(fields.len(), |c| c.args.len());
            let vs: Vec<V> = fields
                .into_iter()
                .map(|t| {
                    let t = self.c.tys.subst(t, &s);
                    self.c.fresh("x", t)
                })
                .collect();
            let x = vs[i + skip];
            res = Some(self.c.vars[x.0 as usize].ty);
            let body = self.c.var(x);
            let vars = self.c.mk(&vs);
            let tvs = self.c.mk_tvs(&ex);
            alts.push(Alt { con: AltCon::Con(*k), tvs, vars, body });
        }
        let res = res.unwrap();
        if alts.len() < family {
            let msg = self.c.names.str(self.h.var(v).name).to_string();
            let body = self.error_call(self.h.known.sel_error, &msg, res);
            alts.push(Alt { con: AltCon::Default, tvs: List::new(0, 0), vars: List::new(0, 0), body });
        }
        let re = self.c.var(r);
        let b = self.c.fresh("r", rt);
        let e = self.c.case(re, b, res, &alts);
        if matches!(self.h.var(v).kind, VarKind::Selector(_)) {
            let n = ks.iter().find_map(|k| Some(self.field_dicts(*k, field(*k)?))).unwrap();
            return self.selected(tvs, r, res, n, e);
        }
        let e = self.c.lam(&[r], e);
        self.c.ty_lam(tvs, e)
    }
    /// How many dictionaries the value of a field takes.
    fn field_dicts(&self, k: ConId, i: usize) -> usize {
        match self.c.tys.node(self.t.cons[k.0 as usize].fields[i]) {
            TyNode::Forall(_, ps, _) => self.c.tys.list(ps).filter(|p| self.c.tys.has_ev(*p)).count(),
            _ => 0,
        }
    }
    /// `\r -> e`, where `e` is the selected field. The quantifiers and the
    /// contexts of its type come before `r`, as in the type of the selector.
    fn selected(&mut self, tvs: &[TvId], r: V, field: Ty, dicts: usize, mut e: E) -> E {
        let mut tvs = tvs.to_vec();
        let mut params = Vec::new();
        // A context without variables, as in `forall. C m => t', is just a function by now.
        let (vs, mut t) = match self.c.tys.node(field) {
            TyNode::Forall(vs, _, t) => (self.c.tys.vec(vs), t),
            _ => (vec![], field),
        };
        if !vs.is_empty() {
            let mut s = Vec::new();
            for v in vs {
                let w = self.c.tys.new_tv(self.c.tys.tv_names[v.0 as usize]);
                tvs.push(w);
                s.push((v, self.c.tys.var(w)));
            }
            t = self.c.tys.subst(t, &s);
            let args: Vec<Ty> = s.into_iter().map(|x| x.1).collect();
            e = self.c.ty_app(e, &args);
        }
        if dicts > 0 {
            for _ in 0..dicts {
                let (d, rest) = self.c.tys.as_fun(t).unwrap();
                params.push(self.c.fresh("d", d));
                t = rest;
            }
            let ds: Vec<E> = params.iter().map(|d| self.c.var(*d)).collect();
            e = self.c.app(e, &ds);
        }
        params.push(r);
        let e = self.c.lam(&params, e);
        self.c.ty_lam(&tvs, e)
    }

    fn cfun(&mut self, name: &str) -> Op {
        self.c.cfuns.push(name.to_string());
        Op::C(self.c.cfuns.len() as u32 - 1)
    }
    fn foreign(&mut self, v: VarId, f: u32) {
        let f = &self.h.foreigns[f as usize];
        self.module = self.h.var(v).module;
        let w = self.vmap[v.0 as usize];
        let ty = self.c.vars[w.0 as usize].ty;
        let entity = &f.entity;
        if !f.prim {
            let e = self.foreign_c(entity, ty);
            return self.top(w, e);
        }
        let op = if let Some(c) = entity.strip_prefix("c:") {
            self.cfun(c)
        } else {
            match Op::named(entity) {
                Some(op) => op,
                // Only names that ghc makes for such code: another one is a mistake.
                None if !entity.ends_with("zh") && !entity.starts_with("stg_") => panic!("unknown primitive `{entity}'"),
                None => {
                    // The code is in a `.cmm' file, which is for the runtime system of ghc. A
                    // program may have such a function and never call it.
                    let msg = format!("the primitive `{entity}' is Cmm code, which shsc cannot compile");
                    let e = self.error_call(self.h.known.no_method, &msg, ty);
                    return self.top(w, e);
                }
            }
        };
        self.c.prims.push(Prim { op, name: self.h.var(v).name, ty });
        let p = PrimId(self.c.prims.len() as u32 - 1);
        let (tvs, mut t) = match self.c.tys.node(ty) {
            TyNode::Forall(vs, _, b) => (self.c.tys.vec(vs), b),
            _ => (vec![], ty),
        };
        let mut params = Vec::new();
        while let Some((a, r)) = self.c.as_fun(t) {
            params.push(self.c.fresh("a", a));
            t = r;
        }
        let ts: Vec<Ty> = tvs.iter().map(|v| self.c.tys.var(*v)).collect();
        let mut args: Vec<E> = params.iter().map(|v| self.c.var(*v)).collect();
        let forced = (op == Op::DataToTag).then(|| {
            let x = self.c.fresh("x", self.c.vars[params[0].0 as usize].ty);
            (std::mem::replace(&mut args[0], self.c.var(x)), x)
        });
        let (ts, args) = (self.c.mk_tys(&ts), self.c.mk(&args));
        let mut e = self.c.e(CE::Prim(p, ts, args));
        if let Some((a, x)) = forced {
            e = self.c.eval(a, x, t, e);
        }
        let e = self.c.lam(&params, e);
        let e = self.c.ty_lam(&tvs, e);
        self.top(w, e);
    }

    // ----- dictionaries -----

    fn inst_var(&mut self, i: InstId) -> V {
        if self.insts[i.0 as usize] != V::NONE {
            return self.insts[i.0 as usize];
        }
        let inst = &self.h.insts[i.0 as usize];
        let it = &self.t.inst_tys[i.0 as usize];
        let (tvs, dicts, args) = (it.tvs.clone(), it.dicts.clone(), it.args.clone());
        let args: Vec<Ty> = args.into_iter().map(|t| self.ty(t)).collect();
        let mut t = self.c.tys.dict(inst.class, &args);
        for d in dicts.iter().rev() {
            let p = self.pred(self.t.dict_ty[d.0 as usize]);
            t = self.c.tys.func(p, t);
        }
        let t = self.c.tys.forall(&tvs, &[], t);
        let head = args.last().map(|a| match self.c.tys.node(*a) {
            TyNode::Con(c, _) => self.c.names.str(self.h.tycon(c).name).to_string(),
            _ => String::new(),
        });
        let n = format!("$f{}{}", self.c.names.str(self.h.class(inst.class).name), head.unwrap_or_default());
        let v = self.c.fresh(&n, t);
        self.c.vars[v.0 as usize].global = true;
        self.c.vars[v.0 as usize].own = self.is_own(inst.module);
        self.c.homes.insert(v, Home(inst.module.0, 1 << 31 | i.0));
        self.insts[i.0 as usize] = v;
        self.queue.push(Item::Inst(i));
        v
    }

    fn instance(&mut self, i: InstId) {
        let inst = &self.h.insts[i.0 as usize];
        self.module = inst.module;
        let it = &self.t.inst_tys[i.0 as usize];
        let (tvs, dicts, args) = (it.tvs.clone(), it.dicts.clone(), it.args.clone());
        let (supers, rep) = (it.supers.clone(), it.rep);
        let args: Vec<Ty> = args.into_iter().map(|t| self.ty(t)).collect();
        let k = self.c.dict_con(inst.class);
        let abs = Abs { tvs: tvs.clone(), dicts };
        let me = self.insts[i.0 as usize];
        let e = self.abstracted(&[abs.clone()], |s| {
            let self_ty = s.c.tys.dict(inst.class, &args);
            let this = s.c.fresh("self", self_ty);
            let mut used = false;
            let mut fields: Vec<E> = supers.into_iter().map(|e| s.ev(e)).collect();
            let n = fields.len();
            let ds: Vec<V> = abs.dicts.iter().map(|d| s.dmap[d]).collect();
            let ts: Vec<Ty> = tvs.iter().map(|v| s.c.tys.var(*v)).collect();
            let con_tys = s.c.con_subst(k, &args);
            let methods = s.h.class(inst.class).methods.clone();
            for (j, m) in methods.iter().enumerate() {
                let fty = s.c.con_of(k).fields[n + j];
                let fty = s.c.tys.subst(fty, &con_tys);
                let e = if let Some((p, ev)) = rep {
                    let d = s.ev(ev);
                    let p = s.ty(p);
                    s.field_of(d, p, n + j)
                } else if let Some(b) = inst.methods[j] {
                    let BindKind::Fun(v, _) = s.h.bind(b).kind else { unreachable!() };
                    let v = s.global(v);
                    let v = s.c.var(v);
                    let e = s.c.ty_app(v, &ts);
                    let ds: Vec<E> = ds.iter().map(|d| s.c.var(*d)).collect();
                    s.c.app(e, &ds)
                } else if let Some(b) = s.h.class(inst.class).defaults[j] {
                    let BindKind::Fun(v, _) = s.h.bind(b).kind else { unreachable!() };
                    let v = s.global(v);
                    let v = s.c.var(v);
                    let e = s.c.ty_app(v, &args);
                    let d = if ts.is_empty() && ds.is_empty() {
                        s.c.var(me)
                    } else {
                        used = true;
                        s.c.var(this)
                    };
                    s.c.app(e, &[d])
                } else {
                    let msg = s.at_line(inst.span, s.h.var(*m).name);
                    s.error_call(s.h.known.no_method, &msg, fty)
                };
                fields.push(e);
            }
            let ats = s.c.mk_tys(&args);
            let fs = s.c.mk(&fields);
            let e = s.c.e(CE::Con(k, ats, fs));
            if !used {
                return e;
            }
            let (vs, es) = (s.c.mk(&[this]), s.c.mk(&[e]));
            let b = s.c.var(this);
            s.c.e(CE::Rec(vs, es, b))
        });
        self.top(me, e);
    }

    /// Field `i` of the dictionary `d :: p`.
    fn field_of(&mut self, d: E, p: Ty, i: usize) -> E {
        let TyNode::Dict(cls, l) = self.c.tys.node(p) else { unreachable!() };
        let k = self.c.dict_con(cls);
        let args = self.c.tys.vec(l);
        let s = self.c.con_subst(k, &args);
        let fields = self.c.con_of(k).fields.clone();
        let vs: Vec<V> = fields
            .into_iter()
            .map(|t| {
                let t = self.c.tys.subst(t, &s);
                self.c.fresh("m", t)
            })
            .collect();
        let ty = self.c.vars[vs[i].0 as usize].ty;
        let body = self.c.var(vs[i]);
        let vars = self.c.mk(&vs);
        let b = self.c.fresh("d", p);
        self.c.case(d, b, ty, &[Alt { con: AltCon::Con(k), tvs: List::new(0, 0), vars, body }])
    }

    fn ev(&mut self, e: EvId) -> E {
        match self.t.evs[e.0 as usize].clone() {
            Ev::Same(e) => self.ev(e),
            Ev::Given(d) => {
                let v = self.dmap[&d];
                self.c.var(v)
            }
            Ev::Super(d, i) => {
                let p = self.ev_ty(d);
                let d = self.ev(d);
                self.field_of(d, p, i as usize)
            }
            Ev::Inst(i, tys, evs) => {
                if tys.is_empty() && evs.is_empty() {
                    let v = self.inst_var(i);
                    return self.c.var(v);
                }
                self.shared(e)
            }
            Ev::Typeable(..) | Ev::TypeableApp(..) | Ev::TypeableClass(..) | Ev::TypeableKnown(..) | Ev::Lit(_) | Ev::WithDict(_) | Ev::Field(..) => self.shared(e),
            Ev::Coercible(p) => {
                let p = self.ty(p);
                let TyNode::Dict(cls, l) = self.c.tys.node(p) else { unreachable!() };
                let (k, args) = (self.c.dict_con(cls), self.c.tys.vec(l));
                let (ats, none) = (self.c.mk_tys(&args), self.c.mk::<E>(&[]));
                self.c.e(CE::Con(k, ats, none))
            }
            Ev::Cast(e, _) => self.ev(e),
            Ev::Abs(_, a, e) => self.abstracted(&[a], |s| s.ev(e)),
            Ev::App(e, tys, evs, _) => {
                let f = self.ev(e);
                let tys: Vec<Ty> = tys.into_iter().map(|t| self.ty(t)).collect();
                let f = self.c.ty_app(f, &tys);
                let args: Vec<E> = evs.into_iter().map(|e| self.ev(e)).collect();
                self.c.app(f, &args)
            }
            Ev::Unsolved => unreachable!("unsolved constraint"),
        }
    }
    /// Whether evidence needs a dictionary parameter.
    fn by_given(&mut self, e: EvId) -> bool {
        if let Some(b) = self.given.get(&e) {
            return *b;
        }
        // Evidence may be cyclic.
        self.given.insert(e, false);
        let b = match self.t.evs[e.0 as usize].clone() {
            Ev::Given(_) | Ev::Abs(..) | Ev::App(..) => true,
            Ev::Super(e, _) | Ev::Same(e) | Ev::Cast(e, _) | Ev::TypeableKnown(e, _) => self.by_given(e),
            Ev::Inst(_, _, es) | Ev::Typeable(_, es) | Ev::TypeableClass(_, es) => es.into_iter().any(|e| self.by_given(e)),
            Ev::TypeableApp(a, b) => self.by_given(a) || self.by_given(b),
            Ev::Lit(_) | Ev::WithDict(_) | Ev::Field(..) | Ev::Coercible(_) | Ev::Unsolved => false,
        };
        self.given.insert(e, b);
        b
    }
    fn shared(&mut self, e: EvId) -> E {
        let t = self.ev_ty(e);
        if self.c.tys.has_var(t) {
            return self.ev_node(e);
        }
        if let Some(v) = self.dicts.get(&t) {
            let v = *v;
            return self.c.var(v);
        }
        if self.by_given(e) {
            return self.ev_node(e);
        }
        let v = self.c.fresh("$d", t);
        self.c.vars[v.0 as usize].global = true;
        self.dicts.insert(t, v);
        self.queue.push(Item::Dict(v, e));
        self.c.var(v)
    }
    fn build_dict(&mut self, i: InstId, tys: &[Ty], evs: &[EvId]) -> E {
        let v = self.inst_var(i);
        let v = self.c.var(v);
        let tys: Vec<Ty> = tys.iter().map(|t| self.ty(*t)).collect();
        let f = self.c.ty_app(v, &tys);
        let args: Vec<E> = evs.iter().map(|e| self.ev(*e)).collect();
        self.c.app(f, &args)
    }
    fn ev_node(&mut self, e: EvId) -> E {
        match self.t.evs[e.0 as usize].clone() {
            Ev::Inst(i, tys, evs) => {
                // It may need itself.
                if let Some(k) = self.making.iter().position(|m| m.0 == e) {
                    if self.making[k].1.is_none() {
                        let t = self.ev_ty(e);
                        self.making[k].1 = Some(self.c.fresh("$d", t));
                    }
                    return self.c.var(self.making[k].1.unwrap());
                }
                self.making.push((e, None));
                let d = self.build_dict(i, &tys, &evs);
                let made = self.making.last().unwrap().1;
                let d = match made {
                    Some(v) => {
                        // Dictionaries are passed evaluated, so this one has to exist before what it
                        // needs is made: each of its fields makes that for itself.
                        let p = self.ev_ty(e);
                        let TyNode::Dict(cls, l) = self.c.tys.node(p) else { unreachable!() };
                        let k = self.c.dict_con(cls);
                        let mut fields = Vec::new();
                        for n in 0..self.c.con_of(k).fields.len() {
                            let d = self.build_dict(i, &tys, &evs);
                            fields.push(self.field_of(d, p, n));
                        }
                        let ats = self.c.tys.vec(l);
                        let (ats, fs) = (self.c.mk_tys(&ats), self.c.mk(&fields));
                        let d = self.c.e(CE::Con(k, ats, fs));
                        let (vs, es, b) = (self.c.mk(&[v]), self.c.mk(&[d]), self.c.var(v));
                        self.c.e(CE::Rec(vs, es, b))
                    }
                    None => d,
                };
                self.making.pop();
                d
            }
            Ev::Typeable(tc, evs) => {
                let args: Vec<E> = evs.into_iter().map(|e| self.type_rep(e)).collect();
                // Types of the same name in two modules are not the same.
                let t = self.h.tycon(tc);
                let name = format!("{}|{}", self.c.names.str(self.h.modules[t.module.0 as usize].name), self.c.names.str(t.name));
                let r = self.con_rep(&name, &args);
                self.typeable_dict(e, r)
            }
            Ev::TypeableClass(c, evs) => {
                let args: Vec<E> = evs.into_iter().map(|e| self.type_rep(e)).collect();
                let t = self.h.class(c);
                let name = format!("{}|{}", self.c.names.str(self.h.modules[t.module.0 as usize].name), self.c.names.str(t.name));
                let r = self.con_rep(&name, &args);
                self.typeable_dict(e, r)
            }
            Ev::TypeableApp(f, x) => {
                let (f, x) = (self.type_rep(f), self.type_rep(x));
                let app = self.global(self.h.known.mk_tr_app);
                let app = self.c.var(app);
                let r = self.c.app(app, &[f, x]);
                self.typeable_dict(e, r)
            }
            Ev::TypeableKnown(ev, _) => {
                let p = self.ev_ty(ev);
                let d = self.ev(ev);
                let x = self.field_of(d, p, 0);
                let TyNode::Dict(c, l) = self.c.tys.node(p) else { unreachable!() };
                let args = self.c.tys.vec(l);
                let r = self.lit_rep(c, args[0], x);
                self.typeable_dict(e, r)
            }
            Ev::Lit(p) => {
                let p = self.ty(p);
                let TyNode::Dict(c, l) = self.c.tys.node(p) else { unreachable!() };
                let args = self.c.tys.vec(l);
                let lit = self.c.tys.as_lit(args[0]).unwrap().clone();
                let k = &self.h.known;
                let (known, x) = match lit {
                    TyLit::Num(n) => (k.c_nat, self.integer(false, &format!("{n:x}"))),
                    TyLit::Str(s) => (k.c_symbol, self.string(s.into_iter())),
                    TyLit::Char(c) => (k.c_char, self.boxed(k.c_hash, Lit::Int(c as i64))),
                };
                if c == self.h.known.c_typeable {
                    let r = self.lit_rep(known, args[0], x);
                    return self.typeable_dict(e, r);
                }
                let k = self.c.dict_con(c);
                let (ts, fs) = (self.c.mk_tys(&args), self.c.mk(&[x]));
                self.c.e(CE::Con(k, ts, fs))
            }
            Ev::Field(v, tys, p) => {
                let p = self.ty(p);
                let TyNode::Dict(c, l) = self.c.tys.node(p) else { unreachable!() };
                let f = self.global(v);
                let f = self.c.var(f);
                let tys: Vec<Ty> = tys.into_iter().map(|t| self.ty(t)).collect();
                let f = self.c.ty_app(f, &tys);
                let k = self.c.dict_con(c);
                let args = self.c.tys.vec(l);
                let (ts, fs) = (self.c.mk_tys(&args), self.c.mk(&[f]));
                self.c.e(CE::Con(k, ts, fs))
            }
            Ev::WithDict(p) => {
                // The method takes one and gives the dictionary to a function.
                let p = self.ty(p);
                let TyNode::Dict(c, l) = self.c.tys.node(p) else { unreachable!() };
                let args = self.c.tys.vec(l);
                let r = self.c.tys.new_tv(Sym(0));
                let rt = self.c.tys.var(r);
                let ft = self.c.tys.func(args[0], rt);
                let (m, f) = (self.c.fresh("m", args[1]), self.c.fresh("k", ft));
                let TyNode::Dict(inner, l) = self.c.tys.node(args[0]) else { unreachable!() };
                let ts = self.c.tys.vec(l);
                let mv = self.c.var(m);
                let k = self.c.dict_con(inner);
                let (ts, fs) = (self.c.mk_tys(&ts), self.c.mk(&[mv]));
                let d = self.c.e(CE::Con(k, ts, fs));
                let fv = self.c.var(f);
                let body = self.c.app(fv, &[d]);
                let body = self.c.lam(&[m, f], body);
                let body = self.c.ty_lam(&[r], body);
                let k = self.c.dict_con(c);
                let (ts, fs) = (self.c.mk_tys(&args), self.c.mk(&[body]));
                self.c.e(CE::Con(k, ts, fs))
            }
            _ => self.ev(e),
        }
    }
    /// The representation of the literal `t` with value `x`, by its class.
    fn lit_rep(&mut self, class: ClassId, t: Ty, x: E) -> E {
        let k = &self.h.known;
        let f = if class == k.c_nat {
            k.mk_tr_nat
        } else if class == k.c_symbol {
            k.mk_tr_symbol
        } else {
            k.mk_tr_char
        };
        let f = self.global(f);
        let f = self.c.var(f);
        let f = self.c.ty_app(f, &[t]);
        self.c.app(f, &[x])
    }
    /// `mkTrCon# "name" bits bits [args]`
    fn con_rep(&mut self, name: &str, args: &[E]) -> E {
        let f = self.global(self.h.known.mk_tr_con);
        let f = self.c.var(f);
        let mut rep = self.c.type_of(f);
        let mut bits_ty = rep;
        for i in 0..4 {
            let (arg, res) = self.c.as_fun(rep).unwrap();
            if i == 1 {
                bits_ty = arg;
            }
            rep = res;
        }
        let (nil, cons) = (ConId(self.h.known.nil.0), ConId(self.h.known.cons.0));
        let rts = self.c.mk_tys(&[rep]);
        let none = self.c.mk::<E>(&[]);
        let mut l = self.c.e(CE::Con(nil, rts, none));
        for r in args.iter().rev() {
            let fs = self.c.mk(&[*r, l]);
            l = self.c.e(CE::Con(cons, rts, fs));
        }
        let (a, b) = name_bits(name);
        let [a, b] = [a, b].map(|n| self.c.e(CE::Lit(Lit::Int(n as i64), bits_ty)));
        let name = self.addr(name.as_bytes());
        self.c.app(f, &[name, a, b, l])
    }
    /// The representation in a `Typeable` dictionary.
    fn type_rep(&mut self, ev: EvId) -> E {
        let p = self.ev_ty(ev);
        let d = self.ev(ev);
        let m = self.field_of(d, p, 0);
        let t = self.c.type_of(m);
        let (pt, _) = self.c.as_fun(t).unwrap();
        let TyNode::Con(proxy, a) = self.c.tys.node(pt) else { unreachable!() };
        let a = self.c.tys.vec(a);
        let ats = self.c.mk_tys(&a);
        let none = self.c.mk::<E>(&[]);
        let px = self.c.e(CE::Con(ConId(self.h.tycon(proxy).cons[0].0), ats, none));
        self.c.app(m, &[px])
    }
    /// The dictionary of `Typeable` for a representation, which is shared
    /// between uses of the dictionary.
    fn typeable_dict(&mut self, e: EvId, body: E) -> E {
        let t = self.ev_ty(e);
        let TyNode::Dict(cls, l) = self.c.tys.node(t) else { unreachable!() };
        let args = self.c.tys.vec(l);
        let k = self.c.dict_con(cls);
        let s = self.c.con_subst(k, &args);
        let mty = self.c.con_of(k).fields[0];
        let mty = self.c.tys.subst(mty, &s);
        let (pt, rep) = self.c.as_fun(mty).unwrap();
        let r = self.c.fresh("rep", rep);
        let x = self.c.fresh("p", pt);
        let re = self.c.var(r);
        let m = self.c.lam(&[x], re);
        let ats = self.c.mk_tys(&args);
        let fs = self.c.mk(&[m]);
        let d = self.c.e(CE::Con(k, ats, fs));
        self.c.e(CE::Let(r, body, d))
    }
    /// The constraint that a piece of evidence proves.
    fn ev_ty(&mut self, e: EvId) -> Ty {
        match self.t.evs[e.0 as usize].clone() {
            Ev::Same(e) => self.ev_ty(e),
            Ev::Given(d) => self.pred(self.t.dict_ty[d.0 as usize]),
            Ev::Super(d, i) => {
                let p = self.ev_ty(d);
                let TyNode::Dict(cls, l) = self.c.tys.node(p) else { unreachable!() };
                let args = self.c.tys.vec(l);
                let k = self.c.dict_con(cls);
                let s = self.c.con_subst(k, &args);
                let f = self.c.con_of(k).fields[i as usize];
                self.c.tys.subst(f, &s)
            }
            Ev::Inst(i, tys, _) => {
                let it = &self.t.inst_tys[i.0 as usize];
                let (tvs, args) = (it.tvs.clone(), it.args.clone());
                let s: Vec<(TvId, Ty)> = tvs.into_iter().zip(tys).map(|(v, t)| (v, self.ty(t))).collect();
                let args: Vec<Ty> = args.into_iter().map(|a| self.c.tys.subst(a, &s)).collect();
                self.c.tys.dict(self.h.insts[i.0 as usize].class, &args)
            }
            ev @ (Ev::Typeable(..) | Ev::TypeableClass(..)) => {
                let (Ev::Typeable(_, evs) | Ev::TypeableClass(_, evs)) = &ev else { unreachable!() };
                let mut args = Vec::new();
                for e in evs {
                    let p = self.ev_ty(*e);
                    let TyNode::Dict(_, l) = self.c.tys.node(p) else { unreachable!() };
                    args.push(self.c.tys.vec(l)[0]);
                }
                let t = match ev {
                    Ev::TypeableClass(c, _) => self.c.tys.dict(c, &args),
                    // The instance's own type, as everywhere else.
                    Ev::Typeable(tc, _) if self.c.tys.is_data_fam(tc) => self.c.tys.fam(tc, &args),
                    Ev::Typeable(tc, _) => self.c.tys.con(tc, &args),
                    _ => unreachable!(),
                };
                self.c.tys.dict(self.h.known.c_typeable, &[t])
            }
            Ev::TypeableApp(f, x) => {
                let mut arg = |e| {
                    let p = self.ev_ty(e);
                    let TyNode::Dict(_, l) = self.c.tys.node(p) else { unreachable!() };
                    self.c.tys.vec(l)[0]
                };
                let (f, x) = (arg(f), arg(x));
                let t = self.c.tys.app(f, x);
                self.c.tys.dict(self.h.known.c_typeable, &[t])
            }
            Ev::Cast(_, p) | Ev::Abs(p, ..) | Ev::App(_, _, _, p) => self.pred(p),
            Ev::Coercible(p) | Ev::Lit(p) | Ev::TypeableKnown(_, p) | Ev::WithDict(p) | Ev::Field(_, _, p) => self.ty(p),
            Ev::Unsolved => unreachable!("unsolved constraint"),
        }
    }

    // ----- errors and literals -----

    fn addr(&mut self, s: &[u8]) -> E {
        let i = self.c.str_lit(s);
        let t = self.c.tys.con(self.h.known.addr_h, &[]);
        self.c.e(CE::Lit(Lit::Str(i), t))
    }
    fn string(&mut self, cs: impl Iterator<Item = u32>) -> E {
        let mut bytes = Vec::new();
        let mut ascii = true;
        for c in cs {
            ascii &= (1..0x80).contains(&c);
            // UTF-8, except that NUL takes two bytes and surrogates are kept.
            match c {
                1..0x80 => bytes.push(c as u8),
                0..0x800 => bytes.extend([0xc0 | (c >> 6) as u8, 0x80 | (c & 63) as u8]),
                0..0x10000 => {
                    bytes.extend([0xe0 | (c >> 12) as u8, 0x80 | (c >> 6 & 63) as u8, 0x80 | (c & 63) as u8])
                }
                _ => bytes.extend([
                    0xf0 | (c >> 18) as u8,
                    0x80 | (c >> 12 & 63) as u8,
                    0x80 | (c >> 6 & 63) as u8,
                    0x80 | (c & 63) as u8,
                ]),
            }
        }
        if bytes.is_empty() {
            let t = self.c.tys.con(self.h.known.char, &[]);
            let ts = self.c.mk_tys(&[t]);
            let none = self.c.mk::<E>(&[]);
            return self.c.e(CE::Con(ConId(self.h.known.nil.0), ts, none));
        }
        let f = self.global(if ascii { self.h.known.unpack } else { self.h.known.unpack_utf8 });
        let f = self.c.var(f);
        let s = self.addr(&bytes);
        self.c.app(f, &[s])
    }
    fn error_call(&mut self, f: VarId, msg: &str, ty: Ty) -> E {
        let f = self.global(f);
        let f = self.c.var(f);
        let f = self.c.ty_app(f, &[ty]);
        let s = self.string(msg.chars().map(|c| c as u32));
        self.c.app(f, &[s])
    }
    fn at_line(&mut self, span: Span, name: Sym) -> String {
        let m = &self.h.modules[self.module.0 as usize];
        let (l, c) = line_col(&m.src, span.lo);
        let file = m.file.rsplit('/').next().unwrap_or("");
        format!("{file}:{l}:{c}|{}", self.c.names.str(name))
    }
    /// Boxed constant of a type the compiler knows, from a primitive one.
    fn boxed(&mut self, con: DConId, l: Lit) -> E {
        let t = self.c.cons[con.0 as usize].fields[0];
        let l = self.c.e(CE::Lit(l, t));
        let (ts, fs) = (self.c.mk_tys(&[]), self.c.mk(&[l]));
        self.c.e(CE::Con(ConId(con.0), ts, fs))
    }
    fn prim_lit(&mut self, l: &syntax::lexer::Lit) -> Lit {
        use syntax::lexer::Lit as L;
        match l {
            L::Int(n) => Lit::Int(*n as i64),
            L::Char(c) => Lit::Int(*c as i64),
            L::Prim(Tok::FloatHash, l) => Lit::Double((self.float(l) as f32 as f64).to_bits()),
            L::Prim(_, l) => match &**l {
                L::Frac(_) => Lit::Double(self.float(l).to_bits()),
                L::Str(s) => {
                    let b: Vec<u8> = s.iter().map(|c| *c as u8).collect();
                    Lit::Str(self.c.str_lit(&b))
                }
                l => self.prim_lit(l),
            },
            _ => unreachable!(),
        }
    }
    fn float(&self, l: &syntax::lexer::Lit) -> f64 {
        use syntax::lexer::Lit as L;
        match l {
            L::Int(n) => *n as f64,
            L::BigInt(s) => {
                // Decimal text rounds correctly, so go through it.
                hex_to_dec(self.c.names.str(*s)).parse().unwrap()
            }
            L::Frac(s) => self.c.names.str(*s).parse().unwrap(),
            _ => unreachable!(),
        }
    }
    fn integer(&mut self, neg: bool, hex: &str) -> E {
        if let Ok(n) = i128::from_str_radix(hex, 16) {
            if let Ok(n) = i64::try_from(if neg { -n } else { n }) {
                return self.boxed(self.h.known.integer_small, Lit::Int(n));
            }
        }
        let s = format!("{}{hex}", if neg { "-" } else { "" });
        let f = self.global(self.h.known.big_lit);
        let f = self.c.var(f);
        let s = self.addr(s.as_bytes());
        self.c.app(f, &[s])
    }
    /// A literal at type `t`, with evidence when the type is not known.
    fn literal(&mut self, l: u32, neg: bool, t: Ty, ev: Option<EvId>) -> E {
        use syntax::lexer::Lit as L;
        let kn = &self.h.known;
        let lit = &self.h.lits[l as usize];
        let hex = match lit {
            L::Char(c) => return self.boxed(kn.c_hash, Lit::Int(*c as i64)),
            L::Str(s) => {
                let list = matches!(self.c.tys.node(t), TyNode::Con(c, _) if c == kn.list);
                let from = kn.from_string;
                let s = self.string(s.iter().copied());
                return match ev {
                    Some(ev) if !list => self.method_call(from, ev, t, s),
                    _ => s,
                };
            }
            L::Prim(..) => {
                let p = self.prim_lit(lit);
                return self.c.e(CE::Lit(p, t));
            }
            L::Int(n) => format!("{n:x}"),
            L::BigInt(s) => self.c.names.str(*s).to_string(),
            L::Frac(_) => String::new(),
        };
        let head = match self.c.tys.node(t) {
            TyNode::Con(c, l) if l.len == 0 => c,
            _ => TyConId::NONE,
        };
        if head == kn.double || head == kn.float {
            let f = self.float(lit) * if neg { -1.0 } else { 1.0 };
            let (k, f) = if head == kn.double { (kn.d_hash, f) } else { (kn.f_hash, f as f32 as f64) };
            return self.boxed(k, Lit::Double(f.to_bits()));
        }
        if !matches!(lit, L::Frac(_)) {
            let wrap = || {
                // Only the low 64 bits matter.
                let h = &hex[hex.len().saturating_sub(16)..];
                let n = u64::from_str_radix(h, 16).unwrap();
                Lit::Int(if neg { n.wrapping_neg() } else { n } as i64)
            };
            if head == kn.int {
                return self.boxed(kn.i_hash, wrap());
            }
            if head == kn.word {
                return self.boxed(kn.w_hash, wrap());
            }
            if head == kn.integer {
                return self.integer(neg, &hex);
            }
            let (ev, n) = (ev.unwrap(), self.integer(false, &hex));
            let x = self.method_call(kn.from_integer, ev, t, n);
            return if neg { self.method_call(kn.negate, ev, t, x) } else { x };
        }
        let L::Frac(s) = lit else { unreachable!() };
        let (n, d) = rational(self.c.names.str(*s));
        let n = self.integer(neg, &n);
        let d = self.integer(false, &d);
        let f = self.global(kn.mk_ratio);
        let f = self.c.var(f);
        let r = self.c.app(f, &[n, d]);
        self.method_call(kn.from_rational, ev.unwrap(), t, r)
    }
    /// `m @t dict arg` for a method of a one-parameter class.
    fn method_call(&mut self, m: VarId, ev: EvId, t: Ty, arg: E) -> E {
        let f = self.global(m);
        let f = self.c.var(f);
        let f = self.c.ty_app(f, &[t]);
        let d = self.ev(ev);
        self.c.app(f, &[d, arg])
    }

    // ----- expressions -----

    /// `tagToEnum#` for one type.
    fn tag_to_enum(&mut self, t: Ty) -> Option<E> {
        let TyNode::Con(c, _) = self.c.tys.node(t) else { return None };
        let cons = self.h.tycon(c).cons.clone();
        if cons.is_empty() || cons.iter().any(|k| !self.h.con(*k).fields.is_empty()) {
            return None;
        }
        let int = self.c.tys.con(self.h.known.int_h, &[]);
        let (n, b) = (self.c.fresh("n", int), self.c.fresh("w", int));
        let TyNode::Con(_, l) = self.c.tys.node(t) else { unreachable!() };
        let tys = self.c.tys.vec(l);
        let mut alts = Vec::new();
        for (i, k) in cons.iter().enumerate() {
            let body = self.con_with(*k, &tys, None);
            // The compiler checks nothing here, so the last one takes the rest.
            let con = if i + 1 < cons.len() { AltCon::Lit(Lit::Int(i as i64)) } else { AltCon::Default };
            alts.push(Alt { con, tvs: List::new(0, 0), vars: List::new(0, 0), body });
        }
        let s = self.c.var(n);
        let e = self.c.case(s, b, t, &alts);
        Some(self.c.lam(&[n], e))
    }
    fn use_var(&mut self, v: VarId, e: EId) -> E {
        if v == self.h.known.tag_to_enum {
            let t = self.t.insts.get(&e).and_then(|s| s.first()).and_then(|s| s.tys.first()).copied();
            let t = t.map(|t| self.ty(t));
            if let Some(e) = t.and_then(|t| self.tag_to_enum(t)) {
                return e;
            }
        }
        let w = self.global_or_local(v);
        let mut x = self.c.var(w);
        let steps = self.t.insts.get(&e).cloned();
        match steps {
            Some(steps) => {
                for s in steps {
                    let tys: Vec<Ty> = s.tys.into_iter().map(|t| self.ty(t)).collect();
                    x = self.c.ty_app(x, &tys);
                    let evs: Vec<E> = s.evs.into_iter().map(|e| self.ev(e)).collect();
                    x = self.c.app(x, &evs);
                }
                if matches!(self.c.names.str(self.h.var(v).name), "unsafeCoerce" | "unsafeCoerce#") {
                    x = self.cast_to_dict(w, x);
                }
            }
            None if self.knots.iter().any(|k| k.0 == v) => {
                let k = self.knots.iter_mut().find(|k| k.0 == v).unwrap();
                k.2 = true;
                x = self.c.var(k.1);
            }
            None => {
                // A use inside its own binding group has the plain type.
                let t = self.c.vars[w.0 as usize].ty;
                if let (TyNode::Forall(..), Some(b)) = (self.c.tys.node(t), self.bind_of.get(&v)) {
                    if let Some(abs) = self.t.abs.get(b).cloned() {
                        for a in abs {
                            let tys: Vec<Ty> = a.tvs.iter().map(|v| self.c.tys.var(*v)).collect();
                            x = self.c.ty_app(x, &tys);
                            let ds: Vec<E> = a
                                .dicts
                                .iter()
                                .map(|d| {
                                    let d = self.dmap[d];
                                    self.c.var(d)
                                })
                                .collect();
                            x = self.c.app(x, &ds);
                        }
                    }
                } else if self.t.abs.get(self.bind_of.get(&v).unwrap_or(&BindId(NONE))).is_some_and(|a| !a[0].dicts.is_empty()) {
                    // Only constraints were abstracted, no type variables.
                    let abs = self.t.abs[&self.bind_of[&v]].clone();
                    let ds: Vec<V> = abs[0].dicts.iter().map(|d| self.dmap[d]).collect();
                    let ds: Vec<E> = ds.into_iter().map(|d| self.c.var(d)).collect();
                    x = self.c.app(x, &ds);
                }
            }
        }
        x
    }
    /// `unsafeCoerce f`, where `f` is a newtype around `forall s. C s => t` or `C => t` and is made a
    /// function of what the only method of `C` is. In ghc that method is the dictionary, and
    /// packages make instances from values this way. Here the function boxes its argument.
    fn cast_to_dict(&mut self, w: V, x: E) -> E {
        let CE::TyApp(_, l) = self.c.at(x) else { return x };
        let [from, to] = self.c.vec(l)[..] else { return x };
        let inner = self.c.expose(from);
        let (vs, t) = match self.c.tys.node(inner) {
            TyNode::Forall(vs, _, t) => (self.c.tys.vec::<TvId>(vs), t),
            _ => (vec![], inner),
        };
        let (Some((d, rest)), Some((arg, _))) = (self.c.tys.as_fun(t), self.c.tys.as_fun(to)) else { return x };
        let TyNode::Dict(cls, _) = self.c.tys.node(d) else { return x };
        let k = self.c.dict_con(cls);
        if self.c.con_of(k).fields.len() != 1 || matches!(self.c.tys.node(arg), TyNode::Dict(..)) {
            return x;
        }
        // Which type the variables stand for makes no difference.
        let unit = self.c.tys.con(self.h.known.t_unit, &[]);
        let s: Vec<(TvId, Ty)> = vs.into_iter().map(|v| (v, unit)).collect();
        let (d, rest) = (self.c.tys.subst(d, &s), self.c.tys.subst(rest, &s));
        let TyNode::Dict(_, l) = self.c.tys.node(d) else { return x };
        let args = self.c.tys.vec(l);
        let s = self.c.con_subst(k, &args);
        let field = self.c.con_of(k).fields[0];
        let field = self.c.tys.subst(field, &s);
        // \f a -> cast (cast f (D:C (cast a)))
        let (f, a) = (self.c.fresh("f", from), self.c.fresh("a", arg));
        let (cast, fv, av) = (self.c.var(w), self.c.var(f), self.c.var(a));
        let method = self.c.ty_app(cast, &[arg, field]);
        let method = self.c.app(method, &[av]);
        let (ts, fs) = (self.c.mk_tys(&args), self.c.mk(&[method]));
        let dict = self.c.e(CE::Con(k, ts, fs));
        let takes = self.c.tys.func(d, rest);
        let g = self.c.ty_app(cast, &[from, takes]);
        let g = self.c.app(g, &[fv, dict]);
        let (_, result) = self.c.tys.as_fun(to).unwrap();
        let g2 = self.c.ty_app(cast, &[rest, result]);
        let body = self.c.app(g2, &[g]);
        self.c.lam(&[f, a], body)
    }
    fn global_or_local(&mut self, v: VarId) -> V {
        let w = self.vmap[v.0 as usize];
        if w != V::NONE { w } else { self.global(v) }
    }

    /// Constructor applied to `args`, evaluating strict fields and adding
    /// parameters for missing arguments.
    /// Whether these are the constructor and types of `(# World#, a #)`, which
    /// is represented as `Ret# a`.
    fn is_ret(&self, k: ConId, tys: &[Ty]) -> bool {
        tys.len() == 2 && self.h.cons[k.0 as usize].tycon == self.h.known.pair_h && self.c.tys.is_world(tys[0])
    }
    fn con_app(&mut self, k: ConId, e: EId, mut args: Vec<E>) -> E {
        if self.proxy == Some(self.h.cons[k.0 as usize].tycon) {
            let t = self.c.tys.con(self.h.known.world, &[]);
            return self.c.e(CE::Lit(Lit::Int(0), t));
        }
        let mut tys = Vec::new();
        let mut fields = Vec::new();
        for s in self.t.insts.get(&e).cloned().unwrap_or_default() {
            tys.extend(s.tys.into_iter().map(|t| self.ty(t)));
            for e in s.evs {
                let e = self.ev(e);
                fields.push(e);
            }
        }
        if self.is_ret(k, &tys) && args.len() == 2 {
            // `(# w, x #)` runs what gives `w`, then returns `x`.
            let r = self.con_with(DConId(self.c.ret_con.0), &tys[1..], args[1]);
            if matches!(self.c.at(args[0]), CE::Var(_) | CE::Lit(..)) {
                return r;
            }
            let (w, t) = (self.c.fresh("w", tys[0]), self.c.type_of(r));
            return self.c.eval(args[0], w, t, r);
        }
        let s = self.c.con_subst(k, &tys);
        let n = self.c.con_of(k).fields.len();
        let mut params = Vec::new();
        while fields.len() + args.len() < n {
            let t = self.c.con_of(k).fields[fields.len() + args.len()];
            let t = self.c.tys.subst(t, &s);
            let v = self.c.fresh("x", t);
            params.push(v);
            args.push(self.c.var(v));
        }
        // More arguments than fields: a newtype around a function.
        let extra = args.split_off(n - fields.len());
        fields.extend(args);
        let mut r = if self.c.con_of(k).newtype {
            fields[0]
        } else {
            let mut evals = Vec::new();
            for (i, f) in fields.iter_mut().enumerate() {
                let c = self.c.con_of(k);
                if c.strict[i] && !matches!(self.c.at(*f), CE::Lit(..)) {
                    let t = self.c.tys.subst(self.c.cons[k.0 as usize].fields[i], &s);
                    let v = self.c.fresh("s", t);
                    evals.push((v, std::mem::replace(f, self.c.var(v))));
                }
            }
            let (ts, fs) = (self.c.mk_tys(&tys), self.c.mk(&fields));
            let mut r = self.c.e(CE::Con(k, ts, fs));
            if !evals.is_empty() {
                let rt = self.c.type_of(r);
                for (v, x) in evals.into_iter().rev() {
                    r = self.c.eval(x, v, rt, r);
                }
            }
            r
        };
        r = self.c.app(r, &extra);
        self.c.lam(&params, r)
    }

    /// The type of an argument for `forall a ->`.
    fn is_required(&self, t: Ty) -> bool {
        t.0 != u32::MAX && matches!(self.c.tys.node(t), TyNode::Con(c, _) if c == self.h.known.t_required)
    }
    fn expr(&mut self, e: EId) -> E {
        if self.h.uses_required && self.is_required(self.t.expr_ty[e.0 as usize]) {
            return self.con_app(ConId(self.h.known.required.0), e, vec![]);
        }
        let Some(abs) = self.t.gens.get(&e).cloned() else { return self.expr1(e) };
        self.abstracted(&[abs], |s| s.expr1(e))
    }
    fn expr1(&mut self, e: EId) -> E {
        let mut x = self.expr2(e);
        let Some(args) = self.t.etas.get(&e).cloned() else { return x };
        let mut vs = Vec::new();
        for (t, steps) in args {
            let t = self.ty(t);
            let v = self.c.fresh("a", t);
            let mut a = self.c.var(v);
            for s in steps {
                let tys: Vec<Ty> = s.tys.into_iter().map(|t| self.ty(t)).collect();
                a = self.c.ty_app(a, &tys);
                let evs: Vec<E> = s.evs.into_iter().map(|e| self.ev(e)).collect();
                a = self.c.app(a, &evs);
            }
            x = self.c.app(x, &[a]);
            vs.push(v);
        }
        let ends = self.t.eta_ends.get(&e).cloned().unwrap_or_default();
        x = self.applied(x, ends);
        self.c.lam(&vs, x)
    }
    fn applied(&mut self, mut x: E, steps: Vec<Step>) -> E {
        for s in steps {
            let tys: Vec<Ty> = s.tys.into_iter().map(|t| self.ty(t)).collect();
            x = self.c.ty_app(x, &tys);
            let evs: Vec<E> = s.evs.into_iter().map(|e| self.ev(e)).collect();
            x = self.c.app(x, &evs);
        }
        x
    }
    fn expr2(&mut self, e: EId) -> E {
        let x = self.expr0(e);
        // Results that are themselves polymorphic.
        match self.h.exprs[e.0 as usize] {
            HExpr::App(..) | HExpr::Sig(..) => {
                let steps = self.t.insts.get(&e).cloned().unwrap_or_default();
                self.applied(x, steps)
            }
            _ => x,
        }
    }
    fn expr0(&mut self, e: EId) -> E {
        let span = self.h.espans[e.0 as usize];
        match self.h.exprs[e.0 as usize] {
            HExpr::Var(v) => self.use_var(v, e),
            HExpr::Con(c) => self.con_app(ConId(c.0), e, vec![]),
            HExpr::Lit(l) => {
                let t = self.ety(e);
                let ev = self.t.lit_ev.get(&e).copied();
                self.literal(l, false, t, ev)
            }
            HExpr::App(f, l) => {
                let args: Vec<E> = self.h.list(l).map(|a| self.expr(a)).collect();
                if let HExpr::Con(c) = self.h.exprs[f.0 as usize] {
                    return self.con_app(ConId(c.0), f, args);
                }
                let mut f = self.expr(f);
                let mut from = 0;
                for (at, steps) in self.t.app_steps.get(&e).cloned().unwrap_or_default() {
                    f = self.c.app(f, &args[from..at as usize]);
                    from = at as usize;
                    f = self.applied(f, steps);
                }
                self.c.app(f, &args[from..])
            }
            HExpr::Lam(ps, b) => {
                let ps: Vec<PId> = self.h.list(ps).collect();
                let vs = self.params(&ps);
                let res = self.ety(b);
                let row = Row { pats: ps, lets: vec![], tail: Tail::Expr(b) };
                let r = self.matching_top(&vs, vec![row], res, "lambda", span);
                self.c.lam(&vs, r)
            }
            HExpr::Let(gs, b) => {
                let mut bs = Vec::new();
                for g in self.h.list(gs) {
                    self.group(g, &mut bs);
                }
                let t = self.ety(b);
                let b = self.expr(b);
                self.wrap(bs, t, b)
            }
            HExpr::If(c, a, b) => {
                let t = self.ety(e);
                let c = self.expr(c);
                let a = self.expr(a);
                let b = self.expr(b);
                self.if_(c, t, a, b)
            }
            HExpr::Case(s, ms) => {
                let t = self.ety(e);
                let st = self.ety(s);
                let s = self.expr(s);
                let rows = self.rows(ms);
                let (v, named) = match self.c.at(s) {
                    CE::Var(v) => (v, true),
                    _ => (self.c.fresh("s", st), false),
                };
                let r = self.matching_top(&[v], rows, t, "case", span);
                if named { r } else { self.c.let_(v, s, t, r) }
            }
            HExpr::Guarded(r) => {
                let t = self.ety(e);
                self.matching_top(&[], vec![Row { pats: vec![], lets: vec![], tail: Tail::Rhs(r) }], t, "multi-way if", span)
            }
            HExpr::Sig(x, _) | HExpr::TyApp(x, _) => self.expr(x),
        }
    }
    fn if_(&mut self, c: E, t: Ty, yes: E, no: E) -> E {
        let k = &self.h.known;
        let bool = self.c.tys.con(k.bool, &[]);
        let b = self.c.fresh("c", bool);
        let none = List::new(0, 0);
        let alt = |k: DConId, body| Alt { con: AltCon::Con(ConId(k.0)), tvs: List::new(0, 0), vars: none, body };
        let alts = [alt(k.false_, no), alt(k.true_, yes)];
        self.c.case(c, b, t, &alts)
    }

    // ----- bindings -----

    fn pat_vars(&self, p: PId) -> Vec<VarId> {
        let mut out = Vec::new();
        self.pat_vars_in(p, &mut out);
        out
    }
    fn pat_vars_in(&self, p: PId, out: &mut Vec<VarId>) {
        match self.h.pats[p.0 as usize] {
            HPat::Var(v) => out.push(v),
            HPat::As(v, p) => {
                out.push(v);
                self.pat_vars_in(p, out);
            }
            HPat::Con(_, l) => self.h.list(l).for_each(|p| self.pat_vars_in(p, out)),
            HPat::Lazy(p) | HPat::Bang(p) | HPat::Sig(p, _) | HPat::View(_, p) => self.pat_vars_in(p, out),
            HPat::Wild | HPat::Lit(..) => {}
        }
    }

    fn group(&mut self, g: GroupId, out: &mut Vec<Bnd>) {
        let binds: Vec<BindId> = self.h.parts(g).into_iter().flatten().collect();
        for b in &binds {
            match self.h.bind(*b).kind {
                BindKind::Fun(v, _) => {
                    self.declare(v, false);
                }
                BindKind::Pat(p, _) => self.pat_vars(p).into_iter().for_each(|v| {
                    self.declare(v, false);
                }),
            }
        }
        let mut bs = Vec::new();
        for b in binds {
            self.bind(b, false, &mut bs);
        }
        if !self.h.group(g).rec {
            out.extend(bs);
            return;
        }
        let mut rec = Vec::new();
        let mut after = Vec::new();
        for b in bs {
            match b {
                Bnd::One(v, e) => rec.push((v, e)),
                Bnd::Rec(v) => rec.extend(v),
                Bnd::Force(v) => after.push(Bnd::Force(v)),
            }
        }
        out.push(Bnd::Rec(rec));
        out.extend(after);
    }

    /// Translates one binding whose variables are already declared.
    fn bind(&mut self, b: BindId, top: bool, out: &mut Vec<Bnd>) {
        match self.h.bind(b).kind {
            BindKind::Fun(v, ms) => {
                let w = self.vmap[v.0 as usize];
                let abs = self.t.abs.get(&b).cloned().unwrap_or_default();
                let constant = self.h.matches[self.h.nth(ms, 0).0 as usize].pats.is_empty();
                let e = match &abs[..] {
                    [a] if constant && !a.dicts.is_empty() && !self.h.sigs.contains_key(&v) => {
                        let n = a.dicts.len();
                        self.abstracted(&abs, |s| s.knot(v, w, n, ms))
                    }
                    _ => self.abstracted(&abs, |s| s.fun(v, ms)),
                };
                out.push(Bnd::One(w, e));
            }
            BindKind::Pat(p, r) => {
                let span = self.h.pspans[p.0 as usize];
                let vars = self.pat_vars(p);
                let own: Vec<V> = vars.iter().map(|v| self.vmap[v.0 as usize]).collect();
                let t = self.ty(self.t.pat_ty[p.0 as usize]);
                let rows = vec![Row { pats: vec![], lets: vec![], tail: Tail::Rhs(r) }];
                let e = self.matching_top(&[], rows, t, "pattern binding", span);
                let mut q = p;
                let mut bang = false;
                loop {
                    match self.h.pats[q.0 as usize] {
                        HPat::Bang(x) => {
                            bang = true;
                            q = x;
                        }
                        HPat::Sig(x, _) | HPat::Lazy(x) => q = x,
                        _ => break,
                    }
                }
                if let HPat::Var(v) = self.h.pats[q.0 as usize] {
                    let v = self.vmap[v.0 as usize];
                    out.push(Bnd::One(v, e));
                    if bang {
                        out.push(Bnd::Force(v));
                    }
                    return;
                }
                if let Some(tvs) = self.t.abs.get(&b).map(|a| a[0].tvs.clone()) {
                    // Every part has the types that are left open, and gives them to the whole.
                    let all = self.c.tys.forall(&tvs, &[], t);
                    let v = self.c.fresh("p", all);
                    self.c.vars[v.0 as usize].global = top;
                    let e = self.c.ty_lam(&tvs, e);
                    out.push(Bnd::One(v, e));
                    let here: Vec<Ty> = tvs.iter().map(|v| self.c.tys.var(*v)).collect();
                    for (x, w) in vars.iter().zip(&own) {
                        let TyNode::Forall(_, _, xt) = self.c.tys.node(self.c.vars[w.0 as usize].ty) else { unreachable!() };
                        let (m, one) = (self.c.fresh("p", t), self.c.fresh("x", xt));
                        let mut e = None;
                        self.project(p, m, &[*x], &[one], span, |_, x| e = Some(x));
                        vars.iter().zip(&own).for_each(|(x, w)| self.vmap[x.0 as usize] = *w);
                        let whole = self.c.var(v);
                        let whole = self.c.ty_app(whole, &here);
                        let e = self.c.let_(m, whole, xt, e.unwrap());
                        out.push(Bnd::One(*w, self.c.ty_lam(&tvs, e)));
                    }
                    return;
                }
                let v = self.c.fresh("p", t);
                self.c.vars[v.0 as usize].global = top;
                out.push(Bnd::One(v, e));
                if bang {
                    out.push(Bnd::Force(v));
                }
                self.project(p, v, &vars, &own, span, |v, e| out.push(Bnd::One(v, e)));
            }
        }
    }

    /// `x = case v of p -> x` for every variable of `p`.
    fn project(&mut self, p: PId, v: V, vars: &[VarId], own: &[V], span: Span, mut out: impl FnMut(V, E)) {
        for (x, w) in vars.iter().zip(own) {
            let t = self.c.vars[w.0 as usize].ty;
            let row = Row { pats: vec![p], lets: vec![], tail: Tail::Var(*x) };
            let e = self.matching_top(&[v], vec![row], t, "pattern binding", span);
            for (x, w) in vars.iter().zip(own) {
                self.vmap[x.0 as usize] = *w;
            }
            out(*w, e);
        }
    }

    fn wrap(&mut self, bs: Vec<Bnd>, t: Ty, mut body: E) -> E {
        for b in bs.into_iter().rev() {
            body = match b {
                Bnd::One(v, e) => self.c.let_(v, e, t, body),
                Bnd::Rec(bs) => {
                    let vs: Vec<V> = bs.iter().map(|b| b.0).collect();
                    let es: Vec<E> = bs.iter().map(|b| b.1).collect();
                    let (vs, es) = (self.c.mk(&vs), self.c.mk(&es));
                    self.c.e(CE::Rec(vs, es, body))
                }
                Bnd::Force(v) => {
                    let vt = self.c.vars[v.0 as usize].ty;
                    let w = self.c.fresh("b", vt);
                    let ve = self.c.var(v);
                    self.c.eval(ve, w, t, body)
                }
            };
        }
        body
    }

    fn rows(&mut self, ms: List<MatchId>) -> Vec<Row> {
        self.h
            .list(ms)
            .map(|m| {
                let m = self.h.matches[m.0 as usize];
                Row { pats: self.h.list(m.pats).collect(), lets: vec![], tail: Tail::Rhs(m.rhs) }
            })
            .collect()
    }
    /// An overloaded constant, as in `fibs = 0 : 1 : zipWith (+) fibs ..` at
    /// the prompt. Uses of itself must share its value, so they go to a local
    /// variable inside of the `dicts` dictionary parameters.
    fn knot(&mut self, v: VarId, w: V, dicts: usize, ms: List<MatchId>) -> E {
        let mut t = self.c.vars[w.0 as usize].ty;
        if let TyNode::Forall(_, _, b) = self.c.tys.node(t) {
            t = b;
        }
        for _ in 0..dicts {
            t = self.c.as_fun(t).expect("dictionary parameters come first").1;
        }
        let m = self.c.new_var(self.h.var(v).name, t);
        self.knots.push((v, m, false));
        let e = self.fun(v, ms);
        if !self.knots.pop().unwrap().2 {
            return e;
        }
        let body = self.c.var(m);
        self.wrap(vec![Bnd::Rec(vec![(m, e)])], t, body)
    }
    fn fun(&mut self, v: VarId, ms: List<MatchId>) -> E {
        let ps: Vec<PId> = self.h.list(self.h.matches[self.h.nth(ms, 0).0 as usize].pats).collect();
        if self.h.var(v).inline {
            self.c.vars[self.vmap[v.0 as usize].0 as usize].inline = 1 + ps.len().min(100) as u8;
        }
        let vs = self.params(&ps);
        let rows = self.rows(ms);
        let res = self.result_ty(ms);
        let r = self.matching_top(&vs, rows, res, "function", self.h.var(v).span);
        self.c.lam(&vs, r)
    }
    /// Type of the bodies of some equations.
    fn result_ty(&mut self, ms: List<MatchId>) -> Ty {
        let m = self.h.matches[self.h.nth(ms, 0).0 as usize];
        let e = self.h.guards(self.h.rhss[m.rhs.0 as usize]).next().unwrap().1;
        self.sigma_of(e)
    }
    fn sigma_of(&mut self, e: EId) -> Ty {
        let t = self.ety(e);
        match self.t.gens.get(&e).cloned() {
            Some(a) => {
                let ds: Vec<Ty> = a.dicts.iter().map(|d| self.pred(self.t.dict_ty[d.0 as usize])).collect();
                let t = self.c.tys.funcs(&ds, t);
                self.c.tys.forall(&a.tvs, &[], t)
            }
            None => t,
        }
    }
    /// Variables for the arguments, named after the patterns.
    fn params(&mut self, ps: &[PId]) -> Vec<V> {
        ps.iter()
            .map(|p| {
                let t = self.ty(self.t.pat_ty[p.0 as usize]);
                let name = self.pat_name(*p);
                match name {
                    Some(s) => self.c.new_var(s, t),
                    None => self.c.fresh("a", t),
                }
            })
            .collect()
    }
    fn pat_name(&self, p: PId) -> Option<Sym> {
        match self.h.pats[p.0 as usize] {
            HPat::Var(v) | HPat::As(v, _) => Some(self.h.var(v).name),
            HPat::Bang(p) | HPat::Lazy(p) | HPat::Sig(p, _) => self.pat_name(p),
            _ => None,
        }
    }

    // ----- pattern matching -----

    fn matching_top(&mut self, vars: &[V], rows: Vec<Row>, res: Ty, what: &'static str, span: Span) -> E {
        self.fail.push(Fail { to: V::NONE, used: false, what, span });
        let e = self.matching(vars, rows, res);
        self.fail.pop();
        e
    }
    fn failed(&mut self, res: Ty) -> E {
        let f = self.fail.last_mut().unwrap();
        f.used = true;
        if f.to != V::NONE {
            let to = f.to;
            let none = self.c.mk::<E>(&[]);
            return self.c.e(CE::Jump(to, none, res));
        }
        let (what, span) = (f.what, f.span);
        let what = self.c.names.intern(what);
        let msg = self.at_line(span, what);
        self.error_call(self.h.known.pat_error, &msg, res)
    }
    /// `first`, going on with `rest` where it falls through.
    fn or_else(&mut self, res: Ty, first: impl FnOnce(&mut Self) -> E, rest: impl FnOnce(&mut Self) -> E) -> E {
        let j = self.c.fresh("next", res);
        let outer = self.fail.last().unwrap();
        let (what, span) = (outer.what, outer.span);
        self.fail.push(Fail { to: j, used: false, what, span });
        let a = first(self);
        if !self.fail.pop().unwrap().used {
            return a;
        }
        let b = rest(self);
        let none = self.c.mk::<V>(&[]);
        self.c.e(CE::Join(j, none, b, a, false))
    }

    /// Reduces the leading pattern of a row against `v`.
    fn tidy(&mut self, row: &mut Row, v: V) -> Head {
        let mut p = row.pats[0];
        loop {
            if self.t.pat_insts.contains_key(&p) && !self.opened.contains(&p) {
                return Head::Inst(p);
            }
            if self.h.uses_required && matches!(self.h.pats[p.0 as usize], HPat::Con(..) | HPat::Lit(..)) && self.is_required(self.t.pat_ty[p.0 as usize]) {
                return Head::Wild;
            }
            match self.h.pats[p.0 as usize] {
                HPat::Wild => return Head::Wild,
                HPat::Var(x) => {
                    self.vmap[x.0 as usize] = v;
                    return Head::Wild;
                }
                HPat::As(x, r) => {
                    self.vmap[x.0 as usize] = v;
                    p = r;
                }
                HPat::Sig(r, _) => p = r,
                HPat::Bang(r) => match self.h.pats[r.0 as usize] {
                    HPat::Con(c, _) if !self.h.tycon(self.h.con(c).tycon).newtype => p = r,
                    HPat::Lit(..) | HPat::Bang(_) => p = r,
                    _ => {
                        row.pats[0] = r;
                        return Head::Bang;
                    }
                },
                HPat::Lazy(r) => {
                    let vars = self.pat_vars(r);
                    if matches!(self.h.pats[r.0 as usize], HPat::Var(_) | HPat::Wild | HPat::Lazy(_)) {
                        p = r;
                        continue;
                    }
                    let own: Vec<V> = vars.iter().map(|x| self.declare(*x, false)).collect();
                    let mut lets = Vec::new();
                    self.project(r, v, &vars, &own, self.h.pspans[p.0 as usize], |v, e| lets.push((v, e)));
                    row.lets.extend(lets);
                    return Head::Wild;
                }
                HPat::View(e, r) => return Head::View(e, r),
                HPat::Lit(l, neg) => return Head::Lit(p, l, neg),
                HPat::Con(c, l) => {
                    if self.h.tycon(self.h.con(c).tycon).newtype {
                        p = self.h.nth(l, 0);
                        continue;
                    }
                    return Head::Con(p, ConId(c.0), l);
                }
            }
        }
    }

    /// Rows are tried in order; patterns match against `vars` left to right.
    fn matching(&mut self, vars: &[V], mut rows: Vec<Row>, res: Ty) -> E {
        if rows.is_empty() {
            return self.failed(res);
        }
        let Some((&v, rest)) = vars.split_first() else {
            let row = rows.remove(0);
            if rows.is_empty() {
                return self.row_tail(row, res);
            }
            return self.or_else(res, |s| s.row_tail(row, res), |s| s.matching(&[], rows, res));
        };
        // The longest prefix of rows whose leading patterns are alike.
        let first = self.tidy(&mut rows[0], v);
        if let Head::Bang = first {
            let t = self.c.vars[v.0 as usize].ty;
            let b = self.matching(vars, rows, res);
            let w = self.c.fresh("b", t);
            let ve = self.c.var(v);
            return self.c.eval(ve, w, res, b);
        }
        let mut heads = vec![first];
        while heads.len() < rows.len() && !matches!(heads[0], Head::View(..) | Head::Inst(_)) {
            let i = heads.len();
            // Peek first: tidying has effects that must happen in order.
            if !self.same_kind(&heads[0], rows[i].pats[0]) {
                break;
            }
            let h = self.tidy(&mut rows[i], v);
            heads.push(h);
        }
        let later = rows.split_off(heads.len());
        let run = |s: &mut Self| match heads[0] {
            Head::Wild => {
                for r in &mut rows {
                    r.pats.remove(0);
                }
                s.matching(rest, rows, res)
            }
            Head::Con(..) => s.match_cons(v, rest, heads, rows, res),
            Head::Lit(..) => s.match_lits(v, rest, heads, rows, res),
            Head::View(e, p) => {
                let mut row = rows.pop().unwrap();
                row.pats[0] = p;
                let t = s.ty(s.t.pat_ty[p.0 as usize]);
                let w = s.c.fresh("v", t);
                let f = s.expr(e);
                let ve = s.c.var(v);
                let mut x = s.c.app(f, &[ve]);
                if let Some(tvs) = s.t.view_tvs.get(&p) {
                    x = s.c.ty_lam(tvs, x);
                }
                let mut vs = vec![w];
                vs.extend(rest);
                let b = s.matching(&vs, vec![row], res);
                s.c.let_(w, x, res, b)
            }
            Head::Inst(p) => {
                let (steps, t) = s.t.pat_insts[&p].clone();
                let mut x = s.c.var(v);
                for st in steps {
                    let tys: Vec<Ty> = st.tys.into_iter().map(|t| s.ty(t)).collect();
                    x = s.c.ty_app(x, &tys);
                    let evs: Vec<E> = st.evs.into_iter().map(|e| s.ev(e)).collect();
                    x = s.c.app(x, &evs);
                }
                let t = s.ty(t);
                let w = s.c.fresh("v", t);
                let mut vs = vec![w];
                vs.extend(rest);
                rows[0].pats[0] = p;
                s.opened.push(p);
                let b = s.matching(&vs, rows, res);
                s.opened.pop();
                s.c.let_(w, x, res, b)
            }
            Head::Bang => unreachable!(),
        };
        if later.is_empty() {
            return run(self);
        }
        self.or_else(res, run, |s| s.matching(vars, later, res))
    }
    fn same_kind(&self, h: &Head, p: PId) -> bool {
        if self.t.pat_insts.contains_key(&p) && !self.opened.contains(&p) {
            return false;
        }
        if self.h.uses_required && self.is_required(self.t.pat_ty[p.0 as usize]) {
            return matches!(h, Head::Wild);
        }
        match self.h.pats[p.0 as usize] {
            HPat::Wild | HPat::Var(_) | HPat::Lazy(_) => matches!(h, Head::Wild),
            HPat::As(_, r) | HPat::Sig(r, _) => self.same_kind(h, r),
            HPat::Bang(r) => !matches!(h, Head::Wild) && self.same_kind(h, r),
            HPat::View(..) => false,
            HPat::Lit(..) => matches!(h, Head::Lit(..)),
            HPat::Con(c, l) => {
                if self.h.tycon(self.h.con(c).tycon).newtype {
                    return self.same_kind(h, self.h.nth(l, 0));
                }
                matches!(h, Head::Con(..))
            }
        }
    }

    fn match_cons(&mut self, v: V, rest: &[V], heads: Vec<Head>, rows: Vec<Row>, res: Ty) -> E {
        // Rows by constructor, keeping their order.
        type Group = (ConId, Vec<(PId, List<PId>, Row)>);
        let mut groups: Vec<Group> = Vec::new();
        for (h, r) in heads.into_iter().zip(rows) {
            let Head::Con(p, k, l) = h else { unreachable!() };
            match groups.iter_mut().find(|g| g.0 == k) {
                Some(g) => g.1.push((p, l, r)),
                None => groups.push((k, vec![(p, l, r)])),
            }
        }
        let family = self.c.con_of(groups[0].0).family as usize;
        let mut alts = Vec::new();
        for (k, rows) in groups {
            let (inst, abs) = self.t.con_pats[&rows[0].0].clone();
            let mut tys: Vec<Ty> = inst.into_iter().map(|t| self.ty(t)).collect();
            tys.extend(abs.tvs.iter().map(|v| self.c.tys.var(*v)));
            let s = self.c.con_subst(k, &tys);
            let fields = self.c.con_of(k).fields.clone();
            let first: Vec<PId> = self.h.list(rows[0].1).collect();
            let nd = fields.len() - first.len();
            let mut vs = Vec::new();
            for (i, t) in fields.into_iter().enumerate() {
                let t = self.c.tys.subst(t, &s);
                let names: Vec<PId> = if i < nd {
                    vec![]
                } else {
                    rows.iter().map(|r| self.h.nth(r.1, (i - nd) as u32)).collect()
                };
                let name = names.into_iter().find_map(|p| self.pat_name(p));
                vs.push(match name {
                    Some(n) => self.c.new_var(n, t),
                    None => self.c.fresh(if i < nd { "$d" } else { "f" }, t),
                });
            }
            let mut sub = Vec::new();
            for (p, l, mut r) in rows {
                let (_, a) = self.t.con_pats[&p].clone();
                for (x, y) in a.tvs.iter().zip(&abs.tvs) {
                    if x != y {
                        let y = self.c.tys.var(*y);
                        self.tv_map.insert(*x, y);
                    }
                }
                for (d, v) in a.dicts.iter().zip(&vs) {
                    self.dmap.insert(*d, *v);
                }
                let mut pats: Vec<PId> = self.h.list(l).collect();
                pats.extend_from_slice(&r.pats[1..]);
                r.pats = pats;
                sub.push(r);
            }
            let mut inner = vs[nd..].to_vec();
            inner.extend(rest);
            let mut body = self.matching(&inner, sub, res);
            let mut k = k;
            if self.is_ret(k, &tys) {
                let w = vs.remove(0);
                let now = self.c.e(CE::Lit(Lit::Int(0), tys[0]));
                body = self.c.eval(now, w, res, body);
                k = self.c.ret_con;
            }
            let vars = self.c.mk(&vs);
            let tvs = self.c.mk_tvs(&abs.tvs);
            alts.push(Alt { con: AltCon::Con(k), tvs, vars, body });
        }
        if alts.len() < family {
            let body = self.failed(res);
            alts.push(Alt { con: AltCon::Default, tvs: List::new(0, 0), vars: List::new(0, 0), body });
        }
        let t = self.c.vars[v.0 as usize].ty;
        let b = self.c.fresh("w", t);
        let ve = self.c.var(v);
        self.c.case(ve, b, res, &alts)
    }

    fn match_lits(&mut self, v: V, rest: &[V], heads: Vec<Head>, mut rows: Vec<Row>, res: Ty) -> E {
        use syntax::lexer::Lit as L;
        let Head::Lit(p0, l0, _) = heads[0] else { unreachable!() };
        let t = self.ty(self.t.pat_ty[p0.0 as usize]);
        let kn = &self.h.known;
        let head = match self.c.tys.node(t) {
            TyNode::Con(c, l) if l.len == 0 => c,
            _ => TyConId::NONE,
        };
        let unbox = if head == kn.int {
            kn.i_hash
        } else if head == kn.word {
            kn.w_hash
        } else if head == kn.char {
            kn.c_hash
        } else {
            DConId::NONE
        };
        let prim = matches!(&self.h.lits[l0 as usize], L::Prim(k, _) if !matches!(k, Tok::DoubleHash | Tok::FloatHash));
        if unbox != DConId::NONE || prim {
            // A switch on the primitive value.
            let mut groups: Vec<(Lit, Vec<Row>)> = Vec::new();
            for (h, mut r) in heads.into_iter().zip(rows) {
                let Head::Lit(_, l, neg) = h else { unreachable!() };
                let x = match &self.h.lits[l as usize] {
                    // Only the low bits of a literal that is too large.
                    L::BigInt(s) => {
                        let s = self.c.names.str(*s);
                        Lit::Int(u64::from_str_radix(&s[s.len() - 16..], 16).unwrap() as i64)
                    }
                    l => self.prim_lit(l),
                };
                let x = match x {
                    Lit::Int(n) if neg => Lit::Int(n.wrapping_neg()),
                    x => x,
                };
                r.pats.remove(0);
                match groups.iter_mut().find(|g| g.0 == x) {
                    Some(g) => g.1.push(r),
                    None => groups.push((x, vec![r])),
                }
            }
            let mut alts = Vec::new();
            for (x, rows) in groups {
                let body = self.matching(rest, rows, res);
                alts.push(Alt { con: AltCon::Lit(x), tvs: List::new(0, 0), vars: List::new(0, 0), body });
            }
            let body = self.failed(res);
            alts.push(Alt { con: AltCon::Default, tvs: List::new(0, 0), vars: List::new(0, 0), body });
            let ve = self.c.var(v);
            if prim {
                let b = self.c.fresh("l", t);
                return self.c.case(ve, b, res, &alts);
            }
            let k = ConId(unbox.0);
            let ft = self.c.con_of(k).fields[0];
            let x = self.c.fresh("x", ft);
            let xe = self.c.var(x);
            let b = self.c.fresh("l", ft);
            let body = self.c.case(xe, b, res, &alts);
            let vars = self.c.mk(&[x]);
            let b = self.c.fresh("w", t);
            let alt = Alt { con: AltCon::Con(k), tvs: List::new(0, 0), vars, body };
            return self.c.case(ve, b, res, &[alt]);
        }
        // One comparison after the other. Equal literals next to each other
        // share theirs.
        let Head::Lit(_, l, neg) = heads[0] else { unreachable!() };
        let same = |h: &Head| matches!(h, Head::Lit(_, m, n) if (l, neg) == (*m, *n));
        let n = heads.iter().take_while(|h| same(h)).count();
        let later = rows.split_off(n);
        let test = |s: &mut Self| {
            let x = s.c.var(v);
            let ev = s.t.pat_ev.get(&p0).copied();
            let lit = s.literal(l, neg, t, ev.map(|e| e.0));
            let test = match ev {
                Some((_, eq)) => {
                    let f = s.global(s.h.known.eq);
                    let f = s.c.var(f);
                    let f = s.c.ty_app(f, &[t]);
                    let d = s.ev(eq);
                    s.c.app(f, &[d, x, lit])
                }
                None => {
                    let f = s.global(s.h.known.eq_string);
                    let f = s.c.var(f);
                    s.c.app(f, &[x, lit])
                }
            };
            for r in &mut rows {
                r.pats.remove(0);
            }
            let yes = s.matching(rest, rows, res);
            let no = s.failed(res);
            s.if_(test, res, yes, no)
        };
        if later.is_empty() {
            return test(self);
        }
        let mut vars = vec![v];
        vars.extend(rest);
        self.or_else(res, test, |s| s.matching(&vars, later, res))
    }

    fn row_tail(&mut self, row: Row, res: Ty) -> E {
        let e = match row.tail {
            Tail::Rhs(r) => {
                let r = self.h.rhss[r.0 as usize];
                let mut bs = Vec::new();
                for g in self.h.list(r.wheres) {
                    self.group(g, &mut bs);
                }
                let gs: Vec<(List<SId>, EId)> = self.h.guards(r).collect();
                let e = self.guards(&gs, res);
                self.wrap(bs, res, e)
            }
            Tail::Expr(e) => self.expr(e),
            Tail::Stmts(l, i, e) => self.guard(l, i, e, res),
            Tail::Var(x) => {
                let v = self.vmap[x.0 as usize];
                self.c.var(v)
            }
        };
        let bs = row.lets.into_iter().map(|(v, e)| Bnd::One(v, e)).collect();
        self.wrap(bs, res, e)
    }
    fn guards(&mut self, gs: &[(List<SId>, EId)], res: Ty) -> E {
        let Some(((l, e), later)) = gs.split_first() else { return self.failed(res) };
        if l.len == 0 {
            return self.expr(*e);
        }
        if later.is_empty() {
            return self.guard(*l, 0, *e, res);
        }
        self.or_else(res, |s| s.guard(*l, 0, *e, res), |s| s.guards(later, res))
    }
    fn guard(&mut self, l: List<SId>, i: u32, e: EId, res: Ty) -> E {
        if i == l.len {
            return self.expr(e);
        }
        match self.h.stmts[self.h.nth(l, i).0 as usize] {
            HStmt::Guard(c) => {
                let always = match self.h.exprs[c.0 as usize] {
                    HExpr::Con(k) => k == self.h.known.true_,
                    HExpr::Var(v) => v == self.h.known.otherwise,
                    _ => false,
                };
                if always {
                    return self.guard(l, i + 1, e, res);
                }
                let c = self.expr(c);
                let yes = self.guard(l, i + 1, e, res);
                let no = self.failed(res);
                self.if_(c, res, yes, no)
            }
            HStmt::Let(gs) => {
                let mut bs = Vec::new();
                for g in self.h.list(gs) {
                    self.group(g, &mut bs);
                }
                let b = self.guard(l, i + 1, e, res);
                self.wrap(bs, res, b)
            }
            HStmt::Bind(p, x) => {
                let t = self.ty(self.t.pat_ty[p.0 as usize]);
                let x = self.expr(x);
                let v = self.c.fresh("g", t);
                let row = Row { pats: vec![p], lets: vec![], tail: Tail::Stmts(l, i + 1, e) };
                let b = self.matching(&[v], vec![row], res);
                self.c.let_(v, x, res, b)
            }
        }
    }
}

/// Numerator and denominator, as hex digits, of a decimal literal.
fn rational(s: &str) -> (String, String) {
    let (m, e) = s.split_once(['e', 'E']).unwrap_or((s, "0"));
    let mut e: i64 = e.trim_start_matches('+').parse().unwrap_or(0);
    let mut digits = m.to_string();
    if let Some(p) = m.find('.') {
        e -= (m.len() - p - 1) as i64;
        digits.remove(p);
    }
    let ten = |n: i64| "1".to_string() + &"0".repeat(n.max(0) as usize);
    digits += &"0".repeat(e.max(0) as usize);
    (dec_to_hex(&digits), dec_to_hex(&ten(-e)))
}
fn dec_to_hex(s: &str) -> String {
    let r = convert(s, 10, 16);
    if r.is_empty() { "0".into() } else { r }
}
fn hex_to_dec(s: &str) -> String {
    convert(s, 16, 10)
}
fn convert(s: &str, from: u32, to: u32) -> String {
    let mut out: Vec<u32> = Vec::new();
    for c in s.chars() {
        let mut carry = c.to_digit(from).unwrap();
        for d in out.iter_mut() {
            let v = *d * from + carry;
            *d = v % to;
            carry = v / to;
        }
        while carry > 0 {
            out.push(carry % to);
            carry /= to;
        }
    }
    out.iter().rev().map(|d| char::from_digit(*d, to).unwrap()).collect()
}

/// What stands for the name of a type constructor when types are compared, by the rule of
/// `mkRep` in `Shsc.Base`.
fn name_bits(name: &str) -> (u64, u64) {
    let (mut a, mut b) = (0x4bf29ce484222325u64, 0x62b821756295c58du64);
    for c in name.chars() {
        a = (a ^ c as u64).wrapping_mul(0x100000001b3);
        b = (b ^ c as u64).wrapping_mul(0x369dea0f31a53f85);
    }
    (a ^ (a >> 32), b ^ (b >> 32))
}
