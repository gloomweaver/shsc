//! The simplifier: one pass over the program that does beta reduction,
//! inlining, case of known constructor, case of case, let floating, join
//! points, constant folding and specialisation of overloaded functions.
//!
//! Every binder in the input is unique, so substitutions live in tables
//! indexed by variable and need no environments. Whatever is copied gets fresh
//! binders first. The context of the current expression is a continuation, `K`.
use crate::compact::compact;
use crate::core::*;
use crate::occur::{self, Tables};
use crate::prim::{Effect, Op};
use front::hir::Hir;
use front::types::*;
use syntax::ast::{List, NONE};
use syntax::intern::{FxMap, FxSet};

#[derive(Clone, Copy, PartialEq, Debug)]
struct KId(u32);
const STOP: KId = KId(0);

#[derive(Clone, Copy, Debug)]
enum K {
    Stop,
    /// Applied to an argument; the flag marks a finished, trivial one.
    App(E, bool, KId),
    Ty(List<Ty>, KId),
    /// Scrutinised. The flag marks small alternatives that may be copied.
    Sel(V, Ty, List<Alt>, bool, KId),
}

#[derive(Clone, Copy)]
enum Sub {
    None,
    /// Replaced by a finished, trivial expression.
    Done(E),
    /// Used once: simplified at that place.
    Susp(E),
    /// Join point used once: body goes to the jump, in this context.
    Join(List<V>, E, KId),
    /// Small join point, copied to each jump.
    JoinCopy(List<V>, E),
    /// A function all of whose calls are jumps now.
    Jumps,
}

/// What is known about a variable of the output.
#[derive(Clone, Copy)]
enum Def {
    None,
    Evaluated,
    /// Constructor with trivial arguments, or a literal.
    Value(E),
    /// Small function.
    Fun(E),
    /// Function with this many parameters.
    Arity(u32),
}

#[derive(Clone, Copy)]
struct Unf {
    rhs: E,
    size: u32,
    /// Value parameters before a type parameter in between.
    arity: u32,
    /// All value parameters.
    full: u32,
    breaker: bool,
    /// The body builds a dictionary.
    dict_fun: bool,
    /// Parameters that the body scrutinises or calls.
    keen: u64,
    /// Calls with this many arguments never return.
    bottom: u32,
    /// Always makes a new record with several fields.
    builds: bool,
}

/// Calls of a local function: type arguments and dictionaries of each.
#[derive(Default)]
struct Uses {
    calls: Vec<(Vec<Ty>, Vec<E>)>,
    /// What is bound around the place being looked at.
    vars: Vec<V>,
    tvs: Vec<TvId>,
    /// Arguments may use what is bound inside.
    inner: bool,
}

enum Wrap {
    Let(V, E),
    Eval(V, E),
    Rec(Vec<V>, Vec<E>),
    Join(V, List<V>, E),
}

pub struct Simp<'a, 'b> {
    c: &'a mut Core<'b>,
    t: Tables,
    ks: Vec<K>,
    sub: Vec<Sub>,
    def: Vec<Def>,
    unf: Vec<Option<Unf>>,
    tvs: FxMap<TvId, Ty>,
    /// Bound by a pattern, but used in a join point outside of it.
    escaped: FxSet<TvId>,
    ren: Vec<(u32, V)>,
    epoch: u32,
    depth: u32,
    /// Specialised copies by function, types and dictionaries.
    /// With the number of dictionaries at the end.
    specs: FxMap<Box<[u32]>, (V, usize)>,
    pending: Vec<(V, E)>,
    /// What the round before left of each definition, as `KNOWN` and so on.
    left: Vec<u8>,
    /// Last round: no more copying, just clean up.
    last: bool,
    /// How often this round put a larger function in place because of a pragma.
    large: u32,
    /// Finished loops that go through a list or the like.
    walks: FxMap<V, Walk>,
    /// By first field: what was taken apart to get it, and the constructor with its fields.
    boxes: FxMap<V, (V, E)>,
    /// Size of the rounds of such loops that are being written out.
    written: u32,
}

/// A loop that takes apart one of its arguments first and calls itself only with
/// a field of that, always the same one.
#[derive(Clone, Copy)]
struct Walk {
    /// The function; for a join point its parameters and body.
    fun: E,
    size: u32,
    at: usize,
    con: ConId,
    field: usize,
}

/// Was there already.
const KNOWN: u8 = 1;
/// Came out as it went in.
const SAME: u8 = 2;
const BREAKER: u8 = 4;
/// Had one use.
const ONCE: u8 = 8;

const SMALL: u32 = 12;
/// Largest function that an INLINE pragma puts in place of its calls.
const INLINE: u32 = 70;
/// How many more rounds there may be because of them.
const EXTRA: u32 = 4;
/// How much larger a function may be that builds a record which is then taken apart.
const BUILDS: u32 = 24;
/// Longest list written out in the program whose loops are written out too, and how
/// large that may get.
const ITEMS: u32 = 16;
const WRITTEN: u32 = 160;

pub fn simplify(c: &mut Core, rounds: u32) {
    let mut s = Simp::new(c);
    s.start();
    // What an INLINE pragma brings in takes a few rounds to come apart.
    let (mut left, mut extra) = (rounds, EXTRA);
    while left > 0 {
        s.last = left == 1;
        s.large = 0;
        s.round();
        left -= 1;
        if s.large > 0 && left == 1 && extra > 0 {
            extra -= 1;
            left += 1;
        }
    }
}

/// What `parts` tells about a definition: whether its body goes along, and `Fact` without
/// what other passes know.
pub struct Summary {
    pub body: bool,
    pub arity: u32,
    pub full: u32,
    pub bottom: u32,
}
/// The largest body that goes along, unless it is made for certain types or dictionaries.
const SHOWN: u32 = 100;

pub fn summaries(c: &mut Core, breakers: &FxSet<V>) -> Vec<Summary> {
    let mut s = Simp::new(c);
    s.sizes();
    s.others();
    let mut out = Vec::new();
    for (v, e) in s.c.tops.clone() {
        s.learn(v, e, breakers.contains(&v));
        let u = s.unf[v.0 as usize].unwrap();
        let (_, ps, b) = s.peel(e);
        let overloaded = s.c.list(ps).next().is_some_and(|p| s.c.var_rep(p) == Rep::Dict);
        let body = u.size < SHOWN || overloaded || s.is_dict(b);
        out.push(Summary { body, arity: u.arity, full: u.full, bottom: u.bottom });
    }
    out
}

impl<'a, 'b> Simp<'a, 'b> {
    fn new(c: &'a mut Core<'b>) -> Simp<'a, 'b> {
        Simp {
            c,
            t: Tables::default(),
            ks: vec![K::Stop],
            sub: vec![],
            def: vec![],
            unf: vec![],
            tvs: FxMap::default(),
            escaped: FxSet::default(),
            ren: vec![],
            epoch: 0,
            depth: 0,
            specs: FxMap::default(),
            pending: vec![],
            left: vec![],
            last: false,
            large: 0,
            walks: FxMap::default(),
            boxes: FxMap::default(),
            written: 0,
        }
    }
    fn h(&self) -> &Hir {
        self.c.h
    }

    /// Gives every binder of the program its own identity.
    fn start(&mut self) {
        for i in 0..self.c.tops.len() {
            let (v, e) = self.c.tops[i];
            let e = self.copy(e, vec![]);
            self.c.tops[i] = (v, e);
        }
        self.unf.resize(self.c.vars.len(), None);
    }

    /// Forgets old expressions between rounds.
    fn compact(&mut self) {
        let Some(m) = compact(self.c) else { return };
        let mut def = vec![Def::None; self.c.vars.len()];
        for (i, d) in self.def.iter().enumerate() {
            let Some(v) = m.var(V(i as u32)) else { continue };
            def[v.0 as usize] = match *d {
                Def::Value(e) => m.expr(e).map_or(Def::None, Def::Value),
                Def::Fun(e) => m.expr(e).map_or(Def::None, Def::Fun),
                d => d,
            };
        }
        self.def = def;
        let mut left = vec![0; self.c.vars.len()];
        for (i, l) in self.left.iter().enumerate().filter(|x| *x.1 != 0) {
            if let Some(v) = m.var(V(i as u32)) {
                left[v.0 as usize] = *l;
            }
        }
        self.left = left;
        self.specs = std::mem::take(&mut self.specs)
            .into_iter()
            .filter_map(|(mut k, (v, dicts))| {
                let from = k.len() - dicts;
                for (i, x) in k.iter_mut().enumerate() {
                    if i == 0 || i >= from {
                        *x = m.var(V(*x))?.0;
                    }
                }
                Some((k, (m.var(v)?, dicts)))
            })
            .collect();
        self.t = Tables::default();
        self.sub.clear();
        self.unf.clear();
        self.ren.clear();
        self.walks.clear();
        self.boxes.clear();
    }

    fn round(&mut self) {
        self.compact();
        let mut a = occur::analyse(self.c, &mut self.t);
        self.sizes();
        // Nothing dead comes back.
        let tops: Vec<(V, E)> = a.live.iter().map(|i| self.c.tops[*i as usize]).collect();
        let live: FxSet<V> = tops.iter().map(|t| t.0).collect();
        self.specs.retain(|_, v| live.contains(&v.0));
        self.unf.fill(None);
        self.others();
        let costs: Vec<u32> = tops
            .iter()
            .map(|(_, e)| {
                // Dictionaries and their builders should stay transparent.
                let (_, _, b) = self.peel(*e);
                let n = self.size(*e, 500);
                if self.is_dict(b) {
                    0
                } else {
                    n + 1
                }
            })
            .collect();
        for r in &mut a.refs {
            r.sort_unstable();
            r.dedup();
        }
        let (order, breaker) = occur::order(&a.refs, |i| costs[i as usize]);
        self.c.tops.clear();
        // A definition that came out as it went in does so again, unless
        // something that it uses is another one now.
        self.left.resize(self.c.vars.len(), 0);
        let mut left = vec![0; self.c.vars.len()];
        let mut news: Vec<bool> = Vec::with_capacity(tops.len());
        for (i, (v, _)) in tops.iter().enumerate() {
            let now = KNOWN | if breaker[i] { BREAKER } else { 0 } | if self.occ(*v).n == 1 { ONCE } else { 0 };
            left[v.0 as usize] = now;
            news.push(self.left[v.0 as usize] != now | SAME);
        }
        let old = news.clone();
        for i in order {
            let (i, (v, e)) = (i as usize, tops[i as usize]);
            if !old[i] && !a.refs[i].iter().any(|r| news[*r as usize]) {
                self.add_top(v, e, breaker[i]);
                left[v.0 as usize] |= SAME;
                continue;
            }
            let before = self.c.tops.len();
            self.top(v, e, breaker[i], false);
            let same = self.c.tops.len() == before + 1 && self.pending.is_empty() && self.same(e, self.c.tops[before].1);
            news[i] = !same || left[v.0 as usize] != self.left[v.0 as usize] & !SAME;
            if same {
                left[v.0 as usize] |= SAME;
            }
            while let Some((v, e)) = self.pending.pop() {
                self.top(v, e, false, true);
            }
        }
        self.left = left;
    }
    /// Whether they are written alike, apart from the names of what they bind:
    /// `b` was made from `a`, and may have bound something anew.
    fn same(&mut self, a: E, b: E) -> bool {
        let mut names = FxMap::default();
        Same { c: self.c, names: &mut names }.go(a, b)
    }
    fn sizes(&mut self) {
        let n = self.c.vars.len();
        self.t.grow(n);
        self.sub.resize(n, Sub::None);
        self.def.resize(n, Def::None);
        self.unf.resize(n, None);
        self.ren.resize(n, (0, V::NONE));
    }

    /// Splits off type and value parameters; the number is that of type lambdas.
    fn peel(&self, mut e: E) -> (u32, List<V>, E) {
        let mut tys = 0;
        while let CE::TyLam(_, b) = self.c.at(e) {
            tys += 1;
            e = b;
        }
        match self.c.at(e) {
            CE::Lam(vs, b) => (tys, vs, b),
            _ => (tys, List::new(0, 0), e),
        }
    }
    /// A dictionary, possibly one that refers to itself.
    fn is_dict(&self, e: E) -> bool {
        match self.c.at(e) {
            CE::Con(k, ..) => self.c.con_of(k).dict,
            CE::Rec(_, rs, b) => rs.len == 1 && matches!(self.c.at(b), CE::Var(_)) && self.is_dict(self.c.nth(rs, 0)),
            _ => false,
        }
    }

    fn top(&mut self, v: V, e: E, breaker: bool, copy: bool) {
        self.ks.truncate(1);
        let mut e = self.rhs(e, false);
        // Bindings at the front of a constant become constants themselves.
        loop {
            match self.c.at(e) {
                CE::Let(x, r, b) => {
                    self.c.vars[x.0 as usize].global = true;
                    self.add_top(x, r, false);
                    e = b;
                }
                CE::Rec(xs, rs, b) => {
                    for (x, r) in self.c.vec(xs).into_iter().zip(self.c.vec(rs)) {
                        self.c.vars[x.0 as usize].global = true;
                        self.add_top(x, r, true);
                    }
                    e = b;
                }
                _ => break,
            }
        }
        // A copy made in this round for some types or dictionaries: `order` has not seen it.
        // Put in place of its own calls, it would double with each of them.
        let breaker = breaker || copy && self.mentions(e, v);
        self.add_top(v, e, breaker);
    }
    fn add_top(&mut self, v: V, e: E, breaker: bool) {
        let mut e = e;
        if let CE::Con(k, tys, l) = self.c.at(e) {
            // Fields become constants of their own, so that they can be shared.
            let name = self.c.vars[v.0 as usize].name;
            let mut args = self.c.vec(l);
            for a in &mut args {
                if !self.trivial(*a) && self.lifted(*a) {
                    let t = self.c.type_of(*a);
                    let x = self.nv(name, t);
                    self.c.vars[x.0 as usize].global = true;
                    self.add_top(x, *a, false);
                    *a = self.c.var(x);
                }
            }
            let l = self.c.mk(&args);
            e = self.c.e(CE::Con(k, tys, l));
            if args.iter().all(|a| self.trivial(*a)) {
                self.def[v.0 as usize] = Def::Value(e);
            }
        } else if let CE::Lit(..) = self.c.at(e) {
            self.def[v.0 as usize] = Def::Value(e);
        }
        self.c.tops.push((v, e));
        self.learn(v, e, breaker);
    }
    /// What is known about definitions of other parts.
    fn others(&mut self) {
        for x in self.c.ext.clone() {
            let i = x.v.0 as usize;
            let Some(e) = x.body else {
                let f = &x.fact;
                self.unf[i] = Some(Unf { rhs: E(NONE), size: 200, arity: f.arity, full: f.full, breaker: true, dict_fun: false, keen: 0, bottom: f.bottom, builds: false });
                continue;
            };
            let value = match self.c.at(e) {
                CE::Con(_, _, l) => self.c.list(l).all(|a| self.trivial(a)),
                CE::Lit(..) => true,
                _ => false,
            };
            if value {
                self.def[i] = Def::Value(e);
            }
            self.learn(x.v, e, x.fact.breaker);
            if x.fact.breaker {
                self.walk(x.v, e);
            }
            self.unf[i].as_mut().unwrap().bottom = x.fact.bottom;
        }
    }
    fn learn(&mut self, v: V, e: E, breaker: bool) {
        let size = self.size(e, 200);
        let (tys, vs, b) = self.peel(e);
        let mut unf = Unf {
            rhs: e,
            size,
            arity: vs.len,
            full: self.params(e),
            breaker,
            dict_fun: (vs.len > 0 || tys > 0) && self.is_dict(b),
            keen: 0,
            bottom: 0,
            builds: vs.len > 0 && self.builds(b),
        };
        if self.diverges(b) {
            unf.bottom = vs.len.max(1);
        }
        if size < 200 && !breaker {
            unf.keen = self.keen(vs, b);
        }
        // Copies of it need occurrence counts that are right.
        self.t.local(self.c, e);
        self.unf[v.0 as usize] = Some(unf);
        if breaker {
            self.walk(v, e);
        }
    }
    fn lifted(&mut self, e: E) -> bool {
        let t = self.c.type_of(e);
        !matches!(self.c.rep(t), Rep::Int | Rep::Double | Rep::Ptr | Rep::Ret)
    }
    /// Never returns, as far as a glance can tell.
    /// Does this end in the only constructor of a type?
    fn builds(&self, e: E) -> bool {
        match self.c.at(e) {
            CE::Con(k, _, l) => self.c.con_of(k).family == 1 && l.len > 1,
            CE::Let(_, _, b) => self.builds(b),
            CE::Case(_, _, _, alts) if alts.len == 1 => self.builds(self.c.alts(alts)[0].body),
            _ => false,
        }
    }
    fn diverges(&self, e: E) -> bool {
        match self.c.at(e) {
            CE::Prim(p, ..) => self.c.prims[p.0 as usize].op == Op::Raise,
            CE::App(f, l) => {
                let f = self.head(f);
                match self.c.at(f) {
                    CE::Var(v) => self.unf[v.0 as usize].is_some_and(|u| u.bottom > 0 && u.bottom <= l.len),
                    _ => false,
                }
            }
            CE::Let(_, _, b) | CE::Rec(_, _, b) => self.diverges(b),
            _ => false,
        }
    }
    /// Which parameters are scrutinised or called, as a bit set.
    fn keen(&self, vs: List<V>, b: E) -> u64 {
        let vs = self.c.vec(vs);
        let mut set = 0;
        self.keen_in(&vs, b, &mut set, 40);
        set
    }
    fn keen_in(&self, vs: &[V], e: E, set: &mut u64, fuel: u32) {
        if fuel == 0 {
            return;
        }
        let head = match self.c.at(e) {
            CE::Case(s, ..) => s,
            CE::App(f, _) => match self.c.at(f) {
                CE::TyApp(g, _) => g,
                _ => f,
            },
            _ => e,
        };
        if head != e {
            if let CE::Var(v) = self.c.at(head) {
                if let Some(i) = vs.iter().position(|w| *w == v) {
                    *set |= 1 << i.min(63);
                }
            }
        }
        self.c.children(e, &mut |x| self.keen_in(vs, x, set, fuel - 1));
    }

    // ----- small helpers -----

    /// Fresh variable, assumed to be used many times.
    fn nv(&mut self, name: syntax::intern::Sym, ty: Ty) -> V {
        let v = self.c.new_var(name, ty);
        self.sizes();
        self.t.occ[v.0 as usize] = occur::Occ { n: 2, in_lam: true, tail: u32::MAX };
        v
    }
    fn k(&mut self, k: K) -> KId {
        self.ks.push(k);
        KId(self.ks.len() as u32 - 1)
    }
    fn st(&mut self, t: Ty) -> Ty {
        if self.tvs.is_empty() || !self.c.tys.has_var(t) {
            return t;
        }
        let mut free = Vec::new();
        self.c.tys.free_vars(t, &mut free);
        let s: Vec<(TvId, Ty)> = free.iter().filter_map(|v| self.tvs.get(v).map(|t| (*v, *t))).collect();
        self.c.tys.subst(t, &s)
    }
    fn st_list(&mut self, l: List<Ty>) -> List<Ty> {
        if self.tvs.is_empty() || !self.c.list(l).any(|t| self.c.tys.has_var(t)) {
            return l;
        }
        let v: Vec<Ty> = self.c.vec(l).into_iter().map(|t| self.st(t)).collect();
        self.c.mk_tys(&v)
    }
    /// Moves a binder to the output.
    fn out(&mut self, v: V) {
        let t = self.c.vars[v.0 as usize].ty;
        self.c.vars[v.0 as usize].ty = self.st(t);
        self.sub[v.0 as usize] = Sub::None;
        self.def[v.0 as usize] = Def::None;
    }
    fn occ(&self, v: V) -> occur::Occ {
        self.t.occ[v.0 as usize]
    }
    /// Without type arguments.
    fn head(&self, mut e: E) -> E {
        while let CE::TyApp(f, _) = self.c.at(e) {
            e = f;
        }
        e
    }
    fn trivial(&self, e: E) -> bool {
        match self.c.at(e) {
            CE::Var(_) | CE::Lit(..) => true,
            CE::TyApp(f, _) => matches!(self.c.at(f), CE::Var(_) | CE::TyApp(..)) && self.trivial(f),
            CE::Con(_, _, l) => l.len == 0,
            _ => false,
        }
    }
    fn size(&self, e: E, limit: u32) -> u32 {
        fn go(c: &Core, e: E, n: &mut u32, limit: u32) {
            if *n > limit {
                return;
            }
            *n += match c.at(e) {
                CE::Var(_) | CE::Lit(..) | CE::TyApp(..) | CE::TyLam(..) | CE::Lam(..) => 0,
                CE::App(_, l) => 1 + l.len,
                CE::Con(_, _, l) | CE::Prim(_, _, l) | CE::Jump(_, l, _) => (l.len > 0) as u32 + l.len / 3,
                CE::Let(..) | CE::Rec(..) => 2,
                CE::Join(..) => 1,
                CE::Case(_, _, _, a) => 1 + a.len,
            };
            c.children(e, &mut |x| go(c, x, n, limit));
        }
        let mut n = 0;
        go(self.c, e, &mut n, limit);
        n
    }
    /// Can be evaluated early without cost, failure or effect.
    fn speculative(&self, e: E) -> bool {
        match self.c.at(e) {
            CE::Lit(..) => true,
            CE::Var(v) => self.c.var_rep(v) != Rep::Lifted,
            CE::Prim(p, _, l) => {
                self.c.prims[p.0 as usize].op.effect() == Effect::Pure && self.c.list(l).all(|a| self.speculative(a))
            }
            _ => false,
        }
    }

    // ----- copying -----

    fn copy(&mut self, e: E, mut tvs: Vec<(TvId, Ty)>) -> E {
        self.epoch += 1;
        self.sizes();
        self.copy_in(e, &mut tvs)
    }
    fn cv(&self, v: V) -> V {
        let (e, w) = self.ren[v.0 as usize];
        if e == self.epoch {
            w
        } else {
            v
        }
    }
    fn bind_copy(&mut self, v: V, tvs: &[(TvId, Ty)]) -> V {
        let var = self.c.vars[v.0 as usize];
        let t = self.c.tys.subst(var.ty, tvs);
        let w = self.c.new_var(var.name, t);
        self.c.vars[w.0 as usize].inline = var.inline;
        self.sizes();
        self.t.occ[w.0 as usize] = self.t.occ[v.0 as usize];
        self.ren[v.0 as usize] = (self.epoch, w);
        w
    }
    fn bind_all(&mut self, l: List<V>, tvs: &[(TvId, Ty)]) -> List<V> {
        let v: Vec<V> = self.c.vec(l).into_iter().map(|v| self.bind_copy(v, tvs)).collect();
        self.c.mk(&v)
    }
    fn bind_tvs(&mut self, l: List<TvId>, tvs: &mut Vec<(TvId, Ty)>) -> List<TvId> {
        let mut out = Vec::new();
        for v in self.c.vec(l) {
            let w = self.c.tys.new_tv(self.c.tys.tv_names[v.0 as usize]);
            self.c.tys.loose[w.0 as usize] = self.c.tys.loose[v.0 as usize];
            out.push(w);
            let t = self.c.tys.var(w);
            // The innermost binding of a variable counts.
            tvs.insert(0, (v, t));
        }
        self.c.mk_tvs(&out)
    }
    fn copy_tys(&mut self, l: List<Ty>, tvs: &[(TvId, Ty)]) -> List<Ty> {
        if tvs.is_empty() || l.len == 0 {
            return l;
        }
        let v: Vec<Ty> = self.c.vec(l).into_iter().map(|t| self.c.tys.subst(t, tvs)).collect();
        self.c.mk_tys(&v)
    }
    fn copy_list(&mut self, l: List<E>, tvs: &mut Vec<(TvId, Ty)>) -> List<E> {
        let v: Vec<E> = self.c.vec(l).into_iter().map(|e| self.copy_in(e, tvs)).collect();
        self.c.mk(&v)
    }
    fn copy_in(&mut self, e: E, tvs: &mut Vec<(TvId, Ty)>) -> E {
        let n = match self.c.at(e) {
            CE::Var(v) => CE::Var(self.cv(v)),
            CE::Lit(..) => return e,
            CE::App(f, l) => CE::App(self.copy_in(f, tvs), self.copy_list(l, tvs)),
            CE::TyApp(f, l) => CE::TyApp(self.copy_in(f, tvs), self.copy_tys(l, tvs)),
            CE::Lam(vs, b) => {
                let vs = self.bind_all(vs, tvs);
                CE::Lam(vs, self.copy_in(b, tvs))
            }
            CE::TyLam(vs, b) => {
                let n = tvs.len();
                let vs = self.bind_tvs(vs, tvs);
                let b = self.copy_in(b, tvs);
                tvs.drain(..tvs.len() - n);
                CE::TyLam(vs, b)
            }
            CE::Con(k, t, l) => CE::Con(k, self.copy_tys(t, tvs), self.copy_list(l, tvs)),
            CE::Prim(k, t, l) => CE::Prim(k, self.copy_tys(t, tvs), self.copy_list(l, tvs)),
            CE::Let(v, r, b) => {
                let r = self.copy_in(r, tvs);
                let v = self.bind_copy(v, tvs);
                CE::Let(v, r, self.copy_in(b, tvs))
            }
            CE::Rec(vs, rs, b) => {
                let vs = self.bind_all(vs, tvs);
                CE::Rec(vs, self.copy_list(rs, tvs), self.copy_in(b, tvs))
            }
            CE::Case(s, b, t, alts) => {
                let s = self.copy_in(s, tvs);
                let b = self.bind_copy(b, tvs);
                let t = self.c.tys.subst(t, tvs);
                CE::Case(s, b, t, self.copy_alts(alts, tvs))
            }
            CE::Join(j, vs, r, b, rec) => {
                let j = self.bind_copy(j, tvs);
                let vs = self.bind_all(vs, tvs);
                CE::Join(j, vs, self.copy_in(r, tvs), self.copy_in(b, tvs), rec)
            }
            CE::Jump(j, l, t) => {
                let t = self.c.tys.subst(t, tvs);
                CE::Jump(self.cv(j), self.copy_list(l, tvs), t)
            }
        };
        self.c.e(n)
    }
    fn copy_alts(&mut self, alts: List<Alt>, tvs: &mut Vec<(TvId, Ty)>) -> List<Alt> {
        let mut out = Vec::new();
        for a in self.c.alts(alts).to_vec() {
            let n = tvs.len();
            let atvs = self.bind_tvs(a.tvs, tvs);
            let vars = self.bind_all(a.vars, tvs);
            let body = self.copy_in(a.body, tvs);
            tvs.drain(..tvs.len() - n);
            out.push(Alt { con: a.con, tvs: atvs, vars, body });
        }
        self.c.mk_alts(&out)
    }

    // ----- expressions -----

    /// Type of the result when an expression of type `t` goes into `k`.
    fn result(&mut self, mut t: Ty, mut k: KId) -> Ty {
        loop {
            match self.ks[k.0 as usize] {
                K::Stop => return t,
                K::App(_, _, n) => {
                    t = self.c.as_fun(t).map_or(t, |x| x.1);
                    k = n;
                }
                K::Ty(l, n) => {
                    let tys = self.c.vec(l);
                    t = self.c.inst_ty(t, &tys);
                    k = n;
                }
                K::Sel(_, r, _, _, n) => {
                    t = r;
                    k = n;
                }
            }
        }
    }

    /// Simplifies a right-hand side, making actions explicit functions.
    fn rhs(&mut self, e: E, under: bool) -> E {
        let e = self.simp(e, STOP);
        self.eta(e, under)
    }
    /// `e` as `\w -> e w` when it is an action and that repeats no work.
    fn eta(&mut self, e: E, under: bool) -> E {
        if let CE::Lam(..) | CE::Var(_) | CE::Lit(..) | CE::Con(..) = self.c.at(e) {
            return e;
        }
        if let CE::TyLam(vs, b) = self.c.at(e) {
            let b = self.eta(b, under);
            return self.c.e(CE::TyLam(vs, b));
        }
        let t = self.c.type_of(e);
        let Some((a, _)) = self.c.as_fun(t) else { return if under { self.saturate(e) } else { e } };
        let action = matches!(self.c.tys.node(a), TyNode::Con(c, _) if c == self.world());
        if !action {
            return if under { self.saturate(e) } else { e };
        }
        if under && self.runs_effects(e) {
            return e;
        }
        let mut wraps = Vec::new();
        let e = if under {
            e
        } else {
            let x = self.share(e, &mut wraps);
            if x == e && !self.cheap(e) {
                return e;
            }
            x
        };
        let name = self.c.names.intern("w");
        let w = self.nv(name, a);
        let we = self.c.var(w);
        self.t.local(self.c, e);
        let k = self.k(K::App(we, true, STOP));
        let b = self.simp(e, k);
        let e = self.c.lam(&[w], b);
        self.wrap(wraps, e)
    }
    /// Has effects of its own when evaluated, as `unsafePerformIO` does. They
    /// must not be repeated each time the resulting action runs.
    fn runs_effects(&self, e: E) -> bool {
        // Code that is too large counts as having some.
        let mut left = 4000;
        let mut todo = vec![e];
        while let Some(e) = todo.pop() {
            left -= 1;
            match self.c.at(e) {
                _ if left == 0 => return true,
                CE::Prim(p, _, _) if self.c.prims[p.0 as usize].op == Op::World => return true,
                CE::Lam(..) => {}
                _ => self.c.children(e, &mut |x| todo.push(x)),
            }
        }
        false
    }
    fn arity(&self, v: V) -> u32 {
        match self.def[v.0 as usize] {
            Def::Arity(n) => n,
            Def::Fun(e) => self.params(e),
            _ => self.unf[v.0 as usize].map_or(0, |u| u.full),
        }
    }
    /// All value parameters: two of `\x -> /\ a -> \y -> e`.
    fn params(&self, mut e: E) -> u32 {
        let mut n = 0;
        while let CE::TyLam(_, b) | CE::Lam(_, b) = self.c.at(e) {
            if let CE::Lam(vs, _) = self.c.at(e) {
                n += vs.len;
            }
            e = b;
        }
        n
    }
    /// The variable that is called, and the number of arguments.
    fn spine(&self, mut e: E) -> Option<(V, u32)> {
        let mut n = 0;
        loop {
            match self.c.at(e) {
                CE::App(f, l) => (e, n) = (f, n + l.len),
                CE::TyApp(f, _) => e = f,
                CE::Var(v) => return Some((v, n)),
                _ => return None,
            }
        }
    }
    /// A call that lacks arguments gets them, if that repeats no work: `f x` becomes
    /// `\y -> f x y`, also where types are in between as in `/\ r -> \s -> f x @r s`.
    fn saturate(&mut self, e: E) -> E {
        let (CE::App(..) | CE::TyApp(..)) = self.c.at(e) else { return e };
        let Some((v, n)) = self.spine(e) else { return e };
        let all = self.arity(v);
        if n == 0 || all <= n || !self.cheap(e) {
            return e;
        }
        enum Part {
            Tys(List<TvId>),
            Vals(Vec<V>),
        }
        let mut parts = Vec::new();
        let mut t = self.c.type_of(e);
        let mut left = all - n;
        while left > 0 {
            if let Some((a, r)) = self.c.as_fun(t) {
                let name = self.c.names.intern("e");
                let w = self.nv(name, a);
                match parts.last_mut() {
                    Some(Part::Vals(l)) => l.push(w),
                    _ => parts.push(Part::Vals(vec![w])),
                }
                left -= 1;
                t = r;
                continue;
            }
            let u = self.c.expose(t);
            let TyNode::Forall(vs, preds, b) = self.c.tys.node(u) else { return e };
            if preds.len > 0 {
                return e;
            }
            let mut new = Vec::new();
            let mut s = Vec::new();
            for v in self.c.tys.list(vs).collect::<Vec<_>>() {
                let w = self.c.tys.new_tv(self.c.tys.tv_names[v.0 as usize]);
                new.push(w);
                s.push((v, self.c.tys.var(w)));
            }
            t = self.c.tys.subst(b, &s);
            parts.push(Part::Tys(self.c.mk_tvs(&new)));
        }
        let mut call = e;
        for p in &parts {
            call = match p {
                Part::Tys(l) => {
                    let ts: Vec<Ty> = self.c.vec(*l).into_iter().map(|v| self.c.tys.var(v)).collect();
                    self.c.ty_app(call, &ts)
                }
                Part::Vals(l) => {
                    let new: Vec<E> = l.iter().map(|v| self.c.var(*v)).collect();
                    self.c.app(call, &new)
                }
            };
        }
        for p in parts.into_iter().rev() {
            call = match p {
                Part::Tys(l) => self.c.e(CE::TyLam(l, call)),
                Part::Vals(l) => self.c.lam(&l, call),
            };
        }
        self.t.local(self.c, call);
        call
    }
    /// The body of a function: `let k = \x -> a in \y -> b` becomes `\y -> let k = .. in b`, so
    /// that calls with all arguments build no function in between. Only behind bindings
    /// that cost no more than their memory, and `case` of variables.
    fn parameters_first(&mut self, e: E) -> E {
        let mut path = Vec::new();
        let mut at = e;
        let end = loop {
            at = match self.c.at(at) {
                CE::Let(_, r, b) if self.only_memory(r) => b,
                CE::Rec(_, rs, b) if self.c.list(rs).all(|r| self.only_memory(r)) => b,
                CE::Case(s, _, _, alts) if alts.len == 1 && matches!(self.c.at(s), CE::Var(_)) => {
                    let a = self.c.alts(alts)[0];
                    if a.tvs.len > 0 {
                        return e;
                    }
                    a.body
                }
                CE::App(..) | CE::TyApp(..) if !path.is_empty() => {
                    let x = self.saturate(at);
                    if x == at {
                        return e;
                    }
                    break x;
                }
                CE::Lam(..) | CE::TyLam(..) if !path.is_empty() => break at,
                _ => return e,
            };
            path.push(at);
        };
        if self.params(end) == 0 {
            return e;
        }
        // The nodes on the way, from the outside: `e` and all but the last of `path`.
        let last = path.len() - 1;
        let mut heads = Vec::new();
        let mut b = end;
        while let CE::Lam(..) | CE::TyLam(..) = self.c.at(b) {
            heads.push(b);
            b = match self.c.at(b) {
                CE::Lam(_, x) | CE::TyLam(_, x) => x,
                _ => unreachable!(),
            };
        }
        for i in (0..=last).rev() {
            let node = if i == 0 { e } else { path[i - 1] };
            b = match self.c.at(node) {
                CE::Let(v, r, _) => self.c.e(CE::Let(v, r, b)),
                CE::Rec(vs, rs, _) => self.c.e(CE::Rec(vs, rs, b)),
                CE::Case(s, w, _, alts) => {
                    let a = self.c.alts(alts)[0];
                    let t = self.c.type_of(b);
                    self.c.case(s, w, t, &[Alt { body: b, ..a }])
                }
                _ => unreachable!(),
            };
        }
        for h in heads.into_iter().rev() {
            b = match self.c.at(h) {
                CE::Lam(vs, _) => {
                    let vs = self.c.vec(vs);
                    self.c.lam(&vs, b)
                }
                CE::TyLam(vs, _) => self.c.e(CE::TyLam(vs, b)),
                _ => unreachable!(),
            };
        }
        b
    }
    fn only_memory(&self, e: E) -> bool {
        match self.c.at(e) {
            CE::Lam(..) => true,
            CE::TyLam(_, b) => self.only_memory(b),
            CE::Con(_, _, l) => self.c.list(l).all(|a| self.trivial(a) || self.only_memory(a)),
            CE::App(_, l) => self.spine(e).is_some_and(|(v, n)| self.arity(v) > n) && self.c.list(l).all(|a| self.trivial(a) || self.only_memory(a)),
            _ => self.trivial(e),
        }
    }
    /// Names the arguments of a partial application that take work, so that
    /// the application itself can be repeated freely.
    fn share(&mut self, e: E, wraps: &mut Vec<Wrap>) -> E {
        let CE::App(f, l) = self.c.at(e) else { return e };
        let g = self.head(f);
        let CE::Var(v) = self.c.at(g) else { return e };
        if self.arity(v) <= l.len {
            return e;
        }
        let mut args = self.c.vec(l);
        for a in &mut args {
            if self.trivial(*a) || matches!(self.c.at(*a), CE::Lam(..)) {
                continue;
            }
            let b = self.share(*a, wraps);
            if b != *a || self.cheap(b) {
                *a = b;
                continue;
            }
            let t = self.c.type_of(*a);
            let name = self.c.names.intern("a");
            let x = self.nv(name, t);
            if self.c.strict_ty(t) {
                self.def[x.0 as usize] = Def::Evaluated;
                wraps.push(Wrap::Eval(x, *a));
            } else {
                self.bind_out(x, *a, wraps);
            }
            *a = match self.sub[x.0 as usize] {
                Sub::Done(d) => d,
                _ => self.c.var(x),
            };
        }
        let l = self.c.mk(&args);
        self.c.e(CE::App(f, l))
    }
    fn world(&self) -> front::hir::TyConId {
        self.h().known.world
    }
    /// Costs next to nothing to evaluate again.
    fn cheap(&self, e: E) -> bool {
        match self.c.at(e) {
            CE::Var(_) | CE::Lit(..) | CE::Lam(..) | CE::Con(..) => true,
            CE::TyApp(f, _) | CE::TyLam(_, f) => self.cheap(f),
            CE::App(f, l) => {
                // A partial application.
                self.spine(e).is_some_and(|(v, n)| self.arity(v) > n)
                    && self.c.list(l).all(|a| self.trivial(a) || self.cheap(a))
                    && (matches!(self.c.at(self.head(f)), CE::Var(_)) || self.cheap(f))
            }
            CE::Case(s, _, _, alts) => {
                matches!(self.c.at(s), CE::Var(v) if !matches!(self.def[v.0 as usize], Def::None))
                    && self.c.alts(alts).iter().all(|a| self.cheap(a.body))
            }
            _ => false,
        }
    }

    fn simp(&mut self, e: E, k: KId) -> E {
        match self.c.at(e) {
            CE::Var(v) => match self.sub[v.0 as usize] {
                Sub::Done(x) => match self.c.at(x) {
                    CE::Var(w) => self.call(w, k),
                    CE::TyApp(..) => {
                        let (mut x, mut k) = (x, k);
                        while let CE::TyApp(f, l) = self.c.at(x) {
                            k = self.k(K::Ty(l, k));
                            x = f;
                        }
                        let CE::Var(w) = self.c.at(x) else { unreachable!() };
                        self.call(w, k)
                    }
                    _ => self.rebuild(x, k),
                },
                Sub::Susp(x) => {
                    self.sub[v.0 as usize] = Sub::None;
                    self.simp(x, k)
                }
                _ => self.call(v, k),
            },
            CE::Lit(..) => self.rebuild(e, k),
            CE::App(f, l) => {
                if let CE::Var(v) = self.c.at(f) {
                    if !matches!(self.sub[v.0 as usize], Sub::None | Sub::Done(_) | Sub::Susp(_)) {
                        let t = self.c.type_of(e);
                        let t = self.st(t);
                        return self.jump(v, l, t, k);
                    }
                }
                let mut k = k;
                for a in self.c.vec(l).into_iter().rev() {
                    k = self.k(K::App(a, false, k));
                }
                self.simp(f, k)
            }
            CE::TyApp(f, l) => {
                let l = self.st_list(l);
                let k = self.k(K::Ty(l, k));
                self.simp(f, k)
            }
            CE::Lam(vs, b) => self.beta(self.c.vec(vs), b, k),
            CE::TyLam(vs, b) => {
                if let K::Ty(l, n) = self.ks[k.0 as usize] {
                    for (v, t) in self.c.vec(vs).into_iter().zip(self.c.vec(l)) {
                        self.tvs.insert(v, t);
                    }
                    return self.simp(b, n);
                }
                for v in self.c.vec(vs) {
                    self.tvs.remove(&v);
                }
                let b = self.simp(b, STOP);
                // /\ a -> f @a
                if let CE::TyApp(f, ts) = self.c.at(b) {
                    let same = |s: &Self| {
                        ts.len == vs.len
                            && s.c
                                .list(ts)
                                .zip(s.c.list(vs))
                                .all(|(t, v)| matches!(s.c.tys.node(t), TyNode::Var(w) if w == v))
                    };
                    if self.trivial(f) && same(self) && !self.free_in(vs, f) {
                        return match self.c.at(f) {
                            CE::Var(v) => self.call(v, k),
                            _ => self.rebuild(f, k),
                        };
                    }
                }
                let e = self.c.e(CE::TyLam(vs, b));
                self.rebuild(e, k)
            }
            CE::Con(c, tys, l) => {
                let tys = self.st_list(tys);
                if let K::Sel(b, _, alts, dup, n) = self.ks[k.0 as usize] {
                    let args = self.c.vec(l);
                    return self.known_con(c, tys, args, b, alts, dup, n);
                }
                let args: Vec<E> = self.c.vec(l).into_iter().map(|a| self.arg(a)).collect();
                if let Some(v) = self.taken_apart(c, tys, &args) {
                    // A use that was not there before: the binder has to stay.
                    self.t.occ[v.0 as usize] = occur::Occ { n: 2, in_lam: true, tail: u32::MAX };
                    return self.c.var(v);
                }
                let l = self.c.mk(&args);
                self.c.e(CE::Con(c, tys, l))
            }
            CE::Prim(p, tys, l) => {
                let tys = self.st_list(tys);
                let args: Vec<E> = self.c.vec(l).into_iter().map(|a| self.arg(a)).collect();
                self.prim(p, tys, args, k)
            }
            CE::Let(v, r, b) => self.let_(v, r, b, k),
            CE::Rec(vs, rs, b) => self.rec(vs, rs, b, k),
            CE::Case(s, b, t, alts) => {
                let t = self.st(t);
                let k = self.k(K::Sel(b, t, alts, false, k));
                self.simp(s, k)
            }
            CE::Join(j, vs, r, b, rec) => self.join(j, vs, r, b, rec, k),
            CE::Jump(j, l, t) => {
                let t = self.st(t);
                self.jump(j, l, t, k)
            }
        }
    }
    /// `case x of b { K u -> .. K u .. }`: the second `K u` is `b`.
    fn taken_apart(&self, c: ConId, tys: List<Ty>, args: &[E]) -> Option<V> {
        let CE::Var(u) = self.c.at(*args.first()?) else { return None };
        let (b, x) = *self.boxes.get(&u)?;
        let CE::Con(k, ts, l) = self.c.at(x) else { return None };
        let same = |(a, b): (&E, E)| matches!((self.c.at(*a), self.c.at(b)), (CE::Var(v), CE::Var(w)) if v == w);
        (k == c && self.c.list(ts).eq(self.c.list(tys)) && l.len as usize == args.len() && args.iter().zip(self.c.list(l)).all(same)).then_some(b)
    }
    /// Do the type arguments of `f` use any of the variables?
    fn free_in(&self, vs: List<TvId>, mut f: E) -> bool {
        let mut free = Vec::new();
        while let CE::TyApp(g, ts) = self.c.at(f) {
            self.c.list(ts).for_each(|t| self.c.tys.free_vars(t, &mut free));
            f = g;
        }
        self.c.list(vs).any(|v| free.contains(&v))
    }
    /// An argument on its own.
    fn arg(&mut self, a: E) -> E {
        let x = self.simp(a, STOP);
        if self.trivial(x) {
            x
        } else {
            self.eta(x, false)
        }
    }

    fn wrap(&mut self, ws: Vec<Wrap>, mut e: E) -> E {
        for w in ws.into_iter().rev() {
            e = match w {
                Wrap::Let(v, r) => self.c.e(CE::Let(v, r, e)),
                Wrap::Eval(v, r) => {
                    let t = self.c.type_of(e);
                    self.c.eval(r, v, t, e)
                }
                Wrap::Rec(vs, rs) => {
                    let (vs, rs) = (self.c.mk(&vs), self.c.mk(&rs));
                    self.c.e(CE::Rec(vs, rs, e))
                }
                Wrap::Join(j, vs, r) => self.c.e(CE::Join(j, vs, r, e, false)),
            };
        }
        e
    }

    /// Function meets arguments.
    fn beta(&mut self, vs: Vec<V>, b: E, mut k: KId) -> E {
        let mut wraps = Vec::new();
        let mut i = 0;
        while i < vs.len() {
            let K::App(a, done, n) = self.ks[k.0 as usize] else { break };
            let v = vs[i];
            i += 1;
            k = n;
            if done {
                self.sub[v.0 as usize] = Sub::Done(a);
                continue;
            }
            if self.c.var_rep(v) != Rep::Lifted && !self.is_atom(a) {
                // Evaluated before the call; the rest happens inside.
                let rest = if i == vs.len() {
                    b
                } else {
                    let l = self.c.mk(&vs[i..]);
                    self.c.e(CE::Lam(l, b))
                };
                let t = self.c.type_of(rest);
                let t = self.st(t);
                let e = self.c.eval(a, v, t, rest);
                let CE::Case(s, bnd, t, alts) = self.c.at(e) else { unreachable!() };
                let k = self.k(K::Sel(bnd, t, alts, false, k));
                let e = self.simp(s, k);
                return self.wrap(wraps, e);
            }
            self.bind_lazy(v, a, &mut wraps);
        }
        let e = if i == vs.len() {
            self.simp(b, k)
        } else {
            for v in &vs[i..] {
                self.out(*v);
                if self.c.var_rep(*v) != Rep::Lifted {
                    self.def[v.0 as usize] = Def::Evaluated;
                }
            }
            let body = self.simp(b, STOP);
            let body = self.eta(body, true);
            let body = self.parameters_first(body);
            let e = self.c.lam(&vs[i..], body);
            self.rebuild(e, k)
        };
        self.wrap(wraps, e)
    }
    fn is_atom(&self, a: E) -> bool {
        matches!(self.c.at(a), CE::Var(_) | CE::Lit(..))
    }

    /// `v = a` without evaluating `a`; `a` has not been simplified.
    fn bind_lazy(&mut self, v: V, a: E, wraps: &mut Vec<Wrap>) {
        let o = self.occ(v);
        if o.n == 0 {
            return;
        }
        if o.n == 1 && !self.is_atom(a) && (!o.in_lam || self.peel(a).1.len > 0) {
            self.sub[v.0 as usize] = Sub::Susp(a);
            return;
        }
        let r = self.rhs(a, false);
        self.bind_out(v, r, wraps);
    }
    /// `v = r` for a finished `r`.
    fn bind_out(&mut self, v: V, mut r: E, wraps: &mut Vec<Wrap>) {
        // let v = (let y = e in K y) in b: the inner binding goes first. The same for a
        // function that is used once, which can then go where it is used.
        let once = self.occ(v).n == 1;
        while self.exposes_value(r) || once && self.exposes_function(r) {
            match self.c.at(r) {
                CE::Let(y, s, b) => {
                    wraps.push(Wrap::Let(y, s));
                    r = b;
                }
                CE::Rec(ys, ss, b) => {
                    wraps.push(Wrap::Rec(self.c.vec(ys), self.c.vec(ss)));
                    r = b;
                }
                CE::Case(s, y, _, alts) => {
                    wraps.push(Wrap::Eval(y, s));
                    r = self.c.alts(alts)[0].body;
                }
                CE::Con(k, tys, l) => {
                    // Name the arguments, so that uses of `v` can share them.
                    let mut args = self.c.vec(l);
                    for a in &mut args {
                        if self.trivial(*a) {
                            continue;
                        }
                        let t = self.c.type_of(*a);
                        let name = self.c.names.intern("x");
                        let x = self.nv(name, t);
                        if self.c.rep(t) == Rep::Lifted || self.c.rep(t) == Rep::Dict && !self.speculative(*a) {
                            if self.c.rep(t) == Rep::Dict {
                                continue;
                            }
                            self.bind_out(x, *a, wraps);
                        } else if self.speculative(*a) {
                            wraps.push(Wrap::Eval(x, *a));
                        } else {
                            continue;
                        }
                        *a = match self.sub[x.0 as usize] {
                            Sub::Done(d) => d,
                            _ => self.c.var(x),
                        };
                    }
                    let l = self.c.mk(&args);
                    r = self.c.e(CE::Con(k, tys, l));
                    break;
                }
                _ => break,
            }
        }
        if self.trivial(r) {
            self.sub[v.0 as usize] = Sub::Done(r);
            return;
        }
        self.out(v);
        self.define(v, r);
        wraps.push(Wrap::Let(v, r));
    }
    fn exposes_value(&self, e: E) -> bool {
        match self.c.at(e) {
            CE::Con(..) => true,
            CE::Lam(..) => false,
            CE::Let(_, _, b) | CE::Rec(_, _, b) => self.exposes_value(b),
            CE::Case(s, _, _, alts) => {
                let a = self.c.alts(alts)[0];
                a.con == AltCon::Default && self.speculative(s) && self.exposes_value(a.body)
            }
            _ => false,
        }
    }
    /// A function within bindings.
    fn exposes_function(&self, mut e: E) -> bool {
        let mut inside = false;
        while let CE::Let(_, _, b) | CE::Rec(_, _, b) = self.c.at(e) {
            inside = true;
            e = b;
        }
        inside && self.peel(e).1.len > 0
    }
    /// Remembers what a new binding looks like.
    fn define(&mut self, v: V, r: E) {
        self.def[v.0 as usize] = match self.c.at(r) {
            CE::Con(_, _, l) if self.c.list(l).all(|a| self.trivial(a)) => Def::Value(r),
            CE::Con(..) => Def::Evaluated,
            CE::Lam(..) | CE::TyLam(..) if self.size(r, SMALL + 1) <= SMALL => {
                self.t.local(self.c, r);
                Def::Fun(r)
            }
            CE::Lam(..) if self.c.vars[v.0 as usize].inline > 0 && self.size(r, INLINE + 1) <= INLINE => {
                self.t.local(self.c, r);
                Def::Fun(r)
            }
            CE::Lam(..) => Def::Arity(self.params(r)),
            // `let p = f x` for an `f` that takes more: `p y` is `f x y`.
            CE::App(f, l)
                if matches!(self.c.at(self.head(f)), CE::Var(_))
                    && self.c.list(l).all(|a| self.trivial(a))
                    && self.spine(r).is_some_and(|(f, n)| self.arity(f) > n) =>
            {
                let e = self.saturate(r);
                if !matches!(self.c.at(e), CE::Lam(..)) || self.size(e, SMALL + 1) > SMALL {
                    Def::None
                } else {
                    self.t.local(self.c, e);
                    Def::Fun(e)
                }
            }
            _ => Def::None,
        };
    }

    fn let_(&mut self, v: V, r: E, b: E, k: KId) -> E {
        let o = self.occ(v);
        if let CE::Lam(vs, rb) = self.c.at(r) {
            if o.n > 0 && o.tail == vs.len + 1 {
                self.sub[v.0 as usize] = Sub::Jumps;
                return self.join(v, vs, rb, b, false, k);
            }
        }
        let mut wraps = Vec::new();
        self.bind_lazy(v, r, &mut wraps);
        let e = self.simp(b, k);
        self.wrap(wraps, e)
    }

    fn rec(&mut self, vs: List<V>, rs: List<E>, b: E, k: KId) -> E {
        let vs = self.c.vec(vs);
        let rs = self.c.vec(rs);
        let live: Vec<usize> = (0..vs.len()).filter(|i| self.occ(vs[*i]).n > 0).collect();
        if live.is_empty() {
            return self.simp(b, k);
        }
        let mut rs = rs;
        let mut b = b;
        let mut extra = Vec::new();
        if let [i] = live[..] {
            let v = vs[i];
            if let CE::Lam(ps, rb) = self.c.at(rs[i]) {
                if self.occ(v).tail == ps.len + 1 {
                    self.sub[v.0 as usize] = Sub::Jumps;
                    return self.join(v, ps, rb, b, true, k);
                }
                // letrec f in case f x of alts: the loop moves inwards, where
                // it can become a join point.
                if let CE::Case(s, w, t, alts) = self.c.at(b) {
                    if !self.c.alts(alts).iter().any(|a| self.mentions(a.body, v)) {
                        let (vl, rl) = (self.c.mk(&[v]), self.c.mk(&[rs[i]]));
                        let s = self.c.e(CE::Rec(vl, rl, s));
                        let t = self.st(t);
                        // Its calls may be tail calls from here.
                        self.t.local(self.c, s);
                        let k = self.k(K::Sel(w, t, alts, false, k));
                        return self.simp(s, k);
                    }
                }
            }
            if let Some((r2, b2, dicts)) = self.monomorphic(v, rs[i], b) {
                rs[i] = r2;
                b = b2;
                for (d, x) in dicts {
                    let x = self.arg(x);
                    if self.trivial(x) {
                        self.sub[d.0 as usize] = Sub::Done(x);
                    } else {
                        self.out(d);
                        self.def[d.0 as usize] = Def::Evaluated;
                        extra.push(Wrap::Eval(d, x));
                    }
                }
            }
        }
        for i in &live {
            self.out(vs[*i]);
            if self.c.var_rep(vs[*i]) == Rep::Dict {
                self.def[vs[*i].0 as usize] = Def::Evaluated;
            }
        }
        let mut wraps = extra;
        let mut out = Vec::new();
        for i in &live {
            if let CE::Lam(..) = self.c.at(rs[*i]) {
                self.def[vs[*i].0 as usize] = Def::Arity(self.params(rs[*i]));
            }
        }
        for i in &live {
            let r = self.rhs(rs[*i], false);
            out.push(r);
            if let CE::Con(_, _, l) = self.c.at(r) {
                if self.c.list(l).all(|a| self.trivial(a)) {
                    self.def[vs[*i].0 as usize] = Def::Value(r);
                }
            }
        }
        if let [i] = live[..] {
            self.walk(vs[i], out[0]);
        }
        let names: Vec<V> = live.iter().map(|i| vs[*i]).collect();
        wraps.push(Wrap::Rec(names, out));
        let e = self.simp(b, k);
        self.wrap(wraps, e)
    }

    fn mentions(&self, e: E, v: V) -> bool {
        if matches!(self.c.at(e), CE::Var(w) | CE::Jump(w, ..) if w == v) {
            return true;
        }
        let mut found = false;
        self.c.children(e, &mut |x| found = found || self.mentions(x, v));
        found
    }
    /// A local recursive function that passes its type and dictionary
    /// parameters on unchanged, and gets them from a single place outside, is
    /// not really overloaded. Returns the function without them, the scope with
    /// its calls adapted, and what the dictionaries are.
    fn monomorphic(&mut self, v: V, r: E, b: E) -> Option<(E, E, Vec<(V, E)>)> {
        let (tvs, inner) = match self.c.at(r) {
            CE::TyLam(vs, b) => (self.c.vec(vs), b),
            _ => (vec![], r),
        };
        let ps = match self.c.at(inner) {
            CE::Lam(ps, _) => self.c.vec(ps),
            _ => vec![],
        };
        let nd = ps.iter().take_while(|p| self.c.var_rep(**p) == Rep::Dict).count();
        if tvs.is_empty() && nd == 0 {
            return None;
        }
        // Calls: type arguments and dictionaries.
        let mut outside = Uses::default();
        let mut inside = Uses { inner: true, ..Uses::default() };
        if !self.uses(b, v, tvs.len(), nd, &mut outside) || !self.uses(inner, v, tvs.len(), nd, &mut inside) {
            return None;
        }
        let same = inside.calls.iter().all(|(ts, ds)| {
            ts.iter().zip(&tvs).all(|(t, v)| matches!(self.c.tys.node(*t), TyNode::Var(w) if w == *v))
                && ds.iter().zip(&ps).all(|(d, p)| matches!(self.c.at(*d), CE::Var(w) if w == *p))
        });
        if !same || outside.calls.len() != 1 {
            return None;
        }
        let (tys, ds) = outside.calls.pop().unwrap();
        for (v, t) in tvs.iter().zip(tys) {
            let t = self.st(t);
            self.tvs.insert(*v, t);
        }
        let body = match self.c.at(inner) {
            CE::Lam(_, b) if nd == ps.len() => b,
            CE::Lam(_, b) => {
                let l = self.c.mk(&ps[nd..]);
                self.c.e(CE::Lam(l, b))
            }
            _ => inner,
        };
        let t = self.c.type_of(body);
        self.c.vars[v.0 as usize].ty = t;
        let body = self.strip(body, v, nd);
        let b = self.strip(b, v, nd);
        Some((body, b, ps.into_iter().zip(ds).collect()))
    }
    /// Collects the leading arguments of every call of `v`; false when some use
    /// is not such a call, or needs something bound inside `e`.
    fn uses(&self, e: E, v: V, nt: usize, nd: usize, out: &mut Uses) -> bool {
        let (mut f, mut tys, mut args) = (e, vec![], vec![]);
        if let CE::App(g, l) = self.c.at(f) {
            args = self.c.vec(l);
            f = g;
        }
        if nt > 0 {
            if let CE::TyApp(g, l) = self.c.at(f) {
                tys = self.c.vec(l);
                f = g;
            }
        }
        if matches!(self.c.at(f), CE::Var(w) if w == v) {
            if tys.len() != nt || args.len() < nd {
                return false;
            }
            let mut free = Vec::new();
            tys.iter().for_each(|t| self.c.tys.free_vars(*t, &mut free));
            if !out.inner
                && (free.iter().any(|v| out.tvs.contains(v))
                    || args[..nd].iter().any(|a| out.vars.iter().any(|b| self.mentions(*a, *b))))
            {
                return false;
            }
            let ok = args.iter().all(|a| self.uses(*a, v, nt, nd, out));
            args.truncate(nd);
            out.calls.push((tys, args));
            return ok;
        }
        let (nv, nt0) = (out.vars.len(), out.tvs.len());
        match self.c.at(e) {
            CE::Lam(vs, _) | CE::Rec(vs, ..) | CE::Join(_, vs, ..) => out.vars.extend(self.c.list(vs)),
            CE::TyLam(vs, _) => out.tvs.extend(self.c.list(vs)),
            CE::Let(x, ..) => out.vars.push(x),
            CE::Case(_, b, _, alts) => {
                out.vars.push(b);
                for a in self.c.alts(alts) {
                    out.vars.extend(self.c.list(a.vars));
                    out.tvs.extend(self.c.list(a.tvs));
                }
            }
            _ => {}
        }
        let mut ok = true;
        self.c.children(e, &mut |x| ok = ok && self.uses(x, v, nt, nd, out));
        out.vars.truncate(nv);
        out.tvs.truncate(nt0);
        ok
    }
    /// Drops type arguments and `nd` dictionaries from the calls of `v`.
    fn strip(&mut self, e: E, v: V, nd: usize) -> E {
        if !self.mentions(e, v) {
            return e;
        }
        let (mut f, mut args) = (e, vec![]);
        if let CE::App(g, l) = self.c.at(f) {
            args = self.c.vec(l);
            f = g;
        }
        if let CE::TyApp(g, _) = self.c.at(f) {
            f = g;
        }
        if matches!(self.c.at(f), CE::Var(w) if w == v) {
            let args: Vec<E> = args.into_iter().skip(nd).map(|a| self.strip(a, v, nd)).collect();
            return self.c.app(f, &args);
        }
        let list = |s: &mut Self, l: List<E>| {
            let v: Vec<E> = s.c.vec(l).into_iter().map(|x| s.strip(x, v, nd)).collect();
            s.c.mk(&v)
        };
        let n = match self.c.at(e) {
            CE::Var(_) | CE::Lit(..) => return e,
            CE::App(f, l) => CE::App(self.strip(f, v, nd), list(self, l)),
            CE::TyApp(f, l) => CE::TyApp(self.strip(f, v, nd), l),
            CE::Lam(vs, b) => CE::Lam(vs, self.strip(b, v, nd)),
            CE::TyLam(vs, b) => CE::TyLam(vs, self.strip(b, v, nd)),
            CE::Con(k, t, l) => CE::Con(k, t, list(self, l)),
            CE::Prim(k, t, l) => CE::Prim(k, t, list(self, l)),
            CE::Let(x, r, b) => CE::Let(x, self.strip(r, v, nd), self.strip(b, v, nd)),
            CE::Rec(vs, rs, b) => CE::Rec(vs, list(self, rs), self.strip(b, v, nd)),
            CE::Case(s, b, t, alts) => {
                let s = self.strip(s, v, nd);
                let mut out = self.c.alts(alts).to_vec();
                for a in &mut out {
                    a.body = self.strip(a.body, v, nd);
                }
                CE::Case(s, b, t, self.c.mk_alts(&out))
            }
            CE::Join(j, vs, r, b, rec) => CE::Join(j, vs, self.strip(r, v, nd), self.strip(b, v, nd), rec),
            CE::Jump(j, l, t) => CE::Jump(j, list(self, l), t),
        };
        self.c.e(n)
    }

    // ----- join points -----

    fn join(&mut self, j: V, vs: List<V>, r: E, b: E, rec: bool, k: KId) -> E {
        let o = self.occ(j);
        if o.n == 0 {
            return self.simp(b, k);
        }
        let (k, wraps) = self.dup(k);
        let mark = self.ks.len();
        if o.n == 1 && !rec {
            self.sub[j.0 as usize] = Sub::Join(vs, r, k);
            let e = self.simp(b, k);
            return self.wrap(wraps, e);
        }
        if !rec {
            let r = self.look_first(j, vs, r);
            if let Some(i) = self.splits(j, vs, r) {
                let e = self.split(j, vs, r, i, b, k);
                return self.wrap(wraps, e);
            }
        }
        self.sub[j.0 as usize] = Sub::Jumps;
        for v in self.c.vec(vs) {
            self.out(v);
            if self.c.var_rep(v) != Rep::Lifted {
                self.def[v.0 as usize] = Def::Evaluated;
            }
        }
        let r = self.simp(r, k);
        if !rec && (self.size(r, SMALL + 1) <= SMALL / 2 || self.diverges(r)) {
            let l = self.c.e(CE::Lam(vs, r));
            self.t.local(self.c, l);
            self.sub[j.0 as usize] = Sub::JoinCopy(vs, r);
            let e = self.simp(b, k);
            return self.wrap(wraps, e);
        }
        if rec {
            let l = self.c.e(CE::Lam(vs, r));
            self.walk(j, l);
        }
        let b = self.simp(b, k);
        self.ks.truncate(mark);
        let e = self.c.e(CE::Join(j, vs, r, b, rec));
        self.wrap(wraps, e)
    }

    /// `case i +# 1 of x { _ -> case p of K u -> e }` with the look at a parameter `p` that some
    /// jump builds a value for in front, where `splits` finds it.
    fn look_first(&mut self, j: V, vs: List<V>, r: E) -> E {
        let built = self.t.built[j.0 as usize];
        let mut before = Vec::new();
        let mut e = r;
        while let (CE::Case(s, b, _, alts), true) = (self.c.at(e), built != 0 && before.len() < 4) {
            if let CE::Var(p) = self.c.at(s) {
                let there = self.c.list(vs).position(|v| v == p).is_some_and(|i| i < 32 && built >> i & 1 == 1);
                if !there || alts.len != 1 || before.is_empty() {
                    return r;
                }
                let CE::Case(_, _, t, _) = self.c.at(e) else { unreachable!() };
                let mut a = self.c.alts(alts)[0];
                for (s, b) in before.into_iter().rev() {
                    a.body = self.c.eval(s, b, t, a.body);
                }
                return self.c.case(s, b, t, &[a]);
            }
            let a = self.c.alts(alts)[0];
            if alts.len != 1 || a.con != AltCon::Default || !self.speculative(s) {
                return r;
            }
            before.push((s, b));
            e = a.body;
        }
        r
    }
    /// Does the join point begin with a look at a parameter that some jump builds a
    /// value for? Its position.
    fn splits(&self, j: V, vs: List<V>, r: E) -> Option<usize> {
        let built = self.t.built[j.0 as usize];
        let CE::Case(s, _, _, alts) = self.c.at(r) else { return None };
        let CE::Var(p) = self.c.at(s) else { return None };
        if built == 0 || alts.len > 8 {
            return None;
        }
        let i = self.c.list(vs).position(|v| v == p).filter(|i| *i < 32 && built >> i & 1 == 1)?;
        let plain = |a: &Alt| match a.con {
            AltCon::Con(k) => a.tvs.len == 0 && !self.c.con_of(k).gadt,
            _ => true,
        };
        self.c.alts(alts).iter().all(plain).then_some(i)
    }
    /// Gives every alternative a join point of its own, and leaves the choice between
    /// them to the jumps, many of which know the answer:
    /// `join j x = case x of K a -> e in .. jump j (K b)` jumps to `e` with `b`.
    fn split(&mut self, j: V, vs: List<V>, r: E, i: usize, b: E, k: KId) -> E {
        let CE::Case(s, w, t, alts) = self.c.at(r) else { unreachable!() };
        let t = self.st(t);
        let rt = self.result(t, k);
        let vs = self.c.vec(vs);
        let p = vs[i];
        let bt = self.c.vars[w.0 as usize].ty;
        let whole = self.occ(w).n + self.occ(p).n > 1;
        let others: Vec<V> = vs.iter().copied().filter(|v| *v != p && self.occ(*v).n > 0).collect();
        let mut wraps = Vec::new();
        let mut out = Vec::new();
        let nw = self.nv(self.c.vars[w.0 as usize].name, bt);
        for a in self.c.alts(alts).to_vec() {
            let fields = self.c.vec(a.vars);
            let olds: Vec<V> =
                others.iter().copied().chain(fields.iter().copied().filter(|v| self.occ(*v).n > 0)).collect();
            // The parameters of the new join point.
            self.epoch += 1;
            self.sizes();
            let mut params: Vec<V> = olds.iter().map(|v| self.bind_copy(*v, &[])).collect();
            let nb = self.bind_copy(w, &[]);
            self.ren[p.0 as usize] = (self.epoch, nb);
            if whole {
                params.push(nb);
            }
            let body = self.copy_in(a.body, &mut vec![]);
            for v in &params {
                self.out(*v);
                if self.c.var_rep(*v) != Rep::Lifted {
                    self.def[v.0 as usize] = Def::Evaluated;
                }
            }
            self.def[nb.0 as usize] = Def::Evaluated;
            let body = self.simp(body, k);
            let jk = self.new_join(rt);
            let ps = self.c.mk(&params);
            wraps.push(Wrap::Join(jk, ps, body));
            // The alternative that is left at the jumps.
            let nvs: Vec<V> =
                fields.iter().map(|v| self.nv(self.c.vars[v.0 as usize].name, self.c.vars[v.0 as usize].ty)).collect();
            let mut args = Vec::new();
            for v in &olds {
                let x = fields.iter().position(|f| f == v).map_or(*v, |i| nvs[i]);
                args.push(self.c.var(x));
            }
            if whole {
                args.push(self.c.var(nw));
            }
            let l = self.c.mk(&args);
            let body = self.c.e(CE::Jump(jk, l, rt));
            out.push(Alt { con: a.con, tvs: a.tvs, vars: self.c.mk(&nvs), body });
        }
        let r = self.c.case(s, nw, rt, &out);
        let vs = self.c.mk(&vs);
        let l = self.c.e(CE::Lam(vs, r));
        self.sizes();
        self.t.local(self.c, l);
        self.sub[j.0 as usize] = Sub::JoinCopy(vs, r);
        let e = self.simp(b, k);
        self.wrap(wraps, e)
    }

    fn jump(&mut self, j: V, l: List<E>, t: Ty, k: KId) -> E {
        match self.sub[j.0 as usize] {
            Sub::Join(vs, r, k) => {
                self.sub[j.0 as usize] = Sub::Jumps;
                for (v, t) in self.instance(vs, l) {
                    self.tvs.insert(v, t);
                }
                let mut k = k;
                for a in self.c.vec(l).into_iter().rev() {
                    k = self.k(K::App(a, false, k));
                }
                self.beta(self.c.vec(vs), r, k)
            }
            Sub::JoinCopy(vs, r) => {
                // The body is finished, context included.
                let mut k = STOP;
                for a in self.c.vec(l).into_iter().rev() {
                    k = self.k(K::App(a, false, k));
                }
                if vs.len == 0 {
                    let e = self.copy(r, vec![]);
                    return self.simp(e, k);
                }
                let e = self.c.e(CE::Lam(vs, r));
                let s = self.instance(vs, l);
                let e = self.copy(e, s);
                self.simp(e, k)
            }
            _ => {
                if let Some(w) = self.walks.get(&j).copied() {
                    if l.len as usize > w.at && self.written_out(&w, self.c.nth(l, w.at)) {
                        // The body is finished, context included.
                        let mut k = STOP;
                        for a in self.c.vec(l).into_iter().rev() {
                            k = self.k(K::App(a, false, k));
                        }
                        let CE::Lam(vs, _) = self.c.at(w.fun) else { unreachable!() };
                        let s = self.instance(vs, l);
                        return self.next_round(&w, s, k);
                    }
                }
                let args: Vec<E> = self.c.vec(l).into_iter().map(|a| self.arg(a)).collect();
                let l = self.c.mk(&args);
                let t = self.result(t, k);
                self.c.e(CE::Jump(j, l, t))
            }
        }
    }

    /// What the types that only a jump knows stand for, from its arguments.
    fn instance(&mut self, vs: List<V>, l: List<E>) -> Vec<(TvId, Ty)> {
        let mut out = Vec::new();
        if self.escaped.is_empty() {
            return out;
        }
        for (v, a) in self.c.vec(vs).into_iter().zip(self.c.vec(l)) {
            let p = self.c.vars[v.0 as usize].ty;
            if self.c.tys.has_var(p) {
                let t = self.c.type_of(a);
                let t = self.st(t);
                self.matching(p, t, &mut out);
            }
        }
        out
    }
    fn matching(&mut self, p: Ty, t: Ty, out: &mut Vec<(TvId, Ty)>) {
        let lists = match (self.c.tys.node(p), self.c.tys.node(t)) {
            (TyNode::Var(v), _) => {
                if p != t && self.escaped.contains(&v) && !out.iter().any(|x| x.0 == v) {
                    out.push((v, t));
                }
                return;
            }
            (TyNode::Con(c, xs), TyNode::Con(d, ys)) if c == d => (xs, ys),
            (TyNode::Dict(c, xs), TyNode::Dict(d, ys)) if c == d => (xs, ys),
            (TyNode::App(f, x), TyNode::App(g, y)) => {
                self.matching(f, g, out);
                return self.matching(x, y, out);
            }
            _ => return,
        };
        for (x, y) in self.c.tys.vec(lists.0).into_iter().zip(self.c.tys.vec(lists.1)) {
            self.matching(x, y, out);
        }
    }

    /// Makes a context that can be used more than once.
    fn dup(&mut self, k: KId) -> (KId, Vec<Wrap>) {
        match self.ks[k.0 as usize] {
            K::Stop => (k, vec![]),
            K::Ty(l, n) => {
                let (n, w) = self.dup(n);
                (self.k(K::Ty(l, n)), w)
            }
            K::App(_, true, n) if matches!(self.ks[n.0 as usize], K::Stop) => (k, vec![]),
            K::App(a, done, n) => {
                let (n, mut w) = self.dup(n);
                let a = if done { a } else { self.arg(a) };
                if self.trivial(a) {
                    return (self.k(K::App(a, true, n)), w);
                }
                let t = self.c.type_of(a);
                let name = self.c.names.intern("a");
                let x = self.nv(name, t);
                if self.c.strict_ty(t) {
                    self.def[x.0 as usize] = Def::Evaluated;
                    // Evaluated before the function, which the order of
                    // evaluation leaves open.
                    w.push(Wrap::Eval(x, a));
                } else {
                    self.bind_out(x, a, &mut w);
                }
                let xe = match self.sub[x.0 as usize] {
                    Sub::Done(d) => d,
                    _ => self.c.var(x),
                };
                (self.k(K::App(xe, true, n)), w)
            }
            K::Sel(_, _, _, true, _) => (k, vec![]),
            K::Sel(b, t, alts, false, n) => {
                let rt = self.result(t, n);
                let (n, mut w) = self.dup(n);
                self.out(b);
                let bt = self.c.vars[b.0 as usize].ty;
                let bocc = self.occ(b).n > 0;
                let mut out = Vec::new();
                let nb = self.nv(self.c.vars[b.0 as usize].name, bt);
                for a in self.c.alts(alts).to_vec() {
                    let vs = self.c.vec(a.vars);
                    self.alt_def(&a, b, bt, None);
                    if let (false, Some(u)) = (bocc, vs.first()) {
                        // The join point gets the fields only.
                        self.boxes.remove(u);
                    }
                    let body = self.simp(a.body, n);
                    if let Some(u) = vs.first() {
                        // It has another name for `b`, should it be looked at again.
                        self.boxes.remove(u);
                    }
                    if self.size(body, 6) <= 3 && !bocc {
                        out.push(Alt { body, ..a });
                        continue;
                    }
                    // The join point is outside of where these are bound.
                    for v in self.c.vec(a.tvs) {
                        self.c.tys.loose[v.0 as usize] = true;
                        self.escaped.insert(v);
                    }
                    // Where the scrutinee was used, the fields may be now.
                    let mut params: Vec<V> = vs.iter().copied().filter(|v| bocc || self.occ(*v).n > 0).collect();
                    if bocc {
                        params.push(b);
                    }
                    // Copies of the variables for the alternative itself.
                    let mut nvs = Vec::new();
                    for v in &vs {
                        let var = self.c.vars[v.0 as usize];
                        nvs.push(self.nv(var.name, var.ty));
                    }
                    let mut args = Vec::new();
                    for p in &params {
                        let w = match vs.iter().position(|v| v == p) {
                            Some(i) => nvs[i],
                            None => nb,
                        };
                        args.push(self.c.var(w));
                    }
                    if bocc {
                        // Each alternative needs its own name for the scrutinee.
                        let last = params.len() - 1;
                        params[last] = self.nv(self.c.vars[b.0 as usize].name, bt);
                        let clone = self.rename(body, b, params[last]);
                        let j = self.new_join(rt);
                        let ps = self.c.mk(&params);
                        w.push(Wrap::Join(j, ps, clone));
                        let l = self.c.mk(&args);
                        let body = self.c.e(CE::Jump(j, l, rt));
                        let vars = self.c.mk(&nvs);
                        out.push(Alt { vars, body, ..a });
                        continue;
                    }
                    let j = self.new_join(rt);
                    let ps = self.c.mk(&params);
                    w.push(Wrap::Join(j, ps, body));
                    let l = self.c.mk(&args);
                    let body = self.c.e(CE::Jump(j, l, rt));
                    let vars = self.c.mk(&nvs);
                    out.push(Alt { vars, body, ..a });
                }
                self.def[b.0 as usize] = Def::None;
                let alts = self.c.mk_alts(&out);
                // Counts for the new alternatives.
                let dummy = self.c.int(0, bt);
                let e = self.c.e(CE::Case(dummy, nb, rt, alts));
                self.t.local(self.c, e);
                (self.k(K::Sel(nb, rt, alts, true, STOP)), w)
            }
        }
    }
    fn new_join(&mut self, t: Ty) -> V {
        let name = self.c.names.intern("j");
        let j = self.nv(name, t);
        self.sub[j.0 as usize] = Sub::Jumps;
        j
    }
    /// `e` with the free variable `v` replaced, everything else as it was.
    fn rename(&mut self, e: E, v: V, w: V) -> E {
        self.epoch += 1;
        self.sizes();
        self.ren[v.0 as usize] = (self.epoch, w);
        let e = self.copy_in(e, &mut vec![]);
        self.t.local(self.c, e);
        e
    }

    // ----- case -----

    /// Records what an alternative says about the scrutinee.
    fn alt_def(&mut self, a: &Alt, b: V, bt: Ty, scrut: Option<V>) {
        for v in self.c.vec(a.tvs) {
            self.tvs.remove(&v);
        }
        let vs = self.c.vec(a.vars);
        for v in &vs {
            self.out(*v);
        }
        let d = match a.con {
            AltCon::Default => Def::Evaluated,
            AltCon::Lit(l) => Def::Value(self.c.e(CE::Lit(l, bt))),
            AltCon::Con(k) => {
                let con = self.c.con_of(k);
                let strict = con.strict.clone();
                for (v, s) in vs.iter().zip(strict) {
                    if s || self.c.var_rep(*v) != Rep::Lifted && self.c.var_rep(*v) != Rep::Dict {
                        self.def[v.0 as usize] = Def::Evaluated;
                    }
                }
                let t = self.c.expose(bt);
                let mut tys = match self.c.tys.node(t) {
                    TyNode::Con(_, l) | TyNode::Dict(_, l) => self.c.tys.vec(l),
                    _ => vec![],
                };
                if tys.len() == self.c.con_of(k).univ.len() {
                    tys.extend(self.c.vec(a.tvs).into_iter().map(|v| self.c.tys.var(v)));
                    let args: Vec<E> = vs.iter().map(|v| self.c.var(*v)).collect();
                    let (tys, args) = (self.c.mk_tys(&tys), self.c.mk(&args));
                    let e = self.c.e(CE::Con(k, tys, args));
                    // The result of an action is no box: at run time it is its only field.
                    if let (Some(u), true) = (vs.first(), k != self.c.ret_con) {
                        self.boxes.insert(*u, (b, e));
                    }
                    Def::Value(e)
                } else {
                    Def::Evaluated
                }
            }
        };
        self.def[b.0 as usize] = d;
        if let Some(s) = scrut {
            self.def[s.0 as usize] = d;
        }
    }

    /// Case of a constructor whose arguments have not been simplified.
    #[allow(clippy::too_many_arguments)]
    fn known_con(&mut self, c: ConId, tys: List<Ty>, args: Vec<E>, b: V, alts: List<Alt>, dup: bool, k: KId) -> E {
        let (b, alts) = self.own_alts(b, alts, dup);
        let alts = self.c.alts(alts).to_vec();
        let a = alts.iter().find(|a| a.con == AltCon::Con(c) || a.con == AltCon::Default).copied();
        let Some(a) = a else {
            return self.never(alts[0], k);
        };
        // The fields as variables, then the constructor itself if it is used.
        let mut wraps = Vec::new();
        let mut fields = self.c.vec(a.vars);
        if let Some(u) = fields.first() {
            // The case may have been looked at before, when it had a box to offer.
            self.boxes.remove(u);
        }
        if a.con == AltCon::Default {
            if self.occ(b).n == 0 {
                return self.simp(a.body, k);
            }
            let ts = self.c.vec(tys);
            let s = self.c.con_subst(c, &ts);
            fields.clear();
            for t in self.c.con_of(c).fields.clone() {
                let t = self.c.tys.subst(t, &s);
                let name = self.c.names.intern("x");
                fields.push(self.nv(name, t));
            }
        } else {
            let n = self.c.con_of(c).univ.len();
            let ex: Vec<Ty> = self.c.list(tys).skip(n).collect();
            for (v, t) in self.c.vec(a.tvs).into_iter().zip(ex) {
                self.tvs.insert(v, t);
            }
            if self.occ(b).n > 0 {
                for v in &fields {
                    // Used by the rebuilt constructor as well.
                    self.t.occ[v.0 as usize] = occur::Occ { n: 2, in_lam: true, tail: u32::MAX };
                }
            }
        }
        let mut body = a.body;
        if self.occ(b).n > 0 {
            let vs: Vec<E> = fields.iter().map(|v| self.c.var(*v)).collect();
            let l = self.c.mk(&vs);
            let con = self.c.e(CE::Con(c, tys, l));
            body = self.c.e(CE::Let(b, con, body));
        }
        // Lazy fields first; evaluated ones nest around the body.
        let mut strict = Vec::new();
        for (v, x) in fields.iter().zip(args) {
            let r = self.c.rep(self.c.vars[v.0 as usize].ty);
            let once = self.occ(*v).n <= 1 && !self.occ(*v).in_lam;
            if r == Rep::Lifted || r == Rep::Dict && once || self.is_atom(x) {
                self.bind_lazy(*v, x, &mut wraps);
            } else {
                strict.push((*v, x));
            }
        }
        if strict.is_empty() {
            let e = self.simp(body, k);
            return self.wrap(wraps, e);
        }
        let t = self.c.type_of(body);
        let t = self.st(t);
        for (v, x) in strict.into_iter().rev() {
            body = self.c.eval(x, v, t, body);
        }
        let e = self.simp(body, k);
        self.wrap(wraps, e)
    }
    /// Types rule this out; only unreachable GADT code gets here. What its
    /// variables stand for does not matter.
    fn never(&mut self, a: Alt, k: KId) -> E {
        for v in self.c.vec(a.vars) {
            let t = self.c.vars[v.0 as usize].ty;
            let t = self.st(t);
            let e = match self.c.rep(t) {
                Rep::Lifted => {
                    let name = self.c.names.intern("never");
                    let x = self.nv(name, t);
                    let e = self.c.var(x);
                    let (vs, es) = (self.c.mk(&[x]), self.c.mk(&[e]));
                    self.c.e(CE::Rec(vs, es, e))
                }
                Rep::Double => self.c.e(CE::Lit(Lit::Double(0), t)),
                _ => self.c.e(CE::Lit(Lit::Int(0), t)),
            };
            self.sub[v.0 as usize] = Sub::Done(e);
        }
        self.simp(a.body, k)
    }
    /// Alternatives to consume: a shared context keeps its own.
    fn own_alts(&mut self, b: V, alts: List<Alt>, dup: bool) -> (V, List<Alt>) {
        if !dup {
            return (b, alts);
        }
        self.epoch += 1;
        self.sizes();
        let b = self.bind_copy(b, &[]);
        (b, self.copy_alts(alts, &mut vec![]))
    }
    fn known_lit(&mut self, l: Lit, e: E, b: V, alts: List<Alt>, dup: bool, k: KId) -> E {
        let (b, alts) = self.own_alts(b, alts, dup);
        let alts = self.c.alts(alts).to_vec();
        // Evidence in unreachable code is a number.
        let Some(a) = alts.iter().find(|a| a.con == AltCon::Lit(l) || a.con == AltCon::Default) else {
            return self.never(alts[0], k);
        };
        self.sub[b.0 as usize] = Sub::Done(e);
        self.simp(a.body, k)
    }

    /// Puts a finished expression into its context.
    fn rebuild(&mut self, e: E, k: KId) -> E {
        match self.ks[k.0 as usize] {
            K::Stop => e,
            K::App(..) => {
                let mut args = Vec::new();
                let mut k = k;
                while let K::App(a, done, n) = self.ks[k.0 as usize] {
                    args.push(if done { a } else { self.arg(a) });
                    k = n;
                }
                let e = self.c.app(e, &args);
                if self.diverges(e) {
                    return self.stop_here(e, k);
                }
                self.rebuild(e, k)
            }
            K::Ty(l, n) => {
                let t = self.c.type_of(e);
                if matches!(self.c.tys.node(t), TyNode::Var(v) if self.c.tys.is_loose(v)) && self.diverges(e) {
                    // Something that never returns is of any type as it is. Something else
                    // may get to know its type later, from a list that is written out.
                    return self.rebuild(e, n);
                }
                let e = self.c.e(CE::TyApp(e, l));
                self.rebuild(e, n)
            }
            K::Sel(b, t, alts, dup, n) => self.build_case(e, b, t, alts, dup, n),
        }
    }
    /// `e` never returns, so its context does not matter.
    fn stop_here(&mut self, e: E, k: KId) -> E {
        // A result of any type fits everywhere, and needs no more arguments.
        if let CE::App(f, l) = self.c.at(e) {
            let mut t = self.c.type_of(f);
            for n in 0..=l.len as usize {
                if matches!(self.c.tys.node(t), TyNode::Var(v) if self.c.tys.is_loose(v)) {
                    let l = self.c.vec(l);
                    return if n == 0 { f } else { self.c.app(f, &l[..n]) };
                }
                let Some(x) = self.c.as_fun(t) else { break };
                t = x.1;
            }
        }
        if k == STOP {
            return e;
        }
        let t = self.c.type_of(e);
        let r = self.result(t, k);
        if r == t {
            return e;
        }
        // `error @t s` becomes `error @r s`.
        match self.c.at(e) {
            CE::App(f, l) => {
                if let CE::TyApp(g, ts) = self.c.at(f) {
                    let ft = self.c.type_of(g);
                    if let TyNode::Forall(vs, _, b) = self.c.tys.node(ft) {
                        // Arguments beyond the type of `g` are part of the
                        // context: `undefined @(s -> t) x`.
                        let (mut b, mut n) = (b, 0);
                        while let Some(x) = self.c.as_fun(b).filter(|_| n < l.len) {
                            (b, n) = (x.1, n + 1);
                        }
                        let pos =
                            self.c.tys.list(vs).position(|v| matches!(self.c.tys.node(b), TyNode::Var(w) if v == w));
                        if let Some(i) = pos {
                            let mut ts = self.c.vec(ts);
                            ts[i] = r;
                            let ts = self.c.mk_tys(&ts);
                            let f = self.c.e(CE::TyApp(g, ts));
                            if n == 0 {
                                return f;
                            }
                            let l = self.c.vec(l);
                            return self.c.app(f, &l[..n as usize]);
                        }
                    }
                }
            }
            CE::Prim(p, ts, l) if self.c.prims[p.0 as usize].op == Op::Raise => {
                let mut ts = self.c.vec(ts);
                *ts.last_mut().unwrap() = r;
                let ts = self.c.mk_tys(&ts);
                return self.c.e(CE::Prim(p, ts, l));
            }
            _ => {}
        }
        self.rebuild(e, k)
    }

    fn build_case(&mut self, s: E, b: V, t: Ty, alts: List<Alt>, dup: bool, k: KId) -> E {
        if let CE::Lit(l, _) = self.c.at(s) {
            return self.known_lit(l, s, b, alts, dup, k);
        }
        let (b, alts) = self.own_alts(b, alts, dup);
        let mut alts = self.c.alts(alts).to_vec();
        let scrut = match self.c.at(s) {
            CE::Var(v) => Some(v),
            _ => None,
        };
        let known = scrut.is_some_and(|v| self.evaluated(v));
        if alts[0].con == AltCon::Default {
            if matches!(self.c.at(s), CE::Lam(..)) || scrut.is_none() && self.known_function(s) {
                let mut wraps = Vec::new();
                self.bind_out(b, s, &mut wraps);
                let e = self.simp(alts[0].body, k);
                return self.wrap(wraps, e);
            }
            if known {
                self.sub[b.0 as usize] = Sub::Done(s);
                return self.simp(alts[0].body, k);
            }
            if self.occ(b).n == 0 && self.speculative(s) {
                return self.simp(alts[0].body, k);
            }
        }
        // case v of b { K -> x; _ -> case v of w { L -> y; .. } } is one case.
        while let Some(d) = alts.last().filter(|a| a.con == AltCon::Default) {
            let CE::Case(s2, w, _, inner) = self.c.at(d.body) else { break };
            let CE::Var(x) = self.c.at(s2) else { break };
            let x = match self.sub[x.0 as usize] {
                Sub::Done(e) => match self.c.at(e) {
                    CE::Var(y) => y,
                    _ => break,
                },
                Sub::None => x,
                _ => break,
            };
            let inner = self.c.alts(inner).to_vec();
            if x != b && Some(x) != scrut || inner[0].con == AltCon::Default {
                break;
            }
            let be = self.c.var(b);
            self.sub[w.0 as usize] = Sub::Done(be);
            self.t.occ[b.0 as usize].n += self.occ(w).n;
            alts.pop();
            let seen: Vec<AltCon> = alts.iter().map(|a| a.con).collect();
            alts.extend(inner.into_iter().filter(|a| !seen.contains(&a.con)));
        }
        if let AltCon::Con(c) = alts[0].con {
            // Nothing is left for the default.
            if alts.len() as u32 > self.c.con_of(c).family {
                alts.pop();
            }
        }
        let rt = self.result(t, k);
        let (k, wraps) = if alts.len() > 1 { self.dup(k) } else { (k, vec![]) };
        self.out(b);
        let bt = self.c.vars[b.0 as usize].ty;
        let saved = scrut.map(|v| self.def[v.0 as usize]);
        let mark = self.ks.len();
        let mut out = Vec::new();
        for a in alts {
            self.alt_def(&a, b, bt, scrut);
            let body = self.simp(a.body, k);
            out.push(Alt { body, ..a });
        }
        self.ks.truncate(mark.max(1));
        if let (Some(v), Some(d)) = (scrut, saved) {
            self.def[v.0 as usize] = d;
        }
        // case e of b { _ -> b }
        if out.len() == 1 && out[0].con == AltCon::Default && matches!(self.c.at(out[0].body), CE::Var(v) if v == b) {
            return self.wrap(wraps, s);
        }
        let e = self.c.case(s, b, rt, &out);
        self.wrap(wraps, e)
    }
    /// A function that has a name, perhaps with type arguments.
    fn known_function(&self, e: E) -> bool {
        let mut e = e;
        while let CE::TyLam(_, b) = self.c.at(e) {
            e = b;
        }
        match self.c.at(self.head(e)) {
            CE::Var(v) => self.arity(v) > 0,
            CE::Lam(..) => true,
            _ => false,
        }
    }
    fn evaluated(&self, v: V) -> bool {
        match self.def[v.0 as usize] {
            Def::None => !matches!(self.c.var_rep(v), Rep::Lifted | Rep::Dict),
            _ => true,
        }
    }

    // ----- calls and inlining -----

    /// A variable of the output, in function position.
    fn call(&mut self, v: V, k: KId) -> E {
        match (self.def[v.0 as usize], self.ks[k.0 as usize]) {
            (Def::Value(x), K::Sel(b, _, alts, dup, n)) => match self.c.at(x) {
                CE::Lit(l, _) => return self.known_lit(l, x, b, alts, dup, n),
                CE::Con(c, tys, l) => {
                    let args = self.c.vec(l);
                    if self.occ(b).n > 0 && !dup {
                        // Use the variable itself instead of building anew.
                        let ve = self.c.var(v);
                        self.sub[b.0 as usize] = Sub::Done(ve);
                        self.t.occ[b.0 as usize].n = 0;
                    }
                    return self.known_con(c, tys, args, b, alts, dup, n);
                }
                _ => {}
            },
            (Def::Value(x), _) if matches!(self.c.at(x), CE::Lit(..)) => return self.rebuild(x, k),
            (Def::Fun(r), _) => {
                let (_, vs, b) = self.peel(r);
                // `/\ a -> f @Int @a` is another name of `f`.
                let alias = vs.len == 0 && self.trivial(b) && matches!(self.ks[k.0 as usize], K::Ty(..));
                let n = self.args_in(k).0;
                // `/\ a -> f @a x` for an `f` that takes more, as in `define`.
                let partial = vs.len == 0 && n > 0 && self.partial(b);
                if (vs.len > 0 && n >= vs.len || alias || partial) && self.depth < 12 {
                    let r = self.copy(r, vec![]);
                    self.depth += 1;
                    let e = self.simp(r, k);
                    self.depth -= 1;
                    return e;
                }
            }
            _ => {}
        }
        if let Some(w) = self.walks.get(&v).copied() {
            if self.arg_at(k, w.at).is_some_and(|a| self.written_out(&w, a)) {
                return self.next_round(&w, vec![], k);
            }
        }
        if let Some(u) = self.unf[v.0 as usize] {
            // A method that only gets its dictionaries here, as in the dictionary of an
            // instance: a copy under a name of its own keeps the INLINE pragma. As long as
            // the dictionaries are not known it stays a call.
            if self.c.vars[v.0 as usize].inline > 1 && self.only_dicts(&u, k) {
                if let Some((w, k)) = self.specialise(v, &u, k) {
                    return self.call(w, k);
                }
                let e = self.c.var(v);
                return self.rebuild(e, k);
            }
            if self.wants_inline(v, &u, k) {
                self.depth += 1;
                self.large += (u.size > SMALL && self.c.vars[v.0 as usize].inline > 0) as u32;
                let r = self.copy(u.rhs, vec![]);
                let e = self.simp(r, k);
                self.depth -= 1;
                return e;
            }
            if let Some((w, k)) = self.specialise(v, &u, k) {
                return self.call(w, k);
            }
        }
        let e = self.c.var(v);
        self.rebuild(e, k)
    }
    /// The value argument at a position, if there are as many.
    fn arg_at(&self, mut k: KId, mut i: usize) -> Option<E> {
        loop {
            match self.ks[k.0 as usize] {
                K::App(a, _, _) if i == 0 => return Some(a),
                K::App(_, _, r) => {
                    i -= 1;
                    k = r;
                }
                K::Ty(_, r) => k = r,
                _ => return None,
            }
        }
    }
    /// One round of a loop in place of a call. What the round calls is looked at in
    /// the same way, with a shorter list.
    fn next_round(&mut self, w: &Walk, tys: Vec<(TvId, Ty)>, k: KId) -> E {
        self.written += w.size;
        let f = self.copy(w.fun, tys);
        let e = self.simp(f, k);
        self.written -= w.size;
        e
    }
    /// Is this a list with all its cells there, short enough for the loop?
    fn written_out(&self, w: &Walk, mut e: E) -> bool {
        // Also for an empty list: loops may go on with each other at their ends.
        if self.written > WRITTEN {
            return false;
        }
        let mut n = 0;
        loop {
            match self.c.at(e) {
                CE::Con(c, _, l) if c == w.con => {
                    n += 1;
                    if n > ITEMS || self.written + n * w.size > WRITTEN {
                        return false;
                    }
                    e = self.c.nth(l, w.field);
                }
                CE::Con(..) => return true,
                CE::Var(v) => {
                    e = match (self.sub[v.0 as usize], self.def[v.0 as usize]) {
                        (Sub::Done(x), _) if x != e => x,
                        (Sub::Susp(x), _) => x,
                        (_, Def::Value(x)) => x,
                        _ => return false,
                    }
                }
                _ => return false,
            }
        }
    }
    /// Remembers `f` if it is a loop that goes through a list.
    fn walk(&mut self, f: V, fun: E) {
        let size = self.size(fun, WRITTEN + 1);
        if size > WRITTEN {
            return;
        }
        let (_, ps, b) = self.peel(fun);
        let CE::Case(s, _, _, alts) = self.c.at(b) else { return };
        let CE::Var(x) = self.c.at(s) else { return };
        let Some(at) = self.c.list(ps).position(|p| p == x) else { return };
        let mut found = None;
        for a in self.c.alts(alts).to_vec() {
            let fields = self.c.vec(a.vars);
            let mut ok = true;
            self.steps(
                a.body,
                f,
                ps.len,
                at,
                &mut |e| match self.c.at(e?) {
                    CE::Var(y) => fields.iter().position(|v| *v == y),
                    _ => None,
                },
                &mut |i| {
                    let AltCon::Con(c) = a.con else { return ok = false };
                    match (i, found) {
                        (Some(i), None) => found = Some((c, i)),
                        (Some(i), Some(g)) if g == (c, i) => {}
                        _ => ok = false,
                    }
                },
            );
            if !ok {
                return;
            }
        }
        let Some((con, field)) = found else { return };
        self.t.local(self.c, fun);
        self.walks.insert(f, Walk { fun, size: size.max(1), at, con, field });
    }
    /// Tells `out` about each use of `f`: what `get` makes of the argument at `at`, or
    /// of nothing if it is no full call.
    fn steps(
        &self,
        e: E,
        f: V,
        full: u32,
        at: usize,
        get: &mut dyn FnMut(Option<E>) -> Option<usize>,
        out: &mut dyn FnMut(Option<usize>),
    ) {
        match self.c.at(e) {
            CE::Var(v) if v == f => out(None),
            CE::App(g, l) if matches!(self.c.at(self.head(g)), CE::Var(v) if v == f) => {
                out(if l.len >= full { get(Some(self.c.nth(l, at))) } else { None });
                self.c.list(l).for_each(|a| self.steps(a, f, full, at, get, out));
            }
            CE::Jump(j, l, _) if j == f => {
                out(get(Some(self.c.nth(l, at))));
                self.c.list(l).for_each(|a| self.steps(a, f, full, at, get, out));
            }
            _ => self.c.children(e, &mut |x| self.steps(x, f, full, at, get, out)),
        }
    }
    /// Number of value arguments waiting, and the context after them.
    fn args_in(&self, mut k: KId) -> (u32, KId) {
        let mut n = 0;
        loop {
            match self.ks[k.0 as usize] {
                K::App(_, _, r) => {
                    n += 1;
                    k = r;
                }
                K::Ty(_, r) => k = r,
                _ => return (n, k),
            }
        }
    }
    fn wants_inline(&mut self, v: V, u: &Unf, k: KId) -> bool {
        if u.breaker || self.depth > 20 || u.bottom > 0 {
            return false;
        }
        let (n, after) = self.args_in(k);
        if u.arity == 0 {
            // Constants keep their identity; aliases do not.
            return self.trivial(u.rhs) && !matches!(self.c.at(u.rhs), CE::Con(..))
                || matches!(self.c.at(u.rhs), CE::TyLam(..)) && self.trivial(self.peel(u.rhs).2)
                || n > 0 && self.partial(self.peel(u.rhs).2);
        }
        let inline = self.c.vars[v.0 as usize].inline;
        if n < u.arity {
            // A partial application becomes a function that does the work itself.
            if n == 0 || u.dict_fun {
                return false;
            }
            if inline > 0 && u.size <= INLINE {
                let (_, ps, _) = self.peel(u.rhs);
                let dicts = self.c.list(ps).take_while(|p| self.c.var_rep(*p) == Rep::Dict).count() as u32;
                if n >= dicts + inline as u32 - 1 {
                    return true;
                }
            }
            return u.size <= SMALL && self.gain(u, k) > 0;
        }
        let sel =
            matches!(self.ks[after.0 as usize], K::Sel(_, _, alts, ..) if self.c.alts(alts)[0].con != AltCon::Default);
        if u.dict_fun {
            return sel;
        }
        if u.size <= SMALL || inline > 0 && u.size <= INLINE {
            return true;
        }
        if self.occ(v).n == 1 && !self.last && u.size < 200 && self.depth < 6 {
            return true;
        }
        if self.depth > 6 {
            return false;
        }
        let looked_at = matches!(self.ks[after.0 as usize], K::Sel(..));
        let gain = if u.builds && looked_at { BUILDS } else if sel { 6 } else { 0 } + self.gain(u, k);
        u.size <= SMALL + gain
    }
    fn only_dicts(&self, u: &Unf, k: KId) -> bool {
        if u.rhs.0 == NONE {
            // The function of another part.
            return false;
        }
        let (_, ps, _) = self.peel(u.rhs);
        let n = self.args_in(k).0;
        n > 0 && n <= ps.len && self.c.list(ps).take(n as usize).all(|p| self.c.var_rep(p) == Rep::Dict)
    }
    /// `f = g x` for a `g` that takes more: `f y` is `g x y`. For a dictionary `x`, `f` becomes
    /// a copy of `g`, which is better than `g` in pieces at each call.
    fn partial(&self, e: E) -> bool {
        let plain = |a| self.trivial(a) && !matches!(self.c.at(self.head(a)), CE::Var(v) if self.c.var_rep(v) == Rep::Dict);
        matches!(self.c.at(e), CE::App(_, l) if self.c.list(l).all(plain))
            && self.spine(e).is_some_and(|(g, m)| self.arity(g) > m)
    }
    /// How much is known about arguments that matter.
    fn gain(&self, u: &Unf, k: KId) -> u32 {
        let mut gain = 0;
        let mut i = 0;
        let mut k = k;
        while i < u.arity {
            match self.ks[k.0 as usize] {
                K::App(a, _, r) => {
                    if u.keen >> i.min(63) & 1 == 1 && self.informative(a) {
                        gain += 16;
                    }
                    i += 1;
                    k = r;
                }
                K::Ty(_, r) => k = r,
                _ => break,
            }
        }
        gain
    }
    /// Knowing this argument could simplify a function's body.
    fn informative(&self, a: E) -> bool {
        match self.c.at(a) {
            CE::Lit(..) | CE::Con(..) | CE::Lam(..) => true,
            CE::TyApp(f, _) => self.informative(f),
            CE::Var(v) => match self.sub[v.0 as usize] {
                Sub::Done(x) => self.informative(x),
                Sub::Susp(x) => matches!(self.c.at(x), CE::Con(..) | CE::Lam(..)),
                _ => {
                    matches!(self.def[v.0 as usize], Def::Value(_) | Def::Fun(_))
                        || self.unf[v.0 as usize].is_some_and(|u| u.arity > 0)
                }
            },
            _ => false,
        }
    }

    /// `f @t dict` with closed types and known dictionaries becomes a copy of
    /// `f` made for them.
    fn specialise(&mut self, v: V, u: &Unf, k: KId) -> Option<(V, KId)> {
        if self.last || u.rhs.0 == NONE {
            return None;
        }
        let (tvs, ps, _) = self.peel(u.rhs);
        let ps = self.c.vec(ps);
        let nd = ps.iter().take_while(|p| self.c.var_rep(**p) == Rep::Dict).count();
        if nd == 0 && !(u.dict_fun && ps.is_empty()) {
            return None;
        }
        let mut key = vec![v.0];
        let mut tys = Vec::new();
        let mut k = k;
        for _ in 0..tvs {
            let K::Ty(l, n) = self.ks[k.0 as usize] else { return None };
            let mut layer = Vec::new();
            for t in self.c.vec(l) {
                let t = self.close(t);
                if self.ty_depth(t) > 6 {
                    return None;
                }
                key.push(t.0);
                layer.push(t);
            }
            tys.push(layer);
            k = n;
        }
        // Types that no dictionary depends on make no difference to the code. A function that
        // calls itself at ever other types would have a copy for each.
        let mut fixed = Vec::new();
        for p in &ps[..nd] {
            let t = self.c.vars[p.0 as usize].ty;
            self.c.tys.free_vars(t, &mut fixed);
        }
        let (mut x, mut at) = (u.rhs, 1);
        for l in &mut tys {
            let CE::TyLam(vs, b) = self.c.at(x) else { unreachable!() };
            for (v, t) in self.c.vec(vs).into_iter().zip(l) {
                if !fixed.contains(&v) && self.c.rep(*t) == Rep::Lifted {
                    *t = self.c.tys.any();
                    key[at] = t.0;
                }
                at += 1;
            }
            x = b;
        }
        // Dictionaries evaluate to themselves whenever they are asked for.
        let mut dicts = Vec::new();
        for _ in 0..nd {
            let K::App(a, done, n) = self.ks[k.0 as usize] else { return None };
            dicts.push((a, done));
            k = n;
        }
        let mut args = Vec::new();
        for (a, done) in &dicts {
            let plain = *done && matches!(self.c.at(*a), CE::Var(_));
            let a = if plain { *a } else { self.closed_dict(*a)? };
            let CE::Var(d) = self.c.at(a) else { return None };
            if !self.c.vars[d.0 as usize].global {
                return None;
            }
            key.push(d.0);
            args.push(a);
        }
        if let Some(w) = self.specs.get(&key[..]) {
            return Some((w.0, k));
        }
        let mut e = self.c.var(v);
        for l in &tys {
            e = self.c.ty_app(e, l);
        }
        let e = if nd > 0 { self.c.app(e, &args) } else { e };
        let t = self.c.type_of(e);
        let w = self.nv(self.c.vars[v.0 as usize].name, t);
        self.c.vars[w.0 as usize].global = true;
        self.c.vars[w.0 as usize].own = self.c.vars[v.0 as usize].own;
        self.c.vars[w.0 as usize].inline = self.c.vars[v.0 as usize].inline;
        self.specs.insert(key.into_boxed_slice(), (w, nd));
        // The body: parameters replaced, not yet simplified.
        let mut body = self.copy(u.rhs, vec![]);
        for l in &tys {
            let CE::TyLam(vs, b) = self.c.at(body) else { unreachable!() };
            for (v, t) in self.c.vec(vs).into_iter().zip(l) {
                self.tvs.insert(v, *t);
            }
            body = b;
        }
        if let CE::Lam(vs, b) = self.c.at(body) {
            let vs = self.c.vec(vs);
            for (v, a) in vs.iter().zip(&args) {
                self.sub[v.0 as usize] = Sub::Done(*a);
            }
            body = if vs.len() == nd {
                b
            } else {
                let l = self.c.mk(&vs[nd..]);
                self.c.e(CE::Lam(l, b))
            };
        }
        self.pending.push((w, body));
        Some((w, k))
    }
    /// The type with its variables replaced by one that stands for any type.
    /// Code never depends on them, so copies can be shared.
    fn close(&mut self, t: Ty) -> Ty {
        if !self.c.tys.has_var(t) {
            return t;
        }
        let mut free = Vec::new();
        self.c.tys.free_vars(t, &mut free);
        let any = self.c.tys.any();
        let s: Vec<(TvId, Ty)> = free.iter().map(|v| (*v, any)).collect();
        self.c.tys.subst(t, &s)
    }
    /// A dictionary argument that needs nothing from its surroundings, as a
    /// global variable. Builders applied to such dictionaries are specialised.
    fn closed_dict(&mut self, a: E) -> Option<E> {
        match self.c.at(a) {
            CE::Var(v) => match self.sub[v.0 as usize] {
                Sub::Done(x) => {
                    if matches!(self.c.at(x), CE::Var(w) if self.c.vars[w.0 as usize].global) {
                        Some(x)
                    } else {
                        None
                    }
                }
                Sub::None if self.c.vars[v.0 as usize].global => Some(a),
                _ => None,
            },
            CE::App(..) | CE::TyApp(..) => {
                let (f, l) = if let CE::App(f, l) = self.c.at(a) { (f, l) } else { (a, List::new(0, 0)) };
                let (g, tys) = match self.c.at(f) {
                    CE::TyApp(g, t) => (g, t),
                    _ => (f, List::new(0, 0)),
                };
                let CE::Var(v) = self.c.at(g) else { return None };
                if !self.c.vars[v.0 as usize].global {
                    return None;
                }
                let u = self.unf[v.0 as usize]?;
                if u.arity != l.len {
                    return None;
                }
                let tys = self.st_list(tys);
                let mut k = STOP;
                for x in self.c.vec(l).into_iter().rev() {
                    let x = self.closed_dict(x)?;
                    k = self.k(K::App(x, true, k));
                }
                if tys.len > 0 {
                    k = self.k(K::Ty(tys, k));
                }
                let (w, _) = self.specialise(v, &u, k)?;
                Some(self.c.var(w))
            }
            CE::Case(s, _, _, alts) => {
                // A superclass of a known dictionary.
                let s = self.closed_dict(s)?;
                let CE::Var(d) = self.c.at(s) else { return None };
                let Def::Value(x) = self.def[d.0 as usize] else { return None };
                let CE::Con(k, _, fields) = self.c.at(x) else { return None };
                let a = self.c.alts(alts)[0];
                // In code that cannot run a constraint may have become another one.
                if a.con != AltCon::Con(k) {
                    return None;
                }
                let CE::Var(w) = self.c.at(a.body) else { return None };
                let i = self.c.list(a.vars).position(|x| x == w)?;
                let f = self.c.nth(fields, i);
                matches!(self.c.at(f), CE::Var(_)).then_some(f)
            }
            _ => None,
        }
    }
    fn ty_depth(&self, t: Ty) -> u32 {
        match self.c.tys.node(t) {
            TyNode::Con(_, l) | TyNode::Dict(_, l) | TyNode::Fam(_, l) => {
                1 + self.c.tys.list(l).map(|t| self.ty_depth(t)).max().unwrap_or(0)
            }
            TyNode::App(a, b) => 1 + self.ty_depth(a).max(self.ty_depth(b)),
            _ => 1,
        }
    }

    // ----- primitives -----

    fn prim(&mut self, p: PrimId, tys: List<Ty>, args: Vec<E>, k: KId) -> E {
        let op = self.c.prims[p.0 as usize].op;
        if op == Op::DataToTag {
            if let CE::Var(v) = self.c.at(args[0]) {
                if let Def::Value(x) = self.def[v.0 as usize] {
                    if let CE::Con(c, ..) = self.c.at(x) {
                        let t = self.c.con_of(c).tag as i64;
                        let ty = self.c.tys.con(self.h().known.int_h, &[]);
                        let e = self.c.int(t, ty);
                        return self.rebuild(e, k);
                    }
                }
            }
        }
        if let Some(l) = self.fold(op, &args) {
            let l0 = self.c.mk(&args);
            let e = self.c.e(CE::Prim(p, tys, l0));
            let t = self.c.type_of(e);
            let e = self.c.e(CE::Lit(l, t));
            return self.rebuild(e, k);
        }
        let l = self.c.mk(&args);
        let e = self.c.e(CE::Prim(p, tys, l));
        if op == Op::Raise {
            return self.stop_here(e, k);
        }
        self.rebuild(e, k)
    }
    fn fold(&self, op: Op, args: &[E]) -> Option<Lit> {
        let lit = |i: usize| match self.c.at(*args.get(i)?) {
            CE::Lit(l, _) => Some(l),
            _ => None,
        };
        let int = |i| match lit(i) {
            Some(Lit::Int(n)) => Some(n),
            _ => None,
        };
        let dbl = |i| match lit(i) {
            Some(Lit::Double(b)) => Some(f64::from_bits(b)),
            _ => None,
        };
        let b = |x: bool| Some(Lit::Int(x as i64));
        let d = |x: f64| Some(Lit::Double(x.to_bits()));
        match op {
            Op::IntAdd => Some(Lit::Int(int(0)?.wrapping_add(int(1)?))),
            Op::IntSub => Some(Lit::Int(int(0)?.wrapping_sub(int(1)?))),
            Op::IntMul => Some(Lit::Int(int(0)?.wrapping_mul(int(1)?))),
            Op::IntQuot if int(1)? != 0 => Some(Lit::Int(int(0)?.wrapping_div(int(1)?))),
            Op::IntRem if int(1)? != 0 => Some(Lit::Int(int(0)?.wrapping_rem(int(1)?))),
            Op::IntNeg => Some(Lit::Int(int(0)?.wrapping_neg())),
            Op::IntAnd => Some(Lit::Int(int(0)? & int(1)?)),
            Op::IntOr => Some(Lit::Int(int(0)? | int(1)?)),
            Op::IntXor => Some(Lit::Int(int(0)? ^ int(1)?)),
            Op::IntAddOv => b(int(0)?.checked_add(int(1)?).is_none()),
            Op::IntSubOv => b(int(0)?.checked_sub(int(1)?).is_none()),
            Op::IntMulOv => b(int(0)?.checked_mul(int(1)?).is_none()),
            Op::IntEq => b(int(0)? == int(1)?),
            Op::IntNe => b(int(0)? != int(1)?),
            Op::IntLt => b(int(0)? < int(1)?),
            Op::IntLe => b(int(0)? <= int(1)?),
            Op::IntGt => b(int(0)? > int(1)?),
            Op::IntGe => b(int(0)? >= int(1)?),
            Op::WordLt => b((int(0)? as u64) < int(1)? as u64),
            Op::WordLe => b(int(0)? as u64 <= int(1)? as u64),
            Op::Cast => Some(Lit::Int(int(0)?)),
            Op::NarrowS8 => Some(Lit::Int(int(0)? as i8 as i64)),
            Op::NarrowS16 => Some(Lit::Int(int(0)? as i16 as i64)),
            Op::NarrowS32 => Some(Lit::Int(int(0)? as i32 as i64)),
            Op::NarrowU8 => Some(Lit::Int(int(0)? as u8 as i64)),
            Op::NarrowU16 => Some(Lit::Int(int(0)? as u16 as i64)),
            Op::NarrowU32 => Some(Lit::Int(int(0)? as u32 as i64)),
            Op::IntToDouble => d(int(0)? as f64),
            Op::DoubleToFloat => d(dbl(0)? as f32 as f64),
            Op::FloatToDouble => d(dbl(0)?),
            Op::DoubleNeg => d(-dbl(0)?),
            Op::DoubleAdd => d(dbl(0)? + dbl(1)?),
            Op::DoubleSub => d(dbl(0)? - dbl(1)?),
            Op::DoubleMul => d(dbl(0)? * dbl(1)?),
            Op::DoubleDiv => d(dbl(0)? / dbl(1)?),
            _ => None,
        }
    }
}

pub(crate) struct Same<'a, 'b> {
    pub c: &'a Core<'b>,
    /// What stands for a variable of the first one in the second.
    pub names: &'a mut FxMap<V, V>,
}
impl Same<'_, '_> {
    fn var(&self, v: V, w: V) -> bool {
        *self.names.get(&v).unwrap_or(&v) == w
    }
    fn bind(&mut self, v: V, w: V) -> bool {
        if v != w {
            self.names.insert(v, w);
        }
        self.c.vars[v.0 as usize].ty == self.c.vars[w.0 as usize].ty
    }
    fn binds(&mut self, l: List<V>, m: List<V>) -> bool {
        l.len == m.len && (0..l.len as usize).all(|i| self.bind(self.c.nth(l, i), self.c.nth(m, i)))
    }
    fn list(&mut self, l: List<E>, m: List<E>) -> bool {
        l.len == m.len && (0..l.len as usize).all(|i| self.go(self.c.nth(l, i), self.c.nth(m, i)))
    }
    fn tys<T: From<u32> + PartialEq>(&self, l: List<T>, m: List<T>) -> bool {
        self.c.list(l).eq(self.c.list(m))
    }
    pub fn go(&mut self, a: E, b: E) -> bool {
        match (self.c.at(a), self.c.at(b)) {
            (CE::Var(v), CE::Var(w)) => self.var(v, w),
            (CE::Lit(l, t), CE::Lit(m, u)) => l == m && t == u,
            (CE::App(f, l), CE::App(g, m)) => self.go(f, g) && self.list(l, m),
            (CE::TyApp(f, l), CE::TyApp(g, m)) => self.tys(l, m) && self.go(f, g),
            (CE::Lam(l, f), CE::Lam(m, g)) => self.binds(l, m) && self.go(f, g),
            (CE::TyLam(l, f), CE::TyLam(m, g)) => self.tys(l, m) && self.go(f, g),
            (CE::Con(k, t, l), CE::Con(j, u, m)) => k == j && self.tys(t, u) && self.list(l, m),
            (CE::Prim(k, t, l), CE::Prim(j, u, m)) => k == j && self.tys(t, u) && self.list(l, m),
            (CE::Let(v, r, f), CE::Let(w, s, g)) => self.bind(v, w) && self.go(r, s) && self.go(f, g),
            (CE::Rec(v, r, f), CE::Rec(w, s, g)) => self.binds(v, w) && self.list(r, s) && self.go(f, g),
            (CE::Case(s, v, t, l), CE::Case(r, w, u, m)) => {
                self.bind(v, w) && t == u && l.len == m.len && self.go(s, r) && {
                    let (l, m) = (self.c.alts(l), self.c.alts(m));
                    l.iter().zip(m).all(|(a, b)| a.con == b.con && self.tys(a.tvs, b.tvs) && self.binds(a.vars, b.vars) && self.go(a.body, b.body))
                }
            }
            (CE::Join(j, v, r, f, x), CE::Join(k, w, s, g, y)) => x == y && self.bind(j, k) && self.binds(v, w) && self.go(r, s) && self.go(f, g),
            (CE::Jump(j, l, t), CE::Jump(k, m, u)) => self.var(j, k) && t == u && self.list(l, m),
            _ => false,
        }
    }
}
