//! Loop fusion: a loop that goes through a list which another loop makes for it
//! alone becomes one loop without the list, after Ohori and Sasano, "Lightweight
//! Fusion by Fixed Point Promotion".
//!
//! For `sum (map f xs)` that means a copy of the loop in `sum` that takes what the
//! loop in `map` takes. Where that one makes a cell, the copy goes on with what
//! `sum` does for a cell; where that one calls itself, the copy calls itself.
//! Results that are not understood go to the original `sum`.
//!
//! Every variable has one binder before this pass and after it.
use crate::core::*;
use crate::occur;
use front::types::*;
use syntax::ast::List;
use syntax::intern::FxMap;

/// Nodes that one fusion may make, and those of a function that is looked at.
const BUDGET: u32 = 600;
const LARGEST: u32 = 150;
/// The place of what is shared at the top level.
const TOP: u32 = u32::MAX;

/// A function with everything that it takes.
#[derive(Clone)]
struct Fun {
    tvs: Vec<TvId>,
    ps: Vec<V>,
    body: E,
    join: bool,
    /// The rest is known, and how large the function is.
    seen: bool,
    small: bool,
    /// Which argument is the list, if it is a loop that takes one apart.
    list: Option<usize>,
    /// Arguments that stay the same in all rounds.
    still: Vec<bool>,
}

/// What names in copied code stand for: a chain of single entries.
type Env = u32;
#[derive(Clone, Copy)]
enum To {
    Var(V),
    /// A list that is made where it is taken apart.
    Late(E, Env),
    Start,
}

/// A function that makes a list, as the copied code sees it.
#[derive(Clone)]
struct Maker {
    fun: Fun,
    env: Env,
    /// The bindings where the fused version goes; 0 for the outermost place.
    home: u32,
    /// The fused version for each list of types.
    made: Vec<(Vec<Ty>, V)>,
}
struct Wanted {
    maker: V,
    tys: Vec<Ty>,
    var: V,
    home: u32,
}
/// A function to be bound.
type Def = (V, Vec<V>, E);

/// A function that may be a loop.
struct Loop<'a> {
    f: V,
    tvs: &'a [TvId],
    ps: &'a [V],
    at: usize,
}
/// The loop that takes the list, for one fusion.
struct Taker {
    f: V,
    tys: Vec<Ty>,
    fun: Fun,
    at: usize,
    result: Ty,
    /// Names for the arguments that stay the same, bound outside.
    fixed: Vec<Option<V>>,
    /// Closed, so that it can share fused versions with the rest of the program.
    top: bool,
}

struct Fuse<'a, 'b> {
    c: &'a mut Core<'b>,
    funs: FxMap<V, Fun>,
    // One fusion:
    envs: Vec<(Env, V, To, Tys)>,
    /// Type variables of copied code.
    types: Vec<Vec<(TvId, Ty)>>,
    makers: FxMap<V, Maker>,
    wanted: Vec<Wanted>,
    /// The fused version of two functions at the top level, with their types.
    shared: Vec<([V; 2], [Vec<Ty>; 2], V)>,
    tops: Vec<(V, E)>,
    /// Type variables of the functions around the current place.
    scope: Vec<TvId>,
    /// The code may run more than once.
    again: bool,
    /// Fused loops for the top level.
    defs: Vec<Def>,
    homes: u32,
    spent: u32,
    cells: u32,
    found: bool,
}
type Tys = u32;

/// True if there was something to do.
pub fn fuse(c: &mut Core) -> bool {
    let mut s = Fuse {
        c,
        funs: FxMap::default(),
        envs: vec![],
        types: vec![],
        makers: FxMap::default(),
        wanted: vec![],
        shared: vec![],
        tops: vec![],
        scope: vec![],
        again: false,
        defs: vec![],
        homes: 0,
        spent: 0,
        cells: 0,
        found: false,
    };
    let mut tops = std::mem::take(&mut s.c.tops);
    for (v, e) in &tops {
        s.learn(*v, *e);
    }
    for (v, e) in s.c.ext.iter().filter_map(|x| Some((x.v, x.body?))).collect::<Vec<_>>() {
        s.learn(v, e);
    }
    for (v, e) in &mut tops {
        s.again = *v != s.c.main;
        let n = s.walk(*e);
        if n != *e {
            *e = n;
            s.learn(*v, n);
        }
    }
    tops.append(&mut s.tops);
    s.c.tops = tops;
    s.found
}

impl Fuse<'_, '_> {
    // ----- finding loops -----

    fn learn(&mut self, v: V, e: E) {
        let (mut tvs, mut b) = (vec![], e);
        if let CE::TyLam(vs, x) = self.c.at(b) {
            (tvs, b) = (self.c.vec(vs), x);
        }
        if let CE::Lam(vs, body) = self.c.at(b) {
            let ps = self.c.vec(vs);
            self.function(v, tvs, ps, body, false);
        }
    }
    /// The functions inside of new code.
    fn learn_all(&mut self, e: E) {
        let mut kids = vec![];
        self.c.children(e, &mut |x| kids.push(x));
        kids.into_iter().for_each(|x| self.learn_all(x));
        match self.c.at(e) {
            CE::Let(v, r, _) => self.learn(v, r),
            CE::Rec(vs, rs, _) => {
                for (v, r) in self.c.vec(vs).into_iter().zip(self.c.vec(rs)) {
                    self.learn(v, r);
                }
            }
            CE::Join(j, vs, r, _, true) => {
                let ps = self.c.vec(vs);
                self.function(j, vec![], ps, r, true);
            }
            _ => {}
        }
    }
    fn function(&mut self, v: V, tvs: Vec<TvId>, ps: Vec<V>, body: E, join: bool) {
        self.funs.insert(v, Fun { tvs, ps, body, join, seen: false, small: false, list: None, still: vec![] });
    }
    /// The function, if it is small enough, with what `Fun` says about loops.
    fn fun(&mut self, v: V) -> Option<&Fun> {
        let f = self.funs.get(&v)?;
        if !f.seen {
            let mut f = f.clone();
            f.seen = true;
            let mut n = 0;
            self.size(f.body, &mut n);
            f.small = n <= LARGEST;
            if f.small {
                f.list = (0..f.ps.len()).find(|i| self.takes(v, &f.tvs, &f.ps, *i, f.body));
                f.still = vec![f.list.is_some(); f.ps.len()];
                if f.list.is_some() && self.stays(f.body, v, &f.ps, &mut f.still) != self.mentions(f.body, v) {
                    f.still.fill(false);
                }
            }
            self.funs.insert(v, f);
        }
        self.funs.get(&v).filter(|f| f.small)
    }
    fn size(&self, e: E, n: &mut u32) {
        if *n <= LARGEST {
            *n += !matches!(self.c.at(e), CE::Var(_) | CE::Lit(..)) as u32;
            self.c.children(e, &mut |x| self.size(x, n));
        }
    }
    /// Crosses out what the calls of `f` in `e` change; the number of calls.
    fn stays(&self, e: E, f: V, ps: &[V], still: &mut [bool]) -> u32 {
        let mut n = 0;
        if let Some((g, _, args)) = self.call(e) {
            if g == f && args.len() == ps.len() {
                n = 1;
                for ((a, p), s) in args.iter().zip(ps).zip(still.iter_mut()) {
                    *s &= matches!(self.c.at(*a), CE::Var(v) if v == *p);
                }
            }
        }
        self.c.children(e, &mut |x| n += self.stays(x, f, ps, still));
        n
    }
    fn mentions(&self, e: E, v: V) -> u32 {
        let mut n = matches!(self.c.at(e), CE::Var(w) | CE::Jump(w, ..) if w == v) as u32;
        self.c.children(e, &mut |x| n += self.mentions(x, v));
        n
    }
    /// Is the function a loop that does nothing with argument `i` but take it
    /// apart, and with the rest of the list but give it to itself?
    fn takes(&self, f: V, tvs: &[TvId], ps: &[V], i: usize, body: E) -> bool {
        let x = ps[i];
        let Some((b, alts)) = self.taken(body, x) else { return false };
        if self.mentions(body, x) != 1 {
            return false;
        }
        let mut again = false;
        for a in self.c.alts(alts) {
            if self.mentions(a.body, b) > 0 {
                return false;
            }
            if let AltCon::Con(_) = a.con {
                if a.vars.len == 2 {
                    let rest = self.c.nth(a.vars, 1);
                    let n = self.uses(a.body, rest, &Loop { f, tvs, ps, at: i }, &mut vec![]);
                    if n > 1 {
                        return false;
                    }
                    again |= n == 1;
                } else if a.vars.len > 0 {
                    return false;
                }
            }
        }
        again
    }
    /// `case x of` as the last thing that `e` does.
    fn taken(&self, e: E, x: V) -> Option<(V, List<Alt>)> {
        match self.c.at(e) {
            CE::Case(s, b, _, alts) => {
                if matches!(self.c.at(s), CE::Var(v) if v == x) {
                    return Some((b, alts));
                }
                self.c.alts(alts).iter().find_map(|a| self.taken(a.body, x))
            }
            CE::Let(_, _, b) | CE::Rec(_, _, b) => self.taken(b, x),
            CE::Join(_, _, r, b, false) => self.taken(r, x).or_else(|| self.taken(b, x)),
            _ => None,
        }
    }
    /// How often a run of `e` gives `x` to `f`; many for any other use. `via` are
    /// inner functions that do so, whose calls count.
    fn uses(&self, e: E, x: V, l: &Loop, via: &mut Vec<(V, u32)>) -> u32 {
        const MANY: u32 = 1000;
        let many = |n: u32| if n > 0 { MANY } else { 0 };
        match self.c.at(e) {
            CE::Var(v) => return many((v == x || via.iter().any(|j| j.0 == v)) as u32),
            CE::Lam(_, b) => return many(self.uses(b, x, l, via)),
            CE::Case(s, _, _, alts) => {
                let mut most = 0;
                for a in self.c.alts(alts) {
                    most = most.max(self.uses(a.body, x, l, via));
                }
                return self.uses(s, x, l, via) + most;
            }
            CE::Join(j, ps, r, b, _) => return self.inner((j, ps.len), r, b, x, l, via),
            CE::Let(j, r, b) => {
                if let CE::Lam(ps, r) = self.c.at(r) {
                    return self.inner((j, ps.len), r, b, x, l, via);
                }
            }
            CE::Rec(vs, rs, b) if vs.len == 1 => {
                if let CE::Lam(ps, r) = self.c.at(self.c.nth(rs, 0)) {
                    return self.inner((self.c.nth(vs, 0), ps.len), r, b, x, l, via);
                }
            }
            _ => {}
        }
        let mut n = 0;
        if let Some((g, tys, args)) = self.call(e) {
            if via.contains(&(g, args.len() as u32)) {
                n = 1;
            }
            let same = || {
                let var = |t: Ty, v: TvId| matches!(self.c.tys.node(t), TyNode::Var(w) if w == v);
                tys.len() == l.tvs.len() && tys.iter().zip(l.tvs).all(|(t, v)| var(*t, *v))
            };
            if g == l.f
                && args.len() == l.ps.len()
                && matches!(self.c.at(args[l.at]), CE::Var(v) if v == x)
                && same()
            {
                n = 1;
            }
            if n == 1 {
                for a in &args {
                    if !matches!(self.c.at(*a), CE::Var(v) if v == x && g == l.f) {
                        n += self.uses(*a, x, l, via);
                    }
                }
                return n;
            }
            if via.iter().any(|j| j.0 == g) {
                return MANY;
            }
        }
        self.c.children(e, &mut |k| n += self.uses(k, x, l, via));
        n
    }
    fn inner(&self, j: (V, u32), r: E, b: E, x: V, l: &Loop, via: &mut Vec<(V, u32)>) -> u32 {
        // Whether `j` calls itself matters only if it leads to `x`.
        let n = self.uses(r, x, l, via);
        if n == 0 {
            return self.uses(b, x, l, via);
        }
        via.push(j);
        let n = self.uses(r, x, l, via).max(self.uses(b, x, l, via));
        via.pop();
        n
    }
    fn call(&self, e: E) -> Option<(V, Vec<Ty>, Vec<E>)> {
        match self.c.at(e) {
            CE::App(g, l) => {
                let (g, tys) = if let CE::TyApp(h, t) = self.c.at(g) { (h, self.c.vec(t)) } else { (g, vec![]) };
                let CE::Var(v) = self.c.at(g) else { return None };
                Some((v, tys, self.c.vec(l)))
            }
            CE::Jump(j, l, _) => Some((j, vec![], self.c.vec(l))),
            _ => None,
        }
    }

    fn list(&mut self, l: List<E>) -> List<E> {
        let old = self.c.vec(l);
        let new: Vec<E> = old.iter().map(|x| self.walk(*x)).collect();
        if new == old { l } else { self.c.mk(&new) }
    }
    /// Inner loops first, so that a chain of them becomes one.
    fn walk(&mut self, e: E) -> E {
        let before = self.found;
        self.found = false;
        let n = match self.c.at(e) {
            CE::Var(_) | CE::Lit(..) => {
                self.found = before;
                return e;
            }
            CE::App(f, l) => CE::App(self.walk(f), self.list(l)),
            CE::TyApp(f, l) => CE::TyApp(self.walk(f), l),
            CE::Lam(vs, b) => {
                let was = self.again;
                self.again |= !self.c.list(vs).all(|v| self.c.tys.is_world(self.c.vars[v.0 as usize].ty));
                let b = self.walk(b);
                self.again = was;
                CE::Lam(vs, b)
            }
            CE::TyLam(vs, b) => {
                let n = self.scope.len();
                self.scope.extend(self.c.list(vs));
                let b = self.walk(b);
                self.scope.truncate(n);
                CE::TyLam(vs, b)
            }
            CE::Con(k, t, l) => CE::Con(k, t, self.list(l)),
            CE::Prim(k, t, l) => CE::Prim(k, t, self.list(l)),
            CE::Let(v, r, b) => {
                let r = self.walk(r);
                self.learn(v, r);
                CE::Let(v, r, self.walk(b))
            }
            CE::Rec(vs, rs, b) => {
                let rs = self.list(rs);
                for (v, r) in self.c.vec(vs).into_iter().zip(self.c.vec(rs)) {
                    self.learn(v, r);
                }
                CE::Rec(vs, rs, self.walk(b))
            }
            CE::Case(s, b, t, alts) => {
                let s = self.walk(s);
                let mut out = self.c.alts(alts).to_vec();
                out.iter_mut().for_each(|a| a.body = self.walk(a.body));
                let alts = if self.found { self.c.mk_alts(&out) } else { alts };
                CE::Case(s, b, t, alts)
            }
            CE::Join(j, vs, r, b, rec) => {
                let was = self.again;
                self.again |= rec;
                let r = self.walk(r);
                self.again = was;
                if rec {
                    let ps = self.c.vec(vs);
                    self.function(j, vec![], ps, r, true);
                }
                CE::Join(j, vs, r, self.walk(b), rec)
            }
            CE::Jump(j, l, t) => CE::Jump(j, self.list(l), t),
        };
        let mut e = if self.found { self.c.e(n) } else { e };
        if matches!(n, CE::App(..) | CE::Jump(..)) {
            if let Some(n) = self.fused(e) {
                self.found = true;
                e = n;
            }
        }
        self.found |= before;
        e
    }

    // ----- one fusion -----

    fn fused(&mut self, e: E) -> Option<E> {
        let (f, tys, mut args) = self.call(e)?;
        let made = |x: &E| !matches!(self.c.at(*x), CE::Var(_) | CE::Lit(..) | CE::Lam(..) | CE::Prim(..));
        if !args.iter().any(made) {
            return None;
        }
        let fun = self.fun(f)?.clone();
        let at = fun.list?;
        if at >= args.len() || tys.len() != fun.tvs.len() || !self.makes(args[at], 0) {
            return None;
        }
        // What does not depend on anything is made once for all rounds.
        if self.again && self.constant(args[at], &mut vec![]) == Some(true) {
            return None;
        }
        let mut fun = fun;
        // An action, which will rarely run twice.
        let mut world = None;
        if args.len() + 1 == fun.ps.len() && !fun.join {
            let w = self.c.vars[fun.ps[args.len()].0 as usize];
            if self.c.tys.is_world(w.ty) {
                let w = self.c.new_var(w.name, w.ty);
                args.push(self.c.var(w));
                world = Some(w);
            }
        }
        if args.len() != fun.ps.len() {
            return None;
        }
        self.envs = vec![(0, V::NONE, To::Start, 0)];
        self.types = vec![vec![]];
        self.makers.clear();
        self.wanted.clear();
        self.defs.clear();
        let shared = self.shared.len();
        (self.homes, self.spent, self.cells) = (0, 0, 0);
        let l = self.c.mk(&args);
        let whole = match self.c.at(e) {
            CE::App(g, _) => self.c.e(CE::App(g, l)),
            _ => e,
        };
        let result = self.c.type_of(whole);
        let fixed = vec![None; args.len()];
        let closed = tys.iter().all(|t| !self.c.tys.has_var(*t));
        // Rather one version of `++` for all literals than one for each of them.
        let direct = self.call(args[at]).is_some_and(|q| self.c.vars[q.0.0 as usize].global);
        let top = closed && self.c.vars[f.0 as usize].global && (direct || !fun.still.contains(&true));
        if top {
            fun.still.fill(false);
        }
        let mut t = Taker { f, tys, fun, at, result, fixed, top };
        let mut binds = vec![];
        let mut others = vec![];
        for (i, x) in args.iter().enumerate() {
            if i == at {
                continue;
            }
            let mut x = self.copy(&t, *x, 0);
            if t.fun.still[i] {
                let v = if let CE::Var(v) = self.c.at(x) {
                    v
                } else {
                    let env = self.start(&t);
                    let (_, v) = self.bind(env, t.fun.ps[i]);
                    binds.push((v, x));
                    x = self.c.var(v);
                    v
                };
                t.fixed[i] = Some(v);
            }
            others.push(x);
        }
        let e = self.consume(&t, args[at], 0, others);
        let e = self.place(&t, 0, e).and_then(|e| self.place(&t, TOP, e));
        let e = match e {
            Some(e) if self.spent <= BUDGET && self.cells > 0 => e,
            _ => {
                self.shared.truncate(shared);
                return None;
            }
        };
        for (v, ps, b) in std::mem::take(&mut self.defs) {
            let ps = self.c.mk(&ps);
            let e = self.c.e(CE::Lam(ps, b));
            self.learn_all(e);
            self.learn(v, e);
            self.tops.push((v, e));
        }
        self.learn_all(e);
        let e = binds.into_iter().rev().fold(e, |e, (v, x)| self.c.let_(v, x, result, e));
        Some(match world {
            Some(w) => self.c.lam(&[w], e),
            None => e,
        })
    }
    /// None if `e` depends on its surroundings, otherwise whether it takes long:
    /// whether it uses functions that use others.
    fn constant(&self, e: E, bound: &mut Vec<V>) -> Option<bool> {
        let depth = bound.len();
        match self.c.at(e) {
            CE::Var(v) if self.c.vars[v.0 as usize].global => {
                let leaf = self.funs.get(&v).is_some_and(|f| f.small && !self.globals(f.body, v));
                return Some(!leaf);
            }
            CE::Var(v) => return bound.contains(&v).then_some(false),
            CE::Lam(vs, _) | CE::Rec(vs, ..) => bound.extend(self.c.list(vs)),
            CE::Let(v, ..) => bound.push(v),
            CE::Join(j, vs, ..) => {
                bound.push(j);
                bound.extend(self.c.list(vs));
            }
            CE::Case(_, b, _, alts) => {
                bound.push(b);
                self.c.alts(alts).iter().for_each(|a| bound.extend(self.c.list(a.vars)));
            }
            _ => {}
        }
        let mut long = Some(false);
        // With a choice between constants, the simplifier can make the choice first.
        let choice = if let CE::Case(s, ..) = self.c.at(e) { Some(s) } else { None };
        self.c.children(e, &mut |x| {
            if choice == Some(x) {
                long = self.constant(x, bound).or(Some(false));
            } else if let Some(l) = long {
                long = self.constant(x, bound).map(|n| l | n);
            }
        });
        bound.truncate(depth);
        long
    }
    fn globals(&self, e: E, but: V) -> bool {
        let mut found = matches!(self.c.at(e), CE::Var(v) if v != but && self.c.vars[v.0 as usize].global);
        self.c.children(e, &mut |x| found = found || self.globals(x, but));
        found
    }
    /// Is this a list from a loop that is understood?
    fn makes(&mut self, e: E, depth: u32) -> bool {
        match self.c.at(e) {
            CE::Let(_, _, b) => self.makes(b, depth),
            CE::Rec(_, _, b) | CE::Join(_, _, _, b, _) => self.makes(b, depth),
            CE::Case(_, _, _, alts) => self.c.alts(alts).to_vec().iter().any(|a| self.makes(a.body, depth)),
            CE::Con(_, _, l) => depth > 0 && l.len == 2,
            CE::App(..) => {
                let Some((q, tys, args)) = self.call(e) else { return false };
                let Some(m) = self.fun(q) else { return false };
                let (body, fits) = (m.body, !m.join && m.ps.len() == args.len() && m.tvs.len() == tys.len());
                fits && (depth >= 3 || self.makes(body, depth + 1))
            }
            _ => false,
        }
    }
    /// Puts the fused loops that belong here around `e`.
    fn place(&mut self, t: &Taker, home: u32, mut e: E) -> Option<E> {
        let mut defs: Vec<Def> = vec![];
        while let Some(i) = self.wanted.iter().position(|w| w.home == home) {
            let w = self.wanted.remove(i);
            let m = self.makers[&w.maker].clone();
            let mut env = m.env;
            if !w.tys.is_empty() {
                let s = m.fun.tvs.iter().copied().zip(w.tys.iter().copied()).collect();
                env = self.typed(env, s);
            }
            let mut ps = vec![];
            for p in &m.fun.ps {
                let (n, v) = self.bind(env, *p);
                ps.push(v);
                env = n;
            }
            let mut mine = self.start(t);
            for (i, p) in t.fun.ps.iter().enumerate() {
                if i != t.at && t.fixed[i].is_none() {
                    let (n, v) = self.bind(mine, *p);
                    ps.push(v);
                    mine = n;
                }
            }
            mine = self.enter(mine, t.fun.ps[t.at], To::Late(m.fun.body, env));
            let b = self.copy(t, t.fun.body, mine);
            if self.spent > BUDGET {
                return None;
            }
            defs.push((w.var, ps, b));
        }
        if home == TOP {
            self.defs.extend(defs);
            return Some(e);
        }
        let live = vec![true; defs.len()];
        let refs: Vec<Vec<u32>> = defs
            .iter()
            .map(|d| (0..defs.len() as u32).filter(|i| self.mentions(d.2, defs[*i as usize].0) > 0).collect())
            .collect();
        for set in occur::sccs(&refs, &live).iter().rev() {
            if t.fun.join {
                let [i] = set[..] else { return None };
                let (v, ps, b) = &defs[i as usize];
                let ps = self.c.mk(ps);
                e = self.c.e(CE::Join(*v, ps, *b, e, refs[i as usize].contains(&i)));
                continue;
            }
            let vs: Vec<V> = set.iter().map(|i| defs[*i as usize].0).collect();
            let rs: Vec<E> = set
                .iter()
                .map(|i| {
                    let (_, ps, b) = &defs[*i as usize];
                    let ps = self.c.mk(ps);
                    self.c.e(CE::Lam(ps, *b))
                })
                .collect();
            let (vs, rs) = (self.c.mk(&vs), self.c.mk(&rs));
            e = self.c.e(CE::Rec(vs, rs, e));
        }
        Some(e)
    }

    /// What the loop does with the list `e` and these other arguments.
    fn consume(&mut self, t: &Taker, e: E, env: Env, others: Vec<E>) -> E {
        match self.c.at(e) {
            CE::App(..) => {
                if let Some(e) = self.go_on(t, e, env, &others) {
                    return e;
                }
            }
            CE::Case(..) | CE::Let(..) | CE::Rec(..) | CE::Join(..) | CE::Con(..) => {
                let mut mine = self.start(t);
                let mut binds = vec![];
                let mut others = others.into_iter();
                for (i, p) in t.fun.ps.iter().enumerate() {
                    if i == t.at {
                        mine = self.enter(mine, *p, To::Late(e, env));
                        continue;
                    }
                    let x = others.next().unwrap();
                    if t.fixed[i].is_some() {
                        continue;
                    }
                    if let CE::Var(v) = self.c.at(x) {
                        mine = self.enter(mine, *p, To::Var(v));
                    } else {
                        let (n, v) = self.bind(mine, *p);
                        mine = n;
                        binds.push((v, x));
                    }
                }
                let b = self.copy(t, t.fun.body, mine);
                return binds.into_iter().rev().fold(b, |b, (v, x)| self.c.let_(v, x, t.result, b));
            }
            _ => {}
        }
        let e = self.copy(t, e, env);
        self.original(t, e, &others)
    }
    /// The loop as it was.
    fn original(&mut self, t: &Taker, list: E, others: &[E]) -> E {
        let mut args = others.to_vec();
        args.insert(t.at, list);
        let l = self.c.mk(&args);
        if t.fun.join {
            return self.c.e(CE::Jump(t.f, l, t.result));
        }
        let f = self.c.var(t.f);
        let f = self.c.ty_app(f, &t.tys);
        self.c.e(CE::App(f, l))
    }
    /// A call of the fused version, if a loop that is understood makes the list.
    fn go_on(&mut self, t: &Taker, e: E, env: Env, others: &[E]) -> Option<E> {
        let (q, tys, args) = self.call(e)?;
        let q = match self.find(env, q) {
            Some(To::Var(v)) => v,
            Some(_) => return None,
            None => q,
        };
        if !self.makers.contains_key(&q) {
            let fun = self.fun(q)?;
            if fun.join {
                return None;
            }
            let fun = fun.clone();
            self.makers.insert(q, Maker { fun, env: 0, home: 0, made: vec![] });
        }
        let m = &self.makers[&q];
        if m.fun.ps.len() != args.len() || m.fun.tvs.len() != tys.len() {
            return None;
        }
        let tys: Vec<Ty> = tys.into_iter().map(|x| self.ty(env, x)).collect();
        // A type from inside of the list's code means nothing where the fused loop goes.
        let mut vars = vec![];
        tys.iter().for_each(|t| self.c.tys.free_vars(*t, &mut vars));
        if vars.iter().any(|v| t.top || !self.scope.contains(v)) {
            return None;
        }
        let m = &self.makers[&q];
        let share = t.top && m.home == 0 && self.c.vars[q.0 as usize].global && tys.iter().all(|t| !self.c.tys.has_var(*t));
        let made = if share {
            let mine = |x: &&([V; 2], [Vec<Ty>; 2], V)| x.0 == [t.f, q] && x.1[0] == t.tys && x.1[1] == tys;
            let old = self.shared.iter().find(mine).map(|x| x.2);
            self.cells += old.is_some() as u32;
            old
        } else {
            m.made.iter().find(|x| x.0 == tys).map(|x| x.1)
        };
        let var = match made {
            Some(v) => v,
            None => {
                let s: Vec<(TvId, Ty)> = m.fun.tvs.iter().copied().zip(tys.iter().copied()).collect();
                let (home, env) = (m.home, m.env);
                let mut ts: Vec<Ty> = m.fun.ps.clone().into_iter().map(|p| self.c.vars[p.0 as usize].ty).collect();
                for x in &mut ts {
                    *x = self.ty(env, *x);
                    *x = self.c.tys.subst(*x, &s);
                }
                let mine = self.start(t);
                for (i, p) in t.fun.ps.iter().enumerate() {
                    if i != t.at && t.fixed[i].is_none() {
                        ts.push(self.ty(mine, self.c.vars[p.0 as usize].ty));
                    }
                }
                let ty = self.c.tys.funcs(&ts, t.result);
                let was = self.c.vars[t.f.0 as usize];
                let var = self.c.new_var(was.name, ty);
                self.c.vars[var.0 as usize].own = self.c.vars[q.0 as usize].own || was.own;
                if share {
                    self.c.vars[var.0 as usize].global = true;
                    self.shared.push(([t.f, q], [t.tys.clone(), tys.clone()], var));
                } else {
                    self.makers.get_mut(&q).unwrap().made.push((tys.clone(), var));
                }
                self.wanted.push(Wanted { maker: q, tys, var, home: if share { TOP } else { home } });
                var
            }
        };
        let mut all: Vec<E> = args.into_iter().map(|x| self.copy(t, x, env)).collect();
        let places = (0..t.fun.ps.len()).filter(|i| *i != t.at);
        all.extend(places.zip(others).filter(|(i, _)| t.fixed[*i].is_none()).map(|x| *x.1));
        let l = self.c.mk(&all);
        Some(if t.fun.join {
            self.c.e(CE::Jump(var, l, t.result))
        } else {
            let f = self.c.var(var);
            self.c.e(CE::App(f, l))
        })
    }

    /// `case e of alts`, where `alts` belong to the loop that takes the list.
    fn push(&mut self, t: &Taker, e: E, env: Env, alts: List<Alt>, ty: Ty, mine: Env) -> E {
        self.spent += 1;
        if self.spent > BUDGET {
            return e;
        }
        let n = match self.c.at(e) {
            CE::Con(k, _, l) => {
                let alts = self.c.alts(alts);
                let a = *alts.iter().find(|a| a.con == AltCon::Con(k)).or(alts.iter().find(|a| a.con == AltCon::Default)).unwrap();
                if a.con == AltCon::Default || l.len == 0 {
                    return self.copy(t, a.body, mine);
                }
                self.cells += 1;
                let x = self.copy(t, self.c.nth(l, 0), env);
                let (mut mine, v) = self.bind(mine, self.c.nth(a.vars, 0));
                mine = self.enter(mine, self.c.nth(a.vars, 1), To::Late(self.c.nth(l, 1), env));
                let b = self.copy(t, a.body, mine);
                return self.c.let_(v, x, ty, b);
            }
            CE::Case(s, b, _, inner) => {
                let s = self.copy(t, s, env);
                let (env, b) = self.bind(env, b);
                let mut out = self.c.alts(inner).to_vec();
                for a in &mut out {
                    let (env, vs) = self.bind_all(env, a.vars);
                    a.vars = vs;
                    a.body = self.push(t, a.body, env, alts, ty, mine);
                }
                CE::Case(s, b, ty, self.c.mk_alts(&out))
            }
            CE::Let(v, r, b) => {
                let r = self.copy(t, r, env);
                let (env, v) = self.bind(env, v);
                CE::Let(v, r, self.push(t, b, env, alts, ty, mine))
            }
            CE::Rec(vs, rs, b) => {
                let (inner, new) = self.bind_all(env, vs);
                self.homes += 1;
                let home = self.homes;
                for (v, r) in self.c.vec(new).into_iter().zip(self.c.vec(rs)) {
                    if let CE::Lam(ps, body) = self.c.at(r) {
                        let ps = self.c.vec(ps);
                        let fun = Fun { tvs: vec![], ps, body, join: false, seen: true, small: true, list: None, still: vec![] };
                        self.makers.insert(v, Maker { fun, env: inner, home, made: vec![] });
                    }
                }
                let rs = self.copies(t, rs, inner);
                let b = self.push(t, b, inner, alts, ty, mine);
                let Some(b) = self.place(t, home, b) else {
                    self.spent = BUDGET + 1;
                    return e;
                };
                CE::Rec(new, rs, b)
            }
            CE::Join(j, vs, r, b, rec) => {
                let (outer, j) = self.bind(env, j);
                let (inner, vs) = self.bind_all(outer, vs);
                let r = self.push(t, r, inner, alts, ty, mine);
                CE::Join(j, vs, r, self.push(t, b, outer, alts, ty, mine), rec)
            }
            CE::Jump(j, l, _) => {
                let CE::Var(j) = self.to(env, j) else { unreachable!() };
                CE::Jump(j, self.copies(t, l, env), ty)
            }
            _ => {
                // The original starts again with what it got.
                let mut others = vec![];
                for (i, p) in t.fun.ps.iter().enumerate() {
                    if i != t.at {
                        let x = self.to(mine, *p);
                        others.push(self.c.e(x));
                    }
                }
                if let Some(e) = self.go_on(t, e, env, &others) {
                    return e;
                }
                let e = self.copy(t, e, env);
                return self.original(t, e, &others);
            }
        };
        self.c.e(n)
    }

    // ----- names -----

    fn start(&mut self, t: &Taker) -> Env {
        let s = t.fun.tvs.iter().copied().zip(t.tys.iter().copied()).collect();
        let mut env = self.typed(0, s);
        for (p, v) in t.fun.ps.iter().zip(&t.fixed) {
            if let Some(v) = v {
                env = self.enter(env, *p, To::Var(*v));
            }
        }
        env
    }
    fn typed(&mut self, env: Env, mut s: Vec<(TvId, Ty)>) -> Env {
        if s.is_empty() {
            return env;
        }
        let (_, _, _, old) = self.envs[env as usize];
        s.extend(self.types[old as usize].clone());
        self.types.push(s);
        self.envs.push((env, V::NONE, To::Start, self.types.len() as u32 - 1));
        self.envs.len() as u32 - 1
    }
    fn enter(&mut self, env: Env, v: V, to: To) -> Env {
        self.envs.push((env, v, to, self.envs[env as usize].3));
        self.envs.len() as u32 - 1
    }
    fn find(&self, mut env: Env, v: V) -> Option<To> {
        while env != 0 {
            let (next, w, to, _) = self.envs[env as usize];
            if v == w {
                return Some(to);
            }
            env = next;
        }
        None
    }
    fn to(&self, env: Env, v: V) -> CE {
        match self.find(env, v) {
            Some(To::Var(w)) => CE::Var(w),
            None => CE::Var(v),
            _ => unreachable!("the list is used"),
        }
    }
    fn ty(&mut self, env: Env, t: Ty) -> Ty {
        let s = self.envs[env as usize].3 as usize;
        if self.types[s].is_empty() { t } else { self.c.tys.subst(t, &self.types[s]) }
    }
    fn tys(&mut self, env: Env, l: List<Ty>) -> List<Ty> {
        if self.types[self.envs[env as usize].3 as usize].is_empty() {
            return l;
        }
        let v: Vec<Ty> = self.c.vec(l).into_iter().map(|t| self.ty(env, t)).collect();
        self.c.mk_tys(&v)
    }
    fn bind(&mut self, env: Env, v: V) -> (Env, V) {
        let var = self.c.vars[v.0 as usize];
        let t = self.ty(env, var.ty);
        let w = self.c.new_var(var.name, t);
        self.c.vars[w.0 as usize].own = var.own;
        (self.enter(env, v, To::Var(w)), w)
    }
    fn bind_all(&mut self, mut env: Env, l: List<V>) -> (Env, List<V>) {
        let mut out = vec![];
        for v in self.c.vec(l) {
            let (n, w) = self.bind(env, v);
            env = n;
            out.push(w);
        }
        (env, self.c.mk(&out))
    }

    // ----- copying -----

    fn copies(&mut self, t: &Taker, l: List<E>, env: Env) -> List<E> {
        let v: Vec<E> = self.c.vec(l).into_iter().map(|x| self.copy(t, x, env)).collect();
        self.c.mk(&v)
    }
    fn copy(&mut self, t: &Taker, e: E, env: Env) -> E {
        self.spent += !matches!(self.c.at(e), CE::Var(_) | CE::Lit(..)) as u32;
        if self.spent > BUDGET {
            return e;
        }
        if let Some((f, _, args)) = self.call(e) {
            if f == t.f && args.len() == t.fun.ps.len() {
                if let CE::Var(v) = self.c.at(args[t.at]) {
                    if let Some(To::Late(list, there)) = self.find(env, v) {
                        let mut others = args;
                        others.remove(t.at);
                        let others = others.into_iter().map(|x| self.copy(t, x, env)).collect();
                        return self.consume(t, list, there, others);
                    }
                }
            }
        }
        let n = match self.c.at(e) {
            CE::Var(v) => self.to(env, v),
            CE::Lit(l, ty) => CE::Lit(l, self.ty(env, ty)),
            CE::App(f, l) => CE::App(self.copy(t, f, env), self.copies(t, l, env)),
            CE::TyApp(f, l) => CE::TyApp(self.copy(t, f, env), self.tys(env, l)),
            CE::Lam(vs, b) => {
                let (env, vs) = self.bind_all(env, vs);
                CE::Lam(vs, self.copy(t, b, env))
            }
            CE::TyLam(vs, b) => CE::TyLam(vs, self.copy(t, b, env)),
            CE::Con(k, ts, l) => CE::Con(k, self.tys(env, ts), self.copies(t, l, env)),
            CE::Prim(k, ts, l) => CE::Prim(k, self.tys(env, ts), self.copies(t, l, env)),
            CE::Let(v, r, b) => {
                let r = self.copy(t, r, env);
                let (env, v) = self.bind(env, v);
                CE::Let(v, r, self.copy(t, b, env))
            }
            CE::Rec(vs, rs, b) => {
                let (env, vs) = self.bind_all(env, vs);
                CE::Rec(vs, self.copies(t, rs, env), self.copy(t, b, env))
            }
            CE::Case(s, b, ty, alts) => {
                let ty = self.ty(env, ty);
                if let CE::Var(v) = self.c.at(s) {
                    if let Some(To::Late(list, there)) = self.find(env, v) {
                        return self.push(t, list, there, alts, ty, env);
                    }
                }
                let s = self.copy(t, s, env);
                let (env, b) = self.bind(env, b);
                let mut out = self.c.alts(alts).to_vec();
                for a in &mut out {
                    let (env, vs) = self.bind_all(env, a.vars);
                    a.vars = vs;
                    a.body = self.copy(t, a.body, env);
                }
                CE::Case(s, b, ty, self.c.mk_alts(&out))
            }
            CE::Join(j, vs, r, b, rec) => {
                let (outer, j) = self.bind(env, j);
                let (inner, vs) = self.bind_all(outer, vs);
                CE::Join(j, vs, self.copy(t, r, inner), self.copy(t, b, outer), rec)
            }
            CE::Jump(j, l, ty) => {
                let CE::Var(j) = self.to(env, j) else { unreachable!() };
                CE::Jump(j, self.copies(t, l, env), self.ty(env, ty))
            }
        };
        self.c.e(n)
    }
}
