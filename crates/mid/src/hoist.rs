//! Moves calls that give the same in each round of a loop in front of the loop:
//!
//! ```text
//! letrec go = \cs -> case cs of { [] -> []; c : cs -> each c (expand rest) (go cs) } in go cs
//! let x = expand rest in letrec go = \cs -> ... each c x (go cs) ... in go cs
//! ```
//!
//! That can save any amount of work, but it also keeps the result for as long as the loop
//! runs. So this leaves alone what is not on the way to another round, loops with side
//! effects, which may run forever, and lists that are made from numbers only, like `[1 .. n]`.
use crate::core::*;
use crate::prim::{Effect, Op};
use front::types::*;
use syntax::ast::List;
use syntax::intern::{FxMap, FxSet};

struct Loop {
    /// Its functions, all in one group.
    fs: Vec<V>,
    /// Something outside of the branch goes on to another round, or something in it.
    seen: bool,
    here: bool,
    /// The branch.
    part: E,
    /// What goes in front.
    out: Vec<(V, E)>,
}
struct Hoist<'a, 'h> {
    c: &'a mut Core<'h>,
    loops: Vec<Loop>,
    /// Nothing leaves the loops outside of this one.
    floor: usize,
    /// In how many loops a variable is bound.
    level: Vec<u32>,
    tv_level: FxMap<TvId, u32>,
    /// Start and end of each expression that branches, and where loops are called.
    span: FxMap<E, (u32, u32)>,
    calls: FxMap<V, Vec<u32>>,
    now: u32,
    /// Functions that never return.
    bottom: FxSet<V>,
}

pub fn hoist(c: &mut Core) {
    let n = c.vars.len();
    let mut h = Hoist {
        c,
        loops: vec![],
        floor: 0,
        level: vec![0; n],
        tv_level: FxMap::default(),
        span: FxMap::default(),
        calls: FxMap::default(),
        now: 0,
        bottom: FxSet::default(),
    };
    let others = h.c.ext.iter().filter(|x| x.fact.never).map(|x| x.v);
    h.bottom.extend(others);
    for i in 0..h.c.tops.len() {
        let (v, e) = h.c.tops[i];
        if h.fails(e) {
            h.bottom.insert(v);
        }
    }
    for i in 0..h.c.tops.len() {
        let e = h.c.tops[i].1;
        h.span.clear();
        h.calls.clear();
        h.number(e);
        if !h.calls.is_empty() {
            h.walk(e);
        }
    }
}

impl Hoist<'_, '_> {
    fn fails(&self, e: E) -> bool {
        match self.c.at(e) {
            CE::TyLam(_, b) | CE::Lam(_, b) | CE::Let(_, _, b) => self.fails(b),
            CE::Prim(p, ..) => self.c.prims[p.0 as usize].op == Op::Raise,
            CE::App(f, _) => matches!(self.c.at(self.head(f)), CE::Var(v) if self.bottom.contains(&v)),
            _ => false,
        }
    }
    fn head(&self, mut e: E) -> E {
        while let CE::TyApp(f, _) = self.c.at(e) {
            e = f;
        }
        e
    }
    /// The functions of a loop.
    fn loops_in(&self, e: E) -> Vec<V> {
        match self.c.at(e) {
            CE::Rec(vs, rs, _) if self.c.list(rs).all(|r| self.function(r)) => self.c.vec(vs),
            CE::Join(j, _, _, _, true) => vec![j],
            _ => vec![],
        }
    }
    fn function(&self, mut e: E) -> bool {
        while let CE::TyLam(_, b) = self.c.at(e) {
            e = b;
        }
        matches!(self.c.at(e), CE::Lam(..))
    }
    fn number(&mut self, e: E) {
        for f in self.loops_in(e) {
            self.calls.insert(f, vec![]);
        }
        let from = self.now;
        self.now += 1;
        if let CE::Var(v) | CE::Jump(v, ..) = self.c.at(e) {
            if let Some(l) = self.calls.get_mut(&v) {
                l.push(from);
            }
        }
        let mut kids = Vec::new();
        self.c.children(e, &mut |x| kids.push(x));
        if kids.is_empty() {
            return;
        }
        kids.into_iter().for_each(|x| self.number(x));
        self.span.insert(e, (from, self.now));
    }
    /// How often `e` goes on to another round of a loop.
    fn goes_on(&self, e: E, l: &Loop) -> usize {
        let Some((a, b)) = self.span.get(&e).copied() else {
            return matches!(self.c.at(e), CE::Var(v) | CE::Jump(v, ..) if l.fs.contains(&v)) as usize;
        };
        let before = |f: &V, n: u32| self.calls[f].partition_point(|x| *x < n);
        l.fs.iter().map(|f| before(f, b) - before(f, a)).sum()
    }

    fn bind(&mut self, v: V) {
        self.level[v.0 as usize] = self.loops.len() as u32;
    }
    fn bind_tvs(&mut self, l: List<TvId>) {
        let n = self.loops.len() as u32;
        for v in self.c.vec(l) {
            self.tv_level.insert(v, n);
        }
    }
    /// `e`, one of the branches `all`, of which one runs.
    fn branch(&mut self, e: E, all: &[E]) {
        let old: Vec<(bool, bool, E)> = self.loops.iter().map(|l| (l.seen, l.here, l.part)).collect();
        for i in 0..self.loops.len() {
            let l = &self.loops[i];
            let seen = l.seen || self.goes_on(l.part, l) > all.iter().map(|b| self.goes_on(*b, l)).sum();
            let here = self.goes_on(e, l) > 0;
            let l = &mut self.loops[i];
            (l.seen, l.here, l.part) = (seen, here, e);
        }
        self.walk(e);
        for (l, o) in self.loops.iter_mut().zip(old) {
            (l.seen, l.here, l.part) = o;
        }
    }
    /// One round of a loop. Its variables are bound inside.
    fn round(&mut self, body: E) {
        let i = self.loops.len() - 1;
        self.loops[i].part = body;
        self.loops[i].here = self.goes_on(body, &self.loops[i]) > 0;
        self.walk(body);
    }
    fn walk(&mut self, e: E) {
        match self.c.at(e) {
            CE::Var(_) | CE::Lit(..) => {}
            CE::App(_, l) => {
                if !self.leaves(e) {
                    self.c.vec(l).into_iter().for_each(|a| self.walk(a));
                }
            }
            CE::Con(_, _, l) | CE::Prim(_, _, l) | CE::Jump(_, l, _) => self.c.vec(l).into_iter().for_each(|a| self.walk(a)),
            CE::TyApp(f, _) => self.walk(f),
            CE::TyLam(vs, b) => {
                self.bind_tvs(vs);
                self.walk(b);
            }
            CE::Lam(vs, b) => {
                let old = self.floor;
                for v in self.c.vec(vs) {
                    self.bind(v);
                    let t = self.c.vars[v.0 as usize].ty;
                    if matches!(self.c.tys.node(t), TyNode::Con(c, _) if c == self.c.h.known.world) {
                        self.floor = self.loops.len();
                    }
                }
                self.walk(b);
                self.floor = old;
            }
            CE::Let(v, r, b) => {
                self.bind(v);
                self.walk(r);
                self.walk(b);
            }
            CE::Case(s, b, _, alts) => {
                self.bind(b);
                self.walk(s);
                let all: Vec<E> = self.c.alts(alts).iter().map(|a| a.body).collect();
                for a in self.c.alts(alts).to_vec() {
                    self.bind_tvs(a.tvs);
                    self.c.vec(a.vars).into_iter().for_each(|v| self.bind(v));
                    self.branch(a.body, &all);
                }
            }
            CE::Join(j, vs, r, b, false) => {
                self.bind(j);
                self.c.vec(vs).into_iter().for_each(|v| self.bind(v));
                self.branch(r, &[r, b]);
                self.walk(b);
            }
            CE::Join(j, vs, r, b, true) => {
                self.loops.push(Loop { fs: vec![j], seen: false, here: false, part: e, out: vec![] });
                self.bind(j);
                self.c.vec(vs).into_iter().for_each(|v| self.bind(v));
                self.round(r);
                self.done(e);
                self.walk(b);
            }
            CE::Rec(vs, rs, b) => {
                if self.loops_in(e).is_empty() {
                    self.c.vec(vs).into_iter().for_each(|v| self.bind(v));
                    self.c.vec(rs).into_iter().for_each(|r| self.walk(r));
                    return self.walk(b);
                }
                self.loops.push(Loop { fs: self.c.vec(vs), seen: false, here: false, part: e, out: vec![] });
                self.c.vec(vs).into_iter().for_each(|v| self.bind(v));
                self.c.vec(rs).into_iter().for_each(|r| self.round(r));
                self.done(e);
                self.walk(b);
            }
        }
    }
    /// Puts what left the loop in front of it.
    fn done(&mut self, e: E) {
        for (v, r) in self.loops.pop().unwrap().out {
            let inner = self.c.at(e);
            let inner = self.c.e(inner);
            self.c.set(e, CE::Let(v, r, inner));
        }
    }

    /// Moves a call out as far as it helps.
    fn leaves(&mut self, e: E) -> bool {
        if self.loops.len() <= self.floor {
            return false;
        }
        let mut level = self.floor as u32;
        let (mut nodes, mut local) = (0, false);
        // What uses nothing local becomes a constant later.
        if !self.free(e, &mut level, &mut nodes, &mut local) || !local || level as usize >= self.loops.len() {
            return false;
        }
        let Some(i) = (level as usize..self.loops.len()).find(|i| self.loops[*i].seen || self.loops[*i].here) else {
            return false;
        };
        let CE::App(f, l) = self.c.at(e) else { return false };
        if !matches!(self.c.at(self.head(f)), CE::Var(v) if !self.bottom.contains(&v)) {
            return false;
        }
        let t = self.c.type_of(e);
        if self.c.rep(t) != Rep::Lifted || self.c.as_fun(t).is_some() {
            return false;
        }
        // Something with parts, from flat values only: it may be made while it is used up.
        if !self.flat(t) {
            let args = self.c.vec(l);
            if args.into_iter().all(|a| {
                let t = self.c.type_of(a);
                self.c.rep(t) != Rep::Lifted || self.flat(t) || self.c.as_fun(t).is_some()
            }) {
                return false;
            }
        }
        if let Some((v, _)) = self.loops[i].out.iter().find(|o| self.alike(o.1, e)) {
            self.c.set(e, CE::Var(*v));
            return true;
        }
        let v = self.c.fresh("same", t);
        self.level.resize(self.c.vars.len(), 0);
        self.level[v.0 as usize] = i as u32;
        let call = self.c.at(e);
        let call = self.c.e(call);
        self.loops[i].out.push((v, call));
        self.c.set(e, CE::Var(v));
        true
    }
    /// Both are of the kind that `free` lets through.
    fn alike(&self, a: E, b: E) -> bool {
        let list = |a: List<E>, b: List<E>| a.len == b.len && self.c.list(a).zip(self.c.list(b)).all(|(a, b)| self.alike(a, b));
        let tys = |a: List<Ty>, b: List<Ty>| self.c.list(a).eq(self.c.list(b));
        match (self.c.at(a), self.c.at(b)) {
            (CE::Var(v), CE::Var(w)) => v == w,
            (CE::Lit(l, t), CE::Lit(m, u)) => l == m && t == u,
            (CE::App(f, l), CE::App(g, m)) => self.alike(f, g) && list(l, m),
            (CE::TyApp(f, l), CE::TyApp(g, m)) => self.alike(f, g) && tys(l, m),
            (CE::Con(k, t, l), CE::Con(j, u, m)) => k == j && tys(t, u) && list(l, m),
            (CE::Prim(p, t, l), CE::Prim(q, u, m)) => p == q && tys(t, u) && list(l, m),
            _ => false,
        }
    }
    fn flat(&mut self, t: Ty) -> bool {
        let t = self.c.expose(t);
        matches!(self.c.tys.node(t), TyNode::Con(_, l) if l.len == 0)
    }
    /// Loops around what `e` uses; false if it is more than calls of variables.
    fn free(&self, e: E, level: &mut u32, nodes: &mut u32, local: &mut bool) -> bool {
        *nodes += 1;
        let tys = |l: List<Ty>, level: &mut u32| {
            let mut vs = Vec::new();
            self.c.list(l).for_each(|t| self.c.tys.free_vars(t, &mut vs));
            vs.iter().for_each(|v| *level = (*level).max(self.tv_level.get(v).copied().unwrap_or(0)));
        };
        *nodes <= 30
            && match self.c.at(e) {
                CE::Var(v) => {
                    *level = (*level).max(self.level[v.0 as usize]);
                    *local |= !self.c.vars[v.0 as usize].global;
                    true
                }
                CE::Lit(..) => true,
                CE::App(f, l) => self.free(f, level, nodes, local) && self.c.list(l).all(|a| self.free(a, level, nodes, local)),
                CE::TyApp(f, l) => {
                    tys(l, level);
                    self.free(f, level, nodes, local)
                }
                CE::Con(_, t, l) => {
                    tys(t, level);
                    self.c.list(l).all(|a| self.free(a, level, nodes, local))
                }
                CE::Prim(p, t, l) if self.c.prims[p.0 as usize].op.effect() == Effect::Pure && self.c.prims[p.0 as usize].op != Op::World => {
                    tys(t, level);
                    self.c.list(l).all(|a| self.free(a, level, nodes, local))
                }
                _ => false,
            }
    }
}
