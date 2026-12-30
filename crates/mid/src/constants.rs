//! Constant expressions: what a function computes from global names only is
//! moved to the top level, so that it is computed once and not at every call.
//! Local functions without free variables move as well.
//!
//! Lambdas over nothing but the world run once as a rule, and are not counted
//! as functions here. Types may mention variables bound where the expression
//! was; nothing after this pass looks at them.
use crate::core::*;
use crate::prim::{Effect, Op};
use front::types::*;
use syntax::ast::List;

pub fn constants(c: &mut Core) {
    let n = c.exprs.len();
    let mut level = vec![0; c.vars.len()];
    for (v, _) in &c.tops {
        level[v.0 as usize] = u32::MAX;
    }
    let mut arity = vec![0; c.vars.len()];
    for (v, e) in &c.tops {
        arity[v.0 as usize] = params(c, *e);
    }
    for x in &c.ext {
        level[x.v.0 as usize] = u32::MAX;
        arity[x.v.0 as usize] = x.fact.arity;
    }
    let world = c.tys.con(c.h.known.world, &[]);
    let mut s = Go { level, arity, start: vec![0; n], low: vec![0; n], now: 1, world, lifted: vec![], new: vec![], c };
    let tops = s.c.tops.clone();
    for (_, e) in &tops {
        s.scan(*e);
    }
    for (i, (_, e)) in tops.iter().enumerate() {
        s.c.tops[i].1 = s.go(*e, false);
    }
    let new = std::mem::take(&mut s.new);
    s.c.tops.extend(new);
}

fn params(c: &Core, e: E) -> u32 {
    match c.at(e) {
        CE::TyLam(_, b) => params(c, b),
        CE::Lam(vs, _) => vs.len,
        _ => 0,
    }
}

struct Go<'a, 'b> {
    c: &'a mut Core<'b>,
    /// Local variables are numbered in the order of their binders.
    level: Vec<u32>,
    /// Parameters of global functions.
    arity: Vec<u32>,
    /// By expression: the first number for a binder inside, and the lowest
    /// number used. Everything used is bound inside if `low >= start`.
    start: Vec<u32>,
    low: Vec<u32>,
    now: u32,
    world: Ty,
    /// Join points that became global functions.
    lifted: Vec<(V, V)>,
    new: Vec<(V, E)>,
}

impl Go<'_, '_> {
    fn bind(&mut self, vs: List<V>) {
        for i in 0..vs.len as usize {
            let v = self.c.nth(vs, i);
            self.bind1(v);
        }
    }
    fn bind1(&mut self, v: V) {
        self.level[v.0 as usize] = self.now;
        self.now += 1;
    }
    fn scan(&mut self, e: E) -> u32 {
        let start = self.now;
        let mut low = match self.c.at(e) {
            CE::Var(v) | CE::Jump(v, ..) => self.level[v.0 as usize],
            // What has effects must happen where it is.
            CE::Prim(p, ..) => {
                let op = self.c.prims[p.0 as usize].op;
                if op == Op::World || op.effect() == Effect::Effect { 0 } else { u32::MAX }
            }
            _ => u32::MAX,
        };
        match self.c.at(e) {
            CE::Lam(vs, _) | CE::Rec(vs, ..) => self.bind(vs),
            CE::Let(v, ..) => self.bind1(v),
            CE::Join(j, vs, ..) => {
                self.bind1(j);
                self.bind(vs);
            }
            CE::Case(_, b, _, alts) => {
                self.bind1(b);
                for a in self.c.alts(alts).to_vec() {
                    self.bind(a.vars);
                }
            }
            _ => {}
        }
        let mut kids = Vec::new();
        self.c.children(e, &mut |x| kids.push(x));
        if let Some(vs) = self.functions(e) {
            let body = kids.pop().unwrap();
            let used = kids.drain(..).map(|x| self.scan(x)).min().unwrap_or(u32::MAX);
            if used >= start {
                for v in vs {
                    self.level[v.0 as usize] = u32::MAX;
                    self.c.vars[v.0 as usize].global = true;
                }
            } else {
                low = low.min(used);
            }
            kids.push(body);
        }
        for x in kids {
            low = low.min(self.scan(x));
        }
        self.start[e.0 as usize] = start;
        self.low[e.0 as usize] = low;
        low
    }
    /// The variables of a `let` that binds functions only.
    fn functions(&mut self, e: E) -> Option<Vec<V>> {
        let (vs, rs) = match self.c.at(e) {
            CE::Let(v, r, _) => (vec![v], vec![r]),
            CE::Rec(vs, rs, _) => (self.c.vec(vs), self.c.vec(rs)),
            _ => return None,
        };
        for (v, r) in vs.iter().zip(&rs) {
            self.arity[v.0 as usize] = params(self.c, *r);
            if self.arity[v.0 as usize] == 0 {
                return None;
            }
        }
        Some(vs)
    }
    fn closed(&self, e: E) -> bool {
        self.low[e.0 as usize] >= self.start[e.0 as usize]
    }

    /// Takes work to evaluate, and more than a list is worth that is cheaper
    /// to make again than to keep.
    fn work(&self, e: E) -> bool {
        match self.c.at(e) {
            CE::TyApp(f, _) => self.work(f),
            CE::App(f, l) => match self.head(f) {
                Some(f) if self.c.vars[f.0 as usize].global => {
                    l.len >= self.arity[f.0 as usize]
                        && !self.c.names.str(self.c.vars[f.0 as usize].name).starts_with("eft")
                }
                _ => true,
            },
            CE::Case(..) | CE::Let(..) | CE::Rec(..) | CE::Join(..) => true,
            _ => false,
        }
    }
    fn head(&self, f: E) -> Option<V> {
        match self.c.at(f) {
            CE::Var(v) => Some(v),
            CE::TyApp(f, _) => self.head(f),
            _ => None,
        }
    }
    fn global(&mut self, name: &str, t: Ty, rhs: E) -> V {
        let v = self.c.fresh(name, t);
        self.c.vars[v.0 as usize].global = true;
        self.new.push((v, rhs));
        v
    }

    fn list(&mut self, l: List<E>, lam: bool) -> List<E> {
        let v: Vec<E> = self.c.vec(l).into_iter().map(|e| self.go(e, lam)).collect();
        self.c.mk(&v)
    }
    fn many(&self, vs: List<V>) -> bool {
        self.c.list(vs).any(|v| self.c.vars[v.0 as usize].ty != self.world)
    }
    /// `lam`: inside a function that may be called often.
    fn go(&mut self, e: E, lam: bool) -> E {
        if lam && self.closed(e) && self.work(e) {
            let t = self.c.type_of(e);
            if self.c.rep(t) == Rep::Lifted {
                let rhs = self.go(e, false);
                let v = self.global("const", t, rhs);
                return self.c.var(v);
            }
        }
        let n = match self.c.at(e) {
            n @ (CE::Var(_) | CE::Lit(..)) => n,
            CE::App(f, l) => CE::App(self.go(f, lam), self.list(l, lam)),
            CE::TyApp(f, l) => CE::TyApp(self.go(f, lam), l),
            CE::Lam(vs, b) => {
                let lam = lam || self.many(vs);
                CE::Lam(vs, self.go(b, lam))
            }
            CE::TyLam(vs, b) => CE::TyLam(vs, self.go(b, lam)),
            CE::Con(k, tys, l) => {
                let strict = self.c.con_of(k).strict.clone();
                let args: Vec<E> = (self.c.vec(l).into_iter().enumerate())
                    // Strict fields hold values, not constants yet to compute.
                    .map(|(i, a)| self.go(a, lam && !strict.get(i).is_some_and(|s| *s)))
                    .collect();
                let atoms = args.iter().all(|a| matches!(self.c.at(*a), CE::Var(_) | CE::Lit(..)));
                let l = self.c.mk(&args);
                if lam && !args.is_empty() && atoms && self.closed(e) {
                    let t = self.c.type_of(e);
                    if self.c.rep(t) == Rep::Lifted {
                        let rhs = self.c.e(CE::Con(k, tys, l));
                        let v = self.global("const", t, rhs);
                        return self.c.var(v);
                    }
                }
                CE::Con(k, tys, l)
            }
            CE::Prim(p, tys, l) => CE::Prim(p, tys, self.list(l, lam)),
            CE::Let(v, r, b) if self.c.vars[v.0 as usize].global => {
                let r = self.go(r, false);
                self.new.push((v, r));
                return self.go(b, lam);
            }
            CE::Rec(vs, l, b) if self.c.vars[self.c.nth(vs, 0).0 as usize].global => {
                for (v, r) in self.c.vec(vs).into_iter().zip(self.c.vec(l)) {
                    let r = self.go(r, false);
                    self.new.push((v, r));
                }
                return self.go(b, lam);
            }
            CE::Let(v, a, b) => CE::Let(v, self.go(a, lam), self.go(b, lam)),
            CE::Rec(vs, l, b) => CE::Rec(vs, self.list(l, lam), self.go(b, lam)),
            CE::Case(s, b, t, alts) => {
                let s = self.go(s, lam);
                let mut out = self.c.alts(alts).to_vec();
                for a in &mut out {
                    a.body = self.go(a.body, lam);
                }
                CE::Case(s, b, t, self.c.mk_alts(&out))
            }
            CE::Join(j, vs, r, b, rec) => {
                if lam && !rec && self.worth_lifting(j, vs, r, b) {
                    return self.lift(j, vs, r, b);
                }
                let inner = lam || rec && self.many(vs);
                CE::Join(j, vs, self.go(r, inner), self.go(b, lam), rec)
            }
            CE::Jump(j, l, t) => {
                let l = self.list(l, lam);
                match self.lifted.iter().find(|x| x.0 == j) {
                    None => CE::Jump(j, l, t),
                    Some((_, f)) => {
                        let f = *f;
                        let constant = self.c.list(l).all(|a| match self.c.at(a) {
                            CE::Var(v) => self.c.vars[v.0 as usize].global,
                            CE::Lit(..) => true,
                            _ => false,
                        });
                        let f = self.c.var(f);
                        let call = CE::App(f, l);
                        if lam && constant {
                            let rhs = self.c.e(call);
                            let v = self.global("const", t, rhs);
                            return self.c.var(v);
                        }
                        call
                    }
                }
            }
        };
        self.c.e(n)
    }

    // ----- join points -----

    /// A join point that depends on nothing but its parameters, and that is
    /// reached with constants from somewhere, is a constant expression there.
    fn worth_lifting(&mut self, j: V, vs: List<V>, r: E, b: E) -> bool {
        if vs.len == 0 || !self.many(vs) || !self.work(r) {
            return false;
        }
        let t = self.c.type_of(r);
        // The parameters are numbered right after the join point itself.
        self.c.rep(t) == Rep::Lifted && self.low[r.0 as usize] > self.level[j.0 as usize] && self.constant_jump(j, b)
    }
    fn constant_jump(&self, j: V, e: E) -> bool {
        if let CE::Jump(k, l, _) = self.c.at(e) {
            if k == j {
                return self.c.list(l).all(|a| self.closed(a) && matches!(self.c.at(a), CE::Var(_) | CE::Lit(..) | CE::Con(..)));
            }
        }
        let mut found = false;
        self.c.children(e, &mut |x| found = found || self.constant_jump(j, x));
        found
    }
    fn lift(&mut self, j: V, vs: List<V>, r: E, b: E) -> E {
        let t = self.c.type_of(r);
        let ps: Vec<Ty> = self.c.list(vs).map(|v| self.c.vars[v.0 as usize].ty).collect();
        let t = self.c.tys.funcs(&ps, t);
        let r = self.go(r, true);
        let rhs = self.c.e(CE::Lam(vs, r));
        let f = self.global("join", t, rhs);
        self.lifted.push((j, f));
        self.go(b, true)
    }
}
