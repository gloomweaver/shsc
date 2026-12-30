//! Lambda lifting, after Graf and Peyton Jones, "Selective Lambda Lifting": a local function
//! becomes one at the top level that gets what it captured as further parameters, so that no
//! object is made for it. Only
//!
//! - functions whose every use is a call with all arguments,
//! - that fit into registers with the new parameters,
//! - that capture no function that is known where it is, as a call of it would become slower,
//! - and where no other object has to hold more, because it holds what the function captured
//!   in place of the function.
//!
//! This is the last pass, after `constants`: nothing looks at the types from here on.
use crate::core::*;
use syntax::ast::List;
use syntax::intern::{FxMap, FxSet};

/// Parameters that go in registers.
const REGISTERS: usize = 7;

/// A `let` with functions only.
struct Group {
    fs: Vec<V>,
    arity: Vec<usize>,
    /// Free variables, without the functions themselves.
    free: Vec<V>,
    escapes: bool,
}
#[derive(Default)]
struct Lift {
    groups: Vec<Group>,
    /// The group of a function.
    by_name: FxMap<V, usize>,
    /// What objects hold, apart from the functions in `groups` themselves.
    objects: Vec<Vec<V>>,
    /// What stands for a lifted function.
    takes: FxMap<V, Vec<V>>,
    new: Vec<(V, E)>,
}

pub fn lift(c: &mut Core) {
    let mut l = Lift::default();
    let tops = c.tops.clone();
    for (_, e) in &tops {
        // The functions at the top level are no objects that are made.
        let mut b = *e;
        while let CE::TyLam(_, x) | CE::Lam(_, x) = c.at(b) {
            b = x;
        }
        l.free(c, b);
    }
    // Which objects hold a function.
    let mut holds: FxMap<usize, Vec<usize>> = FxMap::default();
    for (i, o) in l.objects.iter().enumerate() {
        let mut gs: Vec<usize> = o.iter().filter_map(|v| l.by_name.get(v).copied()).collect();
        gs.sort_unstable();
        gs.dedup();
        for g in gs {
            holds.entry(g).or_default().push(i);
        }
    }
    // Those outside come first: what they take is known for the ones inside.
    for i in 0..l.groups.len() {
        let g = &l.groups[i];
        if g.escapes {
            continue;
        }
        let free = l.expand(&g.free);
        let most = g.arity.iter().max().unwrap() + free.len();
        let plain = |v: &V| !l.by_name.contains_key(v) && !matches!(c.var_rep(*v), Rep::Dict | Rep::Ret);
        if most > REGISTERS || !free.iter().all(plain) {
            continue;
        }
        let more = |o: &usize| {
            let has = l.expand(&l.objects[*o]);
            let own = g.fs.iter().filter(|f| has.contains(f)).count();
            free.iter().filter(|v| !has.contains(v)).count() > own
        };
        if holds.get(&i).is_some_and(|o| o.iter().any(more)) {
            continue;
        }
        for f in g.fs.clone() {
            l.takes.insert(f, free.clone());
        }
    }
    if l.takes.is_empty() {
        return;
    }
    for f in l.takes.keys() {
        c.vars[f.0 as usize].global = true;
    }
    for (i, (_, e)) in tops.iter().enumerate() {
        c.tops[i].1 = l.go(c, *e);
    }
    c.tops.append(&mut l.new);
}

impl Lift {
    /// With what they take in place of lifted functions.
    fn expand(&self, vs: &[V]) -> Vec<V> {
        let mut out: Vec<V> = Vec::new();
        for v in vs {
            match self.takes.get(v) {
                None => {
                    if !out.contains(v) {
                        out.push(*v);
                    }
                }
                Some(l) => l.iter().for_each(|w| {
                    if !out.contains(w) {
                        out.push(*w);
                    }
                }),
            }
        }
        out
    }

    /// The free variables of `e`, in order of their use; collects functions and objects.
    fn free(&mut self, c: &Core, e: E) -> Vec<V> {
        let mut out = Vec::new();
        let mut seen = FxSet::default();
        self.go_free(c, e, &mut out, &mut seen);
        out
    }
    fn add(out: &mut Vec<V>, seen: &mut FxSet<V>, vs: impl IntoIterator<Item = V>) {
        for v in vs {
            if seen.insert(v) {
                out.push(v);
            }
        }
    }
    fn without(out: &mut Vec<V>, seen: &mut FxSet<V>, vs: &[V]) {
        if vs.iter().any(|v| seen.contains(v)) {
            out.retain(|v| !vs.contains(v));
            vs.iter().for_each(|v| {
                seen.remove(v);
            });
        }
    }
    /// An argument or what a `let` binds: an object, unless it is a name.
    fn lazy(&mut self, c: &Core, e: E, out: &mut Vec<V>, seen: &mut FxSet<V>) {
        match c.at(e) {
            CE::Var(_) | CE::Lit(..) => self.go_free(c, e, out, seen),
            _ => {
                let vs = self.free(c, e);
                self.objects.push(vs.clone());
                Self::add(out, seen, vs);
            }
        }
    }
    fn go_free(&mut self, c: &Core, e: E, out: &mut Vec<V>, seen: &mut FxSet<V>) {
        match c.at(e) {
            CE::Var(v) => {
                if let Some(g) = self.by_name.get(&v) {
                    self.groups[*g].escapes = true;
                }
                if !c.vars[v.0 as usize].global {
                    Self::add(out, seen, [v]);
                }
            }
            CE::Lit(..) => {}
            CE::App(f, l) => {
                match c.at(f) {
                    CE::Var(v) => {
                        if let Some(g) = self.by_name.get(&v) {
                            let g = &mut self.groups[*g];
                            let i = g.fs.iter().position(|f| *f == v).unwrap();
                            g.escapes |= (l.len as usize) < g.arity[i];
                        }
                        if !c.vars[v.0 as usize].global {
                            Self::add(out, seen, [v]);
                        }
                    }
                    _ => self.go_free(c, f, out, seen),
                }
                for x in c.vec(l) {
                    self.lazy(c, x, out, seen);
                }
            }
            CE::Con(_, _, l) | CE::Prim(_, _, l) | CE::Jump(_, l, _) => {
                for x in c.vec(l) {
                    self.lazy(c, x, out, seen);
                }
            }
            CE::TyApp(f, _) | CE::TyLam(_, f) => self.go_free(c, f, out, seen),
            CE::Lam(vs, b) => {
                let vs = c.vec(vs);
                let mut free = self.free(c, b);
                free.retain(|v| !vs.contains(v));
                self.objects.push(free.clone());
                Self::add(out, seen, free);
            }
            CE::Let(v, r, b) => self.bind(c, vec![v], vec![r], b, out, seen),
            CE::Rec(vs, rs, b) => self.bind(c, c.vec(vs), c.vec(rs), b, out, seen),
            CE::Case(s, b, _, alts) => {
                self.go_free(c, s, out, seen);
                for a in c.alts(alts) {
                    let mut free = self.free(c, a.body);
                    let vs = c.vec(a.vars);
                    free.retain(|v| *v != b && !vs.contains(v));
                    Self::add(out, seen, free);
                }
            }
            CE::Join(_, vs, r, b, _) => {
                let vs = c.vec(vs);
                let mut free = self.free(c, r);
                free.retain(|v| !vs.contains(v));
                Self::add(out, seen, free);
                self.go_free(c, b, out, seen);
            }
        }
    }
    fn bind(&mut self, c: &Core, vs: Vec<V>, rs: Vec<E>, b: E, out: &mut Vec<V>, seen: &mut FxSet<V>) {
        let arity: Option<Vec<usize>> = rs.iter().map(|r| if let CE::Lam(ps, _) = c.at(*r) { Some(ps.len as usize) } else { None }).collect();
        let mut inside = Vec::new();
        let mut known = FxSet::default();
        if let Some(arity) = arity {
            let g = self.groups.len();
            for v in &vs {
                self.by_name.insert(*v, g);
            }
            self.groups.push(Group { fs: vs.clone(), arity, free: vec![], escapes: false });
            for r in rs {
                let CE::Lam(ps, body) = c.at(r) else { unreachable!() };
                let ps = c.vec(ps);
                let mut free = self.free(c, body);
                free.retain(|v| !ps.contains(v));
                Self::add(&mut inside, &mut known, free);
            }
            Self::without(&mut inside, &mut known, &vs);
            self.groups[g].free = inside.clone();
            // It is an object for the functions further out.
            self.objects.push(inside.clone());
        } else {
            for r in rs {
                self.lazy(c, r, &mut inside, &mut known);
            }
        }
        let mut rest = self.free(c, b);
        rest.retain(|v| !vs.contains(v));
        inside.retain(|v| !vs.contains(v));
        Self::add(out, seen, inside);
        Self::add(out, seen, rest);
    }

    fn list(&mut self, c: &mut Core, l: List<E>) -> List<E> {
        let v: Vec<E> = c.vec(l).into_iter().map(|x| self.go(c, x)).collect();
        c.mk(&v)
    }
    fn out(&mut self, c: &mut Core, f: V, r: E) {
        let CE::Lam(ps, b) = c.at(r) else { unreachable!() };
        let mut b = self.go(c, b);
        let mut all = Vec::new();
        for v in self.takes[&f].clone() {
            let Var { name, ty, .. } = c.vars[v.0 as usize];
            let w = c.new_var(name, ty);
            b = c.replace(b, v, w);
            all.push(w);
        }
        let ts: Vec<_> = all.iter().map(|v| c.vars[v.0 as usize].ty).collect();
        c.vars[f.0 as usize].ty = c.tys.funcs(&ts, c.vars[f.0 as usize].ty);
        all.extend(c.vec(ps));
        let l = c.mk(&all);
        let e = c.e(CE::Lam(l, b));
        self.new.push((f, e));
    }
    fn go(&mut self, c: &mut Core, e: E) -> E {
        let n = match c.at(e) {
            CE::Var(_) | CE::Lit(..) => return e,
            CE::App(f, l) => {
                let l = self.list(c, l);
                let takes = if let CE::Var(v) = c.at(f) { self.takes.get(&v).cloned() } else { None };
                match takes {
                    Some(vs) => {
                        let mut args: Vec<E> = vs.into_iter().map(|v| c.var(v)).collect();
                        args.extend(c.vec(l));
                        CE::App(f, c.mk(&args))
                    }
                    None => CE::App(self.go(c, f), l),
                }
            }
            CE::TyApp(f, l) => CE::TyApp(self.go(c, f), l),
            CE::Lam(vs, b) => CE::Lam(vs, self.go(c, b)),
            CE::TyLam(vs, b) => CE::TyLam(vs, self.go(c, b)),
            CE::Con(k, t, l) => CE::Con(k, t, self.list(c, l)),
            CE::Prim(k, t, l) => CE::Prim(k, t, self.list(c, l)),
            CE::Let(v, r, b) if self.takes.contains_key(&v) => {
                self.out(c, v, r);
                return self.go(c, b);
            }
            CE::Rec(vs, rs, b) if self.takes.contains_key(&c.nth(vs, 0)) => {
                for (v, r) in c.vec(vs).into_iter().zip(c.vec(rs)) {
                    self.out(c, v, r);
                }
                return self.go(c, b);
            }
            CE::Let(v, r, b) => CE::Let(v, self.go(c, r), self.go(c, b)),
            CE::Rec(vs, rs, b) => CE::Rec(vs, self.list(c, rs), self.go(c, b)),
            CE::Case(s, b, t, alts) => {
                let s = self.go(c, s);
                let mut out = c.alts(alts).to_vec();
                for a in &mut out {
                    a.body = self.go(c, a.body);
                }
                CE::Case(s, b, t, c.mk_alts(&out))
            }
            CE::Join(j, vs, r, b, rec) => CE::Join(j, vs, self.go(c, r), self.go(c, b), rec),
            CE::Jump(j, l, t) => CE::Jump(j, self.list(c, l), t),
        };
        c.e(n)
    }
}
