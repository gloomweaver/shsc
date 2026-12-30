//! The same for functions that are bound by a `let`, which need no copy: if every call gives
//! the same small function for a parameter, apart from what that function captures, then the
//! calls give what it captures, and the function is built inside, where it is called.
//! `let f = \g x -> .. g x .. in .. f (\y -> K a y) 1 .. f (\y -> K b y) 2` becomes
//! `let f = \c x -> .. K c x .. in .. f a 1 .. f b 2`.
//! Parsers in continuation style that are joined with `<$>` and `<*>` consist of this.
use super::*;
use crate::simplify::Same;

/// The largest function that is moved.
const MOVED: u32 = 12;
/// Parameters that a function may end up with.
const PARAMS: usize = 10;

struct Local {
    f: V,
    /// The lambda.
    rhs: E,
    ps: Vec<V>,
    calls: Vec<E>,
    /// It is more than called, or not with all arguments.
    escapes: bool,
}
#[derive(Default)]
struct Found {
    funs: Vec<Local>,
    by_name: FxMap<V, usize>,
    /// Which parameter of which function.
    params: FxMap<V, (usize, usize)>,
    /// Parameters that are called, that go to a parameter of a local function, and those that
    /// are used in other ways.
    called: FxSet<V>,
    handed: Vec<(V, V, usize)>,
    kept: FxSet<V>,
    alias: FxMap<V, V>,
    /// Small functions under a name.
    small: FxMap<V, E>,
    /// The order of binders, those outside first.
    place: FxMap<V, u32>,
    ty_place: FxMap<TvId, u32>,
    now: u32,
}

/// True if there was something to do.
pub(super) fn locals(s: &mut Spec, tops: &[(V, E)]) -> bool {
    let mut a = Found::default();
    let arity: FxMap<V, usize> = tops.iter().map(|(v, e)| (*v, s.split(*e).1.len())).collect();
    for (_, e) in tops {
        s.look(*e, &mut a);
    }
    // What a parameter is handed to is bound further out.
    let mut wanted = a.called.clone();
    let mut handed = std::mem::take(&mut a.handed);
    handed.sort_by_key(|(_, f, _)| a.place[f]);
    for (p, f, i) in handed {
        let g = &a.funs[a.by_name[&f]];
        if g.ps.get(i).is_some_and(|q| wanted.contains(q) && !a.kept.contains(q)) && !g.escapes {
            wanted.insert(p);
        } else {
            a.kept.insert(p);
        }
    }
    let mut done = false;
    // Inner functions first: they may hand on what they get.
    for k in (0..a.funs.len()).rev() {
        for i in (0..a.funs[k].ps.len()).rev() {
            let p = a.funs[k].ps[i];
            if !a.funs[k].escapes && !a.funs[k].calls.is_empty() && wanted.contains(&p) && !a.kept.contains(&p) {
                done |= s.inside(&mut a, k, i, &arity);
            }
        }
    }
    done
}

impl Spec<'_, '_> {
    fn look(&mut self, e: E, a: &mut Found) {
        a.now += 1;
        let now = a.now;
        match self.c.at(e) {
            CE::Var(v) => {
                let v = a.alias.get(&v).copied().unwrap_or(v);
                a.kept.insert(v);
                if let Some(k) = a.by_name.get(&v) {
                    a.funs[*k].escapes = true;
                }
                return;
            }
            CE::App(f, l) => {
                let mut to = None;
                if let CE::Var(g) = self.c.at(f) {
                    let g = a.alias.get(&g).copied().unwrap_or(g);
                    if let Some(k) = a.by_name.get(&g) {
                        let h = &mut a.funs[*k];
                        h.calls.push(e);
                        h.escapes |= (l.len as usize) < h.ps.len();
                        to = Some(g);
                    }
                    a.called.insert(g);
                } else {
                    self.look(f, a);
                }
                for (i, x) in self.c.vec(l).into_iter().enumerate() {
                    match (self.c.at(x), to) {
                        (CE::Var(v), Some(g)) if a.params.contains_key(&v) => a.handed.push((v, g, i)),
                        _ => self.look(x, a),
                    }
                }
                return;
            }
            CE::Let(v, r, _) => {
                a.place.insert(v, now);
                if let CE::Lam(vs, _) = self.c.at(r) {
                    let ps = self.c.vec(vs);
                    for (i, p) in ps.iter().enumerate() {
                        if self.is_fun(*p) {
                            a.params.insert(*p, (a.funs.len(), i));
                        }
                    }
                    a.by_name.insert(v, a.funs.len());
                    a.funs.push(Local { f: v, rhs: r, ps, calls: vec![], escapes: false });
                    if self.few(r) {
                        a.small.insert(v, r);
                    }
                }
            }
            CE::Lam(vs, _) | CE::Rec(vs, ..) => a.place.extend(self.c.list(vs).map(|v| (v, now))),
            CE::TyLam(vs, _) => a.ty_place.extend(self.c.list(vs).map(|v| (v, now))),
            CE::Join(_, vs, ..) => a.place.extend(self.c.list(vs).map(|v| (v, now))),
            CE::Case(s, b, _, alts) => {
                a.place.insert(b, now);
                for x in self.c.alts(alts) {
                    a.place.extend(self.c.list(x.vars).map(|v| (v, now)));
                    a.ty_place.extend(self.c.list(x.tvs).map(|v| (v, now)));
                }
                if let CE::Var(v) = self.c.at(s) {
                    if a.params.contains_key(&v) {
                        // Evaluated, and used under another name.
                        a.alias.insert(b, v);
                        for x in self.c.alts(alts).to_vec() {
                            self.look(x.body, a);
                        }
                        return;
                    }
                }
            }
            _ => {}
        }
        let mut kids = Vec::new();
        self.c.children(e, &mut |x| kids.push(x));
        kids.into_iter().for_each(|x| self.look(x, a));
    }
    fn few(&self, e: E) -> bool {
        let mut n = 0;
        self.size(e, &mut n);
        n <= MOVED
    }
    /// The function that an argument is, if making it takes no work.
    fn given(&self, x: E, a: &Found, arity: &FxMap<V, usize>) -> Option<E> {
        match self.c.at(x) {
            CE::Var(v) if self.c.vars[v.0 as usize].global => arity.get(&v).is_some_and(|n| *n > 0).then_some(x),
            CE::Var(v) => a.small.get(&v).copied(),
            CE::Lam(..) => self.few(x).then_some(x),
            CE::App(f, l) => {
                let atoms = self.c.list(l).all(|x| matches!(self.c.at(x), CE::Var(_) | CE::Lit(..)));
                (atoms && arity.get(&self.head(f)?).is_some_and(|n| *n > l.len as usize)).then_some(x)
            }
            _ => None,
        }
    }
    fn captured(&self, e: E) -> Vec<V> {
        let (mut used, mut bound) = (Vec::new(), FxSet::default());
        self.free(e, &mut used, &mut bound);
        used.retain(|v| !bound.contains(v));
        used
    }
    /// Builds parameter `i` of function `k` inside, if all calls agree.
    fn inside(&mut self, a: &mut Found, k: usize, i: usize, arity: &FxMap<V, usize>) -> bool {
        let Local { f, rhs, ps, calls, .. } = &a.funs[k];
        let (f, rhs, mut ps, mut calls) = (*f, *rhs, ps.clone(), calls.clone());
        calls.sort_unstable_by_key(|e| e.0);
        calls.dedup();
        let place = a.place[&f];
        let arg = |s: &Self, e: E| match s.c.at(e) {
            CE::App(_, l) => s.c.nth(l, i),
            _ => unreachable!(),
        };
        let Some(first) = self.given(arg(self, calls[0]), a, arity) else { return false };
        let takes = self.captured(first);
        let mut all = vec![takes.clone()];
        for e in &calls[1..] {
            let Some(x) = self.given(arg(self, *e), a, arity) else { return false };
            let xs = self.captured(x);
            if xs.len() != takes.len() || takes.iter().zip(&xs).any(|(v, w)| self.c.vars[v.0 as usize].ty != self.c.vars[w.0 as usize].ty) {
                return false;
            }
            let mut names = takes.iter().copied().zip(xs.iter().copied()).collect();
            if !(Same { c: self.c, names: &mut names }).go(first, x) {
                return false;
            }
            all.push(xs);
        }
        // Types that are only known further in.
        let mut tvs = Vec::new();
        self.free_types(first, &mut tvs);
        if tvs.iter().any(|t| a.ty_place.get(t).is_some_and(|p| *p >= place)) {
            return false;
        }
        // What is the same everywhere and known to the function needs no parameter.
        let given: Vec<usize> =
            (0..takes.len()).filter(|j| a.place.get(&takes[*j]).is_none_or(|p| *p >= place) || all.iter().any(|x| x[*j] != takes[*j])).collect();
        if given.len() > CAPTURED || ps.len() - 1 + given.len() > PARAMS || ps.len() + given.len() == 1 {
            return false;
        }
        for x in &all {
            for j in &given {
                // It is handed on now, and so has to stay as it is.
                a.kept.insert(x[*j]);
                if let Some(h) = a.by_name.get(&x[*j]) {
                    a.funs[*h].escapes = true;
                }
            }
        }
        self.ren.clear();
        self.tys.clear();
        let p = ps[i];
        let new: Vec<V> = given.iter().map(|j| self.bind(takes[*j])).collect();
        for v in &new {
            a.place.insert(*v, a.place[&p]);
        }
        let own = self.copy(first);
        self.note(own, a);
        if matches!(self.c.at(own), CE::Lam(..)) {
            a.small.insert(p, own);
        }
        let CE::Lam(_, body) = self.c.at(rhs) else { unreachable!() };
        let result = self.c.type_of(body);
        let body = self.c.e(CE::Let(p, own, body));
        ps.splice(i..i + 1, new);
        let l = self.c.mk(&ps);
        self.c.set(rhs, CE::Lam(l, body));
        let ts: Vec<Ty> = ps.iter().map(|v| self.c.vars[v.0 as usize].ty).collect();
        self.c.vars[f.0 as usize].ty = self.c.tys.funcs(&ts, result);
        a.small.remove(&f);
        a.funs[k].ps = ps;
        for (e, x) in calls.iter().zip(all) {
            let CE::App(g, l) = self.c.at(*e) else { unreachable!() };
            let mut l = self.c.vec(l);
            let xs: Vec<E> = given.iter().map(|j| self.c.var(x[*j])).collect();
            l.splice(i..i + 1, xs);
            let l = self.c.mk(&l);
            self.c.set(*e, CE::App(g, l));
        }
        true
    }
    /// Calls in a copy.
    fn note(&self, e: E, a: &mut Found) {
        if let CE::App(f, _) = self.c.at(e) {
            if let CE::Var(g) = self.c.at(f) {
                if let Some(k) = a.by_name.get(&g) {
                    a.funs[*k].calls.push(e);
                }
            }
        }
        self.c.children(e, &mut |x| self.note(x, a));
    }
}
