//! Specialisation by lambda sets, after Brandon, Driscoll, Dai, Berkow, Milano,
//! "Better Defunctionalization through Lambda Set Specialization", for sets of one
//! function: a function whose parameter is known at a call gets a copy that calls
//! that function directly and takes what it captures instead of a closure.
//! `f (\x -> x + n) xs` becomes `f' n xs`, and so do the calls of `f` in `f'`.
//!
//! Only functions at the top level are copied. Every variable has one binder before
//! this pass and after it.
use crate::core::*;
use front::types::*;
use syntax::ast::List;
use syntax::intern::{FxMap, FxSet};

mod locals;

/// The largest function that is copied, copies of one function, and variables that a
/// closure may capture.
const LARGEST: u32 = 200;
/// The same for functions with an `INLINE` pragma: ghc copies those of any size.
const PRAGMA: u32 = 1200;
const COPIES: usize = 12;
const CAPTURED: usize = 4;

struct Fun {
    tvs: Vec<TvId>,
    ps: Vec<V>,
    body: E,
    /// Parameters that are only called, or handed to such parameters.
    good: Vec<bool>,
    small: bool,
}
/// A global function and the first of its arguments.
#[derive(Clone)]
struct Known {
    f: V,
    tys: Vec<Ty>,
    args: Vec<V>,
}
type Key = (V, Vec<Ty>, Vec<Option<(V, Vec<Ty>)>>);

struct Spec<'a, 'b> {
    c: &'a mut Core<'b>,
    funs: FxMap<V, Fun>,
    known: FxMap<V, Known>,
    /// Functions bound by a `let`, and what they have become at the top level.
    local: FxMap<V, E>,
    lifted: FxMap<V, Option<Known>>,
    made: FxMap<Key, Option<V>>,
    applied: FxMap<Key, V>,
    count: FxMap<V, usize>,
    ren: FxMap<V, V>,
    tys: Vec<(TvId, Ty)>,
    tops: Vec<(V, E)>,
    todo: Vec<(V, E)>,
    budget: i64,
    all: bool,
}

/// True if there was something to do. `all`: otherwise only functions with an `INLINE` pragma,
/// which may rely on it: with `const` for a function that is not known, `unionWith` leaves
/// something to evaluate for each element, and that keeps both sets in memory.
pub fn lambdas(c: &mut Core, all: bool) -> bool {
    let tops = std::mem::take(&mut c.tops);
    let mut s = Spec {
        c,
        funs: FxMap::default(),
        known: FxMap::default(),
        local: FxMap::default(),
        lifted: FxMap::default(),
        made: FxMap::default(),
        applied: FxMap::default(),
        count: FxMap::default(),
        ren: FxMap::default(),
        tys: vec![],
        tops: vec![],
        todo: vec![],
        budget: 0,
        all,
    };
    let inside = s.all && locals::locals(&mut s, &tops);
    for (v, e) in &tops {
        s.learn(*v, *e);
    }
    s.budget = s.budget / 3 + 2000;
    // What other parts of the program show of theirs can be known, and copied, as well.
    let mut all = tops.clone();
    all.extend(s.c.ext.iter().filter_map(|x| Some((x.v, x.body?))));
    for (v, e) in &all[tops.len()..] {
        s.learn(*v, *e);
    }
    s.usable(&all);
    for (v, e) in tops {
        let e = s.walk(e);
        s.tops.push((v, e));
    }
    while let Some((v, e)) = s.todo.pop() {
        let e = s.walk(e);
        s.tops.push((v, e));
    }
    s.c.tops = std::mem::take(&mut s.tops);
    inside || s.made.values().any(|m| m.is_some())
}

impl Spec<'_, '_> {
    fn split(&self, e: E) -> (Vec<TvId>, Vec<V>, E) {
        let (mut tvs, mut b) = (vec![], e);
        if let CE::TyLam(vs, x) = self.c.at(b) {
            tvs = self.c.vec(vs);
            b = x;
        }
        match self.c.at(b) {
            CE::Lam(vs, x) => (tvs, self.c.vec(vs), x),
            _ => (tvs, vec![], b),
        }
    }
    fn size(&self, e: E, n: &mut u32) {
        if *n <= PRAGMA {
            *n += !matches!(self.c.at(e), CE::Var(_) | CE::Lit(..)) as u32;
            self.c.children(e, &mut |x| self.size(x, n));
        }
    }
    fn learn(&mut self, v: V, e: E) {
        let (tvs, ps, body) = self.split(e);
        let mut n = 0;
        self.size(body, &mut n);
        self.budget += n as i64;
        if ps.is_empty() {
            return;
        }
        let good = ps.iter().map(|p| self.is_fun(*p)).collect();
        self.funs.insert(v, Fun { tvs, ps, body, good, small: if self.c.vars[v.0 as usize].inline > 0 { n <= PRAGMA } else { self.all && n <= LARGEST } });
    }
    fn is_fun(&mut self, p: V) -> bool {
        let t = self.c.vars[p.0 as usize].ty;
        self.c.rep(t) == Rep::Lifted && self.c.as_fun(t).is_some()
    }

    // ----- which parameters -----

    fn usable(&mut self, tops: &[(V, E)]) {
        let mut names = FxMap::default();
        for (v, f) in &self.funs {
            for (i, p) in f.ps.iter().enumerate() {
                if f.good[i] {
                    names.insert(*p, (*v, i));
                }
            }
        }
        // Handed on to another parameter.
        let mut edges: Vec<((V, usize), (V, usize))> = Vec::new();
        let mut bad: Vec<(V, usize)> = Vec::new();
        for (v, _) in tops {
            if let Some(f) = self.funs.get(v) {
                if f.good.contains(&true) {
                    self.uses(f.body, &mut names, &mut edges, &mut bad);
                }
            }
        }
        while let Some((v, i)) = bad.pop() {
            let f = self.funs.get_mut(&v).unwrap();
            if std::mem::replace(&mut f.good[i], false) {
                bad.extend(edges.iter().filter(|e| e.1 == (v, i)).map(|e| e.0));
            }
        }
        for (from, to) in &edges {
            if !self.funs[&to.0].good[to.1] {
                bad.push(*from);
            }
        }
        while let Some((v, i)) = bad.pop() {
            let f = self.funs.get_mut(&v).unwrap();
            if std::mem::replace(&mut f.good[i], false) {
                bad.extend(edges.iter().filter(|e| e.1 == (v, i)).map(|e| e.0));
            }
        }
    }
    #[allow(clippy::type_complexity)]
    fn uses(
        &self,
        e: E,
        names: &mut FxMap<V, (V, usize)>,
        edges: &mut Vec<((V, usize), (V, usize))>,
        bad: &mut Vec<(V, usize)>,
    ) {
        match self.c.at(e) {
            CE::Var(v) => {
                if let Some(p) = names.get(&v) {
                    bad.push(*p);
                }
            }
            CE::App(f, l) => {
                let g = self.head(f);
                let to = g.and_then(|g| self.funs.get(&g).map(|f| (g, f)));
                if g.is_none_or(|g| !names.contains_key(&g)) {
                    self.uses(f, names, edges, bad);
                }
                for (i, x) in self.c.vec(l).into_iter().enumerate() {
                    if let CE::Var(v) = self.c.at(x) {
                        if let Some(p) = names.get(&v) {
                            match to {
                                Some((g, f)) if f.good.get(i) == Some(&true) && l.len as usize >= f.ps.len() => {
                                    edges.push((*p, (g, i)))
                                }
                                _ => bad.push(*p),
                            }
                            continue;
                        }
                    }
                    self.uses(x, names, edges, bad);
                }
            }
            CE::Case(s, b, _, alts) if alts.len == 1 && self.c.alts(alts)[0].con == AltCon::Default => {
                match self.c.at(s) {
                    CE::Var(v) if names.contains_key(&v) => {
                        let p = names[&v];
                        names.insert(b, p);
                    }
                    _ => self.uses(s, names, edges, bad),
                }
                self.uses(self.c.alts(alts)[0].body, names, edges, bad);
            }
            _ => {
                let mut kids = Vec::new();
                self.c.children(e, &mut |x| kids.push(x));
                kids.into_iter().for_each(|x| self.uses(x, names, edges, bad));
            }
        }
    }
    fn head(&self, mut f: E) -> Option<V> {
        while let CE::TyApp(g, _) = self.c.at(f) {
            f = g;
        }
        if let CE::Var(v) = self.c.at(f) {
            Some(v)
        } else {
            None
        }
    }

    // ----- what is known -----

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
    /// `x` as a global function with some arguments. New variables go to `lets`.
    fn resolve(&mut self, x: E, lets: &mut Vec<(V, E)>) -> Option<Known> {
        match self.c.at(x) {
            CE::Var(v) => {
                if let Some(k) = self.known.get(&v) {
                    return Some(k.clone());
                }
                if self.funs.contains_key(&v) {
                    return self.funs[&v].tvs.is_empty().then(|| Known { f: v, tys: vec![], args: vec![] });
                }
                if let Some(k) = self.lifted.get(&v) {
                    return k.clone();
                }
                let e = *self.local.get(&v)?;
                let k = self.lift(e);
                self.lifted.insert(v, k.clone());
                k
            }
            CE::Lam(..) => self.lift(x),
            CE::TyApp(f, l) => {
                let CE::Var(v) = self.c.at(f) else {
                    return None;
                };
                let f = self.funs.get(&v)?;
                let n = f.tvs.len();
                let tys: Vec<Ty> = self.c.vec(l).into_iter().map(|t| self.close(t)).collect();
                (n == tys.len()).then_some(Known { f: v, tys, args: vec![] })
            }
            CE::App(f, l) => {
                let mut k = self.resolve(f, lets)?;
                let n = self.funs.get(&k.f)?.ps.len();
                if k.args.len() + l.len as usize >= n || k.args.len() + l.len as usize > CAPTURED {
                    return None;
                }
                let l = self.c.vec(l);
                if let Some(k) = self.closed(&k, &l) {
                    return Some(k);
                }
                for x in &l {
                    if !matches!(self.c.at(*x), CE::Var(_)) {
                        let t = self.c.type_of(*x);
                        if self.c.rep(t) != Rep::Lifted {
                            return None;
                        }
                    }
                }
                for x in l {
                    if let CE::Var(v) = self.c.at(x) {
                        k.args.push(v);
                    } else {
                        let t = self.c.type_of(x);
                        let v = self.c.fresh("a", t);
                        lets.push((v, x));
                        k.args.push(v);
                    }
                }
                Some(k)
            }
            _ => None,
        }
    }
    /// A function applied to nothing but known functions, such as `const const`, as one that
    /// captures nothing: otherwise only the outer one would be known.
    fn closed(&mut self, k: &Known, l: &[E]) -> Option<Known> {
        if !k.args.is_empty() {
            return None;
        }
        let mut none = Vec::new();
        let mut args = Vec::new();
        for x in l {
            let head = if let CE::TyApp(f, _) = self.c.at(*x) { f } else { *x };
            if !matches!(self.c.at(head), CE::Var(_)) {
                return None;
            }
            args.push(self.resolve(*x, &mut none).filter(|a| a.args.is_empty())?);
        }
        let key: Key = (k.f, k.tys.clone(), args.iter().map(|a| Some((a.f, a.tys.clone()))).collect());
        if let Some(f) = self.applied.get(&key) {
            return Some(Known { f: *f, tys: vec![], args: vec![] });
        }
        let fun = &self.funs[&k.f];
        let sub: Vec<(TvId, Ty)> = fun.tvs.iter().copied().zip(k.tys.iter().copied()).collect();
        let mut ps = Vec::new();
        for p in fun.ps[l.len()..].to_vec() {
            let Var { name, ty, .. } = self.c.vars[p.0 as usize];
            let t = self.c.tys.subst(ty, &sub);
            let t = self.close(t);
            ps.push(self.c.new_var(name, t));
        }
        let mut all: Vec<E> = args.iter().map(|a| self.partial(a)).collect();
        for p in &ps {
            all.push(self.c.var(*p));
        }
        let f = self.partial(k);
        let body = self.c.app(f, &all);
        let f = self.global("lam", ps, body);
        self.applied.insert(key, f);
        Some(Known { f, tys: vec![], args: vec![] })
    }
    /// A function at the top level that takes what the one here captures as well.
    fn lift(&mut self, e: E) -> Option<Known> {
        let mut n = 0;
        self.size(e, &mut n);
        if n > LARGEST || self.budget < n as i64 {
            return None;
        }
        let (mut used, mut bound) = (Vec::new(), FxSet::default());
        self.free(e, &mut used, &mut bound);
        used.retain(|v| !bound.contains(v));
        // Functions that are known here are known there.
        let known: Vec<(V, Known)> = used.iter().filter_map(|v| self.known.get(v).map(|k| (*v, k.clone()))).collect();
        for (v, k) in &known {
            used.retain(|w| w != v);
            for a in &k.args {
                if !used.contains(a) {
                    used.push(*a);
                }
            }
        }
        if used.len() > CAPTURED {
            return None;
        }
        self.budget -= n as i64;
        self.ren.clear();
        self.tys.clear();
        let mut tvs = Vec::new();
        self.free_types(e, &mut tvs);
        let any = self.c.tys.any();
        self.tys = tvs.into_iter().map(|v| (v, any)).collect();
        let mut ps: Vec<V> = used.iter().map(|v| self.bind(*v)).collect();
        let mut lets = Vec::new();
        for (v, mut k) in known {
            let w = self.bind(v);
            k.args = k.args.iter().map(|a| self.ren[a]).collect();
            let e = self.partial(&k);
            lets.push((w, e));
            self.known.insert(w, k);
        }
        let CE::Lam(vs, b) = self.c.at(e) else { unreachable!() };
        let vs = self.c.vec(vs);
        for v in vs {
            ps.push(self.bind(v));
        }
        let mut body = self.copy(b);
        for (v, e) in lets {
            body = self.c.e(CE::Let(v, e, body));
        }
        let f = self.global("lam", ps, body);
        Some(Known { f, tys: vec![], args: used })
    }
    fn global(&mut self, name: &str, ps: Vec<V>, body: E) -> V {
        let ts: Vec<Ty> = ps.iter().map(|v| self.c.vars[v.0 as usize].ty).collect();
        let r = self.c.type_of(body);
        let t = self.c.tys.funcs(&ts, r);
        let f = self.c.fresh(name, t);
        self.c.vars[f.0 as usize].global = true;
        let l = self.c.mk(&ps);
        let e = self.c.e(CE::Lam(l, body));
        self.funs.insert(f, Fun { tvs: vec![], good: vec![false; ps.len()], ps, body, small: false });
        self.todo.push((f, e));
        f
    }
    fn free(&self, e: E, used: &mut Vec<V>, bound: &mut FxSet<V>) {
        match self.c.at(e) {
            CE::Var(v) => {
                if !self.c.vars[v.0 as usize].global && !used.contains(&v) {
                    used.push(v);
                }
            }
            CE::Lam(vs, _) => bound.extend(self.c.list(vs)),
            CE::Let(v, ..) => {
                bound.insert(v);
            }
            CE::Rec(vs, ..) => bound.extend(self.c.list(vs)),
            CE::Case(_, b, _, alts) => {
                bound.insert(b);
                for a in self.c.alts(alts) {
                    bound.extend(self.c.list(a.vars));
                }
            }
            CE::Join(_, vs, ..) => bound.extend(self.c.list(vs)),
            _ => {}
        }
        self.c.children(e, &mut |x| self.free(x, used, bound));
    }
    /// Every type variable, also those that are bound inside: copying keeps their binders.
    fn free_types(&self, e: E, out: &mut Vec<TvId>) {
        let list = |l: List<Ty>, out: &mut Vec<TvId>| self.c.list(l).for_each(|t| self.c.tys.free_vars(t, out));
        let var = |v: V, out: &mut Vec<TvId>| self.c.tys.free_vars(self.c.vars[v.0 as usize].ty, out);
        match self.c.at(e) {
            CE::Var(v) if !self.c.vars[v.0 as usize].global => var(v, out),
            CE::Lit(_, t) | CE::Jump(_, _, t) => self.c.tys.free_vars(t, out),
            CE::TyApp(_, l) | CE::Con(_, l, _) | CE::Prim(_, l, _) => list(l, out),
            CE::Lam(vs, _) | CE::Rec(vs, ..) => self.c.list(vs).for_each(|v| var(v, out)),
            CE::Join(j, vs, ..) => {
                var(j, out);
                self.c.list(vs).for_each(|v| var(v, out));
            }
            CE::Let(v, ..) => var(v, out),
            CE::Case(_, b, t, alts) => {
                self.c.tys.free_vars(t, out);
                var(b, out);
                for a in self.c.alts(alts) {
                    self.c.list(a.vars).for_each(|v| var(v, out));
                }
            }
            _ => {}
        }
        self.c.children(e, &mut |x| self.free_types(x, out));
        match self.c.at(e) {
            CE::TyLam(vs, _) => {
                let vs = self.c.vec(vs);
                out.retain(|v| !vs.contains(v));
            }
            CE::Case(_, _, _, alts) => {
                let vs: Vec<TvId> = self.c.alts(alts).iter().flat_map(|a| self.c.vec(a.tvs)).collect();
                out.retain(|v| !vs.contains(v));
            }
            _ => {}
        }
    }

    // ----- copies -----

    /// How many parameters the function has that `e` gives without doing any work.
    fn gives(&self, mut e: E) -> usize {
        let mut funs: FxMap<V, usize> = FxMap::default();
        let params = |e: E| if let CE::Lam(vs, _) = self.c.at(e) { Some(vs.len as usize) } else { None };
        loop {
            match self.c.at(e) {
                CE::Let(v, r, b) => {
                    let Some(n) = params(r) else { return 0 };
                    funs.insert(v, n);
                    e = b;
                }
                CE::Rec(vs, rs, b) => {
                    for (v, r) in self.c.list(vs).zip(self.c.list(rs)) {
                        let Some(n) = params(r) else { return 0 };
                        funs.insert(v, n);
                    }
                    e = b;
                }
                CE::Var(v) => return funs.get(&v).copied().unwrap_or(0),
                CE::App(f, l) if self.c.list(l).all(|x| matches!(self.c.at(x), CE::Var(_) | CE::Lit(..))) => {
                    let CE::Var(v) = self.c.at(f) else { return 0 };
                    return funs.get(&v).map_or(0, |n| n.saturating_sub(l.len as usize));
                }
                _ => return params(e).unwrap_or(0),
            }
        }
    }
    /// The copy of `g` for these functions.
    fn make(&mut self, g: V, tys: Vec<Ty>, ks: &[Option<Known>]) -> Option<V> {
        let key: Key = (g, tys.clone(), ks.iter().map(|k| k.as_ref().map(|k| (k.f, k.tys.clone()))).collect());
        if let Some(w) = self.made.get(&key) {
            return *w;
        }
        let f = &self.funs[&g];
        let (ps, body, tvs) = (f.ps.clone(), f.body, f.tvs.clone());
        let mut n = 0;
        self.size(body, &mut n);
        let count = self.count.entry(g).or_default();
        if *count >= COPIES || self.budget < n as i64 {
            self.made.insert(key, None);
            return None;
        }
        *count += 1;
        self.budget -= n as i64;
        self.ren.clear();
        self.tys = tvs.into_iter().zip(tys).collect();
        let mut params = Vec::new();
        let mut lets = Vec::new();
        for (p, k) in ps.iter().zip(ks) {
            let v = self.bind(*p);
            let Some(k) = k else {
                params.push(v);
                continue;
            };
            let mut args = Vec::new();
            // The types that the function gives them: other calls that share this copy may
            // have variables of other types.
            let known = &self.funs[&k.f];
            let ts: Vec<Ty> = known.ps.iter().map(|p| self.c.vars[p.0 as usize].ty).collect();
            let sub: Vec<(TvId, Ty)> = known.tvs.iter().copied().zip(k.tys.iter().copied()).collect();
            for (a, t) in k.args.iter().zip(ts) {
                let t = self.c.tys.subst(t, &sub);
                let t = self.close(t);
                args.push(self.c.new_var(self.c.vars[a.0 as usize].name, t));
            }
            params.extend(&args);
            let k = Known { args, ..k.clone() };
            let e = self.partial(&k);
            lets.push((v, e));
            self.known.insert(v, k);
        }
        let mut body = self.copy(body);
        // Nothing of its own is left to take, so it takes what the call gives to its result.
        for _ in ps.len()..if params.is_empty() { ks.len() } else { 0 } {
            let t = self.c.type_of(body);
            let Some((t, _)) = self.c.as_fun(t) else { break };
            let v = self.c.fresh("x", t);
            params.push(v);
            let x = self.c.var(v);
            body = self.c.app(body, &[x]);
        }
        if params.is_empty() {
            self.made.insert(key, None);
            return None;
        }
        for (v, e) in lets.into_iter().rev() {
            body = self.c.e(CE::Let(v, e, body));
        }
        let name = self.c.names.str(self.c.vars[g.0 as usize].name).to_string();
        let w = self.global(&name, params, body);
        self.c.vars[w.0 as usize].own = self.c.vars[g.0 as usize].own;
        self.made.insert(key, Some(w));
        Some(w)
    }
    fn partial(&mut self, k: &Known) -> E {
        let f = self.c.var(k.f);
        let f = self.c.ty_app(f, &k.tys);
        let args: Vec<E> = k.args.iter().map(|v| self.c.var(*v)).collect();
        self.c.app(f, &args)
    }

    // ----- calls -----

    fn list(&mut self, l: List<E>) -> List<E> {
        let v: Vec<E> = self.c.vec(l).into_iter().map(|x| self.walk(x)).collect();
        self.c.mk(&v)
    }
    fn call(&mut self, f: E, l: List<E>) -> Option<E> {
        let g = self.head(f)?;
        if let Some(k) = self.known.get(&g).cloned() {
            // Called directly.
            let args = self.list(l);
            let args = self.c.vec(args);
            let h = self.partial(&k);
            let e = self.c.app(h, &args);
            return Some(e);
        }
        let fun = self.funs.get(&g)?;
        let n = fun.ps.len();
        if !fun.small || (l.len as usize) < n || !fun.good.contains(&true) {
            return None;
        }
        let good = fun.good.clone();
        let nt = fun.tvs.len();
        let tys = match self.c.at(f) {
            CE::TyApp(h, l) if matches!(self.c.at(h), CE::Var(_)) => self.c.vec(l),
            CE::Var(_) => vec![],
            _ => return None,
        };
        if tys.len() != nt {
            return None;
        }
        let args = self.c.vec(l);
        let mut lets = Vec::new();
        let mut ks: Vec<Option<Known>> =
            (0..n).map(|i| if good[i] { self.resolve(args[i], &mut lets) } else { None }).collect();
        if ks.iter().all(|k| k.is_none()) {
            return None;
        }
        let tys = tys.into_iter().map(|t| self.close(t)).collect();
        if ks.iter().all(|k| k.as_ref().is_some_and(|k| k.args.is_empty())) {
            // If it only gives a function, no work is done more than once by asking for all.
            let all = self.gives(self.funs[&g].body);
            ks.resize(args.len().max(n + all), None);
        }
        let w = self.make(g, tys, &ks)?;
        let mut out = Vec::new();
        for (i, x) in args.iter().enumerate() {
            match ks.get(i) {
                Some(Some(k)) => {
                    for a in &k.args {
                        out.push(self.c.var(*a));
                    }
                }
                _ => out.push(self.walk(*x)),
            }
        }
        let w = self.c.var(w);
        let mut e = self.c.app(w, &out);
        for (v, x) in lets.into_iter().rev() {
            let x = self.walk(x);
            e = self.c.e(CE::Let(v, x, e));
        }
        Some(e)
    }
    fn walk(&mut self, e: E) -> E {
        let n = match self.c.at(e) {
            CE::Var(_) | CE::Lit(..) => return e,
            CE::App(f, l) => {
                if let Some(e) = self.call(f, l) {
                    return e;
                }
                CE::App(self.walk(f), self.list(l))
            }
            CE::TyApp(f, l) => CE::TyApp(self.walk(f), l),
            CE::Lam(vs, b) => CE::Lam(vs, self.walk(b)),
            CE::TyLam(vs, b) => CE::TyLam(vs, self.walk(b)),
            CE::Con(k, t, l) => CE::Con(k, t, self.list(l)),
            CE::Prim(k, t, l) => CE::Prim(k, t, self.list(l)),
            CE::Let(v, r, b) => {
                if matches!(self.c.at(r), CE::Lam(..)) {
                    self.local.insert(v, r);
                }
                let r = self.walk(r);
                CE::Let(v, r, self.walk(b))
            }
            CE::Rec(vs, rs, b) => CE::Rec(vs, self.list(rs), self.walk(b)),
            CE::Case(s, b, t, alts) => {
                if let CE::Var(v) = self.c.at(s) {
                    if let Some(k) = self.known.get(&v).cloned() {
                        self.known.insert(b, k);
                    }
                }
                let s = self.walk(s);
                let mut out = self.c.alts(alts).to_vec();
                for a in &mut out {
                    a.body = self.walk(a.body);
                }
                CE::Case(s, b, t, self.c.mk_alts(&out))
            }
            CE::Join(j, vs, r, b, rec) => CE::Join(j, vs, self.walk(r), self.walk(b), rec),
            CE::Jump(j, l, t) => CE::Jump(j, self.list(l), t),
        };
        self.c.e(n)
    }

    // ----- copying -----

    fn ty(&mut self, t: Ty) -> Ty {
        if self.tys.is_empty() {
            t
        } else {
            self.c.tys.subst(t, &self.tys)
        }
    }
    fn ty_list(&mut self, l: List<Ty>) -> List<Ty> {
        let v: Vec<Ty> = self.c.vec(l).into_iter().map(|t| self.ty(t)).collect();
        self.c.mk_tys(&v)
    }
    fn bind(&mut self, v: V) -> V {
        let var = self.c.vars[v.0 as usize];
        let t = self.ty(var.ty);
        let w = self.c.new_var(var.name, t);
        self.c.vars[w.0 as usize].inline = var.inline;
        self.ren.insert(v, w);
        w
    }
    fn bind_all(&mut self, l: List<V>) -> List<V> {
        let v: Vec<V> = self.c.vec(l).into_iter().map(|v| self.bind(v)).collect();
        self.c.mk(&v)
    }
    fn copies(&mut self, l: List<E>) -> List<E> {
        let v: Vec<E> = self.c.vec(l).into_iter().map(|x| self.copy(x)).collect();
        self.c.mk(&v)
    }
    fn copy(&mut self, e: E) -> E {
        let to = |s: &Self, v: V| s.ren.get(&v).copied().unwrap_or(v);
        let n = match self.c.at(e) {
            CE::Var(v) => CE::Var(to(self, v)),
            CE::Lit(l, t) => CE::Lit(l, self.ty(t)),
            CE::App(f, l) => CE::App(self.copy(f), self.copies(l)),
            CE::TyApp(f, l) => CE::TyApp(self.copy(f), self.ty_list(l)),
            CE::Lam(vs, b) => CE::Lam(self.bind_all(vs), self.copy(b)),
            CE::TyLam(vs, b) => CE::TyLam(vs, self.copy(b)),
            CE::Con(k, t, l) => CE::Con(k, self.ty_list(t), self.copies(l)),
            CE::Prim(k, t, l) => CE::Prim(k, self.ty_list(t), self.copies(l)),
            CE::Let(v, r, b) => {
                let r = self.copy(r);
                CE::Let(self.bind(v), r, self.copy(b))
            }
            CE::Rec(vs, rs, b) => CE::Rec(self.bind_all(vs), self.copies(rs), self.copy(b)),
            CE::Case(s, b, t, alts) => {
                let s = self.copy(s);
                let (b, t) = (self.bind(b), self.ty(t));
                let mut out = self.c.alts(alts).to_vec();
                for a in &mut out {
                    a.vars = self.bind_all(a.vars);
                    a.body = self.copy(a.body);
                }
                CE::Case(s, b, t, self.c.mk_alts(&out))
            }
            CE::Join(j, vs, r, b, rec) => {
                let j = self.bind(j);
                CE::Join(j, self.bind_all(vs), self.copy(r), self.copy(b), rec)
            }
            CE::Jump(j, l, t) => CE::Jump(to(self, j), self.copies(l), self.ty(t)),
        };
        self.c.e(n)
    }
}
