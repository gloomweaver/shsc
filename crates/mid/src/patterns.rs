//! Call-pattern specialisation, after Peyton Jones, "Call-pattern Specialisation
//! for Haskell Programs". A loop that takes a value apart and calls itself with
//! one that it has just built gets a copy for that shape, which takes the fields:
//! `go (a, b) n = .. go (a + 1, b) (n - 1)` becomes `go' a b n`.
//!
//! Only functions that call themselves are looked at, local ones and those at the
//! top level. Every variable has one binder before this pass and after it.
use crate::core::*;
use crate::occur;
use crate::prim::Effect;
use front::types::*;
use syntax::ast::List;
use syntax::intern::{FxMap, FxSet};

/// What an argument looks like.
#[derive(Clone, PartialEq, Debug)]
enum Pat {
    Any,
    Con(ConId, Vec<Pat>),
}
impl Pat {
    fn covers(&self, p: &Pat) -> bool {
        match (self, p) {
            (Pat::Any, _) => true,
            (Pat::Con(a, xs), Pat::Con(b, ys)) => a == b && xs.iter().zip(ys).all(|(x, y)| x.covers(y)),
            _ => false,
        }
    }
}

struct Copy {
    var: V,
    pats: Vec<Pat>,
    params: Vec<V>,
    /// Bindings that build the original parameters.
    lets: Vec<(V, E)>,
    body: E,
}

/// The function that is being specialised.
struct Group {
    f: V,
    tvs: List<TvId>,
    ps: Vec<V>,
    body: E,
    result: Ty,
    join: bool,
    copies: Vec<Copy>,
    /// Copies may be added.
    open: bool,
    /// Which of them, plus one, the code that was last rewritten calls; 0 is the original.
    calls: Vec<u32>,
}

const COPIES: usize = 4;
const LARGEST: u32 = 200;
const DEPTH: u32 = 3;

struct Spec<'a, 'b> {
    c: &'a mut Core<'b>,
    /// Variables that hold a constructor with these fields.
    known: FxMap<V, (ConId, Vec<V>)>,
    /// Where a variable is taken apart: constructors and what the fields are called.
    cases: FxMap<V, Vec<(ConId, Vec<V>)>>,
    /// `b` for `v` in `case v of b`.
    alias: FxMap<V, V>,
    /// Used other than to be taken apart.
    whole: FxSet<V>,
    ren: FxMap<V, V>,
    groups: Vec<Group>,
    found: bool,
}

/// True if there was something to do.
pub fn patterns(c: &mut Core) -> bool {
    let mut s = Spec {
        c,
        known: FxMap::default(),
        cases: FxMap::default(),
        alias: FxMap::default(),
        whole: FxSet::default(),
        ren: FxMap::default(),
        groups: vec![],
        found: false,
    };
    let mut tops = Vec::new();
    let mut done = Vec::new();
    for (v, e) in std::mem::take(&mut s.c.tops) {
        let e = s.walk(e);
        let (tvs, ps, body) = s.split(e);
        if ps.is_empty() || !s.mentions(body, v) {
            tops.push((v, e));
            continue;
        }
        match s.specialise(v, tvs, ps.clone(), body, false) {
            None => tops.push((v, e)),
            Some((body, g)) => {
                let e = s.function(tvs, &ps, body);
                tops.push((v, e));
                for k in &g.copies {
                    s.c.vars[k.var.0 as usize].global = true;
                    let e = s.copy_rhs(tvs, k);
                    tops.push((k.var, e));
                }
                done.push(Group { open: false, ..g });
            }
        }
    }
    // Calls from elsewhere.
    for g in done {
        for (_, e) in &mut tops {
            if s.mentions(*e, g.f) {
                s.groups.push(Group { copies: vec![], calls: vec![], ps: g.ps.clone(), ..g });
                let group = s.groups.last_mut().unwrap();
                group.copies = g
                    .copies
                    .iter()
                    .map(|k| Copy { pats: k.pats.clone(), params: vec![], lets: vec![], ..*k })
                    .collect();
                *e = s.redirect(*e);
                s.groups.pop();
            }
        }
    }
    s.c.tops = tops;
    s.found
}

impl Spec<'_, '_> {
    fn split(&self, e: E) -> (List<TvId>, Vec<V>, E) {
        let (mut tvs, mut b) = (List::new(0, 0), e);
        if let CE::TyLam(vs, x) = self.c.at(b) {
            tvs = vs;
            b = x;
        }
        match self.c.at(b) {
            CE::Lam(vs, x) => (tvs, self.c.vec(vs), x),
            _ => (tvs, vec![], b),
        }
    }
    fn function(&mut self, tvs: List<TvId>, ps: &[V], body: E) -> E {
        let l = self.c.mk(ps);
        let e = self.c.e(CE::Lam(l, body));
        if tvs.len > 0 {
            self.c.e(CE::TyLam(tvs, e))
        } else {
            e
        }
    }
    fn wrapped(&mut self, k: &Copy) -> E {
        k.lets.iter().rev().fold(k.body, |b, (v, x)| self.c.e(CE::Let(*v, *x, b)))
    }
    fn copy_rhs(&mut self, tvs: List<TvId>, k: &Copy) -> E {
        let b = self.wrapped(k);
        self.function(tvs, &k.params, b)
    }
    fn mentions(&self, e: E, v: V) -> bool {
        if matches!(self.c.at(e), CE::Var(w) | CE::Jump(w, ..) if w == v) {
            return true;
        }
        let mut found = false;
        self.c.children(e, &mut |x| found = found || self.mentions(x, v));
        found
    }
    fn size(&self, e: E, n: &mut u32) {
        if *n <= LARGEST {
            *n += !matches!(self.c.at(e), CE::Var(_) | CE::Lit(..)) as u32;
            self.c.children(e, &mut |x| self.size(x, n));
        }
    }

    // ----- finding functions -----

    fn list(&mut self, l: List<E>) -> List<E> {
        let v: Vec<E> = self.c.vec(l).into_iter().map(|x| self.walk(x)).collect();
        self.c.mk(&v)
    }
    /// Inner functions first.
    fn walk(&mut self, e: E) -> E {
        let n = match self.c.at(e) {
            CE::Var(_) | CE::Lit(..) => return e,
            CE::App(f, l) => CE::App(self.walk(f), self.list(l)),
            CE::TyApp(f, l) => CE::TyApp(self.walk(f), l),
            CE::Lam(vs, b) => CE::Lam(vs, self.walk(b)),
            CE::TyLam(vs, b) => CE::TyLam(vs, self.walk(b)),
            CE::Con(k, t, l) => CE::Con(k, t, self.list(l)),
            CE::Prim(k, t, l) => CE::Prim(k, t, self.list(l)),
            CE::Let(v, r, b) => {
                let r = self.walk(r);
                self.learn(v, r);
                CE::Let(v, r, self.walk(b))
            }
            CE::Rec(vs, rs, b) => {
                let rs = self.list(rs);
                let b = self.walk(b);
                if vs.len == 1 {
                    let (f, r) = (self.c.nth(vs, 0), self.c.nth(rs, 0));
                    let (tvs, ps, body) = self.split(r);
                    if !ps.is_empty() {
                        if let Some(e) = self.local(f, tvs, ps, body, b, false) {
                            return e;
                        }
                    }
                }
                CE::Rec(vs, rs, b)
            }
            CE::Case(s, b, t, alts) => {
                let s = self.walk(s);
                CE::Case(s, b, t, self.alternatives(s, b, alts, &mut |s, x| s.walk(x)))
            }
            CE::Join(j, vs, r, b, rec) => {
                let r = self.walk(r);
                let b = self.walk(b);
                if rec {
                    let ps = self.c.vec(vs);
                    if let Some(e) = self.local(j, List::new(0, 0), ps, r, b, true) {
                        return e;
                    }
                }
                CE::Join(j, vs, r, b, rec)
            }
            CE::Jump(j, l, t) => CE::Jump(j, self.list(l), t),
        };
        self.c.e(n)
    }
    /// Goes through alternatives with what each says about the scrutinee.
    fn alternatives(&mut self, s: E, b: V, alts: List<Alt>, f: &mut impl FnMut(&mut Self, E) -> E) -> List<Alt> {
        let v = if let CE::Var(v) = self.c.at(s) { Some(v) } else { None };
        let before = v.and_then(|v| self.known.get(&v).cloned());
        if let Some(k) = &before {
            self.known.insert(b, k.clone());
        }
        let mut out = self.c.alts(alts).to_vec();
        for a in &mut out {
            if let AltCon::Con(k) = a.con {
                let is = (k, self.c.vec(a.vars));
                if let Some(v) = v {
                    self.known.insert(v, is.clone());
                }
                self.known.insert(b, is);
            } else if before.is_none() {
                self.known.remove(&b);
            }
            a.body = f(self, a.body);
            if let Some(v) = v {
                match &before {
                    Some(k) => self.known.insert(v, k.clone()),
                    None => self.known.remove(&v),
                };
            }
        }
        self.c.mk_alts(&out)
    }
    fn learn(&mut self, v: V, r: E) {
        if let CE::Con(k, _, l) = self.c.at(r) {
            let vs: Vec<V> =
                self.c.list(l).filter_map(|x| if let CE::Var(v) = self.c.at(x) { Some(v) } else { None }).collect();
            if vs.len() == l.len as usize {
                self.known.insert(v, (k, vs));
            }
        }
    }

    /// A local function and its scope.
    fn local(&mut self, f: V, tvs: List<TvId>, ps: Vec<V>, body: E, scope: E, join: bool) -> Option<E> {
        let (generic, mut g) = self.specialise(f, tvs, ps, body, join)?;
        let mut edges = std::mem::take(&mut g.calls);
        // `calls` of all versions one after the other, each ended by u32::MAX.
        let mut refs: Vec<Vec<u32>> = vec![vec![]];
        edges.drain(..).for_each(|c| if c == u32::MAX { refs.push(vec![]) } else { refs.last_mut().unwrap().push(c) });
        refs.pop();
        g.open = false;
        self.groups.push(g);
        let scope = self.redirect(scope);
        let mut g = self.groups.pop().unwrap();
        let mut live = vec![false; refs.len()];
        let mut todo = std::mem::take(&mut g.calls);
        if join {
            let e = self.nest(&g, generic, &refs, &todo, scope)?;
            self.found = true;
            return Some(e);
        }
        while let Some(i) = todo.pop() {
            if !std::mem::replace(&mut live[i as usize], true) {
                todo.extend(&refs[i as usize]);
            }
        }
        let sets = occur::sccs(&refs, &live);
        self.found = true;
        let mut e = scope;
        // Those that are called are bound outside of their callers.
        for set in sets.iter().rev() {
            let mut vs = Vec::new();
            let mut rs = Vec::new();
            for i in set {
                let (v, ps, b) = match *i {
                    0 => (g.f, g.ps.clone(), generic),
                    i => {
                        let k = &g.copies[i as usize - 1];
                        (k.var, k.params.clone(), self.wrapped(k))
                    }
                };
                vs.push(v);
                rs.push(self.function(g.tvs, &ps, b));
            }
            if vs.len() == 1 && !refs[set[0] as usize].contains(&set[0]) {
                e = self.c.e(CE::Let(vs[0], rs[0], e));
            } else {
                let (vs, rs) = (self.c.mk(&vs), self.c.mk(&rs));
                e = self.c.e(CE::Rec(vs, rs, e));
            }
        }
        Some(e)
    }

    /// Join points around `e`, which calls `from`. A join point knows only those outside of it
    /// and itself, so loops that call each other become one inside of the other. That works if
    /// all calls from elsewhere go to the same one.
    fn nest(&mut self, g: &Group, generic: E, refs: &[Vec<u32>], from: &[u32], mut e: E) -> Option<E> {
        let mut live = vec![false; refs.len()];
        let mut todo = from.to_vec();
        while let Some(i) = todo.pop() {
            if !std::mem::replace(&mut live[i as usize], true) {
                todo.extend(&refs[i as usize]);
            }
        }
        for set in occur::sccs(refs, &live).iter().rev() {
            let outside = |i: &u32| {
                from.contains(i)
                    || (0..refs.len() as u32)
                        .any(|j| live[j as usize] && !set.contains(&j) && refs[j as usize].contains(i))
            };
            let mut entries = set.iter().copied().filter(outside);
            let i = entries.next()?;
            if entries.next().is_some() {
                return None;
            }
            let (v, ps, mut b) = match i {
                0 => (g.f, g.ps.clone(), generic),
                i => {
                    let k = &g.copies[i as usize - 1];
                    (k.var, k.params.clone(), k.body)
                }
            };
            if set.len() > 1 {
                let without =
                    |l: &Vec<u32>| l.iter().copied().filter(|j| *j != i && set.contains(j)).collect::<Vec<u32>>();
                let inner: Vec<Vec<u32>> = refs.iter().map(without).collect();
                b = self.nest(g, generic, &inner, &inner[i as usize], b)?;
            }
            if i > 0 {
                let lets = &g.copies[i as usize - 1].lets;
                b = lets.iter().rev().fold(b, |b, (v, x)| self.c.e(CE::Let(*v, *x, b)));
            }
            let ps = self.c.mk(&ps);
            e = self.c.e(CE::Join(v, ps, b, e, set.len() > 1 || refs[i as usize].contains(&i)));
        }
        Some(e)
    }

    /// Makes the copies. The new body of the original comes back, and in `calls`
    /// what each version calls, the original first.
    fn specialise(&mut self, f: V, tvs: List<TvId>, ps: Vec<V>, body: E, join: bool) -> Option<(E, Group)> {
        self.cases.clear();
        self.alias.clear();
        self.whole.clear();
        self.facts(body, f, &ps);
        if !ps.iter().any(|p| self.cases.contains_key(p)) {
            return None;
        }
        let mut n = 0;
        self.size(body, &mut n);
        if n > LARGEST {
            return None;
        }
        let result = self.c.type_of(body);
        self.groups.push(Group { f, tvs, ps, body, result, join, copies: vec![], open: true, calls: vec![] });
        let generic = self.redirect(body);
        let mut i = 0;
        while i < self.groups.last().unwrap().copies.len() {
            let g = self.groups.last_mut().unwrap();
            g.calls.push(u32::MAX);
            let b = g.copies[i].body;
            for (v, x) in g.copies[i].lets.clone() {
                self.learn(v, x);
            }
            let b = self.redirect(b);
            self.groups.last_mut().unwrap().copies[i].body = b;
            i += 1;
        }
        let mut g = self.groups.pop().unwrap();
        g.calls.push(u32::MAX);
        self.found |= !join && !g.copies.is_empty() && self.c.vars[f.0 as usize].global;
        (!g.copies.is_empty()).then_some((generic, g))
    }

    // ----- patterns -----

    fn root(&self, mut v: V) -> V {
        while let Some(w) = self.alias.get(&v) {
            v = *w;
        }
        v
    }
    fn usable(&self, k: ConId) -> bool {
        let c = self.c.con_of(k);
        c.ex.is_empty() && !c.gadt && !c.dict && k != self.c.ret_con && c.fields.len() <= 8
    }
    /// Where variables are taken apart, and which are used as a whole.
    fn facts(&mut self, e: E, f: V, ps: &[V]) {
        match self.c.at(e) {
            CE::Var(v) => {
                let v = self.root(v);
                self.whole.insert(v);
            }
            CE::Case(s, b, _, alts) => {
                if let CE::Var(v) = self.c.at(s) {
                    let v = self.root(v);
                    self.alias.insert(b, v);
                    for a in self.c.alts(alts).to_vec() {
                        if let AltCon::Con(k) = a.con {
                            let vs = self.c.vec(a.vars);
                            self.cases.entry(v).or_default().push((k, vs));
                        }
                    }
                } else {
                    self.facts(s, f, ps);
                }
                for a in self.c.alts(alts).to_vec() {
                    self.facts(a.body, f, ps);
                }
            }
            _ => {
                if let Some(l) = self.call(e, f) {
                    for (i, x) in l.into_iter().enumerate() {
                        let same = matches!(self.c.at(x), CE::Var(v) if ps.get(i) == Some(&self.root(v)));
                        if !same {
                            self.facts(x, f, ps);
                        }
                    }
                    return;
                }
                let mut kids = Vec::new();
                self.c.children(e, &mut |x| kids.push(x));
                kids.into_iter().for_each(|x| self.facts(x, f, ps));
            }
        }
    }
    /// The arguments, if `e` is a call of `f`.
    fn call(&self, e: E, f: V) -> Option<Vec<E>> {
        match self.c.at(e) {
            CE::App(g, l) => {
                let g = if let CE::TyApp(h, _) = self.c.at(g) { h } else { g };
                matches!(self.c.at(g), CE::Var(v) if v == f).then(|| self.c.vec(l))
            }
            CE::Jump(j, l, _) if j == f => Some(self.c.vec(l)),
            _ => None,
        }
    }
    /// The shape of `x`, as far as code cares that takes `places` apart.
    fn pat(&self, x: E, places: &[V], depth: u32) -> Pat {
        let mut at: Vec<&(ConId, Vec<V>)> = places.iter().filter_map(|v| self.cases.get(v)).flatten().collect();
        if at.is_empty() || depth == DEPTH {
            return Pat::Any;
        }
        let (k, fields) = match self.c.at(x) {
            CE::Con(k, _, l) => (k, self.c.vec(l)),
            CE::Var(v) if !places.iter().any(|p| self.whole.contains(p)) => match self.known.get(&v) {
                Some((k, vs)) => {
                    // Only the shape counts here.
                    if !self.usable(*k) {
                        return Pat::Any;
                    }
                    at.retain(|a| a.0 == *k);
                    let fields = vs.iter().enumerate().map(|(i, w)| {
                        let inner: Vec<V> = at.iter().map(|a| self.root(a.1[i])).collect();
                        self.pat_var(*w, &inner, depth + 1)
                    });
                    return Pat::Con(*k, fields.collect());
                }
                None => return Pat::Any,
            },
            _ => return Pat::Any,
        };
        if !self.usable(k) || !fields.iter().all(|x| self.movable(*x)) {
            return Pat::Any;
        }
        at.retain(|a| a.0 == k);
        let fields = fields.iter().enumerate().map(|(i, x)| {
            let inner: Vec<V> = at.iter().map(|a| self.root(a.1[i])).collect();
            self.pat(*x, &inner, depth + 1)
        });
        Pat::Con(k, fields.collect())
    }
    fn pat_var(&self, w: V, places: &[V], depth: u32) -> Pat {
        let taken = places.iter().any(|v| self.cases.contains_key(v)) && !places.iter().any(|p| self.whole.contains(p));
        match self.known.get(&w) {
            Some((k, vs)) if taken && depth < DEPTH && self.usable(*k) => {
                let at: Vec<&(ConId, Vec<V>)> =
                    places.iter().filter_map(|v| self.cases.get(v)).flatten().filter(|a| a.0 == *k).collect();
                let fields = vs.iter().enumerate().map(|(i, w)| {
                    let inner: Vec<V> = at.iter().map(|a| self.root(a.1[i])).collect();
                    self.pat_var(*w, &inner, depth + 1)
                });
                Pat::Con(*k, fields.collect())
            }
            _ => Pat::Any,
        }
    }
    /// An argument stays lazy unless its type says otherwise; then it must not fail.
    fn movable(&self, x: E) -> bool {
        match self.c.at(x) {
            CE::Prim(p, _, l) => {
                self.c.prims[p.0 as usize].op.effect() == Effect::Pure && self.c.list(l).all(|a| self.movable(a))
            }
            CE::Var(_) | CE::Lit(..) | CE::Con(..) | CE::Lam(..) => true,
            CE::App(f, _) => {
                // Lifted, unless the function returns something else.
                let mut f = f;
                while let CE::TyApp(g, _) = self.c.at(f) {
                    f = g;
                }
                matches!(self.c.at(f), CE::Var(_)) && self.lifted_result(x)
            }
            CE::Case(_, _, t, _) | CE::Jump(_, _, t) => self.c.rep(t) == Rep::Lifted,
            CE::Let(_, _, b) | CE::Rec(_, _, b) | CE::Join(_, _, _, b, _) => self.movable(b),
            CE::TyApp(f, _) | CE::TyLam(_, f) => self.movable(f),
        }
    }
    fn lifted_result(&self, x: E) -> bool {
        let CE::App(f, l) = self.c.at(x) else { return false };
        let f = if let CE::TyApp(g, _) = self.c.at(f) { g } else { f };
        let CE::Var(v) = self.c.at(f) else { return false };
        let mut t = self.c.vars[v.0 as usize].ty;
        if let TyNode::Forall(_, _, b) = self.c.tys.node(t) {
            t = b;
        }
        for _ in 0..l.len {
            // Hidden behind a newtype: lifted for all we need, as those are.
            let Some((_, r)) = self.c.tys.as_fun(t) else { return self.c.rep(t) == Rep::Lifted };
            t = r;
        }
        self.c.rep(t) == Rep::Lifted
    }
    /// The parts of `x` that a copy for this shape takes.
    fn parts(&mut self, x: E, p: &Pat, out: &mut Vec<E>) {
        match p {
            Pat::Any => out.push(x),
            Pat::Con(_, ps) => {
                let fields = match self.c.at(x) {
                    CE::Con(_, _, l) => self.c.vec(l),
                    CE::Var(v) => {
                        let vs = self.known[&v].1.clone();
                        vs.into_iter().map(|v| self.c.var(v)).collect()
                    }
                    _ => unreachable!(),
                };
                for (x, p) in fields.into_iter().zip(ps) {
                    self.parts(x, p, out);
                }
            }
        }
    }
    /// Does `x` have this shape? Even if nobody cares for all of it.
    fn fits(&self, x: E, p: &Pat) -> bool {
        let Pat::Con(k, ps) = p else { return true };
        match self.c.at(x) {
            CE::Con(c, _, l) => {
                c == *k
                    && self.c.list(l).all(|x| self.movable(x))
                    && self.c.list(l).zip(ps).all(|(x, p)| self.fits(x, p))
            }
            CE::Var(v) => self.fits_var(v, p),
            _ => false,
        }
    }
    fn fits_var(&self, v: V, p: &Pat) -> bool {
        let Pat::Con(k, ps) = p else { return true };
        self.known.get(&v).is_some_and(|(c, vs)| c == k && vs.iter().zip(ps).all(|(v, p)| self.fits_var(*v, p)))
    }

    // ----- rewriting -----

    /// Sends the calls in `e` to the copies that fit them best.
    fn redirect(&mut self, e: E) -> E {
        let f = self.groups.last().unwrap().f;
        if let CE::Var(v) = self.c.at(e) {
            if v == f {
                self.groups.last_mut().unwrap().calls.push(0);
            }
            return e;
        }
        if let Some(args) = self.call(e, f) {
            let mut args: Vec<E> = args.into_iter().map(|x| self.redirect(x)).collect();
            let mut before = Vec::new();
            for x in &mut args {
                *x = self.ahead(*x, &mut before);
            }
            let e = self.send(e, args);
            return before.into_iter().rev().fold(e, |e, (s, b)| {
                let t = self.c.type_of(e);
                let alts = self.c.mk_alts(&[Alt {
                    con: AltCon::Default,
                    tvs: List::new(0, 0),
                    vars: List::new(0, 0),
                    body: e,
                }]);
                self.c.e(CE::Case(s, b, t, alts))
            });
        }
        self.inside(e)
    }
    /// `case a +# 1# of b -> (I# b, c)`: the constructor. What comes before it can be done
    /// before the call, as it takes next to no time and cannot fail.
    fn ahead(&self, x: E, before: &mut Vec<(E, V)>) -> E {
        let (mut y, mut found) = (x, Vec::new());
        while let CE::Case(s, b, _, alts) = self.c.at(y) {
            let CE::Prim(_, _, l) = self.c.at(s) else { return x };
            let plain = self.c.list(l).all(|a| matches!(self.c.at(a), CE::Var(_) | CE::Lit(..)));
            if alts.len != 1 || self.c.alts(alts)[0].con != AltCon::Default || !plain || !self.movable(s) {
                return x;
            }
            found.push((s, b));
            y = self.c.alts(alts)[0].body;
        }
        if !matches!(self.c.at(y), CE::Con(..)) {
            return x;
        }
        before.extend(found);
        y
    }
    /// The call `e` with these arguments, to the copy that fits them best.
    fn send(&mut self, e: E, args: Vec<E>) -> E {
        let which = self.choose(&args);
        let g = self.groups.last_mut().unwrap();
        g.calls.push(which);
        let Some(i) = (which as usize).checked_sub(1) else {
            let l = self.c.mk(&args);
            let n = match self.c.at(e) {
                CE::App(g, _) => CE::App(g, l),
                CE::Jump(j, _, t) => CE::Jump(j, l, t),
                _ => unreachable!(),
            };
            return self.c.e(n);
        };
        let (var, pats) = (g.copies[i].var, g.copies[i].pats.clone());
        let mut out = Vec::new();
        for (x, p) in args.iter().zip(&pats) {
            self.parts(*x, p, &mut out);
        }
        out.extend(&args[pats.len()..]);
        let l = self.c.mk(&out);
        let n = match self.c.at(e) {
            CE::Jump(_, _, t) => CE::Jump(var, l, t),
            CE::App(g, _) => {
                let mut h = self.c.var(var);
                if let CE::TyApp(_, tys) = self.c.at(g) {
                    h = self.c.e(CE::TyApp(h, tys));
                }
                CE::App(h, l)
            }
            _ => unreachable!(),
        };
        self.c.e(n)
    }
    fn inside(&mut self, e: E) -> E {
        let list = |s: &mut Self, l: List<E>| {
            let v: Vec<E> = s.c.vec(l).into_iter().map(|x| s.redirect(x)).collect();
            s.c.mk(&v)
        };
        let n = match self.c.at(e) {
            CE::Var(_) | CE::Lit(..) => return e,
            CE::App(g, l) => CE::App(self.redirect(g), list(self, l)),
            CE::TyApp(g, l) => CE::TyApp(self.redirect(g), l),
            CE::Lam(vs, b) => CE::Lam(vs, self.redirect(b)),
            CE::TyLam(vs, b) => CE::TyLam(vs, self.redirect(b)),
            CE::Con(k, t, l) => CE::Con(k, t, list(self, l)),
            CE::Prim(k, t, l) => CE::Prim(k, t, list(self, l)),
            CE::Let(v, r, b) => {
                let r = self.redirect(r);
                self.learn(v, r);
                CE::Let(v, r, self.redirect(b))
            }
            CE::Rec(vs, rs, b) => CE::Rec(vs, list(self, rs), self.redirect(b)),
            CE::Case(s, b, t, alts) => {
                let s = self.redirect(s);
                CE::Case(s, b, t, self.alternatives(s, b, alts, &mut |s, x| s.redirect(x)))
            }
            CE::Join(j, vs, r, b, rec) => CE::Join(j, vs, self.redirect(r), self.redirect(b), rec),
            CE::Jump(j, l, t) => CE::Jump(j, list(self, l), t),
        };
        self.c.e(n)
    }
    /// The number of a copy, plus one, or 0.
    fn choose(&mut self, args: &[E]) -> u32 {
        let g = self.groups.last().unwrap();
        let n = g.ps.len();
        if args.len() < n {
            return 0;
        }
        if g.open {
            let pats: Vec<Pat> = args.iter().zip(&g.ps).map(|(x, p)| self.pat(*x, &[*p], 0)).collect();
            if let Some(i) = g.copies.iter().position(|k| k.pats == pats) {
                return i as u32 + 1;
            }
            if pats.iter().any(|p| *p != Pat::Any) && g.copies.len() < COPIES {
                if let Some(k) = self.make(pats) {
                    let g = self.groups.last_mut().unwrap();
                    g.copies.push(k);
                    return g.copies.len() as u32;
                }
            }
        }
        let g = self.groups.last().unwrap();
        let mut best: Option<usize> = None;
        for (i, k) in g.copies.iter().enumerate() {
            if args.iter().zip(&k.pats).all(|(x, p)| self.fits(*x, p))
                && best.is_none_or(|b| g.copies[b].pats.iter().zip(&k.pats).all(|(p, q)| p.covers(q)))
            {
                best = Some(i);
            }
        }
        best.map_or(0, |i| i as u32 + 1)
    }
    fn make(&mut self, pats: Vec<Pat>) -> Option<Copy> {
        let g = self.groups.last().unwrap();
        let (f, tvs, ps, body, result, join) = (g.f, g.tvs, g.ps.clone(), g.body, g.result, g.join);
        let (mut params, mut lets) = (vec![], vec![]);
        self.ren.clear();
        for (p, pat) in ps.iter().zip(&pats) {
            let var = self.c.vars[p.0 as usize];
            let v = self.build(var.name, var.ty, pat, &mut params, &mut lets)?;
            self.ren.insert(*p, v);
        }
        if params.is_empty() && !join {
            return None;
        }
        let body = self.copy(body);
        let var = self.c.vars[f.0 as usize];
        let t = if join {
            var.ty
        } else {
            let ts: Vec<Ty> = params.iter().map(|v| self.c.vars[v.0 as usize].ty).collect();
            let t = self.c.tys.funcs(&ts, result);
            let tvs = self.c.vec(tvs);
            if tvs.is_empty() {
                t
            } else {
                self.c.tys.forall(&tvs, &[], t)
            }
        };
        let w = self.c.new_var(var.name, t);
        self.c.vars[w.0 as usize].own = var.own;
        Some(Copy { var: w, pats, params, lets, body })
    }
    /// A variable for a value of this shape, bound to a constructor or a parameter.
    fn build(
        &mut self,
        name: syntax::intern::Sym,
        t: Ty,
        p: &Pat,
        params: &mut Vec<V>,
        lets: &mut Vec<(V, E)>,
    ) -> Option<V> {
        let Pat::Con(k, ps) = p else {
            let v = self.c.new_var(name, t);
            params.push(v);
            return Some(v);
        };
        let x = self.c.expose(t);
        let TyNode::Con(_, l) = self.c.tys.node(x) else { return None };
        let tys = self.c.tys.vec(l);
        let con = self.c.con_of(*k);
        if con.univ.len() != tys.len() || con.fields.len() != ps.len() {
            return None;
        }
        let fields = con.fields.clone();
        let s = self.c.con_subst(*k, &tys);
        let mut args = Vec::new();
        for (f, p) in fields.into_iter().zip(ps) {
            let f = self.c.tys.subst(f, &s);
            let v = self.build(name, f, p, params, lets)?;
            args.push(self.c.var(v));
        }
        let (tys, args) = (self.c.mk_tys(&tys), self.c.mk(&args));
        let e = self.c.e(CE::Con(*k, tys, args));
        let v = self.c.new_var(name, t);
        lets.push((v, e));
        Some(v)
    }

    // ----- copying -----

    fn bind(&mut self, v: V) -> V {
        let var = self.c.vars[v.0 as usize];
        let w = self.c.new_var(var.name, var.ty);
        self.ren.insert(v, w);
        // What was found out about the original holds for the copy as well.
        if let Some(r) = self.alias.get(&v).copied() {
            let r = self.ren.get(&r).copied().unwrap_or(r);
            self.alias.insert(w, r);
        }
        w
    }
    fn bind_all(&mut self, l: List<V>) -> List<V> {
        let v: Vec<V> = self.c.vec(l).into_iter().map(|v| self.bind(v)).collect();
        self.c.mk(&v)
    }
    fn to(&self, v: V) -> V {
        self.ren.get(&v).copied().unwrap_or(v)
    }
    fn copies(&mut self, l: List<E>) -> List<E> {
        let v: Vec<E> = self.c.vec(l).into_iter().map(|x| self.copy(x)).collect();
        self.c.mk(&v)
    }
    fn copy(&mut self, e: E) -> E {
        let n = match self.c.at(e) {
            CE::Var(v) => CE::Var(self.to(v)),
            CE::Lit(..) => return e,
            CE::App(f, l) => CE::App(self.copy(f), self.copies(l)),
            CE::TyApp(f, l) => CE::TyApp(self.copy(f), l),
            CE::Lam(vs, b) => CE::Lam(self.bind_all(vs), self.copy(b)),
            CE::TyLam(vs, b) => CE::TyLam(vs, self.copy(b)),
            CE::Con(k, t, l) => CE::Con(k, t, self.copies(l)),
            CE::Prim(k, t, l) => CE::Prim(k, t, self.copies(l)),
            CE::Let(v, r, b) => {
                let r = self.copy(r);
                CE::Let(self.bind(v), r, self.copy(b))
            }
            CE::Rec(vs, rs, b) => CE::Rec(self.bind_all(vs), self.copies(rs), self.copy(b)),
            CE::Case(s, b, t, alts) => {
                let s = self.copy(s);
                let b = self.bind(b);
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
            CE::Jump(j, l, t) => CE::Jump(self.to(j), self.copies(l), t),
        };
        self.c.e(n)
    }
}
