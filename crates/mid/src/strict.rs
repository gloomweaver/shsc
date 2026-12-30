//! Strictness: finds out which variables are certainly evaluated, evaluates
//! those early instead of allocating thunks, and passes the fields of strict
//! arguments and results directly (worker/wrapper).
//!
//! Every variable has one binder in the whole program, so findings are kept in
//! tables by variable.
use crate::core::*;
use crate::prim::{Effect, Op};
use front::types::*;
use syntax::ast::List;

/// Variables evaluated for sure; `None` for code that never returns, which
/// evaluates everything. Sorted.
type Set = Option<Vec<V>>;

fn union(a: Set, b: Set) -> Set {
    let (mut a, b) = (a?, b?);
    if b.is_empty() {
        return Some(a);
    }
    a.extend(b);
    a.sort_unstable();
    a.dedup();
    Some(a)
}
fn inter(a: Set, b: Set) -> Set {
    match (a, b) {
        (None, x) | (x, None) => x,
        (Some(mut a), Some(b)) => {
            a.retain(|v| b.binary_search(v).is_ok());
            Some(a)
        }
    }
}
fn without(a: Set, vs: &[V]) -> Set {
    a.map(|mut a| {
        a.retain(|v| !vs.contains(v));
        a
    })
}

/// What a saturated call does.
#[derive(Clone, PartialEq, Debug)]
struct Sig {
    arity: u32,
    strict: Vec<bool>,
    /// Free variables that a call evaluates, or `None` if it never returns.
    free: Set,
}

#[derive(Clone, Copy, PartialEq, Debug)]
enum Pass {
    Keep,
    /// Constructor whose fields are passed in its place.
    Unbox(ConId),
    Absent,
}
#[derive(Clone, Debug)]
struct Plan {
    params: Vec<Pass>,
    /// The result is always built with this constructor: return its field.
    result: Option<ConId>,
    worker: V,
}

struct Strict<'a, 'b> {
    c: &'a mut Core<'b>,
    sigs: Vec<Option<Sig>>,
    /// Lets to be evaluated early.
    early: Vec<bool>,
    /// Scrutinised as a constructor somewhere.
    cased: Vec<bool>,
    used: Vec<bool>,
    plans: Vec<Option<Plan>>,
}

pub fn strictness(c: &mut Core) {
    let n = c.vars.len();
    let mut s = Strict {
        c,
        sigs: vec![None; n],
        early: vec![false; n],
        cased: vec![false; n],
        used: vec![false; n],
        plans: vec![None; n],
    };
    s.others();
    let tops = s.c.tops.clone();
    for (v, e) in &tops {
        s.function(*v, *e);
    }
    for (v, e) in &tops {
        s.plan(*v, *e);
    }
    let mut out = Vec::new();
    for (v, e) in tops {
        match s.plans[v.0 as usize].clone() {
            Some(p) => {
                let w = s.worker(e, &p);
                s.c.vars[p.worker.0 as usize].global = true;
                out.push((p.worker, w));
                let e = s.wrapper(e, &p);
                out.push((v, e));
            }
            None => {
                let e = s.rewrite_value(e);
                out.push((v, e));
            }
        }
    }
    s.c.tops = out;
}

/// For each definition, the parameters that a call evaluates for sure, and whether it
/// never returns.
pub fn signatures(c: &mut Core) -> Vec<(Vec<bool>, bool)> {
    let n = c.vars.len();
    let mut s = Strict { c, sigs: vec![None; n], early: vec![false; n], cased: vec![false; n], used: vec![false; n], plans: vec![None; n] };
    s.others();
    let tops = s.c.tops.clone();
    for (v, e) in &tops {
        s.function(*v, *e);
    }
    tops.iter().map(|(v, _)| s.sigs[v.0 as usize].take().map_or((vec![], false), |s| (s.strict, s.free.is_none()))).collect()
}

impl Strict<'_, '_> {
    /// What is known about definitions of other parts.
    fn others(&mut self) {
        for x in self.c.ext.iter().filter(|x| !x.fact.strict.is_empty()) {
            let free = if x.fact.never { None } else { Some(vec![]) };
            self.sigs[x.v.0 as usize] = Some(Sig { arity: x.fact.arity, strict: x.fact.strict.clone(), free });
        }
    }
    fn split(&self, e: E) -> (List<TvId>, List<V>, E) {
        let (mut tvs, mut b) = (List::new(0, 0), e);
        if let CE::TyLam(vs, x) = self.c.at(b) {
            tvs = vs;
            b = x;
        }
        match self.c.at(b) {
            CE::Lam(vs, x) => (tvs, vs, x),
            _ => (tvs, List::new(0, 0), b),
        }
    }
    /// Function, type arguments and arguments of a call.
    fn call(&self, e: E) -> Option<(V, List<Ty>, List<E>)> {
        let CE::App(f, l) = self.c.at(e) else { return None };
        match self.c.at(f) {
            CE::Var(v) => Some((v, List::new(0, 0), l)),
            CE::TyApp(g, t) => match self.c.at(g) {
                CE::Var(v) => Some((v, t, l)),
                _ => None,
            },
            _ => None,
        }
    }

    // ----- analysis -----

    /// Analyses a definition; a function gets a signature.
    fn function(&mut self, v: V, e: E) {
        let (_, ps, b) = self.split(e);
        if ps.len == 0 {
            self.go(b);
            return;
        }
        let ps = self.c.vec(ps);
        // Start from the best case, which later rounds take back. Signatures
        // only ever get worse, so an earlier result is a fine start.
        if self.sigs[v.0 as usize].is_none() {
            self.sigs[v.0 as usize] =
                Some(Sig { arity: ps.len() as u32, strict: vec![true; ps.len()], free: None });
        }
        for round in 0.. {
            let s = self.go(b);
            let strict: Vec<bool> =
                ps.iter().map(|p| s.as_ref().is_none_or(|s| s.binary_search(p).is_ok())).collect();
            let sig = Sig { arity: ps.len() as u32, strict, free: without(s, &ps) };
            let done = self.sigs[v.0 as usize].as_ref() == Some(&sig);
            self.sigs[v.0 as usize] = Some(sig);
            if done {
                return;
            }
            if round == 8 {
                self.sigs[v.0 as usize] =
                    Some(Sig { arity: ps.len() as u32, strict: vec![false; ps.len()], free: Some(vec![]) });
                self.go(b);
                return;
            }
        }
    }

    /// Definitions that use each other.
    fn group(&mut self, vs: &[V], rs: &[E]) {
        let funs: Vec<(V, E)> = vs.iter().copied().zip(rs.iter().copied()).filter(|x| self.is_fun(x.1)).collect();
        if let [(v, r)] = funs[..] {
            self.function(v, r);
        } else {
            // The best case for all of them, until none gets worse any more.
            for (v, r) in &funs {
                let n = self.split(*r).1.len;
                self.sigs[v.0 as usize].get_or_insert(Sig { arity: n, strict: vec![true; n as usize], free: None });
            }
            for round in 0.. {
                let before: Vec<Option<Sig>> = funs.iter().map(|x| self.sigs[x.0 .0 as usize].clone()).collect();
                for (v, r) in &funs {
                    self.function(*v, *r);
                }
                if funs.iter().zip(&before).all(|(x, s)| self.sigs[x.0 .0 as usize] == *s) {
                    break;
                }
                if round == 8 {
                    for (v, r) in &funs {
                        let n = self.split(*r).1.len;
                        self.sigs[v.0 as usize] = Some(Sig { arity: n, strict: vec![false; n as usize], free: Some(vec![]) });
                    }
                    for (_, r) in &funs {
                        self.go(*r);
                    }
                    break;
                }
            }
        }
        for r in rs {
            if !self.is_fun(*r) {
                self.go(*r);
            }
        }
    }

    fn lazy(&mut self, l: List<E>) -> Set {
        // Arguments of unlifted type are evaluated on the spot.
        let mut s = Some(vec![]);
        for x in self.c.vec(l) {
            let t = self.go(x);
            if !matches!(self.c.at(x), CE::Lit(..)) && self.unlifted(x) {
                s = union(s, t);
            }
        }
        s
    }
    fn unlifted(&mut self, e: E) -> bool {
        let t = self.c.type_of(e);
        self.c.strict_ty(t)
    }
    fn apply(&mut self, sig: Option<Sig>, l: List<E>) -> Set {
        let Some(sig) = sig.filter(|s| s.arity <= l.len) else { return self.lazy(l) };
        let mut s = sig.free;
        for (i, x) in self.c.vec(l).into_iter().enumerate() {
            let t = self.go(x);
            if sig.strict.get(i) == Some(&true) || self.unlifted(x) {
                s = union(s, t);
            }
        }
        s
    }

    fn go(&mut self, e: E) -> Set {
        match self.c.at(e) {
            CE::Var(v) => {
                self.used[v.0 as usize] = true;
                Some(if self.c.vars[v.0 as usize].global { vec![] } else { vec![v] })
            }
            CE::Lit(..) => Some(vec![]),
            CE::App(f, l) => {
                let Some((v, _, _)) = self.call(e) else {
                    let s = self.go(f);
                    let t = self.lazy(l);
                    return union(s, t);
                };
                let sig = self.sigs[v.0 as usize].clone();
                self.used[v.0 as usize] = true;
                let own = if self.c.vars[v.0 as usize].global { vec![] } else { vec![v] };
                let s = self.apply(sig, l);
                union(s, Some(own))
            }
            CE::TyApp(f, _) => self.go(f),
            CE::TyLam(_, b) => self.go(b),
            CE::Lam(_, b) => {
                self.go(b);
                Some(vec![])
            }
            CE::Con(_, _, l) => self.lazy(l),
            CE::Prim(p, _, l) => {
                let s = self.lazy(l);
                if self.c.prims[p.0 as usize].op == Op::Raise { None } else { s }
            }
            CE::Let(v, r, b) => {
                let i = v.0 as usize;
                if self.is_fun(r) {
                    self.function(v, r);
                    let s = self.go(b);
                    return without(s, &[v]);
                }
                let s = self.go(b);
                let t = self.go(r);
                self.early[i] = s.as_ref().is_some_and(|s| s.binary_search(&v).is_ok()) && !self.is_value(r);
                let s = without(s, &[v]);
                if self.early[i] { union(s, t) } else { s }
            }
            CE::Rec(vs, rs, b) => {
                let vs = self.c.vec(vs);
                let rs = self.c.vec(rs);
                self.group(&vs, &rs);
                let s = self.go(b);
                without(s, &vs)
            }
            CE::Case(s, b, _, alts) => {
                if let CE::Var(v) = self.c.at(s) {
                    if matches!(self.c.alts(alts)[0].con, AltCon::Con(_)) {
                        self.cased[v.0 as usize] = true;
                    }
                }
                let st = self.c.vars[b.0 as usize].ty;
                let effect = self.c.rep(st) == Rep::Ret;
                let first = self.go(s);
                let mut all: Set = None;
                for i in 0..alts.len {
                    let a = self.c.alts[(alts.start + i) as usize];
                    let mut bound = self.c.vec(a.vars);
                    bound.push(b);
                    let x = self.go(a.body);
                    all = inter(all, without(x, &bound));
                }
                // What happens after an effect must not happen before it.
                if effect { first } else { union(first, all) }
            }
            CE::Join(j, vs, r, b, rec) => {
                let vs = self.c.vec(vs);
                let i = j.0 as usize;
                if rec {
                    let l = self.c.mk(&vs);
                    let f = self.c.e(CE::Lam(l, r));
                    self.function(j, f);
                    if vs.is_empty() {
                        // A loop without parameters.
                        self.sigs[i] = None;
                    }
                } else {
                    let s = self.go(r);
                    let strict =
                        vs.iter().map(|p| s.as_ref().is_some_and(|s| s.binary_search(p).is_ok())).collect();
                    self.sigs[i] = Some(Sig { arity: vs.len() as u32, strict, free: without(s, &vs) });
                }
                self.go(b)
            }
            CE::Jump(j, l, _) => {
                let sig = self.sigs[j.0 as usize].clone();
                self.apply(sig, l)
            }
        }
    }
    fn is_fun(&self, e: E) -> bool {
        self.split(e).1.len > 0
    }
    fn is_value(&self, e: E) -> bool {
        matches!(self.c.at(e), CE::Con(..) | CE::Lit(..) | CE::Lam(..))
    }

    /// Builds a value with a few machine operations that cannot fail, on what
    /// is at hand: allocating a thunk for that costs more than doing it.
    fn cheap(&self, e: E) -> bool {
        !self.is_atom_con(e) && self.ops(e).is_some_and(|n| n <= 12)
    }
    fn is_atom_con(&self, e: E) -> bool {
        match self.c.at(e) {
            CE::Con(_, _, l) => self.c.list(l).all(|a| matches!(self.c.at(a), CE::Var(_) | CE::Lit(..))),
            CE::Case(..) => false,
            _ => true,
        }
    }
    /// How many operations, if they qualify.
    fn ops(&self, e: E) -> Option<u32> {
        match self.c.at(e) {
            CE::Lit(..) => Some(0),
            CE::Var(v) => (self.c.var_rep(v) != Rep::Lifted).then_some(0),
            CE::Prim(p, _, l) if self.c.prims[p.0 as usize].op.effect() == Effect::Pure => {
                let cost = (self.c.prims[p.0 as usize].op != Op::Cast) as u32;
                self.c.list(l).try_fold(cost, |n, a| Some(n + self.ops(a)?))
            }
            CE::Con(_, _, l) => self.c.list(l).try_fold(0, |n, a| {
                Some(n + if matches!(self.c.at(a), CE::Var(_)) { 0 } else { self.ops(a)? })
            }),
            CE::Case(s, _, _, alts) => {
                let mut n = self.ops(s)?;
                if !matches!(self.c.at(s), CE::Prim(..) | CE::Var(_) | CE::Lit(..)) {
                    return None;
                }
                for a in self.c.alts(alts) {
                    if a.vars.len > 0 {
                        return None;
                    }
                    n += self.ops(a.body)?;
                }
                Some(n)
            }
            _ => None,
        }
    }

    // ----- plans -----

    /// The only constructor of a type whose fields could be passed instead.
    fn product(&mut self, t: Ty) -> Option<ConId> {
        let t = self.c.expose(t);
        let TyNode::Con(tc, l) = self.c.tys.node(t) else { return None };
        let cons = &self.c.h.tycon(tc).cons;
        if cons.len() != 1 || self.c.rep(t) != Rep::Lifted {
            return None;
        }
        let k = ConId(cons[0].0);
        let c = self.c.con_of(k);
        (c.ex.is_empty() && !c.gadt && c.fields.len() <= 4 && c.univ.len() == l.len as usize).then_some(k)
    }
    fn passes(&mut self, v: V, ps: &[V]) -> Vec<Pass> {
        let Some(sig) = self.sigs[v.0 as usize].clone() else { return vec![Pass::Keep; ps.len()] };
        ps.iter()
            .zip(sig.strict)
            .map(|(p, strict)| {
                let i = p.0 as usize;
                if !self.used[i] && self.c.var_rep(*p) == Rep::Lifted {
                    return Pass::Absent;
                }
                if !strict || !self.cased[i] {
                    return Pass::Keep;
                }
                match self.product(self.c.vars[i].ty) {
                    Some(k) => Pass::Unbox(k),
                    None => Pass::Keep,
                }
            })
            .collect()
    }
    /// Decides whether a function is worth splitting.
    fn plan(&mut self, v: V, e: E) {
        let (_, ps, b) = self.split(e);
        if ps.len > 0 {
            let ps = self.c.vec(ps);
            let params = self.passes(v, &ps);
            let diverges = self.sigs[v.0 as usize].as_ref().is_some_and(|s| s.free.is_none());
            let mut found = None;
            let ok = !diverges && self.constructed(b, v, &ps, &params, &mut found);
            let result = found.filter(|_| ok);
            let some = params.iter().any(|p| matches!(p, Pass::Unbox(_))) || result.is_some();
            if some && !diverges && !self.small(b) {
                let worker = self.worker_var(v, e, &params, result);
                self.plans[v.0 as usize] = Some(Plan { params, result, worker });
            }
        }
        self.plans_in(b);
    }
    fn small(&self, b: E) -> bool {
        // Will be inlined anyway.
        match self.c.at(b) {
            CE::Case(s, _, _, alts) => {
                matches!(self.c.at(s), CE::Var(_)) && alts.len == 1 && self.small(self.c.alts(alts)[0].body)
            }
            CE::Con(..) | CE::Var(_) | CE::Prim(..) | CE::Lit(..) => true,
            CE::App(_, l) => self.c.list(l).all(|a| matches!(self.c.at(a), CE::Var(_) | CE::Lit(..))),
            _ => false,
        }
    }
    fn plans_in(&mut self, e: E) {
        match self.c.at(e) {
            CE::Let(v, r, b) => {
                self.plan(v, r);
                self.plans_in(b);
            }
            CE::Rec(vs, rs, b) => {
                for (v, r) in self.c.vec(vs).into_iter().zip(self.c.vec(rs)) {
                    self.plan(v, r);
                }
                self.plans_in(b);
            }
            CE::Join(j, vs, r, b, _) => {
                let vs = self.c.vec(vs);
                let params = self.passes(j, &vs);
                if params.iter().any(|p| matches!(p, Pass::Unbox(_))) {
                    self.plans[j.0 as usize] = Some(Plan { params, result: None, worker: j });
                }
                self.plans_in(r);
                self.plans_in(b);
            }
            _ => {
                let mut kids = Vec::new();
                self.c.children(e, &mut |x| kids.push(x));
                kids.into_iter().for_each(|x| self.plans_in(x));
            }
        }
    }
    /// Does every way out of `e` build the same one-field constructor?
    fn constructed(&mut self, e: E, me: V, ps: &[V], params: &[Pass], k: &mut Option<ConId>) -> bool {
        let mut found = |s: &Self, c: ConId| {
            let con = s.c.con_of(c);
            let ok = con.family == 1
                && con.fields.len() == 1
                && con.ex.is_empty()
                && matches!(s.c.rep(con.fields[0]), Rep::Int | Rep::Double)
                && !con.dict
                && c != s.c.ret_con
                && k.is_none_or(|k| k == c);
            *k = Some(c);
            ok
        };
        match self.c.at(e) {
            CE::Con(c, ..) => found(self, c),
            CE::Var(v) => match ps.iter().position(|p| *p == v).map(|i| params[i]) {
                Some(Pass::Unbox(c)) => found(self, c),
                _ => false,
            },
            CE::App(_, l) => {
                let Some((v, ..)) = self.call(e) else { return false };
                if v == me {
                    return l.len as usize == ps.len();
                }
                if let Some(p) = &self.plans[v.0 as usize] {
                    if let (Some(c), true) = (p.result, l.len as usize == p.params.len()) {
                        return found(self, c);
                    }
                }
                self.sigs[v.0 as usize].as_ref().is_some_and(|s| s.free.is_none() && s.arity == l.len)
            }
            CE::Let(_, _, b) | CE::Rec(_, _, b) => self.constructed(b, me, ps, params, k),
            CE::Join(_, _, r, b, _) => {
                self.constructed(r, me, ps, params, k) && self.constructed(b, me, ps, params, k)
            }
            CE::Jump(..) => true,
            CE::Case(_, _, _, alts) => {
                self.c.alts(alts).to_vec().iter().all(|a| self.constructed(a.body, me, ps, params, k))
            }
            CE::Prim(p, ..) => self.c.prims[p.0 as usize].op == Op::Raise,
            _ => false,
        }
    }
    fn worker_var(&mut self, v: V, e: E, params: &[Pass], result: Option<ConId>) -> V {
        let (tvs, ps, b) = self.split(e);
        let ps = self.c.vec(ps);
        let mut args = Vec::new();
        for (p, how) in ps.iter().zip(params) {
            let t = self.c.vars[p.0 as usize].ty;
            match how {
                Pass::Keep => args.push(t),
                Pass::Absent => {}
                Pass::Unbox(k) => args.extend(self.fields(*k, t).1),
            }
        }
        if args.is_empty() {
            args.push(self.world());
        }
        let r = match result {
            Some(k) => self.c.con_of(k).fields[0],
            None => self.c.type_of(b),
        };
        let t = self.c.tys.funcs(&args, r);
        let tvs = self.c.vec(tvs);
        let t = self.c.tys.forall(&tvs, &[], t);
        let var = self.c.vars[v.0 as usize];
        let n = format!("$w{}", self.c.names.str(var.name));
        let w = self.new_var(&n, t);
        self.c.vars[w.0 as usize].own = var.own;
        w
    }
    fn world(&mut self) -> Ty {
        self.c.tys.con(self.c.h.known.world, &[])
    }
    fn new_var(&mut self, n: &str, t: Ty) -> V {
        let v = self.c.fresh(n, t);
        self.sigs.push(None);
        self.early.push(false);
        self.cased.push(false);
        self.used.push(true);
        self.plans.push(None);
        v
    }
    /// Type arguments and field types of constructor `k` for a value of type `t`.
    fn fields(&mut self, k: ConId, t: Ty) -> (Vec<Ty>, Vec<Ty>) {
        let t = self.c.expose(t);
        let tys = match self.c.tys.node(t) {
            TyNode::Con(_, l) => self.c.tys.vec(l),
            // Code that copies for several types share.
            _ => vec![self.c.tys.any(); self.c.con_of(k).univ.len()],
        };
        let s = self.c.con_subst(k, &tys);
        let fs = self.c.con_of(k).fields.clone();
        let fs = fs.into_iter().map(|f| self.c.tys.subst(f, &s)).collect();
        (tys, fs)
    }

    // ----- rewriting -----

    /// Parameters of the worker, and the originals rebuilt around `body`.
    fn params(&mut self, ps: &[V], how: &[Pass], mut body: E) -> (Vec<V>, E) {
        let mut out = Vec::new();
        let mut lets = Vec::new();
        for (p, h) in ps.iter().zip(how) {
            match h {
                Pass::Keep => out.push(*p),
                Pass::Absent => {}
                Pass::Unbox(k) => {
                    let t = self.c.vars[p.0 as usize].ty;
                    let (tys, fs) = self.fields(*k, t);
                    let name = self.c.names.str(self.c.vars[p.0 as usize].name).to_string();
                    let vs: Vec<V> = fs.into_iter().map(|f| self.new_var(&name, f)).collect();
                    let es: Vec<E> = vs.iter().map(|v| self.c.var(*v)).collect();
                    let (tys, es) = (self.c.mk_tys(&tys), self.c.mk(&es));
                    let con = self.c.e(CE::Con(*k, tys, es));
                    lets.push((*p, con));
                    out.extend(vs);
                }
            }
        }
        for (p, con) in lets.into_iter().rev() {
            body = self.c.e(CE::Let(p, con, body));
        }
        (out, body)
    }
    fn worker(&mut self, e: E, p: &Plan) -> E {
        let (tvs, ps, b) = self.split(e);
        let ps = self.c.vec(ps);
        let mut body = self.rewrite(b);
        if let Some(k) = p.result {
            let t = self.c.type_of(b);
            body = self.open(body, k, t);
        }
        let (mut vs, body) = self.params(&ps, &p.params, body);
        if vs.is_empty() {
            let t = self.world();
            vs.push(self.new_var("w", t));
        }
        let l = self.c.mk(&vs);
        let f = self.c.e(CE::Lam(l, body));
        let tvs = self.c.vec(tvs);
        self.c.ty_lam(&tvs, f)
    }
    /// `case e of K x -> x`
    fn open(&mut self, e: E, k: ConId, t: Ty) -> E {
        let f = self.c.con_of(k).fields[0];
        let x = self.new_var("r", f);
        let b = self.new_var("r", t);
        let body = self.c.var(x);
        let vars = self.c.mk(&[x]);
        self.c.case(e, b, f, &[Alt { con: AltCon::Con(k), tvs: List::new(0, 0), vars, body }])
    }
    /// The original function in terms of its worker, with new binders.
    fn wrapper(&mut self, e: E, p: &Plan) -> E {
        let (tvs, ps, b) = self.split(e);
        let res = self.c.type_of(b);
        let mut nps = Vec::new();
        for q in self.c.vec(ps) {
            let var = self.c.vars[q.0 as usize];
            let name = self.c.names.str(var.name).to_string();
            nps.push(self.new_var(&name, var.ty));
        }
        let tvs = self.c.vec(tvs);
        let tys: Vec<Ty> = tvs.iter().map(|v| self.c.tys.var(*v)).collect();
        let f = self.c.var(p.worker);
        let f = self.c.ty_app(f, &tys);
        let args: Vec<E> = nps.iter().map(|v| self.c.var(*v)).collect();
        let body = self.unboxing(&args, &nps, &p.params, res, |s, mut args| {
            if args.is_empty() {
                let t = s.world();
                args.push(s.c.int(0, t));
            }
            let call = s.c.app(f, &args);
            let Some(k) = p.result else { return call };
            let ft = s.c.con_of(k).fields[0];
            let r = s.new_var("r", ft);
            let re = s.c.var(r);
            let tys = s.fields(k, res).0;
            let (tys, l) = (s.c.mk_tys(&tys), s.c.mk(&[re]));
            let con = s.c.e(CE::Con(k, tys, l));
            s.c.eval(call, r, res, con)
        });
        let l = self.c.mk(&nps);
        let f = self.c.e(CE::Lam(l, body));
        self.c.ty_lam(&tvs, f)
    }
    /// Evaluates and takes apart `args` as planned, then builds the call.
    fn unboxing(
        &mut self,
        args: &[E],
        ps: &[V],
        how: &[Pass],
        res: Ty,
        call: impl FnOnce(&mut Self, Vec<E>) -> E,
    ) -> E {
        let mut out = Vec::new();
        let mut cases = Vec::new();
        for ((a, p), h) in args.iter().zip(ps).zip(how) {
            match h {
                Pass::Keep => out.push(*a),
                Pass::Absent => {}
                Pass::Unbox(k) => {
                    let t = self.c.vars[p.0 as usize].ty;
                    let (_, fs) = self.fields(*k, t);
                    let vs: Vec<V> = fs.into_iter().map(|f| self.new_var("u", f)).collect();
                    out.extend(vs.iter().map(|v| self.c.var(*v)));
                    cases.push((*a, *k, vs, t));
                }
            }
        }
        let mut e = call(self, out);
        for (a, k, vs, t) in cases.into_iter().rev() {
            let b = self.new_var("b", t);
            let vars = self.c.mk(&vs);
            e = self.c.case(a, b, res, &[Alt { con: AltCon::Con(k), tvs: List::new(0, 0), vars, body: e }]);
        }
        e
    }

    fn list(&mut self, l: List<E>) -> List<E> {
        let v: Vec<E> = self.c.vec(l).into_iter().map(|x| self.rewrite(x)).collect();
        self.c.mk(&v)
    }
    /// Evaluates the strict and the cheap arguments of a call beforehand.
    /// So that a strict field still holds a value: a constructor in it may have
    /// got something to do first.
    fn strict_args(&mut self, sig: Option<&Sig>, args: &mut [E], con: Option<ConId>) -> Vec<(V, E)> {
        let fields = con.map_or(vec![], |k| self.c.con_of(k).strict.clone());
        let first = args.len() - fields.len().min(args.len());
        let mut evals = Vec::new();
        for (i, a) in args.iter_mut().enumerate() {
            let s = sig.is_some_and(|s| s.strict.get(i) == Some(&true)) || i >= first && fields.get(i - first) == Some(&true) || self.cheap(*a);
            let trivial = matches!(self.c.at(*a), CE::Var(_) | CE::Lit(..) | CE::Con(..) | CE::Lam(..) | CE::TyApp(..));
            if s && !(trivial && !self.cheap(*a)) && !self.unlifted(*a) {
                let t = self.c.type_of(*a);
                let v = self.new_var("s", t);
                let x = self.c.var(v);
                evals.push((v, std::mem::replace(a, x)));
            }
        }
        evals
    }
    fn evals(&mut self, evals: Vec<(V, E)>, t: Ty, mut e: E) -> E {
        for (v, x) in evals.into_iter().rev() {
            e = self.c.eval(x, v, t, e);
        }
        e
    }

    /// Like `rewrite`, but a constructor stays one, as nothing can go before it.
    fn rewrite_value(&mut self, e: E) -> E {
        let CE::Con(k, t, l) = self.c.at(e) else { return self.rewrite(e) };
        let l = self.c.vec(l).into_iter().map(|x| self.rewrite_value(x)).collect::<Vec<_>>();
        let l = self.c.mk(&l);
        self.c.e(CE::Con(k, t, l))
    }

    fn rewrite(&mut self, e: E) -> E {
        let n = match self.c.at(e) {
            CE::Var(_) | CE::Lit(..) => return e,
            CE::App(f, l) => {
                let l = self.list(l);
                let known = self.call(e).map(|c| c.0);
                let sig = known.and_then(|v| self.sigs[v.0 as usize].clone()).filter(|s| s.arity <= l.len);
                let f = if known.is_some() { f } else { self.rewrite(f) };
                let mut args = self.c.vec(l);
                let ev = self.strict_args(sig.as_ref(), &mut args, None);
                if !ev.is_empty() {
                    let l = self.c.mk(&args);
                    let e = self.c.e(CE::App(f, l));
                    let t = self.c.type_of(e);
                    return self.evals(ev, t, e);
                }
                CE::App(f, l)
            }
            CE::TyApp(f, l) => CE::TyApp(self.rewrite(f), l),
            CE::Lam(vs, b) => CE::Lam(vs, self.rewrite(b)),
            CE::TyLam(vs, b) => CE::TyLam(vs, self.rewrite(b)),
            CE::Con(k, t, l) => {
                let l = self.list(l);
                let mut args = self.c.vec(l);
                let ev = self.strict_args(None, &mut args, Some(k));
                let l = self.c.mk(&args);
                let e = self.c.e(CE::Con(k, t, l));
                let t = self.c.type_of(e);
                return self.evals(ev, t, e);
            }
            CE::Prim(k, t, l) => CE::Prim(k, t, self.list(l)),
            CE::Let(v, r, b) => {
                if let Some(p) = self.plans[v.0 as usize].clone() {
                    let w = self.worker(r, &p);
                    let f = self.wrapper(r, &p);
                    let b = self.rewrite(b);
                    let b = self.c.e(CE::Let(v, f, b));
                    CE::Let(p.worker, w, b)
                } else {
                    let value = matches!(self.c.at(r), CE::Con(..));
                    let r = self.rewrite(r);
                    let b = self.rewrite(b);
                    // Others rely on it that a value stays one.
                    let value = value && !matches!(self.c.at(r), CE::Con(..));
                    if self.early[v.0 as usize] || value || self.cheap(r) {
                        let t = self.c.type_of(b);
                        return self.c.eval(r, v, t, b);
                    }
                    CE::Let(v, r, b)
                }
            }
            CE::Rec(vs, rs, b) => {
                let vs = self.c.vec(vs);
                let rs = self.c.vec(rs);
                let mut nvs = Vec::new();
                let mut nrs = Vec::new();
                let mut wraps = Vec::new();
                for (v, r) in vs.iter().zip(&rs) {
                    if let Some(p) = self.plans[v.0 as usize].clone() {
                        nvs.push(p.worker);
                        nrs.push(self.worker(*r, &p));
                        wraps.push((*v, *r, p));
                    } else {
                        nvs.push(*v);
                        nrs.push(self.rewrite_value(*r));
                    }
                }
                let mut b = self.rewrite(b);
                // Each scope gets its own copy of the wrappers, which are not
                // recursive and so can be inlined.
                for (v, r, p) in wraps {
                    let f = self.wrapper(r, &p);
                    b = self.c.e(CE::Let(v, f, b));
                    for x in nrs.iter_mut() {
                        let t = self.c.vars[v.0 as usize];
                        let name = self.c.names.str(t.name).to_string();
                        let v2 = self.new_var(&name, t.ty);
                        let f = self.wrapper(r, &p);
                        *x = self.under_binders(*x, v, v2, f);
                    }
                }
                let (nvs, nrs) = (self.c.mk(&nvs), self.c.mk(&nrs));
                CE::Rec(nvs, nrs, b)
            }
            CE::Case(s, b, t, alts) => {
                let s = self.rewrite(s);
                let mut out = self.c.alts(alts).to_vec();
                for a in &mut out {
                    a.body = self.rewrite(a.body);
                }
                let alts = self.c.mk_alts(&out);
                CE::Case(s, b, t, alts)
            }
            CE::Join(j, vs, r, b, rec) => {
                let mut vs = vs;
                let mut r = self.rewrite(r);
                if let Some(p) = self.plans[j.0 as usize].clone() {
                    let ps = self.c.vec(vs);
                    let (nvs, body) = self.params(&ps, &p.params, r);
                    vs = self.c.mk(&nvs);
                    r = body;
                }
                // The parameters are needed for rewriting the jumps.
                let b = self.rewrite(b);
                CE::Join(j, vs, r, b, rec)
            }
            CE::Jump(j, l, t) => {
                let l2 = self.list(l);
                let Some(sig) = self.sigs[j.0 as usize].clone() else { return self.c.e(CE::Jump(j, l2, t)) };
                let mut args = self.c.vec(l2);
                let ev = self.strict_args(Some(&sig), &mut args, None);
                let e = match self.plans[j.0 as usize].clone() {
                    None => {
                        let l = self.c.mk(&args);
                        self.c.e(CE::Jump(j, l, t))
                    }
                    Some(p) => {
                        // Stand-ins that carry the types of the parameters.
                        let mut ps = Vec::new();
                        for a in &args {
                            let t = self.c.type_of(*a);
                            ps.push(self.new_var("p", t));
                        }
                        self.unboxing(&args, &ps, &p.params, t, |s, args| {
                            let l = s.c.mk(&args);
                            s.c.e(CE::Jump(j, l, t))
                        })
                    }
                };
                return self.evals(ev, t, e);
            }
        };
        self.c.e(n)
    }
    /// Puts `let v2 = f` inside the parameters of the function `e`, where `v2`
    /// takes the place of `v`.
    fn under_binders(&mut self, e: E, v: V, v2: V, f: E) -> E {
        match self.c.at(e) {
            CE::TyLam(vs, b) => {
                let b = self.under_binders(b, v, v2, f);
                self.c.e(CE::TyLam(vs, b))
            }
            CE::Lam(vs, b) => {
                let b = self.under_binders(b, v, v2, f);
                self.c.e(CE::Lam(vs, b))
            }
            _ => {
                let e = self.c.replace(e, v, v2);
                self.c.e(CE::Let(v2, f, e))
            }
        }
    }
}
