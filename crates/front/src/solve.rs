//! Class constraint solving: givens, instances, superclasses, defaulting and
//! the contexts of derived instances.
use crate::hir::*;
use crate::typecheck::*;
use crate::types::*;
use syntax::span::Span;

pub struct Scope {
    pub parent: ScopeId,
    /// Available dictionaries, superclasses included.
    pub givens: Vec<(Ty, EvId)>,
    /// Given equalities, as solutions for skolems.
    pub eqs: Vec<(TvId, Ty)>,
    /// This scope or an outer one has equalities.
    pub any_eq: bool,
}

pub struct Wanted {
    pub pred: Ty,
    pub ev: EvId,
    pub scope: ScopeId,
    pub span: Span,
}

pub struct InstTy {
    pub tvs: Vec<TvId>,
    pub ctx: Vec<Ty>,
    pub args: Vec<Ty>,
    pub dicts: Vec<DictVar>,
    pub supers: Vec<EvId>,
    /// Newtype deriving: constraint on the represented type and its evidence.
    pub rep: Option<(Ty, EvId)>,
}

enum Outcome {
    Done,
    Stuck,
    /// No instance can ever match.
    Impossible,
}

enum Match {
    Yes(Vec<(TvId, Ty)>),
    No,
    /// Depends on a metavariable.
    Maybe,
}

impl Checker<'_> {
    fn new_ev(&mut self, e: Ev) -> EvId {
        self.t.evs.push(e);
        EvId(self.t.evs.len() as u32 - 1)
    }
    pub fn want(&mut self, pred: Ty, span: Span) -> EvId {
        let ev = self.new_ev(Ev::Unsolved);
        self.wanted.push(Wanted { pred, ev, scope: self.scope, span });
        ev
    }

    /// Opens a scope in which `dicts` prove the class constraints of `preds`.
    pub fn push_givens(&mut self, dicts: &[DictVar], preds: &[Ty]) {
        if preds.is_empty() {
            return;
        }
        let mut givens = Vec::new();
        let classes: Vec<Ty> =
            preds.iter().copied().filter(|p| matches!(self.t.tys.node(*p), TyNode::Dict(..))).collect();
        for (d, p) in dicts.iter().zip(classes) {
            let ev = self.new_ev(Ev::Given(*d));
            self.add_given(p, ev, &mut givens);
        }
        let mark = self.active.len();
        for p in preds {
            if let TyNode::Eq(a, b) = self.t.tys.node(*p) {
                self.assume(a, b);
            }
        }
        let eqs: Vec<(TvId, Ty)> =
            self.active[mark..].iter().map(|v| (*v, self.tv_is[v.0 as usize].unwrap())).collect();
        for (v, _) in &eqs {
            self.t.tys.loose[v.0 as usize] = true;
        }
        let any_eq = !eqs.is_empty() || self.scopes[self.scope.0 as usize].any_eq;
        self.scopes.push(Scope { parent: self.scope, givens, eqs, any_eq });
        self.scope = ScopeId(self.scopes.len() as u32 - 1);
    }
    pub fn set_scope(&mut self, s: ScopeId) {
        if s == self.scope {
            return;
        }
        self.scope = s;
        for v in std::mem::take(&mut self.active) {
            self.tv_is[v.0 as usize] = None;
        }
        let mut s = &self.scopes[s.0 as usize];
        while s.any_eq {
            for (v, t) in &s.eqs {
                self.tv_is[v.0 as usize] = Some(*t);
                self.active.push(*v);
            }
            s = &self.scopes[s.parent.0 as usize];
        }
    }
    /// Takes `a ~ b` as given by solving a skolem.
    fn assume(&mut self, a: Ty, b: Ty) {
        let (a, b) = (self.head(a), self.head(b));
        if a == b {
            return;
        }
        match (self.t.tys.node(a), self.t.tys.node(b)) {
            (TyNode::Meta(_), _) | (_, TyNode::Meta(_)) => {
                self.unify(a, b);
            }
            (TyNode::Var(v), TyNode::Var(w)) => {
                // The inner one is defined by the outer one.
                let (v, t) = if self.tv_level[v.0 as usize] >= self.tv_level[w.0 as usize] { (v, b) } else { (w, a) };
                self.tv_is[v.0 as usize] = Some(t);
                self.active.push(v);
            }
            (TyNode::Var(v), _) | (_, TyNode::Var(v)) => {
                let t = if matches!(self.t.tys.node(a), TyNode::Var(_)) { b } else { a };
                let t = self.norm(t);
                let mut free = Vec::new();
                self.t.tys.free_vars(t, &mut free);
                if !free.contains(&v) {
                    self.tv_is[v.0 as usize] = Some(t);
                    self.active.push(v);
                }
            }
            (TyNode::Con(c, xs), TyNode::Con(d, ys)) if c == d && xs.len == ys.len => {
                let (xs, ys) = (self.t.tys.vec(xs), self.t.tys.vec(ys));
                xs.into_iter().zip(ys).for_each(|(x, y)| self.assume(x, y));
            }
            (TyNode::App(f, x), TyNode::App(g, y)) => {
                self.assume(f, g);
                self.assume(x, y);
            }
            // Anything else can never hold: the code is unreachable.
            _ => {}
        }
    }
    fn add_given(&mut self, p: Ty, ev: EvId, out: &mut Vec<(Ty, EvId)>) {
        if out.iter().any(|(q, _)| *q == p) {
            return;
        }
        out.push((p, ev));
        let TyNode::Dict(c, args) = self.t.tys.node(p) else { return };
        let args = self.t.tys.vec(args);
        let ct = &self.t.classes[c.0 as usize];
        let supers = ct.supers.clone();
        let s: Vec<(TvId, Ty)> = ct.tvs.iter().copied().zip(args).collect();
        for (i, q) in supers.into_iter().enumerate() {
            let q = self.t.tys.subst(q, &s);
            let e = self.new_ev(Ev::Super(ev, i as u32));
            self.add_given(q, e, out);
        }
    }
    /// Evidence for exactly `p` from the current scope outwards.
    pub fn by_given(&mut self, p: Ty) -> Option<EvId> {
        let mut s = self.scope;
        while s.0 != 0 {
            for i in 0..self.scopes[s.0 as usize].givens.len() {
                let (g, ev) = self.scopes[s.0 as usize].givens[i];
                if g == p || (self.t.tys.has_meta(g) || !self.active.is_empty()) && self.norm(g) == p {
                    return Some(ev);
                }
            }
            s = self.scopes[s.0 as usize].parent;
        }
        None
    }
    /// Drops duplicates and constraints that another one's superclasses give.
    pub fn minimal(&mut self, preds: Vec<Ty>) -> Vec<Ty> {
        let mut out: Vec<Ty> = Vec::new();
        for p in preds {
            if !out.contains(&p) {
                out.push(p);
            }
        }
        let closures: Vec<Vec<Ty>> = out
            .iter()
            .map(|p| {
                let mut v = Vec::new();
                self.add_given(*p, EvId(0), &mut v);
                v.into_iter().skip(1).map(|x| x.0).collect()
            })
            .collect();
        let implied = |p: &Ty| closures.iter().any(|c| c.contains(p));
        out.iter().copied().filter(|p| !implied(p)).collect()
    }

    /// Solves what it can among the constraints added since `mark`.
    pub fn solve_from(&mut self, mark: usize) {
        self.solve_pass(mark, false);
    }
    fn solve_pass(&mut self, mark: usize, last: bool) -> bool {
        let mut progress = false;
        let mut work = self.wanted.split_off(mark);
        work.reverse();
        let mut left = Vec::new();
        while let Some(w) = work.pop() {
            match self.solve_one(&w, last) {
                Outcome::Done => {
                    progress = true;
                    // Constraints of the instance's context.
                    let new = self.wanted.split_off(mark);
                    work.extend(new.into_iter().rev());
                }
                Outcome::Stuck | Outcome::Impossible => left.push(w),
            }
        }
        self.wanted.extend(left);
        progress
    }

    fn solve_one(&mut self, w: &Wanted, last: bool) -> Outcome {
        let saved = self.scope;
        self.set_scope(w.scope);
        let r = self.solve_scoped(w, last);
        self.set_scope(saved);
        r
    }
    fn solve_scoped(&mut self, w: &Wanted, last: bool) -> Outcome {
        let p = self.norm(w.pred);
        let closed = !self.t.tys.has_meta(p) && !self.t.tys.has_var(p);
        if closed {
            if let Some(e) = self.closed.get(&p) {
                self.t.evs[w.ev.0 as usize] = Ev::Same(*e);
                return Outcome::Done;
            }
        }
        let r = self.solve_in(w, p, last);
        if closed && matches!(r, Outcome::Done) {
            self.closed.insert(p, w.ev);
        }
        r
    }

    fn solve_in(&mut self, w: &Wanted, p: Ty, last: bool) -> Outcome {
        if let Some(e) = self.by_given(p) {
            self.t.evs[w.ev.0 as usize] = Ev::Same(e);
            return Outcome::Done;
        }
        let (c, args) = match self.t.tys.node(p) {
            TyNode::Dict(c, l) => (c, self.t.tys.vec(l)),
            TyNode::Eq(a, b) => return if self.unify(a, b) { Outcome::Done } else { Outcome::Impossible },
            _ => return Outcome::Impossible,
        };
        if c == self.h.known.c_typeable {
            return self.typeable(w, c, args[0]);
        }
        let mut best: Option<(InstId, Vec<(TvId, Ty)>)> = None;
        let mut maybe = false;
        for i in 0..self.by_class[c.0 as usize].len() {
            let id = self.by_class[c.0 as usize][i];
            match self.match_inst(id, &args) {
                Match::No => {}
                Match::Maybe => maybe = true,
                Match::Yes(s) => {
                    let better = match &best {
                        None => true,
                        // Overlap: the more specific head wins.
                        Some((b, _)) => {
                            let head = self.t.inst_tys[id.0 as usize].args.clone();
                            matches!(self.match_inst(*b, &head), Match::Yes(_))
                        }
                    };
                    if better {
                        best = Some((id, s));
                    }
                }
            }
        }
        if maybe && !(last && best.is_some()) {
            return Outcome::Stuck;
        }
        let Some((id, mut s)) = best else {
            return if self.t.tys.has_meta(p) && args.iter().any(|a| self.open_head(*a)) {
                Outcome::Stuck
            } else {
                Outcome::Impossible
            };
        };
        let it = &self.t.inst_tys[id.0 as usize];
        let (tvs, ctx) = (it.tvs.clone(), it.ctx.clone());
        for v in &tvs {
            if !s.iter().any(|(w, _)| w == v) {
                s.push((*v, self.fresh()));
            }
        }
        let tys: Vec<Ty> = tvs.iter().map(|v| s.iter().find(|(w, _)| w == v).unwrap().1).collect();
        let mut evs = Vec::new();
        for q in ctx {
            let q = self.t.tys.subst(q, &s);
            if let TyNode::Eq(a, b) = self.t.tys.node(q) {
                if !self.unify(a, b) {
                    return Outcome::Impossible;
                }
            } else {
                evs.push(self.want(q, w.span));
            }
        }
        self.t.evs[w.ev.0 as usize] = Ev::Inst(id, tys, evs);
        Outcome::Done
    }

    fn open_head(&self, t: Ty) -> bool {
        match self.t.tys.node(self.head(t)) {
            TyNode::Meta(_) => true,
            TyNode::App(f, _) => self.open_head(f),
            _ => false,
        }
    }

    fn typeable(&mut self, w: &Wanted, c: ClassId, t: Ty) -> Outcome {
        match self.t.tys.node(t) {
            TyNode::Con(tc, l) => {
                let args = self.t.tys.vec(l);
                let evs = args.into_iter().map(|a| self.want_class(c, a, w.span)).collect();
                self.t.evs[w.ev.0 as usize] = Ev::Typeable(tc, evs);
                Outcome::Done
            }
            TyNode::Meta(_) | TyNode::App(..) => Outcome::Stuck,
            _ => Outcome::Impossible,
        }
    }

    pub fn add_instance(&mut self, i: InstId) {
        let c = self.h.insts[i.0 as usize].class;
        let args = self.t.inst_tys[i.0 as usize].args.clone();
        for j in self.by_class[c.0 as usize].clone() {
            let other = self.t.inst_tys[j.0 as usize].args.clone();
            let same = matches!(self.match_inst(j, &args), Match::Yes(_))
                && matches!(self.match_inst(i, &other), Match::Yes(_));
            let repl = |i: InstId| self.h.modules[self.h.insts[i.0 as usize].module.0 as usize].repl;
            if same && repl(i) && repl(j) {
                // Typed again at the prompt: the new one counts.
                self.by_class[c.0 as usize].retain(|k| *k != j);
                continue;
            }
            if same {
                let p = self.t.tys.dict(c, &args);
                let m = format!("duplicate instance declaration for `{}'", self.show(p));
                self.err(self.h.insts[i.0 as usize].span, m);
                return;
            }
        }
        self.by_class[c.0 as usize].push(i);
    }

    fn match_inst(&self, i: InstId, args: &[Ty]) -> Match {
        let head = &self.t.inst_tys[i.0 as usize].args;
        let mut s = Vec::new();
        let mut maybe = false;
        for (h, a) in head.iter().zip(args) {
            match self.match_ty(*h, *a, &mut s) {
                Some(true) => {}
                Some(false) => maybe = true,
                None => return Match::No,
            }
        }
        if maybe { Match::Maybe } else { Match::Yes(s) }
    }
    /// One-way matching. `Some(false)` when a metavariable is in the way.
    fn match_ty(&self, pat: Ty, t: Ty, s: &mut Vec<(TvId, Ty)>) -> Option<bool> {
        let t = self.head(t);
        match (self.t.tys.node(pat), self.t.tys.node(t)) {
            (TyNode::Var(v), _) => match s.iter().find(|(w, _)| *w == v) {
                None => {
                    s.push((v, t));
                    Some(true)
                }
                Some((_, u)) if *u == t => Some(true),
                Some((_, u)) if self.t.tys.has_meta(*u) || self.t.tys.has_meta(t) => Some(false),
                _ => None,
            },
            (_, TyNode::Meta(_)) => Some(false),
            (TyNode::Con(c, xs), TyNode::Con(d, ys)) => {
                if c != d || xs.len != ys.len {
                    return None;
                }
                let mut all = true;
                for (x, y) in self.t.tys.list(xs).zip(self.t.tys.list(ys)) {
                    all &= self.match_ty(x, y, s)?;
                }
                Some(all)
            }
            (TyNode::App(f, x), TyNode::App(g, y)) => Some(self.match_ty(f, g, s)? & self.match_ty(x, y, s)?),
            (TyNode::Con(..), TyNode::App(f, _)) if self.open_head(f) => Some(false),
            _ if pat == t => Some(true),
            _ => None,
        }
    }

    // ----- end of a module -----

    pub fn finish_module(&mut self) {
        loop {
            while self.solve_pass(0, false) {}
            if !self.default_one() {
                break;
            }
        }
        while self.solve_pass(0, true) {}
        let left = std::mem::take(&mut self.wanted);
        for w in left {
            let p = self.zonk(w.pred);
            let s = self.show(p);
            let mut ms = Vec::new();
            self.free_metas(p, &mut ms);
            let m = if ms.is_empty() {
                format!("no instance for `{s}'")
            } else {
                format!("ambiguous type variable in the constraint `{s}'")
            };
            self.err(w.span, m);
        }
    }

    fn is_numeric(&self, c: ClassId) -> bool {
        if c == self.h.known.c_num {
            return true;
        }
        let supers = &self.t.classes[c.0 as usize].supers;
        supers.iter().any(|s| matches!(self.t.tys.node(*s), TyNode::Dict(d, _) if self.is_numeric(d)))
    }

    /// Applies the defaulting rule to one variable.
    fn default_one(&mut self) -> bool {
        let mut seen: Vec<(u32, Vec<ClassId>)> = Vec::new();
        for i in 0..self.wanted.len() {
            let p = self.zonk(self.wanted[i].pred);
            let TyNode::Dict(c, l) = self.t.tys.node(p) else { continue };
            for a in self.t.tys.vec(l) {
                let TyNode::Meta(m) = self.t.tys.node(a) else { continue };
                match seen.iter_mut().find(|(n, _)| *n == m) {
                    Some((_, cs)) => cs.push(c),
                    None => seen.push((m, vec![c])),
                }
            }
        }
        // The prompt uses GHC's extended rules.
        let repl = self.h.modules[self.module.0 as usize].repl;
        let shown = |c: ClassId| {
            let c = self.h.class(c);
            repl && c.module.0 == 0
                && matches!(self.names.str(c.name), "Show" | "Eq" | "Ord" | "Foldable" | "Traversable")
        };
        let declared = self.h.defaults.iter().find(|(m, _)| *m == self.module).map(|d| d.1.clone());
        let candidates: Vec<Ty> = match declared {
            None if repl => {
                let list = self.t.tys.con(self.h.known.list, &[]);
                vec![self.k.unit, list, self.k.integer, self.k.double]
            }
            None => vec![self.k.integer, self.k.double],
            Some(ts) => ts
                .into_iter()
                .filter_map(|t| match self.h.tys[t.0 as usize] {
                    HTy::Con(c) => Some(self.t.tys.con(c, &[])),
                    _ => None,
                })
                .collect(),
        };
        for (m, cs) in seen {
            if !cs.iter().any(|c| self.is_numeric(*c) || shown(*c)) {
                continue;
            }
            for t in &candidates {
                let fits = cs.iter().all(|c| {
                    self.h.class(*c).vars.len() > 1
                        || self.by_class[c.0 as usize]
                            .iter()
                            .any(|i| matches!(self.match_inst(*i, &[*t]), Match::Yes(_)))
                });
                if fits {
                    self.t.metas[m as usize].sol = Some(*t);
                    return true;
                }
            }
        }
        false
    }

    // ----- deriving -----

    /// The constraint `C rep` for a newtype-derived `C (T ..)`.
    pub fn rep_pred(&mut self, i: InstId) -> Option<Ty> {
        let c = self.h.insts[i.0 as usize].class;
        let args = self.t.inst_tys[i.0 as usize].args.clone();
        let (last, init) = args.split_last()?;
        let TyNode::Con(tc, targs) = self.t.tys.node(*last) else { return None };
        let targs = self.t.tys.vec(targs);
        let con = *self.h.tycon(tc).cons.first()?;
        let ct = &self.t.cons[con.0 as usize];
        let s: Vec<(TvId, Ty)> = ct.univ.iter().copied().zip(targs.iter().copied()).collect();
        let (mut rep, univ) = (ct.fields[0], ct.univ.clone());
        // `newtype T m a = T (S m a) deriving Monad`: drop the trailing
        // parameters that the class's argument lacks.
        for v in univ[targs.len()..].iter().rev() {
            let v = self.t.tys.var(*v);
            rep = match self.t.tys.node(rep) {
                TyNode::Con(c, l) => {
                    let l = self.t.tys.vec(l);
                    let (x, rest) = l.split_last()?;
                    if *x != v {
                        return None;
                    }
                    self.t.tys.con(c, rest)
                }
                TyNode::App(f, x) if x == v => f,
                _ => return None,
            };
        }
        let rep = self.t.tys.subst(rep, &s);
        let mut v = init.to_vec();
        v.push(rep);
        Some(self.t.tys.dict(c, &v))
    }

    /// Contexts of derived instances: the least ones that satisfy the
    /// constraints on the fields, found by iteration from empty contexts.
    pub fn derived_contexts(&mut self) {
        let todo: Vec<InstId> = (0..self.h.insts.len() as u32)
            .map(InstId)
            .filter(|i| {
                let i = &self.h.insts[i.0 as usize];
                i.infer_ctx && i.class != ClassId::NONE
            })
            .collect();
        for _ in 0..20 {
            let mut changed = false;
            for i in &todo {
                let old = self.t.inst_tys[i.0 as usize].ctx.clone();
                let new = self.derived_context(*i);
                if new != old {
                    changed = true;
                    let dicts = self.dict_vars(&new);
                    let it = &mut self.t.inst_tys[i.0 as usize];
                    (it.ctx, it.dicts) = (new, dicts);
                }
            }
            // Evidence found under the old contexts is no longer right.
            self.closed.clear();
            if !changed {
                return;
            }
        }
    }

    /// Constraints on the type constructors applied to something with `v`.
    fn around(&mut self, c: ClassId, t: Ty, v: TvId, out: &mut Vec<Ty>) {
        let mut free = Vec::new();
        self.t.tys.free_vars(t, &mut free);
        if !free.contains(&v) {
            return;
        }
        let mut head = None;
        match self.t.tys.node(t) {
            TyNode::App(f, x) => {
                head = Some(f);
                self.around(c, x, v, out);
            }
            TyNode::Con(k, l) => {
                let l = self.t.tys.vec(l);
                for x in &l {
                    self.around(c, *x, v, out);
                }
                if let Some((_, rest)) = l.split_last() {
                    head = Some(self.t.tys.con(k, rest));
                }
            }
            TyNode::Forall(_, _, b) => self.around(c, b, v, out),
            _ => {}
        }
        if let Some(h) = head.filter(|h| self.t.tys.has_var(*h)) {
            free.clear();
            self.t.tys.free_vars(h, &mut free);
            if !free.contains(&v) {
                out.push(self.t.tys.dict(c, &[h]));
            }
        }
    }

    fn derived_context(&mut self, i: InstId) -> Vec<Ty> {
        let inst = &self.h.insts[i.0 as usize];
        self.module = inst.module;
        let arg = *self.t.inst_tys[i.0 as usize].args.last().unwrap();
        let mut preds = Vec::new();
        if inst.via_newtype {
            preds.extend(self.rep_pred(i));
        } else if let TyNode::Con(tc, targs) = self.t.tys.node(arg) {
            let targs = self.t.tys.vec(targs);
            for c in &self.h.tycon(tc).cons {
                let ct = &self.t.cons[c.0 as usize];
                let s: Vec<(TvId, Ty)> = ct.univ.iter().copied().zip(targs.iter().copied()).collect();
                let missing = ct.univ[targs.len().min(ct.univ.len())..].first().copied();
                for f in ct.fields.clone() {
                    let f = self.t.tys.subst(f, &s);
                    if let Some(v) = missing {
                        // `Functor` and its like, for the types around `v`.
                        self.around(inst.class, f, v, &mut preds);
                        continue;
                    }
                    if self.t.tys.has_var(f) {
                        preds.push(self.t.tys.dict(inst.class, &[f]));
                    }
                }
            }
        }
        preds.dedup();
        let mark = self.wanted.len();
        for p in preds {
            self.want(p, inst.span);
        }
        self.solve_from(mark);
        let mut left = Vec::new();
        for w in self.wanted.split_off(mark) {
            let p = self.zonk(w.pred);
            if self.t.tys.has_var(p) {
                left.push(p);
            }
            // Closed failures are reported when the methods are checked.
        }
        left.sort_unstable();
        self.minimal(left)
    }
}
