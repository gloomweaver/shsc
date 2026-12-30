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
    /// The same for families that cannot be reduced.
    pub fams: Vec<(Ty, Ty)>,
    /// Unknown types of an outer level than this must not be found out here: with the
    /// equalities, what they seem to be is one of several ways to write it.
    pub closed_to: u32,
    /// The same as long as a given constraint that nobody knows yet may be an equality.
    pub maybe: u32,
    /// This scope or an outer one has equalities.
    pub any_eq: bool,
    /// There are givens that are variables or families, or quantified.
    pub open: bool,
    pub quantified: bool,
    /// There are givens without variables, or equalities: evidence for a
    /// constraint without variables may depend on the scope.
    pub local: bool,
    /// Equalities of something that nobody knows yet with hidden types. They say more
    /// once it is known.
    pub late: Vec<(Ty, Ty)>,
    /// Equalities that cannot hold, so that the code is never reached. They still make it
    /// well typed.
    pub never: Vec<(Ty, Ty)>,
}

pub struct Wanted {
    pub pred: Ty,
    pub ev: EvId,
    pub scope: ScopeId,
    pub level: u32,
    /// The instance that needs it, in `chain`.
    pub up: u32,
    pub span: Span,
    /// How many steps led here.
    pub depth: u32,
}

#[derive(Clone)]
pub struct InstTy {
    pub tvs: Vec<TvId>,
    pub ctx: Vec<Ty>,
    pub args: Vec<Ty>,
    pub dicts: Vec<DictVar>,
    pub supers: Vec<EvId>,
    /// Newtype deriving: constraint on the represented type and its evidence.
    pub rep: Option<(Ty, EvId)>,
    pub via: Option<Ty>,
    /// Kinds that arguments are written with.
    pub kinds: Vec<(u32, Ty)>,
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
        if !self.t.tys.meta_kinds.is_empty() {
            self.note_want(pred, ev);
        }
        self.wanted.push(Wanted { pred, ev, scope: self.scope, level: self.level, span, depth: self.depth, up: self.up });
        ev
    }

    /// Opens a scope in which `dicts` prove the class constraints of `preds`.
    pub fn push_givens(&mut self, dicts: &[DictVar], preds: &[Ty]) {
        if preds.is_empty() {
            return;
        }
        let mut givens = Vec::new();
        let classes: Vec<Ty> =
            preds.iter().copied().filter(|p| self.t.tys.has_ev(*p)).collect();
        for (d, p) in dicts.iter().zip(classes) {
            let ev = self.new_ev(Ev::Given(*d));
            self.add_given(p, ev, &mut givens);
        }
        let (mark, fam_mark, never) = (self.active.len(), self.fam_is.len(), self.never.len());
        let more = givens.iter().flat_map(|(p, _)| self.super_eqs(*p)).collect::<Vec<_>>();
        self.assume_all(preds.iter().chain(&more), mark, fam_mark);
        self.any_open |= givens.iter().any(|(p, _)| self.is_open(*p) && self.t.tys.has_meta(*p));
        let mut open = self.scopes[self.scope.0 as usize].open || givens.iter().any(|(p, _)| self.is_open(*p));
        if open {
            self.open_givens(&mut givens, mark, fam_mark);
            open = self.scopes[self.scope.0 as usize].open || givens.iter().any(|(p, _)| self.is_open(*p));
        }
        let quantified = self.scopes[self.scope.0 as usize].quantified
            || givens.iter().any(|(p, _)| matches!(self.t.tys.node(*p), TyNode::Forall(..)));
        let eqs: Vec<(TvId, Ty)> =
            self.active[mark..].iter().map(|v| (*v, self.tv_is[v.0 as usize].unwrap())).collect();
        for (v, _) in &eqs {
            self.t.tys.loose[v.0 as usize] = true;
        }
        let fams = self.fam_is[fam_mark..].to_vec();
        let late = std::mem::take(&mut self.late);
        self.any_late |= !late.is_empty();
        let never = self.never[never..].to_vec();
        let maybe = if givens.iter().any(|(p, _)| self.unknown(*p)) { self.level } else { 0 };
        let any_eq = maybe != 0 || !never.is_empty() || !eqs.is_empty() || !late.is_empty() || !fams.is_empty() || self.scopes[self.scope.0 as usize].any_eq;
        let local = any_eq || self.scopes[self.scope.0 as usize].local || givens.iter().any(|(p, _)| !self.t.tys.has_var(*p));
        // An equality for a type variable of the same pattern says nothing about others.
        let outer = !fams.is_empty() || !late.is_empty() || eqs.iter().any(|(v, _)| self.tv_level[v.0 as usize] < self.level);
        let closed_to = if outer { self.level } else { self.scopes[self.scope.0 as usize].closed_to };
        self.scopes.push(Scope { parent: self.scope, givens, eqs, fams, closed_to, maybe, any_eq, open, quantified, local, late, never });
        self.scope = ScopeId(self.scopes.len() as u32 - 1);
    }
    /// A constraint of which nothing is known.
    fn unknown(&self, p: Ty) -> bool {
        matches!(self.t.tys.node(p), TyNode::Meta(_)) && matches!(self.t.tys.node(self.head(p)), TyNode::Meta(_))
    }
    /// A constraint that may turn out to be any other.
    fn is_open(&self, p: Ty) -> bool {
        matches!(self.t.tys.node(p), TyNode::Var(_) | TyNode::App(..) | TyNode::Fam(..) | TyNode::Meta(_))
    }
    /// What the given constraints that are variables or families are by now.
    fn open_givens(&mut self, givens: &mut Vec<(Ty, EvId)>, mark: usize, fam_mark: usize) {
        for _ in 0..8 {
            let mut all: Vec<(Ty, EvId)> = givens.iter().copied().filter(|g| self.is_open(g.0)).collect();
            let mut s = self.scope;
            while s.0 != 0 {
                let sc = &self.scopes[s.0 as usize];
                if !sc.open {
                    break;
                }
                all.extend(sc.givens.iter().copied().filter(|g| self.is_open(g.0)));
                s = sc.parent;
            }
            let n = givens.len();
            for (p, ev) in all {
                let q = self.norm(p);
                if q != p && !givens.iter().any(|g| g.0 == q) && self.by_given_closed(q).is_none() {
                    let ev = self.new_ev(Ev::Cast(ev, q));
                    self.add_given(q, ev, givens);
                }
            }
            if givens.len() == n {
                return;
            }
            let more = givens[n..].to_vec().iter().flat_map(|(p, _)| self.super_eqs(*p)).collect::<Vec<_>>();
            self.assume_all(more.iter(), mark, fam_mark);
        }
    }
    /// Constraints that were given before anybody knew which: `Dict` in a pattern may be
    /// a `Dict (Show a)` only because of what follows.
    fn reopen(&mut self) {
        let mut s = self.scope;
        while self.scopes[s.0 as usize].open {
            for i in 0..self.scopes[s.0 as usize].givens.len() {
                let (p, ev) = self.scopes[s.0 as usize].givens[i];
                if !self.is_open(p) || !self.t.tys.has_meta(p) {
                    continue;
                }
                let q = self.norm(p);
                if self.is_open(q) || self.scopes[s.0 as usize].givens.iter().any(|g| g.0 == q) {
                    continue;
                }
                let ev = self.new_ev(Ev::Cast(ev, q));
                let mut all = Vec::new();
                self.add_given(q, ev, &mut all);
                let eqs: Vec<Ty> = [q].into_iter().chain(all.iter().map(|g| g.0)).flat_map(|p| [vec![p], self.super_eqs(p)].concat()).collect();
                for p in eqs {
                    if let TyNode::Eq(a, b) = self.t.tys.node(p) {
                        self.scopes[s.0 as usize].late.push((a, b));
                        self.scopes[s.0 as usize].any_eq = true;
                        self.any_late = true;
                    }
                }
                self.scopes[s.0 as usize].givens.extend(all);
            }
            let sc = &self.scopes[s.0 as usize];
            if sc.maybe != 0 && sc.late.is_empty() && sc.eqs.is_empty() && sc.fams.is_empty() && !sc.givens.iter().any(|g| self.unknown(g.0)) {
                self.scopes[s.0 as usize].maybe = 0;
            }
            s = self.scopes[s.0 as usize].parent;
        }
    }
    /// `by_given` without looking at open constraints.
    fn by_given_closed(&self, p: Ty) -> Option<EvId> {
        let mut s = self.scope;
        while s.0 != 0 {
            let sc = &self.scopes[s.0 as usize];
            if let Some(g) = sc.givens.iter().find(|g| g.0 == p) {
                return Some(g.1);
            }
            s = sc.parent;
        }
        None
    }
    fn assume_all<'a>(&mut self, preds: impl Iterator<Item = &'a Ty>, mark: usize, fam_mark: usize) {
        for p in preds {
            if let TyNode::Eq(a, b) = self.t.tys.node(*p) {
                self.assume(a, b);
            }
        }
        // What is now known may let an earlier equality say more.
        let mut seen: Vec<(Ty, Ty)> = Vec::new();
        while self.active.len() > mark || self.fam_is.len() > fam_mark {
            let next = self.fam_is.clone().into_iter().find_map(|(a, b)| {
                let n = self.norm_vars(a);
                (n != a && !matches!(self.t.tys.node(n), TyNode::Fam(..)) && !seen.contains(&(n, b))).then_some((n, b))
            });
            let Some((a, b)) = next else { break };
            seen.push((a, b));
            if seen.len() > 50 {
                break;
            }
            self.assume(a, b);
        }
    }
    pub fn set_scope(&mut self, s: ScopeId) {
        if s == self.scope {
            return;
        }
        self.scope = s;
        for v in std::mem::take(&mut self.active) {
            self.tv_is[v.0 as usize] = None;
        }
        self.fam_is.clear();
        self.never.clear();
        let mut s = &self.scopes[s.0 as usize];
        while s.any_eq {
            for (v, t) in &s.eqs {
                self.tv_is[v.0 as usize] = Some(*t);
                self.active.push(*v);
            }
            self.fam_is.extend(&s.fams);
            self.never.extend(&s.never);
            s = &self.scopes[s.parent.0 as usize];
        }
    }
    /// Whether something here may turn out to be equal that does not look so yet.
    pub fn waits(&self) -> bool {
        let mut s = &self.scopes[self.scope.0 as usize];
        while self.any_late && s.any_eq {
            if !s.late.is_empty() {
                return true;
            }
            s = &self.scopes[s.parent.0 as usize];
        }
        // A given constraint that nobody knows yet may be an equality.
        let mut s = &self.scopes[self.scope.0 as usize];
        while self.any_open && s.open {
            let open = |g: &(Ty, EvId)| {
                let p = self.head(g.0);
                matches!(self.t.tys.node(g.0), TyNode::Meta(_)) && (p == g.0 || !s.givens.iter().any(|q| q.0 == p))
            };
            if s.givens.iter().any(open) {
                return true;
            }
            s = &self.scopes[s.parent.0 as usize];
        }
        false
    }
    /// Uses the late equalities around that say something by now.
    fn catch_up(&mut self) {
        let mut around = Vec::new();
        let mut s = self.scope;
        while self.scopes[s.0 as usize].any_eq {
            if !self.scopes[s.0 as usize].late.is_empty() {
                around.push(s);
            }
            s = self.scopes[s.0 as usize].parent;
        }
        for s in around.into_iter().rev() {
            let (mark, fam_mark, never) = (self.active.len(), self.fam_is.len(), self.never.len());
            let late = std::mem::take(&mut self.scopes[s.0 as usize].late);
            let closed = self.closed_level(s);
            let level = std::mem::replace(&mut self.level, closed);
            late.into_iter().for_each(|(a, b)| self.assume(a, b));
            self.level = level;
            let eqs: Vec<(TvId, Ty)> = self.active[mark..].iter().map(|v| (*v, self.tv_is[v.0 as usize].unwrap())).collect();
            eqs.iter().for_each(|(v, _)| self.t.tys.loose[v.0 as usize] = true);
            let late = std::mem::take(&mut self.late);
            let sc = &mut self.scopes[s.0 as usize];
            sc.eqs.extend(eqs);
            sc.fams.extend(&self.fam_is[fam_mark..]);
            sc.never.extend(&self.never[never..]);
            sc.late = late;
        }
    }
    /// `v ~ t` makes their kinds the same, where one is a variable.
    fn assume_kind(&mut self, v: TvId, t: Ty) {
        let Some(k) = self.t.tys.tv_kinds.get(&v).copied() else { return };
        let j = self.t.tys.kind_of(t);
        let any = self.t.tys.any();
        if k == j || j == any || k == any || self.t.tys.has_meta(k) || self.t.tys.has_meta(j) {
            return;
        }
        if matches!(self.t.tys.node(k), TyNode::Var(_)) || matches!(self.t.tys.node(j), TyNode::Var(_)) {
            self.assume(k, j);
        }
    }
    /// Takes `a ~ b` as given by solving a skolem.
    fn assume(&mut self, a: Ty, b: Ty) {
        let ((a, na), (b, nb)) = (self.shape(a), self.shape(b));
        if a == b {
            return;
        }
        match (na, nb) {
            // Nothing says that an unknown type from outside is what it equals only here.
            (TyNode::Meta(m), _) | (_, TyNode::Meta(m)) if !self.guessing && self.t.metas[m as usize].level < self.level => self.late.push((a, b)),
            (TyNode::Meta(_), _) | (_, TyNode::Meta(_)) => {
                let old = std::mem::replace(&mut self.guessing, true);
                if !self.unify(a, b) {
                    self.late.push((a, b));
                }
                self.guessing = old;
            }
            (TyNode::Var(v), TyNode::Var(w)) => {
                // Both have the same kind.
                for (x, y) in [(v, w), (w, v)] {
                    if self.t.tys.has_kind(x) && !self.t.tys.has_kind(y) {
                        let k = self.t.tys.tv_kinds[&x];
                        self.t.tys.tv_kinds.insert(y, k);
                    }
                }
                self.assume_kind(v, b);
                // The inner one is defined by the outer one.
                let (v, t) = if self.tv_level[v.0 as usize] >= self.tv_level[w.0 as usize] { (v, b) } else { (w, a) };
                self.tv_is[v.0 as usize] = Some(t);
                self.active.push(v);
            }
            (TyNode::Var(v), _) | (_, TyNode::Var(v)) => {
                // `T (a :: k) ~ T (b :: Type)` says what `k` is.
                let u = if matches!(na, TyNode::Var(_)) { b } else { a };
                self.assume_kind(v, u);
                let t = if matches!(self.t.tys.node(a), TyNode::Var(_)) { b } else { a };
                let t = self.norm(t);
                let mut free = Vec::new();
                self.t.tys.free_vars(t, &mut free);
                if !free.contains(&v) {
                    self.tv_is[v.0 as usize] = Some(t);
                    self.active.push(v);
                } else if matches!(self.t.tys.node(t), TyNode::Fam(..)) {
                    let v = self.t.tys.var(v);
                    self.fam_is.push((t, v));
                } else if self.t.tys.has_fam(t) {
                    // `a ~ [F a]` is `a ~ [b], F [b] ~ b`.
                    let mut out = Vec::new();
                    let own = self.t.tys.var(v);
                    let t = self.name_fams(t, own, &mut out);
                    free.clear();
                    self.t.tys.free_vars(t, &mut free);
                    if !free.contains(&v) {
                        self.tv_is[v.0 as usize] = Some(t);
                        self.active.push(v);
                        self.fam_is.extend(out);
                    }
                }
            }
            (TyNode::Fam(c, xs), TyNode::Fam(d, ys)) if c == d && xs.len == ys.len && self.t.tys.is_data_fam(c) => {
                let (xs, ys) = (self.t.tys.vec(xs), self.t.tys.vec(ys));
                xs.into_iter().zip(ys).for_each(|(x, y)| self.assume(x, y));
            }
            (TyNode::Fam(c, xs), TyNode::Con(r, l)) | (TyNode::Con(r, l), TyNode::Fam(c, xs)) if self.t.tys.is_data_fam(c) => {
                let (xs, l) = (self.t.tys.vec(xs), self.t.tys.vec(l));
                if let Some((d, ys)) = self.t.tys.unrep(r, &l) {
                    if c == d && xs.len() == ys.len() {
                        xs.into_iter().zip(ys).for_each(|(x, y)| self.assume(x, y));
                    }
                }
            }
            (TyNode::Fam(c, _), _) if !self.t.tys.is_data_fam(c) => self.assume_fam(a, b),
            (_, TyNode::Fam(c, _)) if !self.t.tys.is_data_fam(c) => self.assume_fam(b, a),
            (TyNode::Con(c, xs), TyNode::Con(d, ys)) if c == d && xs.len == ys.len => {
                let (xs, ys) = (self.t.tys.vec(xs), self.t.tys.vec(ys));
                xs.into_iter().zip(ys).for_each(|(x, y)| self.assume(x, y));
            }
            (TyNode::App(f, x), TyNode::App(g, y)) => {
                self.assume(f, g);
                self.assume(x, y);
            }
            (TyNode::App(f, x), TyNode::Con(..) | TyNode::Dict(..)) | (TyNode::Con(..) | TyNode::Dict(..), TyNode::App(f, x)) => {
                let t = if matches!(self.t.tys.node(a), TyNode::App(..)) { b } else { a };
                if let Some((g, y)) = self.t.tys.split_app(t) {
                    self.assume(f, g);
                    self.assume(x, y);
                }
            }
            // Anything else can never hold: the code is unreachable.
            _ => self.never.push((a, b)),
        }
    }
    /// Takes `F a ~ t` as given.
    fn assume_fam(&mut self, fam: Ty, t: Ty) {
        let t = self.norm_vars(t);
        if !self.t.tys.mentions(t, fam) {
            return self.fam_is.push((fam, t));
        }
        if let TyNode::Fam(..) = self.t.tys.node(t) {
            return self.fam_is.push((t, fam));
        }
        // `F a ~ [G (F a)]' is `F a ~ [b], G (F a) ~ b'.
        let mut out = Vec::new();
        let t = self.name_fams(t, fam, &mut out);
        if !self.t.tys.mentions(t, fam) {
            self.fam_is.push((fam, t));
            self.fam_is.extend(out);
        }
    }
    /// Replaces the families around `inner', a variable or another family, by new variables.
    fn name_fams(&mut self, t: Ty, inner: Ty, out: &mut Vec<(Ty, Ty)>) -> Ty {
        if t == inner || !self.t.tys.has_fam(t) || !self.t.tys.mentions(t, inner) {
            return t;
        }
        if let TyNode::Fam(..) = self.t.tys.node(t) {
            if let Some(x) = out.iter().find(|x| x.0 == t) {
                return x.1;
            }
            let mut free = Vec::new();
            self.t.tys.free_vars(inner, &mut free);
            let w = match free.first() {
                Some(v) => self.copy_tv(*v),
                None => {
                    let t = self.names.intern("t");
                    self.new_tv(t)
                }
            };
            self.t.tys.loose[w.0 as usize] = true;
            let k = self.t.tys.kind_of(t);
            if Some(k) == self.t.tys.any {
                self.t.tys.tv_kinds.remove(&w);
            } else {
                self.t.tys.tv_kinds.insert(w, k);
            }
            let w = self.t.tys.var(w);
            out.push((t, w));
            return w;
        }
        match self.t.tys.node(t) {
            TyNode::Con(c, l) => {
                let l: Vec<Ty> = self.t.tys.vec(l).into_iter().map(|x| self.name_fams(x, inner, out)).collect();
                self.t.tys.con(c, &l)
            }
            TyNode::App(f, x) => {
                let (f, x) = (self.name_fams(f, inner, out), self.name_fams(x, inner, out));
                self.t.tys.app(f, x)
            }
            _ => t,
        }
    }
    /// Equalities that a class constraint implies directly.
    fn super_eqs(&mut self, p: Ty) -> Vec<Ty> {
        let TyNode::Dict(c, args) = self.t.tys.node(p) else { return vec![] };
        let ct = &self.t.classes[c.0 as usize];
        if ct.eqs.is_empty() {
            return vec![];
        }
        let s: Vec<(TvId, Ty)> = ct.tvs.iter().copied().zip(self.t.tys.vec(args)).collect();
        ct.eqs.clone().into_iter().map(|p| self.t.tys.subst(p, &s)).collect()
    }
    fn add_given(&mut self, p: Ty, ev: EvId, out: &mut Vec<(Ty, EvId)>) {
        self.add_given_at(p, ev, out, 0);
    }
    /// A superclass `forall (z :: k). C z` with `k` as it is for the class's own types.
    fn with_super_kinds(&mut self, q: Ty, s: &[(TvId, Ty)]) -> Ty {
        let bound = matches!(self.t.tys.node(q), TyNode::Forall(..)) && !self.t.tys.tv_kinds.is_empty();
        if bound { self.with_head_kinds(q, s, &[]) } else { q }
    }
    fn add_given_at(&mut self, p: Ty, ev: EvId, out: &mut Vec<(Ty, EvId)>, depth: u32) {
        let p = self.t.tys.pred(p);
        // Superclasses may go on for ever.
        if depth > 12 || out.iter().any(|(q, _)| *q == p) {
            return;
        }
        out.push((p, ev));
        if let TyNode::Forall(vs, ps, h) = self.t.tys.node(p) {
            // `forall a. ctx => C a` also has the superclasses of `C a`.
            let TyNode::Dict(c, args) = self.t.tys.node(h) else { return };
            let (vs, ps, args) = (self.t.tys.vec(vs), self.t.tys.vec(ps), self.t.tys.vec(args));
            let ct = &self.t.classes[c.0 as usize];
            let supers = ct.supers.clone();
            let s: Vec<(TvId, Ty)> = ct.tvs.iter().copied().zip(args).collect();
            for (i, q) in supers.into_iter().enumerate() {
                let q = self.with_super_kinds(q, &s);
                let q = self.t.tys.subst(q, &s);
                let dicts = self.dict_vars(&ps);
                let own: Vec<EvId> = dicts.iter().map(|d| self.new_ev(Ev::Given(*d))).collect();
                let tys: Vec<Ty> = vs.iter().map(|v| self.t.tys.var(*v)).collect();
                let e = self.new_ev(Ev::App(ev, tys, own, h));
                let mut e = self.new_ev(Ev::Super(e, i as u32));
                let (mut tvs, mut all, mut dicts, mut head) = (vs.clone(), ps.clone(), dicts, q);
                if let TyNode::Forall(ws, qs, h) = self.t.tys.node(q) {
                    // Both quantifiers together are one.
                    let (ws, qs) = (self.t.tys.vec(ws), self.t.tys.vec(qs));
                    let more = self.dict_vars(&qs);
                    let own: Vec<EvId> = more.iter().map(|d| self.new_ev(Ev::Given(*d))).collect();
                    let tys: Vec<Ty> = ws.iter().map(|v| self.t.tys.var(*v)).collect();
                    e = self.new_ev(Ev::App(e, tys, own, h));
                    tvs.extend(ws);
                    all.extend(qs);
                    dicts.extend(more);
                    head = h;
                }
                let q = self.t.tys.forall(&tvs, &all, head);
                let e = self.new_ev(Ev::Abs(q, Abs { tvs, dicts }, e));
                self.add_given_at(q, e, out, depth + 1);
            }
            return;
        }
        let TyNode::Dict(c, args) = self.t.tys.node(p) else { return };
        let args = self.t.tys.vec(args);
        let ct = &self.t.classes[c.0 as usize];
        let supers = ct.supers.clone();
        let s: Vec<(TvId, Ty)> = ct.tvs.iter().copied().zip(args).collect();
        for (i, q) in supers.into_iter().enumerate() {
            let q = self.with_super_kinds(q, &s);
            let q = self.t.tys.subst(q, &s);
            let e = self.new_ev(Ev::Super(ev, i as u32));
            self.add_given_at(q, e, out, depth + 1);
        }
    }
    /// What the equalities and functional dependencies among a wanted
    /// constraint's superclasses say about its metavariables.
    fn improve_supers(&mut self, p: Ty, span: Span) -> bool {
        let TyNode::Dict(c, _) = self.t.tys.node(p) else { return false };
        if !self.eq_classes[c.0 as usize] {
            return false;
        }
        let mut all = Vec::new();
        self.add_given(p, EvId(0), &mut all);
        let eqs: Vec<Ty> = all.iter().flat_map(|(q, _)| self.super_eqs(*q)).collect();
        let n = self.wanted.len();
        for q in eqs {
            if let TyNode::Eq(a, b) = self.t.tys.node(q) {
                self.unify(a, b);
            }
        }
        for (q, _) in all.into_iter().skip(1) {
            let q = self.norm(q);
            let TyNode::Dict(d, l) = self.t.tys.node(q) else { continue };
            if !self.h.class(d).deps.is_empty() && self.t.tys.has_meta(q) {
                let l = self.t.tys.vec(l);
                self.improve(d, &l, span);
            }
        }
        self.wanted.truncate(n);
        self.norm(p) != p
    }
    /// Which classes have equalities or functional dependencies among their
    /// superclasses.
    pub fn find_eq_classes(&mut self) {
        self.eq_classes = self.t.classes.iter().zip(&self.h.classes).map(|(c, h)| !c.eqs.is_empty() || !h.deps.is_empty()).collect();
        loop {
            let mut changed = false;
            for i in 0..self.t.classes.len() {
                let via = |p: &Ty| matches!(self.t.tys.node(*p), TyNode::Dict(d, _) if self.eq_classes[d.0 as usize]);
                if !self.eq_classes[i] && self.t.classes[i].supers.iter().any(via) {
                    self.eq_classes[i] = true;
                    changed = true;
                }
            }
            if !changed {
                return;
            }
        }
    }
    /// Evidence for exactly `p` from the current scope outwards.
    pub fn by_given(&mut self, p: Ty) -> Option<EvId> {
        let mut s = self.scope;
        while s.0 != 0 {
            for i in 0..self.scopes[s.0 as usize].givens.len() {
                let (g, ev) = self.scopes[s.0 as usize].givens[i];
                if g == p || (self.t.tys.has_meta(g) || self.given_eqs()) && self.norm(g) == p {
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
        // An equality that waited may tell more about the others, and so may what is
        // solved now about a constraint with a functional dependency.
        while self.solve_pass(mark, false)
            && self.wanted[mark..].iter().any(|w| match self.t.tys.node(w.pred) {
                TyNode::Eq(..) => true,
                TyNode::Dict(c, _) => !self.h.class(c).deps.is_empty(),
                _ => false,
            })
        {}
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
        self.improve_pairs(mark) || progress
    }

    /// Takes one unknown type to be what an equality from under a pattern says, although
    /// the equalities of that pattern may have changed how it is written.
    pub fn guess(&mut self, mark: usize) -> bool {
        for i in mark..self.wanted.len() {
            if self.closed_level(self.wanted[i].scope) == 0 || !matches!(self.t.tys.node(self.wanted[i].pred), TyNode::Eq(..)) {
                continue;
            }
            let w = self.wanted.remove(i);
            self.guessing = true;
            let r = self.solve_one(&w, false);
            self.guessing = false;
            if matches!(r, Outcome::Done) {
                return true;
            }
            self.wanted.insert(i, w);
        }
        false
    }
    /// Whether unknown type `m` is not to be found out here.
    pub fn closed_to(&self, m: u32) -> bool {
        !self.guessing && self.t.metas[m as usize].level < self.closed_level(self.scope)
    }
    pub fn closed_level(&self, s: ScopeId) -> u32 {
        let mut sc = &self.scopes[s.0 as usize];
        let mut l = sc.closed_to;
        while self.any_open && sc.open {
            l = l.max(sc.maybe);
            sc = &self.scopes[sc.parent.0 as usize];
        }
        l
    }

    /// Functional dependencies between a constraint and what could prove it.
    fn improve(&mut self, c: ClassId, args: &[Ty], span: Span) -> bool {
        let h = self.h;
        let mut any = false;
        for (from, to) in &h.class(c).deps {
            // What is given says more than instances, which may fit anything.
            let mut found = None;
            let mut s = self.scope;
            while s.0 != 0 && found.is_none() {
                for i in 0..self.scopes[s.0 as usize].givens.len() {
                    let g = self.scopes[s.0 as usize].givens[i].0;
                    let TyNode::Dict(d, _) = self.t.tys.node(g) else { continue };
                    if d != c {
                        continue;
                    }
                    let g = self.norm(g);
                    let TyNode::Dict(_, l) = self.t.tys.node(g) else { continue };
                    let l = self.t.tys.vec(l);
                    if from.iter().all(|i| l[*i as usize] == args[*i as usize]) {
                        found = Some(l);
                        break;
                    }
                }
                s = self.scopes[s.0 as usize].parent;
            }
            if let Some(l) = found {
                any = true;
                self.determine(to, &l, args, span);
            }
        }
        if any || !args.iter().any(|a| self.t.tys.has_meta(*a)) {
            return any;
        }
        // Any `?x` may be a call stack, but only this one has to be.
        if c == h.known.c_ip && !matches!(self.t.tys.as_lit(args[0]), Some(TyLit::Str(s)) if s.iter().copied().eq("callStack".chars().map(|c| c as u32))) {
            return any;
        }
        for (from, to) in &h.class(c).deps {
            let mut found: Option<Vec<Ty>> = None;
            for i in 0..self.by_class[c.0 as usize].len() {
                if found.is_some() {
                    break;
                }
                let id = self.by_class[c.0 as usize][i];
                // One of a later module, which this one cannot see.
                if h.insts[id.0 as usize].module.0 > self.module.0 {
                    continue;
                }
                let it = &self.t.inst_tys[id.0 as usize];
                let (tvs, l) = (it.tvs.clone(), it.args.clone());
                let mut s = Vec::new();
                if from.iter().all(|i| self.match_ty(l[*i as usize], args[*i as usize], &mut s) == Some(true)) {
                    for v in tvs {
                        if !s.iter().any(|(w, _)| *w == v) {
                            s.push((v, self.fresh()));
                        }
                    }
                    found = Some(l.into_iter().map(|t| self.t.tys.subst(t, &s)).collect());
                }
            }
            if let Some(l) = found {
                any = true;
                self.determine(to, &l, args, span);
            }
        }
        any
    }
    /// What `F xs ~ t` says about `xs` when `F` is injective in some of them.
    /// `None` when it cannot hold.
    pub fn inject(&mut self, a: Ty, b: Ty) -> Option<bool> {
        let TyNode::Fam(c, xs) = self.t.tys.node(a) else { return Some(false) };
        let inj = match self.t.tys.fams.map.get(&c) {
            Some(f) if f.inj != 0 => f.inj,
            _ => return Some(false),
        };
        let xs = self.t.tys.vec(xs);
        let mut same: Vec<Vec<Ty>> = Vec::new();
        if let TyNode::Fam(d, ys) = self.t.tys.node(b) {
            if c == d {
                same.push(self.t.tys.vec(ys));
            }
        }
        for (f, t) in self.fam_is.clone() {
            if let (TyNode::Fam(d, ys), true) = (self.t.tys.node(f), t == b) {
                if c == d {
                    same.push(self.t.tys.vec(ys));
                }
            }
        }
        if !matches!(self.t.tys.node(b), TyNode::Fam(..) | TyNode::Meta(_)) {
            for i in 0..self.t.tys.fams.map[&c].eqs.len() {
                let e = &self.t.tys.fams.map[&c].eqs[i];
                let (tvs, lhs, rhs) = (e.tvs.clone(), e.lhs.clone(), e.rhs);
                let mut s = Vec::new();
                // A family within the result says nothing.
                let rhs = if self.t.tys.has_fam(rhs) { self.blur(rhs) } else { rhs };
                if self.match_ty(rhs, b, &mut s) != Some(true) {
                    continue;
                }
                // `F t x = t x` cannot give a pair of types.
                let (j, k) = (self.t.tys.kind_of(rhs), self.t.tys.kind_of(b));
                if !self.t.tys.unifiable(j, k, &mut Vec::new()) || s.iter().any(|(v, t)| self.t.tys.unlike(*v, *t)) {
                    continue;
                }
                for v in tvs {
                    if !s.iter().any(|(w, _)| *w == v) {
                        s.push((v, self.fresh()));
                    }
                }
                same.push(lhs.into_iter().map(|t| self.t.tys.subst(t, &s)).collect());
            }
        }
        let mut any = false;
        for ys in same {
            for (x, y) in xs.iter().zip(&ys).enumerate().filter(|x| inj >> x.0 & 1 == 1).map(|x| x.1) {
                let (x, y) = (self.norm(*x), self.norm(*y));
                if x != y {
                    if !self.unify(x, y) {
                        return None;
                    }
                    any |= self.norm(x) != x || self.norm(y) != y;
                }
            }
        }
        Some(any)
    }
    /// `t` with a new variable for each family.
    fn blur(&mut self, t: Ty) -> Ty {
        match self.t.tys.node(t) {
            _ if !self.t.tys.has_fam(t) => t,
            TyNode::Fam(c, _) if !self.t.tys.is_data_fam(c) => {
                let name = self.letter(0);
                let v = self.new_tv(name);
                self.t.tys.var(v)
            }
            TyNode::Con(c, l) => {
                let l: Vec<Ty> = self.t.tys.vec(l).into_iter().map(|t| self.blur(t)).collect();
                self.t.tys.con(c, &l)
            }
            TyNode::App(f, x) => {
                let (f, x) = (self.blur(f), self.blur(x));
                self.t.tys.app(f, x)
            }
            _ => t,
        }
    }
    fn determine(&mut self, to: &[u32], l: &[Ty], args: &[Ty], span: Span) {
        for i in to {
            let (a, b) = (l[*i as usize], args[*i as usize]);
            if !self.unify(b, a) {
                let (a, b) = (self.show(a), self.show(b));
                self.err(span, format!("couldn't match type `{b}' with `{a}', which a functional dependency asks for"));
            }
        }
    }
    /// The same between constraints that are left.
    fn improve_pairs(&mut self, mark: usize) -> bool {
        let h = self.h;
        let mut any = false;
        for j in mark..self.wanted.len() {
            let TyNode::Dict(c, _) = self.t.tys.node(self.wanted[j].pred) else { continue };
            for (from, to) in &h.class(c).deps {
                for i in 0..j {
                    let (p, q) = (self.wanted[i].pred, self.wanted[j].pred);
                    if !matches!(self.t.tys.node(p), TyNode::Dict(d, _) if d == c) {
                        continue;
                    }
                    let (p, q) = (self.zonk(p), self.zonk(q));
                    let (TyNode::Dict(_, l), TyNode::Dict(_, m)) = (self.t.tys.node(p), self.t.tys.node(q)) else { continue };
                    let (l, m) = (self.t.tys.vec(l), self.t.tys.vec(m));
                    let same = |k: &[u32]| k.iter().all(|i| l[*i as usize] == m[*i as usize]);
                    if same(from) && !same(to) {
                        let n = self.wanted.len();
                        self.determine(to, &l, &m, self.wanted[j].span);
                        // Two that contradict each other stay as they are, and what
                        // has to wait is asked for once. Neither is progress.
                        for w in self.wanted.split_off(n) {
                            if !self.wanted.iter().any(|v| v.pred == w.pred && v.scope == w.scope) {
                                self.wanted.push(w);
                            }
                        }
                        any |= self.wanted.len() > n || self.zonk(p) != p || self.zonk(q) != q;
                    }
                }
            }
        }
        self.improve_families(mark) || any || self.improve_equal(mark)
    }
    /// Equalities that are left say something about each other: with `F a ~ G b` it follows
    /// from `H (F a) ~ c` that `c` is `H (G b)`.
    fn improve_equal(&mut self, mark: usize) -> bool {
        let mut eqs = Vec::new();
        for i in mark..self.wanted.len() {
            let w = self.zonk(self.wanted[i].pred);
            if let TyNode::Eq(a, b) = self.t.tys.node(w) {
                eqs.push((i, w, a, b));
            }
        }
        for &(i, _, a, b) in &eqs {
            for (f, t) in [(a, b), (b, a)] {
                if !matches!(self.t.tys.node(f), TyNode::Fam(..)) || !self.t.tys.has_meta(f) || matches!(self.t.tys.node(t), TyNode::Meta(_)) {
                    continue;
                }
                for &(j, w, x, y) in &eqs {
                    if i == j || !self.t.tys.has_meta(w) || !self.within(self.wanted[j].scope, self.wanted[i].scope) {
                        continue;
                    }
                    let (x2, y2) = (rewrite(&mut self.t.tys, &[(f, t)], x), rewrite(&mut self.t.tys, &[(f, t)], y));
                    if (x2, y2) == (x, y) {
                        continue;
                    }
                    let (scope, level, n) = (self.scope, self.level, self.wanted.len());
                    self.set_scope(self.wanted[j].scope);
                    self.level = level.max(self.wanted[j].level);
                    self.unify(x2, y2);
                    self.level = level;
                    self.set_scope(scope);
                    self.wanted.truncate(n);
                    if self.zonk(w) != w {
                        return true;
                    }
                }
            }
        }
        false
    }
    /// Whether `s` is `outer` or inside of it.
    fn within(&self, mut s: ScopeId, outer: ScopeId) -> bool {
        // An outer one has the smaller number.
        while s.0 > outer.0 {
            s = self.scopes[s.0 as usize].parent;
        }
        s == outer
    }
    /// What superclasses like `F a ~ T a` of the constraints that are left say about
    /// the equalities that are left: with `F a ~ T Int` it follows that `a` is `Int`.
    fn improve_families(&mut self, mark: usize) -> bool {
        let mut any = false;
        for j in mark..self.wanted.len() {
            let p = self.wanted[j].pred;
            if !matches!(self.t.tys.node(p), TyNode::Dict(c, _) if self.eq_classes[c.0 as usize]) {
                continue;
            }
            let p = self.zonk(p);
            if !self.t.tys.has_meta(p) {
                continue;
            }
            let mut all = Vec::new();
            self.add_given(p, EvId(0), &mut all);
            for q in all.into_iter().flat_map(|(q, _)| self.super_eqs(q)).collect::<Vec<Ty>>() {
                for i in mark..self.wanted.len() {
                    let (q, w) = (self.zonk(q), self.zonk(self.wanted[i].pred));
                    let (TyNode::Eq(a, b), TyNode::Eq(x, y)) = (self.t.tys.node(q), self.t.tys.node(w)) else { continue };
                    let fam = |s: &Self, t: Ty| matches!(s.t.tys.node(t), TyNode::Fam(..));
                    let pairs = [(a, x, b, y), (a, y, b, x), (b, x, a, y), (b, y, a, x)];
                    let Some((_, _, s, t)) = pairs.into_iter().find(|(f, g, s, t)| f == g && s != t && fam(self, *f)) else { continue };
                    let n = self.wanted.len();
                    self.unify(s, t);
                    self.wanted.truncate(n);
                    any |= self.zonk(w) != w;
                }
            }
        }
        any
    }

    /// Whether no constructor has a parameter in what it holds.
    fn phantom(&self, c: TyConId, i: usize, seen: &mut Vec<(TyConId, usize)>) -> bool {
        if seen.contains(&(c, i)) {
            return true;
        }
        seen.push((c, i));
        let t = self.h.tycon(c);
        let cons = &t.cons;
        // Without any constructor it is so as well, except of what is built in.
        (!cons.is_empty() || t.module.0 != 0 && t.family.is_none() && t.synonym.is_none() && t.lit.is_none())
            && cons.iter().all(|k| {
                let k = &self.t.cons[k.0 as usize];
                let Some(v) = k.univ.get(i) else { return false };
                let mut free = Vec::new();
                k.ctx.iter().for_each(|p| self.t.tys.free_vars(*p, &mut free));
                !free.contains(v) && k.fields.iter().all(|f| self.lacks(*f, *v, seen))
            })
    }
    /// Whether a type is the same at run time whatever `v` is.
    fn lacks(&self, t: Ty, v: TvId, seen: &mut Vec<(TyConId, usize)>) -> bool {
        let mut free = Vec::new();
        self.t.tys.free_vars(t, &mut free);
        if !free.contains(&v) {
            return true;
        }
        match self.t.tys.node(t) {
            TyNode::Con(d, l) => self.t.tys.vec(l).into_iter().enumerate().all(|(i, x)| self.lacks(x, v, seen) || self.phantom(d, i, seen)),
            TyNode::Forall(_, ps, b) => ps.len == 0 && self.lacks(b, v, seen),
            _ => false,
        }
    }
    /// Whether values of `a` and `b` look the same at run time. `Some(false)`
    /// when that is not known yet.
    fn coercible(&mut self, a: Ty, b: Ty, last: bool, fuel: u32) -> Option<bool> {
        let ((a, na), (b, nb)) = (self.shape(a), self.shape(b));
        if a == b {
            return Some(true);
        }
        if fuel == 0 {
            return None;
        }
        let c = self.h.known.c_coercible;
        for (x, y) in [(a, b), (b, a)] {
            let p = self.t.tys.dict(c, &[x, y]);
            let p = self.norm(p);
            if self.by_given(p).is_some() {
                return Some(true);
            }
        }
        match (na, nb) {
            (TyNode::Meta(_), _) | (_, TyNode::Meta(_)) => return if last { self.unify(a, b).then_some(true) } else { Some(false) },
            (TyNode::Con(c, xs), TyNode::Con(d, ys)) if c == d && xs.len == ys.len => {
                let (xs, ys) = (self.t.tys.vec(xs), self.t.tys.vec(ys));
                let mut all = Some(true);
                for (i, (x, y)) in xs.into_iter().zip(ys).enumerate() {
                    if x != y && self.phantom(c, i, &mut Vec::new()) {
                        continue;
                    }
                    all = match (all, self.coercible(x, y, last, fuel - 1)) {
                        (Some(p), Some(q)) => Some(p && q),
                        _ => None,
                    };
                }
                if all.is_some() || !self.h.tycon(c).newtype {
                    return all;
                }
            }
            (TyNode::App(f, x), TyNode::App(g, y)) => {
                let (p, q) = (self.coercible(f, g, last, fuel - 1)?, self.coercible(x, y, last, fuel - 1)?);
                return Some(p && q);
            }
            (TyNode::Forall(vs, ps, x), TyNode::Forall(ws, qs, y)) => {
                if vs.len != ws.len || ps.len + qs.len > 0 {
                    return self.unify(a, b).then_some(true);
                }
                // The insides, for the same unknown types.
                let mut s = Vec::new();
                let mut r = Vec::new();
                for (v, w) in self.t.tys.vec(vs).into_iter().zip(self.t.tys.vec(ws)) {
                    let n = self.copy_tv(v);
                    let n = self.t.tys.var(n);
                    s.push((v, n));
                    r.push((w, n));
                }
                let (x, y) = (self.t.tys.subst(x, &s), self.t.tys.subst(y, &r));
                return self.coercible(x, y, last, fuel - 1);
            }
            // Data families: an instance may be a newtype.
            _ if [na, nb]
                .iter()
                .any(|n| matches!(n, TyNode::Fam(c, _) if self.t.tys.is_data_fam(*c))) =>
            {
                if !last && (self.t.tys.has_meta(a) || self.t.tys.has_meta(b)) {
                    return Some(false);
                }
                let (u, v) = (self.unwrapped(a), self.unwrapped(b));
                if u.is_none() && v.is_none() {
                    return self.unify(a, b).then_some(true);
                }
                return self.coercible(u.unwrap_or(a), v.unwrap_or(b), last, fuel - 1);
            }
            (TyNode::Fam(..), _) | (_, TyNode::Fam(..)) => {
                // `newtype N = N (F a)` is like `F a`.
                if let Some(a) = self.unwrapped(a) {
                    return self.coercible(a, b, last, fuel - 1);
                }
                if let Some(b) = self.unwrapped(b) {
                    return self.coercible(a, b, last, fuel - 1);
                }
                return if self.t.tys.has_meta(a) || self.t.tys.has_meta(b) { Some(false) } else { self.unify(a, b).then_some(true) };
            }
            _ => {}
        }
        if let Some(a) = self.unwrapped(a) {
            return self.coercible(a, b, last, fuel - 1);
        }
        if let Some(b) = self.unwrapped(b) {
            return self.coercible(a, b, last, fuel - 1);
        }
        match (na, nb) {
            (TyNode::App(f, x), TyNode::Con(..)) | (TyNode::Con(..), TyNode::App(f, x)) => {
                let (g, y) =
                    self.t
                        .tys
                        .split_app(if matches!(na, TyNode::App(..)) { b } else { a })?;
                let (p, q) = (
                    self.coercible(f, g, last, fuel - 1)?,
                    self.coercible(x, y, last, fuel - 1)?,
                );
                Some(p && q)
            }
            _ => {
                // By way of a type that a given constraint relates to one of them.
                for (x, y) in self.given_dicts(c) {
                    let (x, y) = (self.norm(x), self.norm(y));
                    for (p, q) in [(x, y), (y, x)] {
                        if p == a && p != q {
                            if let r @ Some(_) = self.coercible(q, b, last, fuel / 3) {
                                return r;
                            }
                        }
                    }
                }
                None
            }
        }
    }
    /// The types of all given constraints of a class with two parameters.
    fn given_dicts(&self, c: ClassId) -> Vec<(Ty, Ty)> {
        let mut out = Vec::new();
        let mut s = self.scope;
        while s.0 != 0 {
            for (g, _) in &self.scopes[s.0 as usize].givens {
                match self.t.tys.node(*g) {
                    TyNode::Dict(d, l) if d == c => {
                        let l = self.t.tys.vec(l);
                        out.push((l[0], l[1]));
                    }
                    _ => {}
                }
            }
            s = self.scopes[s.0 as usize].parent;
        }
        out
    }
    /// What a newtype stands for.
    fn unwrapped(&mut self, t: Ty) -> Option<Ty> {
        let TyNode::Con(c, l) = self.t.tys.node(t) else { return None };
        if !self.h.tycon(c).newtype {
            return None;
        }
        let ct = &self.t.cons[self.h.tycon(c).cons.first()?.0 as usize];
        let (n, f) = (ct.univ.len(), *ct.fields.first()?);
        let args = self.t.tys.vec(l);
        if args.len() < n {
            return None;
        }
        let s: Vec<(TvId, Ty)> = ct.univ.iter().copied().zip(args.iter().copied()).collect();
        let f = self.t.tys.subst(f, &s);
        Some(self.t.tys.apps(f, &args[n..]))
    }

    fn solve_one(&mut self, w: &Wanted, last: bool) -> Outcome {
        let saved = self.scope;
        self.set_scope(w.scope);
        if self.any_open {
            self.reopen();
        }
        if self.any_late {
            self.catch_up();
        }
        self.span = w.span;
        // Where each step asks for several more, one that went too far is enough.
        if w.depth > 200 || self.too_deep && w.depth > 3 {
            self.too_deep = true;
            self.set_scope(saved);
            return Outcome::Impossible;
        }
        self.depth = w.depth + 1;
        self.up = w.up;
        // New variables may stand for the type variables of the place.
        let level = self.level;
        self.level = level.max(w.level);
        let r = self.solve_scoped(w, last);
        self.level = level;
        self.up = 0;
        self.depth = 0;
        self.set_scope(saved);
        r
    }
    fn solve_scoped(&mut self, w: &Wanted, last: bool) -> Outcome {
        let p = self.norm(w.pred);
        let closed = !self.t.tys.has_meta(p) && !self.t.tys.has_var(p) && !self.scopes[w.scope.0 as usize].local;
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
        if self.scopes[self.scope.0 as usize].quantified {
            if let Some(r) = self.by_quantified(w, p, last) {
                return r;
            }
        }
        let mut p = self.t.tys.pred(p);
        let (c, mut args) = match self.t.tys.node(p) {
            TyNode::Forall(vs, ps, h) => {
                let (vs, ps) = (self.t.tys.vec(vs), self.t.tys.vec(ps));
                let mut s = Vec::new();
                let mut tvs = Vec::new();
                for v in vs {
                    let n = self.copy_tv(v);
                    tvs.push(n);
                    s.push((v, self.t.tys.var(n)));
                }
                let ps: Vec<Ty> = ps.into_iter().map(|p| self.t.tys.subst(p, &s)).collect();
                let h = self.t.tys.subst(h, &s);
                let dicts = self.dict_vars(&ps);
                let saved = self.enter(&tvs, &dicts, &ps);
                let e = self.want(h, w.span);
                self.leave(saved);
                self.t.evs[w.ev.0 as usize] = Ev::Abs(p, Abs { tvs, dicts }, e);
                return Outcome::Done;
            }
            TyNode::Dict(c, l) => (c, self.t.tys.vec(l)),
            TyNode::Eq(a, b) => {
                let n = self.wanted.len();
                if !self.unify(a, b) {
                    return Outcome::Impossible;
                }
                // Waiting for the same thing is no progress.
                if self.wanted.len() > n {
                    let r = self.t.tys.eq(b, a);
                    let new: Vec<Ty> = self.wanted[n..].iter().map(|w| w.pred).collect();
                    if new.into_iter().any(|q| [p, r].contains(&self.norm(q))) {
                        self.wanted.truncate(n);
                        return Outcome::Stuck;
                    }
                }
                return Outcome::Done;
            }
            _ if self.open_head(p) => return Outcome::Stuck,
            _ => return Outcome::Impossible,
        };
        if c == self.h.known.c_coercible {
            return match self.coercible(args[0], args[1], last, 50) {
                Some(true) => {
                    self.t.evs[w.ev.0 as usize] = Ev::Coercible(p);
                    Outcome::Done
                }
                Some(false) => Outcome::Stuck,
                None => Outcome::Impossible,
            };
        }
        if !self.h.class(c).deps.is_empty() && self.improve(c, &args, w.span) {
            p = self.norm(p);
            let TyNode::Dict(_, l) = self.t.tys.node(p) else { unreachable!() };
            args = self.t.tys.vec(l);
            if let Some(e) = self.by_given(p) {
                self.t.evs[w.ev.0 as usize] = Ev::Same(e);
                return Outcome::Done;
            }
        }
        if self.t.tys.has_meta(p) && self.improve_supers(p, w.span) {
            p = self.norm(p);
            let TyNode::Dict(_, l) = self.t.tys.node(p) else { unreachable!() };
            args = self.t.tys.vec(l);
            if let Some(e) = self.by_given(p) {
                self.t.evs[w.ev.0 as usize] = Ev::Same(e);
                return Outcome::Done;
            }
        }
        if c == self.h.known.c_typeable {
            return self.typeable(w, c, args[0]);
        }
        if c == self.h.known.c_with_dict {
            return self.with_dict(w, p, &args);
        }
        if c == self.h.known.c_has_field {
            if let Some(o) = self.has_field(w, p, &args) {
                return o;
            }
        }
        let kn = &self.h.known;
        if c == kn.c_nat || c == kn.c_symbol || c == kn.c_char {
            let ok = match self.t.tys.as_lit(args[0]) {
                Some(TyLit::Num(_)) => c == kn.c_nat,
                Some(TyLit::Str(_)) => c == kn.c_symbol,
                Some(TyLit::Char(_)) => c == kn.c_char,
                None if self.open_head(args[0]) => return Outcome::Stuck,
                None => false,
            };
            if ok {
                self.t.evs[w.ev.0 as usize] = Ev::Lit(p);
                return Outcome::Done;
            }
            return Outcome::Impossible;
        }
        // `Eq (Fix f)` may need `Eq (f (Fix f))`, which needs `Eq (Fix f)` again.
        let fixed = !self.t.tys.has_meta(p);
        let mut up = if fixed { self.up } else { 0 };
        while up != 0 {
            let (q, ev, scope, next) = self.chain[up as usize - 1];
            if q == p && scope == self.scope {
                self.t.evs[w.ev.0 as usize] = Ev::Same(ev);
                return Outcome::Done;
            }
            up = next;
        }
        let mut best: Option<(InstId, Vec<(TvId, Ty)>)> = None;
        let mut maybe = false;
        let hidden = !self.t.tys.tv_kinds.is_empty() && args.iter().any(|t| self.hidden_kind(*t));
        for i in 0..self.by_class[c.0 as usize].len() {
            let id = self.by_class[c.0 as usize][i];
            match self.match_inst(id, &args) {
                Match::No => {}
                Match::Maybe => maybe = true,
                // Instances for all types are no use to modules that do not know of
                // them. An inferred type would get their contexts in place of the class.
                Match::Yes(_) if self.for_all_types(id) && !self.sees(self.module, self.h.insts[id.0 as usize].module) => {}
                Match::Yes(s) => {
                    let better = match &best {
                        None => true,
                        // Overlap: the more specific head wins.
                        Some((_, r)) if hidden && self.kinds_cover(r) != self.kinds_cover(&s) => {
                            self.kinds_cover(&s)
                        }
                        Some((b, _)) => {
                            let head = self.t.inst_tys[id.0 as usize].args.clone();
                            let b = *b;
                            self.wider(b, id, &head) && !(self.twins && {
                                let other = self.t.inst_tys[b.0 as usize].args.clone();
                                let same = self.covers(id, &other);
                                let here = |i: InstId| self.sees(self.module, self.h.insts[i.0 as usize].module);
                                same && here(b) && !here(id)
                            })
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
        if !last && self.t.tys.has_meta(p) && self.given_may_be(p) {
            return Outcome::Stuck;
        }
        let it = &self.t.inst_tys[id.0 as usize];
        let (tvs, ctx, written) = (it.tvs.clone(), it.ctx.clone(), it.kinds.clone());
        if !written.is_empty() {
            self.head_vars(&written, w.ev, &mut s);
        }
        for v in &tvs {
            if !s.iter().any(|(w, _)| w == v) {
                // Not `any`, which would do for every instance.
                let t = self.from_kinds(*v, &s).filter(|t| self.t.tys.any != Some(*t));
                let t = t.unwrap_or_else(|| self.fresh());
                s.push((*v, t));
            }
        }
        let tys: Vec<Ty> = tvs.iter().map(|v| s.iter().find(|(w, _)| w == v).unwrap().1).collect();
        let mut evs = Vec::new();
        if fixed && !ctx.is_empty() {
            self.chain.push((p, w.ev, self.scope, self.up));
            self.up = self.chain.len() as u32;
        }
        for q in ctx {
            let q = self.with_super_kinds(q, &s);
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

    /// Whether `p` may turn out to be something that is given, once its unknown types
    /// are known. Then an instance would be a guess.
    fn given_may_be(&mut self, p: Ty) -> bool {
        let TyNode::Dict(c, _) = self.t.tys.node(p) else { return false };
        let mut s = self.scope;
        while s.0 != 0 {
            for i in 0..self.scopes[s.0 as usize].givens.len() {
                let g = self.scopes[s.0 as usize].givens[i].0;
                if !matches!(self.t.tys.node(g), TyNode::Dict(d, _) if d == c) {
                    continue;
                }
                let g = self.norm(g);
                if self.may_become(p, g) {
                    return true;
                }
            }
            s = self.scopes[s.0 as usize].parent;
        }
        false
    }
    fn may_become(&mut self, a: Ty, b: Ty) -> bool {
        if a == b || !self.t.tys.has_meta(a) && !self.t.tys.has_meta(b) && !self.t.tys.has_fam(a) && !self.t.tys.has_fam(b) {
            return a == b;
        }
        match (self.t.tys.node(a), self.t.tys.node(b)) {
            (TyNode::Meta(_) | TyNode::Fam(..), _) | (_, TyNode::Meta(_) | TyNode::Fam(..)) => true,
            (TyNode::Con(c, l), TyNode::Con(d, m)) => c == d && self.all_may(l, m),
            (TyNode::Dict(c, l), TyNode::Dict(d, m)) => c == d && self.all_may(l, m),
            _ => match (self.t.tys.split_app(a), self.t.tys.split_app(b)) {
                (Some((f, x)), Some((g, y))) => self.may_become(f, g) && self.may_become(x, y),
                _ => false,
            },
        }
    }
    fn all_may(&mut self, l: syntax::ast::List<Ty>, m: syntax::ast::List<Ty>) -> bool {
        let (l, m) = (self.t.tys.vec(l), self.t.tys.vec(m));
        l.len() == m.len() && l.into_iter().zip(m).all(|(x, y)| self.may_become(x, y))
    }

    /// Whether one of the types for `vs` is certainly not of the kind of its variable.
    fn other_kinds(&mut self, vs: &[TvId], s: &[(TvId, Ty)]) -> bool {
        s.iter().filter(|x| vs.contains(&x.0)).any(|(v, t)| {
            let Some(k) = self.t.tys.tv_kinds.get(v).copied() else { return false };
            let k = self.t.tys.subst(k, s);
            let j = self.t.tys.kind_of(*t);
            let (k, j) = (self.norm(k), self.norm(j));
            self.kinds_clash(k, j, vs)
        })
    }
    fn kinds_clash(&mut self, k: Ty, j: Ty, vs: &[TvId]) -> bool {
        if k == j || [Some(k), Some(j)].contains(&self.t.tys.any) {
            return false;
        }
        match (self.t.tys.node(k), self.t.tys.node(j)) {
            (TyNode::Var(v), _) | (_, TyNode::Var(v)) if vs.contains(&v) => false,
            (TyNode::Var(_), TyNode::Con(..)) | (TyNode::Con(..), TyNode::Var(_)) => true,
            (TyNode::Con(c, l), TyNode::Con(d, m)) => {
                c != d || {
                    let (l, m) = (self.t.tys.vec(l), self.t.tys.vec(m));
                    l.into_iter().zip(m).any(|(a, b)| self.kinds_clash(a, b, vs))
                }
            }
            _ => false,
        }
    }
    /// Quantified constraints among the givens work like instances.
    fn by_quantified(&mut self, w: &Wanted, p: Ty, last: bool) -> Option<Outcome> {
        let mut sc = self.scope;
        let mut stuck = false;
        while self.scopes[sc.0 as usize].quantified {
            for i in 0..self.scopes[sc.0 as usize].givens.len() {
                let (g, ev) = self.scopes[sc.0 as usize].givens[i];
                if !matches!(self.t.tys.node(g), TyNode::Forall(..)) {
                    continue;
                }
                // What was not known when it was noted may be known now.
                let g = if self.t.tys.has_meta(g) { self.zonk(g) } else { g };
                let TyNode::Forall(vs, ps, h) = self.t.tys.node(g) else { continue };
                let (vs, ps) = (self.t.tys.vec(vs), self.t.tys.vec(ps));
                let mut free = Vec::new();
                self.t.tys.free_vars(g, &mut free);
                let mut s = Vec::new();
                for v in free {
                    let t = self.t.tys.var(v);
                    s.push((v, self.norm(t)));
                }
                match self.match_ty(h, p, &mut s) {
                    None => continue,
                    Some(false) => {
                        stuck = true;
                        continue;
                    }
                    Some(true) => {}
                }
                if !self.t.tys.tv_kinds.is_empty() && self.other_kinds(&vs, &s) {
                    continue;
                }
                for v in &vs {
                    if !s.iter().any(|(w, _)| w == v) {
                        s.push((*v, self.fresh()));
                    }
                }
                let tys: Vec<Ty> = vs.iter().map(|v| s.iter().find(|(w, _)| w == v).unwrap().1).collect();
                let mut evs = Vec::new();
                for q in ps {
                    let q = self.t.tys.subst(q, &s);
                    let e = self.want(q, w.span);
                    if self.t.tys.has_ev(q) {
                        evs.push(e);
                    }
                }
                self.t.evs[w.ev.0 as usize] = Ev::App(ev, tys, evs, p);
                return Some(Outcome::Done);
            }
            sc = self.scopes[sc.0 as usize].parent;
        }
        (stuck && !last).then_some(Outcome::Stuck)
    }

    fn open_head(&self, t: Ty) -> bool {
        match self.t.tys.node(self.head(t)) {
            TyNode::Meta(_) => true,
            TyNode::App(f, _) => self.open_head(f),
            TyNode::Fam(..) => true,
            _ => false,
        }
    }

    /// A record's own field. `None` leaves the constraint to the instances.
    fn has_field(&mut self, w: &Wanted, p: Ty, args: &[Ty]) -> Option<Outcome> {
        let Some(TyLit::Str(s)) = self.t.tys.as_lit(args[0]) else { return None };
        let name: String = s.iter().filter_map(|c| char::from_u32(*c)).collect();
        let r = self.head(args[1]);
        let TyNode::Con(tc, targs) = self.t.tys.node(r) else { return None };
        let targs = self.t.tys.vec(targs);
        let h = self.h;
        let of = |c: &DConId| h.con(*c).fields.iter().position(|f| self.names.str(h.var(*f).name) == name).map(|i| (*c, i));
        let (con, at) = h.tycon(tc).cons.iter().find_map(of)?;
        let ct = &self.t.cons[con.0 as usize];
        let (univ, t) = (ct.univ.clone(), ct.fields[at]);
        let mut free = Vec::new();
        self.t.tys.free_vars(t, &mut free);
        if targs.len() != univ.len() || free.iter().any(|v| !univ.contains(v)) || matches!(self.t.tys.node(t), TyNode::Forall(..)) {
            return None;
        }
        let s: Vec<(TvId, Ty)> = univ.into_iter().zip(targs.iter().copied()).collect();
        let t = self.t.tys.subst(t, &s);
        if !self.unify(t, args[2]) {
            return Some(Outcome::Impossible);
        }
        let (field, tys) = (h.con(con).fields[at], targs);
        self.t.evs[w.ev.0 as usize] = Ev::Field(field, tys, p);
        Some(Outcome::Done)
    }

    fn typeable(&mut self, w: &Wanted, c: ClassId, t: Ty) -> Outcome {
        let of = match self.t.tys.node(t) {
            TyNode::Con(tc, l) => Some((tc, self.t.tys.vec(l))),
            _ => None,
        };
        // An instance of a data family goes by the family's name.
        if let Some((tc, args)) = self.t.tys.data_fam(t).or(of) {
            let evs = args
                .into_iter()
                .map(|a| self.want_class(c, a, w.span))
                .collect();
            self.t.evs[w.ev.0 as usize] = Ev::Typeable(tc, evs);
            return Outcome::Done;
        }
        match self.t.tys.node(t) {
            // A constraint used as a type.
            TyNode::Dict(d, l) => {
                let evs = self.t.tys.vec(l).into_iter().map(|a| self.want_class(c, a, w.span)).collect();
                self.t.evs[w.ev.0 as usize] = Ev::TypeableClass(d, evs);
                Outcome::Done
            }
            TyNode::Lit(_) => {
                self.t.evs[w.ev.0 as usize] = Ev::Lit(self.t.tys.dict(c, &[t]));
                Outcome::Done
            }
            TyNode::App(f, x) if !self.open_head(f) => {
                let (f, x) = (self.want_class(c, f, w.span), self.want_class(c, x, w.span));
                self.t.evs[w.ev.0 as usize] = Ev::TypeableApp(f, x);
                Outcome::Done
            }
            TyNode::Meta(_) | TyNode::App(..) | TyNode::Fam(..) => Outcome::Stuck,
            // Kinds are not kept, so what is given for a kind may not say for which.
            TyNode::Var(_) => match self.given_open(c) {
                None if self.known_lit(t).is_some() => {
                    let ev = self.known_lit(t).unwrap();
                    self.t.evs[w.ev.0 as usize] = Ev::TypeableKnown(ev, self.t.tys.dict(c, &[t]));
                    Outcome::Done
                }
                Some(m) if self.unify(m, t) => Outcome::Stuck,
                _ => Outcome::Impossible,
            },
            _ => Outcome::Impossible,
        }
    }
    /// What is given about `t` as a literal.
    fn known_lit(&mut self, t: Ty) -> Option<EvId> {
        let k = &self.h.known;
        [k.c_symbol, k.c_nat, k.c_char].into_iter().find_map(|c| {
            let p = self.t.tys.dict(c, &[t]);
            self.by_given(p)
        })
    }
    /// The argument of a given `c ?`.
    fn given_open(&self, c: ClassId) -> Option<Ty> {
        let mut s = self.scope;
        while s.0 != 0 {
            for (g, _) in &self.scopes[s.0 as usize].givens {
                if let TyNode::Dict(d, l) = self.t.tys.node(*g) {
                    let a = self.t.tys.list(l).next().map(|t| self.head(t));
                    if let (true, Some(a)) = (c == d, a) {
                        if matches!(self.t.tys.node(a), TyNode::Meta(_)) {
                            return Some(a);
                        }
                    }
                }
            }
            s = self.scopes[s.0 as usize].parent;
        }
        None
    }

    /// `WithDict c m`, where the class `c` has nothing but one method, of type
    /// `m`.
    fn with_dict(&mut self, w: &Wanted, p: Ty, args: &[Ty]) -> Outcome {
        let TyNode::Dict(c, l) = self.t.tys.node(args[0]) else {
            return if self.open_head(args[0]) { Outcome::Stuck } else { Outcome::Impossible };
        };
        let ct = &self.t.classes[c.0 as usize];
        let ([], [m]) = (&ct.supers[..], &ct.methods[..]) else { return Outcome::Impossible };
        let s: Vec<(TvId, Ty)> = ct.tvs.iter().copied().zip(self.t.tys.vec(l)).collect();
        let m = self.t.tys.subst(*m, &s);
        if !self.unify(m, args[1]) {
            return Outcome::Impossible;
        }
        self.t.evs[w.ev.0 as usize] = Ev::WithDict(p);
        Outcome::Done
    }

    /// Whether the variables of an instance are of kinds that say no more than those of
    /// the types for them.
    fn kinds_cover(&mut self, s: &[(TvId, Ty)]) -> bool {
        s.iter().all(|(v, t)| {
            let Some(k) = self.t.tys.tv_kinds.get(v).copied() else { return true };
            let j = self.t.tys.kind_of(*t);
            self.t.tys.covers(k, j)
        })
    }
    /// Whether the kind of `t` has variables that its arguments do not settle.
    fn hidden_kind(&mut self, t: Ty) -> bool {
        let (TyNode::Con(c, l) | TyNode::Fam(c, l)) = self.t.tys.node(t) else { return false };
        let Some((ps, r)) = self.t.tys.con_kinds.get(c.0 as usize).cloned() else { return false };
        let n = ps.len().min(l.len as usize);
        let mut settled = Vec::new();
        ps[..n].iter().for_each(|p| self.t.tys.free_vars(*p, &mut settled));
        let mut rest = Vec::new();
        ps[n..].iter().chain([&r]).for_each(|p| self.t.tys.free_vars(*p, &mut rest));
        n > 0 && rest.iter().any(|v| !settled.contains(v) && Some(self.t.tys.var(*v)) != self.t.tys.any)
    }
    pub fn add_instance(&mut self, i: InstId) {
        let c = self.h.insts[i.0 as usize].class;
        let args = self.t.inst_tys[i.0 as usize].args.clone();
        for j in self.by_class[c.0 as usize].clone() {
            let other = self.t.inst_tys[j.0 as usize].args.clone();
            let same = self.covers(j, &args) && self.covers(i, &other);
            let repl = |i: InstId| self.h.modules[self.h.insts[i.0 as usize].module.0 as usize].repl;
            if same && repl(i) && repl(j) {
                // Typed again at the prompt: the new one counts.
                self.by_class[c.0 as usize].retain(|k| *k != j);
                continue;
            }
            let (m, n) = (self.h.insts[i.0 as usize].module, self.h.insts[j.0 as usize].module);
            if same && !self.sees(m, n) {
                // Neither module knows of the other one.
                self.twins = true;
                continue;
            }
            // `a ~ b` and `a ~~ b` are the same here.
            if same && matches!(args[..], [a] if matches!(self.t.tys.node(a), TyNode::Dict(d, _) if d == self.h.known.c_equal)) {
                return;
            }
            // Of different kinds that the arguments do not show, which only GHC can tell
            // apart: both stay.
            if same && args.iter().any(|t| self.hidden_kind(*t)) {
                continue;
            }
            if same {
                let p = self.t.tys.dict(c, &args);
                let m = format!("duplicate instance declaration for `{}'", self.show(p));
                self.err(self.h.insts[i.0 as usize].span, m);
                return;
            }
        }
        self.consistent(i, c);
        self.by_class[c.0 as usize].push(i);
    }

    /// `k` of `instance Typeable k => C (a :: k)`, from the kind of what `a` is.
    fn from_kinds(&mut self, v: TvId, s: &[(TvId, Ty)]) -> Option<Ty> {
        let me = self.t.tys.var(v);
        for (w, t) in s {
            let Some(k) = self.t.tys.tv_kinds.get(w).copied() else { continue };
            let mut free = Vec::new();
            self.t.tys.free_vars(k, &mut free);
            if !free.contains(&v) {
                continue;
            }
            let t = self.zonk(*t);
            let j = self.t.tys.kind_of(t);
            let mut b = Vec::new();
            self.t.tys.unifiable(k, j, &mut b);
            return match self.t.tys.resolve(me, &b, &mut 1000) {
                // Most often it is that where nothing else is known.
                r if r == me => self.t.tys.type_kind,
                r => match (self.t.tys.any, self.t.tys.type_kind) {
                    (Some(any), Some(k)) => {
                        let TyNode::Var(any) = self.t.tys.node(any) else { unreachable!() };
                        Some(self.t.tys.subst(r, &[(any, k)]))
                    }
                    _ => Some(r),
                },
            };
        }
        None
    }
    fn for_all_types(&self, i: InstId) -> bool {
        self.t.inst_tys[i.0 as usize].args.iter().all(|a| matches!(self.t.tys.node(*a), TyNode::Var(_)))
    }

    /// Whether a module needs another one, or is that one.
    fn sees(&self, m: ModId, n: ModId) -> bool {
        let mut todo = vec![m.0];
        let mut seen = vec![false; self.h.modules.len()];
        while let Some(m) = todo.pop() {
            if m == n.0 {
                return true;
            }
            if !std::mem::replace(&mut seen[m as usize], true) {
                todo.extend(&self.h.modules[m as usize].deps);
            }
        }
        false
    }

    /// Two instances must agree on what a functional dependency determines.
    fn consistent(&mut self, i: InstId, c: ClassId) {
        let h = self.h;
        for (from, to) in &h.class(c).deps {
            for j in self.by_class[c.0 as usize].clone() {
                let head = |i: InstId| &self.t.inst_tys[i.0 as usize].args;
                let pairs: Vec<(Ty, Ty)> = from.iter().map(|k| (head(i)[*k as usize], head(j)[*k as usize])).collect();
                let mut differ = |a: Ty, b: Ty| matches!(self.t.tys.node(a), TyNode::Var(v) if self.t.tys.unlike(v, b));
                if pairs.into_iter().any(|(a, b)| differ(a, b) || differ(b, a)) {
                    continue;
                }
                let mut kinds: Vec<(Ty, Ty)> = Vec::new();
                let [a, b] = [i, j].map(|i| {
                    let it = &self.t.inst_tys[i.0 as usize];
                    let (tvs, args) = (it.tvs.clone(), it.args.clone());
                    let s: Vec<(TvId, Ty)> = tvs.into_iter().map(|v| (v, self.fresh())).collect();
                    for (v, m) in &s {
                        if let Some(k) = self.t.tys.tv_kinds.get(v).copied() {
                            kinds.push((*m, self.t.tys.subst(k, &s)));
                        }
                    }
                    args.into_iter().map(|t| self.t.tys.subst(t, &s)).collect::<Vec<_>>()
                });
                let mut agree = |l: &[u32]| l.iter().all(|k| self.unify(a[*k as usize], b[*k as usize]));
                if agree(from) && !agree(to) {
                    // Nothing is both, if the kinds differ.
                    let never = kinds.into_iter().any(|(m, k)| {
                        let t = self.zonk(m);
                        let (k, j) = (self.zonk(k), self.t.tys.kind_of(t));
                        !self.t.tys.unifiable(k, j, &mut Vec::new())
                    });
                    // Modules that do not know of each other may say what they like.
                    let [m, n] = [i, j].map(|i| self.h.insts[i.0 as usize].module);
                    if never || !self.sees(m, n) && !self.sees(n, m) {
                        continue;
                    }
                    let args = self.t.inst_tys[i.0 as usize].args.clone();
                    let p = self.t.tys.dict(c, &args);
                    let m = format!("the instance `{}' conflicts with another one on a functional dependency", self.show(p));
                    self.err(self.h.insts[i.0 as usize].span, m);
                    return;
                }
            }
        }
    }

    /// Whether instance `i` is for more than `j`, whose head this is. Simple kinds only
    /// matter where the heads say the same, as they are not known everywhere.
    fn wider(&mut self, i: InstId, j: InstId, head: &[Ty]) -> bool {
        if !matches!(self.match_inst(i, head), Match::Yes(_)) {
            return false;
        }
        let other = self.t.inst_tys[i.0 as usize].args.clone();
        !matches!(self.match_inst(j, &other), Match::Yes(_)) || self.covers(i, head)
    }
    /// Whether an instance is for everything that another one with this head is for.
    fn covers(&mut self, i: InstId, head: &[Ty]) -> bool {
        self.heads = true;
        let r = matches!(self.match_inst(i, head), Match::Yes(_));
        self.heads = false;
        r
    }
    fn match_inst(&mut self, i: InstId, args: &[Ty]) -> Match {
        let head = self.t.inst_tys[i.0 as usize].args.clone();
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
    fn match_all(&mut self, xs: &[Ty], ys: &[Ty], s: &mut Vec<(TvId, Ty)>) -> Option<bool> {
        if xs.len() != ys.len() {
            return None;
        }
        let mut all = true;
        for (x, y) in xs.iter().zip(ys) {
            all &= self.match_ty(*x, *y, s)?;
        }
        Some(all)
    }
    /// One-way matching. `Some(false)` when a metavariable is in the way.
    fn match_ty(&mut self, pat: Ty, t: Ty, s: &mut Vec<(TvId, Ty)>) -> Option<bool> {
        let t = self.head(t);
        match (self.t.tys.node(pat), self.t.tys.node(t)) {
            (TyNode::Var(v), _) => match s.iter().find(|(w, _)| *w == v) {
                None if self.t.tys.unlike(v, t) => None,
                // A variable of any kind is more than one of this kind.
                None if self.heads && self.t.tys.has_kind(v) && matches!(self.t.tys.node(t), TyNode::Var(w) if !self.t.tys.has_kind(w)) => None,
                None => {
                    s.push((v, t));
                    Some(true)
                }
                Some((_, u)) if *u == t => Some(true),
                Some((_, u)) if [*u, t].iter().any(|t| self.t.tys.has_meta(*t) || self.t.tys.has_fam(*t)) => Some(false),
                _ => None,
            },
            (_, TyNode::Meta(_)) => Some(false),
            (TyNode::Fam(c, xs), TyNode::Fam(d, ys)) if c == d && self.t.tys.is_data_fam(c) => {
                let (xs, ys) = (self.t.tys.vec(xs), self.t.tys.vec(ys));
                self.match_all(&xs, &ys, s)
            }
            // In a quantified constraint.
            (TyNode::Fam(..), TyNode::Fam(..)) => Some(self.t.tys.subst(pat, s) == t),
            // `t a` for a data family, which may lack types.
            (TyNode::App(f, x), TyNode::Fam(..) | TyNode::Con(..)) if self.t.tys.data_fam(t).is_some() => {
                let (d, ys) = self.t.tys.data_fam(t)?;
                let (y, init) = ys.split_last()?;
                let g = self.t.tys.fam(d, init);
                Some(self.match_ty(f, g, s)? & self.match_ty(x, *y, s)?)
            }
            (_, TyNode::Fam(..)) => Some(false),
            // `instance C (D a)` for every instance of a data family.
            (TyNode::Fam(c, xs), TyNode::Con(r, l)) => {
                let (xs, l) = (self.t.tys.vec(xs), self.t.tys.vec(l));
                let (d, ys) = self.t.tys.unrep(r, &l)?;
                if c == d { self.match_all(&xs, &ys, s) } else { None }
            }
            (TyNode::Con(c, xs), TyNode::Con(d, ys)) => {
                if c != d || xs.len != ys.len {
                    return None;
                }
                let (xs, ys) = (self.t.tys.vec(xs), self.t.tys.vec(ys));
                self.match_all(&xs, &ys, s)
            }
            (TyNode::Dict(c, xs), TyNode::Dict(d, ys)) => {
                if c != d || xs.len != ys.len {
                    return None;
                }
                let (xs, ys) = (self.t.tys.vec(xs), self.t.tys.vec(ys));
                self.match_all(&xs, &ys, s)
            }
            (TyNode::App(f, x), TyNode::App(g, y)) => {
                Some(self.match_ty(f, g, s)? & self.match_ty(x, y, s)?)
            }
            (TyNode::App(f, x), TyNode::Con(..) | TyNode::Dict(..)) => {
                let (g, y) = self.t.tys.split_app(t)?;
                Some(self.match_ty(f, g, s)? & self.match_ty(x, y, s)?)
            }
            (TyNode::Con(..), TyNode::App(f, _)) if self.open_head(f) => Some(false),
            _ if pat == t => Some(true),
            _ => None,
        }
    }

    // ----- end of a module -----

    pub fn finish_module(&mut self) {
        self.too_deep = false;
        loop {
            while self.solve_pass(0, false) {}
            if self.guess(0) {
                continue;
            }
            if let Some(v) = self.runs.take() {
                self.fixed = self.splice_types(v);
            }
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
            let m = if let Some(m) = self.type_error(p) {
                m
            } else if self.h.loose {
                continue;
            } else if let TyNode::Eq(a, b) = self.t.tys.node(p) {
                let (a, b) = (self.show(a), self.show(b));
                format!("couldn't match type `{a}' with `{b}'")
            } else if ms.is_empty() {
                format!("no instance for `{s}'")
            } else {
                format!("ambiguous type variable in the constraint `{s}'")
            };
            self.err(w.span, m);
        }
    }

    /// The types without unknowns that this function is used at.
    fn splice_types(&mut self, f: VarId) -> Vec<(u32, Ty)> {
        let used: Vec<(u32, Ty)> = (self.t.insts.iter())
            .filter(|(e, _)| matches!(self.h.exprs[e.0 as usize], HExpr::Var(v) if v == f))
            .filter_map(|(e, s)| Some((self.h.espans[e.0 as usize].lo, *s.first()?.tys.first()?)))
            .collect();
        used.into_iter().map(|(at, t)| (at, self.zonk(t))).collect::<Vec<_>>().into_iter().filter(|x| !self.t.tys.has_meta(x.1)).collect()
    }

    /// The message of a `TypeError` within a type.
    fn type_error(&mut self, t: Ty) -> Option<String> {
        match self.t.tys.node(t) {
            TyNode::Fam(c, l) => {
                let c = self.h.tycon(c);
                let l = self.t.tys.vec(l);
                if self.names.str(c.name) == "TypeError" && self.names.str(self.h.modules[c.module.0 as usize].name) == "GHC.TypeError" {
                    return Some(self.message(*l.last()?));
                }
                l.into_iter().find_map(|t| self.type_error(t))
            }
            TyNode::Con(_, l) | TyNode::Dict(_, l) => self.t.tys.vec(l).into_iter().find_map(|t| self.type_error(t)),
            TyNode::App(a, b) | TyNode::Eq(a, b) => self.type_error(a).or_else(|| self.type_error(b)),
            _ => None,
        }
    }
    fn message(&mut self, t: Ty) -> String {
        let t = self.head(t);
        let TyNode::Con(c, l) = self.t.tys.node(t) else { return self.show(t) };
        let l = self.t.tys.vec(l);
        match (self.names.str(self.h.tycon(c).name).trim_start_matches('\''), &l[..]) {
            ("Text", [s]) => match self.t.tys.as_lit(self.head(*s)) {
                Some(TyLit::Str(s)) => s.iter().filter_map(|c| char::from_u32(*c)).collect(),
                _ => self.show(*s),
            },
            ("ShowType", [.., t]) => self.show(*t),
            (":<>:", [a, b]) => self.message(*a) + &self.message(*b),
            (":$$:", [a, b]) => self.message(*a) + "\n" + &self.message(*b),
            _ => self.show(t),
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
        let shown = |me: &Self, c: ClassId| {
            let c = me.h.class(c);
            repl && c.module.0 == 0
                && matches!(me.names.str(c.name), "Show" | "Eq" | "Ord" | "Foldable" | "Traversable")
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
            let text = cs.contains(&self.h.known.c_is_string);
            if !text && !cs.iter().any(|c| self.is_numeric(*c) || shown(self, *c)) {
                continue;
            }
            let string = text.then_some(self.k.string);
            for t in candidates.iter().chain(&string) {
                let fits = cs.iter().all(|c| {
                    self.h.class(*c).vars.len() > 1
                        || self.by_class[c.0 as usize]
                            .clone()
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
    /// `deriving via`: the two types have to look the same at run time.
    pub fn want_via(&mut self, i: InstId, via: Ty, span: Span) {
        let Some(mut t) = self.t.inst_tys[i.0 as usize].args.last().copied() else { return };
        let mut via = via;
        // Both sides get the parameters that the class's argument lacks.
        if let TyNode::Con(c, l) = self.t.tys.node(t) {
            for v in self.h.tycon(c).vars.iter().skip(l.len as usize) {
                let v = self.new_tv(*v);
                let v = self.t.tys.var(v);
                (t, via) = (self.t.tys.apps(t, &[v]), self.t.tys.apps(via, &[v]));
            }
        }
        let p = self.t.tys.dict(self.h.known.c_coercible, &[t, via]);
        self.want(p, span);
    }

    pub fn rep_pred(&mut self, i: InstId) -> Option<Ty> {
        let c = self.h.insts[i.0 as usize].class;
        let args = self.t.inst_tys[i.0 as usize].args.clone();
        let (last, init) = args.split_last()?;
        if let Some(t) = self.t.inst_tys[i.0 as usize].via {
            let mut v = init.to_vec();
            v.push(t);
            return Some(self.t.tys.dict(c, &v));
        }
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
    pub fn derived_contexts(&mut self, new: std::ops::Range<u32>) {
        let todo: Vec<InstId> = new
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
                // The code for tuples goes into them by itself.
                let tuple = self.names.str(self.h.tycon(k).name).starts_with("(#") || self.names.str(self.h.tycon(k).name).starts_with("(,");
                if let Some((_, rest)) = l.split_last().filter(|_| !tuple) {
                    head = Some(self.t.tys.con(k, rest));
                }
            }
            TyNode::Forall(vs, ps, b) => {
                // What the variables here need has to come from their own context.
                let (vs, ps) = (self.t.tys.vec(vs), self.t.tys.vec(ps));
                let mut own = Vec::new();
                self.around(c, b, v, &mut own);
                for p in own {
                    free.clear();
                    self.t.tys.free_vars(p, &mut free);
                    let p = if vs.iter().any(|v| free.contains(v)) { self.t.tys.forall(&vs, &ps, p) } else { p };
                    out.push(p);
                }
            }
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

    /// Types that are applied to others in `t`.
    fn applied(&self, t: Ty, out: &mut Vec<Ty>) {
        match self.t.tys.node(t) {
            TyNode::App(f, x) => {
                out.push(f);
                self.applied(f, out);
                self.applied(x, out);
            }
            TyNode::Con(_, l) => self.t.tys.vec(l).into_iter().for_each(|x| self.applied(x, out)),
            TyNode::Forall(_, _, b) => self.applied(b, out),
            _ => {}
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
            // `Data` also for parameters that are in no field.
            let class = self.h.class(inst.class);
            let is_data = self.names.str(class.name) == "Data" && self.names.str(self.h.modules[class.module.0 as usize].name) == "Data.Data";
            let mut heads = Vec::new();
            for c in &self.h.tycon(tc).cons {
                let ct = &self.t.cons[c.0 as usize];
                let s: Vec<(TvId, Ty)> = ct.univ.iter().copied().zip(targs.iter().copied()).collect();
                let missing = ct.univ[targs.len().min(ct.univ.len())..].first().copied();
                for f in ct.fields.clone() {
                    let f = self.t.tys.subst(f, &s);
                    if is_data {
                        self.applied(f, &mut heads);
                    }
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
            if is_data {
                let kinds = self.t.tys.con_kinds[tc.0 as usize].0.clone();
                let star = self.t.tys.type_kind;
                // Not when one of them is no type, like `s` of `T (s :: Scheme)`.
                let other = targs.iter().enumerate().any(|(i, t)| {
                    heads.contains(t) || kinds.get(i).is_some_and(|k| Some(*k) != star && !matches!(self.t.tys.node(*k), TyNode::Var(_)))
                });
                for t in targs.iter().filter(|_| !other) {
                    if matches!(self.t.tys.node(*t), TyNode::Var(_)) {
                        preds.push(self.t.tys.dict(inst.class, &[*t]));
                    }
                }
            }
        }
        // What the class itself asks for.
        let ct = &self.t.classes[inst.class.0 as usize];
        let args = &self.t.inst_tys[i.0 as usize].args;
        let s: Vec<(TvId, Ty)> = ct.tvs.iter().copied().zip(args.iter().copied()).collect();
        let supers: Vec<Ty> = ct.supers.iter().filter(|p| matches!(self.t.tys.node(**p), TyNode::Dict(..))).copied().collect();
        let supers: Vec<Ty> = supers.into_iter().map(|p| self.t.tys.subst(p, &s)).collect();
        preds.extend(&supers);
        preds.dedup();
        let mark = self.wanted.len();
        for p in preds {
            self.want(p, inst.span);
        }
        self.solve_from(mark);
        let mut left = Vec::new();
        for w in self.wanted.split_off(mark) {
            let p = self.zonk(w.pred);
            // A missing instance of a superclass is the user's to write.
            if self.t.tys.has_var(p) && self.t.tys.has_ev(p) && !supers.contains(&p) {
                left.push(p);
            }
            // Closed failures are reported when the methods are checked.
        }
        left.sort_unstable();
        self.minimal(left)
    }
}

syntax::save_struct! { InstTy { tvs, ctx, args, dicts, supers, rep, via, kinds } }
