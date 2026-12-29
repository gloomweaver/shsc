//! Type and data families. An application of a family is reduced where it is
//! built, so substitution and zonking reduce as they go and no pass has to ask
//! for it. What cannot be reduced yet stays a `TyNode::Fam`.
//!
//! Every instance of a data family is a data type of its own, and the family
//! an injective function to those.
use crate::hir::TyConId;
use crate::types::*;
use syntax::intern::FxMap;

pub struct Equation {
    pub tvs: Vec<TvId>,
    /// Without families.
    pub lhs: Vec<Ty>,
    pub rhs: Ty,
    /// Earlier equations of a closed family that have to be ruled out first.
    pub after: Vec<u32>,
}

#[derive(Default)]
pub struct Family {
    pub data: bool,
    /// Data families take any number of arguments.
    pub arity: usize,
    pub closed: bool,
    pub eqs: Vec<Equation>,
}

#[derive(Default)]
pub struct Families {
    pub map: FxMap<TyConId, Family>,
    /// Data types of data family instances: the family and its equation.
    pub reps: FxMap<TyConId, (TyConId, u32)>,
    /// All equations are known.
    pub ready: bool,
    pub too_deep: bool,
    depth: u32,
    steps: u32,
}

type Bind = Vec<(Ty, Ty)>;

impl Types {
    /// Application of a family.
    pub fn fam(&mut self, c: TyConId, args: &[Ty]) -> Ty {
        if let Some(t) = self.known_fam(c, args) {
            return t;
        }
        let f = &self.fams.map[&c];
        let (data, n) = (f.data, f.arity);
        if !data && args.len() > n {
            let t = self.fam(c, &args[..n]);
            return self.apps(t, &args[n..]);
        }
        if !self.fams.ready {
            return self.stuck_fam(c, args);
        }
        if self.fams.depth == 0 {
            self.fams.steps = 0;
        }
        self.fams.steps += 1;
        if self.fams.depth > 400 || self.fams.steps > 200_000 {
            self.fams.too_deep = true;
            return self.stuck_fam(c, args);
        }
        self.fams.depth += 1;
        let r = self.reduce(c, args);
        self.fams.depth -= 1;
        match r {
            Some(t) => {
                self.remember_fam(c, args, t);
                t
            }
            None => self.stuck_fam(c, args),
        }
    }

    fn reduce(&mut self, c: TyConId, args: &[Ty]) -> Option<Ty> {
        for i in 0..self.fams.map[&c].eqs.len() {
            let e = &self.fams.map[&c].eqs[i];
            let n = e.lhs.len();
            if args.len() < n {
                continue;
            }
            let (lhs, rhs, after) = (e.lhs.clone(), e.rhs, e.after.clone());
            let mut s = Vec::new();
            if !lhs.iter().zip(args).all(|(p, t)| self.match_pat(*p, *t, &mut s)) {
                continue;
            }
            for j in after {
                let lhs = self.fams.map[&c].eqs[j as usize].lhs.clone();
                if self.may_match(&lhs, args) {
                    return None;
                }
            }
            let r = self.inst(rhs, &s);
            return Some(self.apps(r, &args[n..]));
        }
        None
    }

    fn match_pat(&mut self, pat: Ty, t: Ty, s: &mut Vec<(TvId, Ty)>) -> bool {
        match (self.node(pat), self.node(t)) {
            (TyNode::Var(v), _) => match s.iter().find(|(w, _)| *w == v) {
                Some((_, u)) => *u == t,
                None => {
                    s.push((v, t));
                    true
                }
            },
            (TyNode::Con(c, xs), TyNode::Con(d, ys)) => {
                c == d && xs.len == ys.len && {
                    let (xs, ys) = (self.vec(xs), self.vec(ys));
                    xs.into_iter().zip(ys).all(|(x, y)| self.match_pat(x, y, s))
                }
            }
            (TyNode::Dict(c, xs), TyNode::Dict(d, ys)) => {
                c == d && xs.len == ys.len && {
                    let (xs, ys) = (self.vec(xs), self.vec(ys));
                    xs.into_iter().zip(ys).all(|(x, y)| self.match_pat(x, y, s))
                }
            }
            (TyNode::App(f, x), TyNode::App(g, y)) => self.match_pat(f, g, s) && self.match_pat(x, y, s),
            (TyNode::App(f, x), TyNode::Con(c, l)) => {
                let l = self.vec(l);
                let Some((y, init)) = l.split_last() else { return false };
                let g = self.con(c, init);
                self.match_pat(f, g, s) && self.match_pat(x, *y, s)
            }
            _ => pat == t,
        }
    }

    /// Whether some instance of `args` could match `lhs`.
    fn may_match(&mut self, lhs: &[Ty], args: &[Ty]) -> bool {
        let mut s = Vec::new();
        lhs.iter().zip(args).all(|(a, b)| self.unifiable(*a, *b, &mut s))
    }
    fn walk(&self, mut t: Ty, s: &Bind) -> Ty {
        while let Some((_, u)) = s.iter().find(|(v, _)| *v == t) {
            t = *u;
        }
        t
    }
    /// Unification without an occurs check, for all kinds of variables. Says
    /// yes when in doubt.
    fn unifiable(&mut self, a: Ty, b: Ty, s: &mut Bind) -> bool {
        let (a, b) = (self.walk(a, s), self.walk(b, s));
        if a == b {
            return true;
        }
        let all = |me: &mut Self, xs: Vec<Ty>, ys: Vec<Ty>, s: &mut Bind| {
            xs.len() == ys.len() && xs.into_iter().zip(ys).all(|(x, y)| me.unifiable(x, y, s))
        };
        match (self.node(a), self.node(b)) {
            (TyNode::Var(_) | TyNode::Meta(_), _) => {
                s.push((a, b));
                true
            }
            (_, TyNode::Var(_) | TyNode::Meta(_)) => {
                s.push((b, a));
                true
            }
            (TyNode::Fam(c, _), _) | (_, TyNode::Fam(c, _)) if !self.is_data_fam(c) => true,
            (TyNode::Fam(c, xs), TyNode::Fam(d, ys)) => c == d && all(self, self.vec(xs), self.vec(ys), s),
            (TyNode::Fam(c, xs), TyNode::Con(r, l)) | (TyNode::Con(r, l), TyNode::Fam(c, xs)) => {
                let (xs, l) = (self.vec(xs), self.vec(l));
                self.unrep(r, &l).is_some_and(|(d, ys)| c == d && all(self, xs, ys, s))
            }
            (TyNode::Fam(..), _) | (_, TyNode::Fam(..)) => true,
            (TyNode::Con(c, xs), TyNode::Con(d, ys)) => c == d && all(self, self.vec(xs), self.vec(ys), s),
            (TyNode::Dict(c, xs), TyNode::Dict(d, ys)) => c == d && all(self, self.vec(xs), self.vec(ys), s),
            (TyNode::App(f, x), TyNode::App(g, y)) => self.unifiable(f, g, s) && self.unifiable(x, y, s),
            (TyNode::App(f, x), TyNode::Con(c, l)) | (TyNode::Con(c, l), TyNode::App(f, x)) => {
                let l = self.vec(l);
                let Some((y, init)) = l.split_last() else { return false };
                let g = self.con(c, init);
                self.unifiable(f, g, s) && self.unifiable(x, *y, s)
            }
            (TyNode::Forall(..), TyNode::Forall(..)) => true,
            _ => false,
        }
    }
    fn resolve(&mut self, t: Ty, s: &Bind, depth: u32) -> Ty {
        let t = self.walk(t, s);
        if depth > 30 || !self.has_var(t) {
            return t;
        }
        self.map_children(t, &mut |ts, c| ts.resolve(c, s, depth + 1))
    }
    /// Whether two equations give the same result wherever both apply.
    fn compatible(&mut self, c: TyConId, i: usize, j: usize) -> bool {
        let get = |me: &Self, i: usize| {
            let e = &me.fams.map[&c].eqs[i];
            (e.lhs.clone(), e.rhs)
        };
        let ((l, x), (m, y)) = (get(self, i), get(self, j));
        let mut s = Vec::new();
        let n = l.len().min(m.len());
        if !l[..n].iter().zip(&m).all(|(a, b)| self.unifiable(*a, *b, &mut s)) {
            return true;
        }
        self.resolve(x, &s, 0) == self.resolve(y, &s, 0)
    }

    /// To be called once every equation is there. Returns the equations that
    /// contradict an earlier one.
    pub fn families_ready(&mut self) -> Vec<(TyConId, usize)> {
        let mut bad = Vec::new();
        let ids: Vec<TyConId> = self.fams.map.keys().copied().collect();
        for c in ids {
            let f = &self.fams.map[&c];
            let closed = f.closed;
            for i in 1..f.eqs.len() {
                let after: Vec<u32> = (0..i).filter(|j| !self.compatible(c, i, *j)).map(|j| j as u32).collect();
                if closed {
                    self.fams.map.get_mut(&c).unwrap().eqs[i].after = after;
                } else if !after.is_empty() {
                    bad.push((c, i));
                }
            }
        }
        self.fams.ready = true;
        self.forget_fams();
        bad
    }

    /// `subst`, which also reduces families that were built before the
    /// equations were known.
    fn inst(&mut self, t: Ty, s: &[(TvId, Ty)]) -> Ty {
        if !self.has_fam(t) {
            return self.subst(t, s);
        }
        self.map_children(t, &mut |ts, c| ts.inst(c, s))
    }

    /// The family application that a data family's instance type stands for,
    /// for `args` to its type constructor.
    pub fn unrep(&mut self, c: TyConId, args: &[Ty]) -> Option<(TyConId, Vec<Ty>)> {
        let (f, i) = *self.fams.reps.get(&c)?;
        let e = &self.fams.map[&f].eqs[i as usize];
        let (n, tvs, lhs) = (e.tvs.len(), e.tvs.clone(), e.lhs.clone());
        if args.len() < n {
            return None;
        }
        let s: Vec<(TvId, Ty)> = tvs.into_iter().zip(args.iter().copied()).collect();
        let mut l: Vec<Ty> = lhs.into_iter().map(|t| self.subst(t, &s)).collect();
        l.extend(&args[n..]);
        Some((f, l))
    }
    pub fn is_data_fam(&self, c: TyConId) -> bool {
        self.fams.map.get(&c).is_some_and(|f| f.data)
    }
}
