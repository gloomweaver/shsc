//! Type and data families. An application of a family is reduced where it is
//! built, so substitution and zonking reduce as they go and no pass has to ask
//! for it. What cannot be reduced yet stays a `TyNode::Fam`.
//!
//! Every instance of a data family is a data type of its own, and the family
//! an injective function to those.
use crate::hir::TyConId;
use crate::types::*;
use syntax::intern::{FxMap, FxSet};

#[derive(Clone)]
pub struct Equation {
    pub tvs: Vec<TvId>,
    /// Without families.
    pub lhs: Vec<Ty>,
    pub rhs: Ty,
    /// Earlier equations of a closed family that have to be ruled out first.
    pub after: Vec<u32>,
    /// Variables of `rhs` that are only in kinds on the left.
    pub kvars: Vec<TvId>,
    /// Kinds of the arguments after the family's own, where instances may differ in
    /// them: `type instance Sing = SBool`, with `Sing :: k -> Type`.
    pub more: Vec<Ty>,
}

#[derive(Clone, Default)]
pub struct Family {
    pub data: bool,
    /// Data families take any number of arguments.
    pub arity: usize,
    pub closed: bool,
    /// Parameters that the result determines, one bit for each.
    pub inj: u64,
    pub eqs: Vec<Equation>,
}

/// Functions on literals. Comparisons give 0, 1 or 2.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Builtin {
    Add,
    Sub,
    Mul,
    Pow,
    Div,
    Mod,
    Log2,
    Cmp,
    Append,
    Cons,
    Head,
    Tail,
    Ord,
    Chr,
}

#[derive(Clone, Default)]
pub struct Families {
    pub map: FxMap<TyConId, Family>,
    /// Those with equations that differ in the kinds of further arguments.
    pub kinded: FxSet<TyConId>,
    /// Variables of equations whose kinds say more than what the family and the rest
    /// of the left side ask for.
    pub telling: FxSet<TvId>,
    /// Applications that a kind may still decide.
    pub waiting: Vec<Ty>,
    /// Data types of data family instances: the family and its equation.
    pub reps: FxMap<TyConId, (TyConId, u32)>,
    /// Applications that could not be reduced before there were new equations.
    pub doubt: FxSet<Ty>,
    /// All equations are known.
    pub ready: bool,
    pub too_deep: bool,
    /// Families that the compiler computes.
    pub builtin: FxMap<TyConId, Builtin>,
    depth: u32,
    steps: u32,
    /// Something matched whose kind is not known.
    unsure: bool,
}

pub(crate) type Bind = Vec<(Ty, Ty)>;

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
            None => {
                let t = self.stuck_fam(c, args);
                if self.has_meta(t) && !self.kinds_open.is_empty() {
                    self.fams.waiting.push(t);
                }
                t
            }
        }
    }

    /// Also for arguments that are not literals, where that needs only one.
    fn compute(&mut self, b: Builtin, args: &[Ty]) -> Option<Ty> {
        use Builtin::*;
        let (x, y) = (args[0], args.get(1).copied().unwrap_or(args[0]));
        let nums = (self.as_num(x), self.as_num(y));
        let r = match (b, nums) {
            (Cmp, _) if x == y => TyLit::Num(1),
            (Cmp, _) => {
                use std::cmp::Ordering;
                let o = match (self.as_lit(x)?, self.as_lit(y)?) {
                    (TyLit::Num(a), TyLit::Num(b)) => a.cmp(b),
                    (TyLit::Str(a), TyLit::Str(b)) => a.cmp(b),
                    (TyLit::Char(a), TyLit::Char(b)) => a.cmp(b),
                    _ => return None,
                };
                TyLit::Num(match o {
                    Ordering::Less => 0,
                    Ordering::Equal => 1,
                    Ordering::Greater => 2,
                })
            }
            (Add, (Some(0), _)) | (Mul, (Some(1), _)) => return Some(y),
            (Add | Sub, (_, Some(0))) | (Mul | Pow | Div, (_, Some(1))) => return Some(x),
            (Mul, (Some(0), _) | (_, Some(0))) | (Mod, (_, Some(1))) => TyLit::Num(0),
            (Pow, (_, Some(0)) | (Some(1), _)) => TyLit::Num(1),
            (Add, (Some(a), Some(b))) => TyLit::Num(a.checked_add(b)?),
            (Sub, (Some(a), Some(b))) => TyLit::Num(a.checked_sub(b)?),
            (Mul, (Some(a), Some(b))) => TyLit::Num(a.checked_mul(b)?),
            (Pow, (Some(a), Some(b))) => TyLit::Num(a.checked_pow(b.try_into().ok()?)?),
            (Div, (Some(a), Some(b))) => TyLit::Num(a.checked_div(b)?),
            (Mod, (Some(a), Some(b))) => TyLit::Num(a.checked_rem(b)?),
            (Log2, (Some(a), _)) => TyLit::Num(a.checked_ilog2()? as u128),
            (Append, _) => {
                let empty = |t: Option<&TyLit>| matches!(t, Some(TyLit::Str(s)) if s.is_empty());
                if empty(self.as_lit(x)) {
                    return Some(y);
                }
                if empty(self.as_lit(y)) {
                    return Some(x);
                }
                match (self.as_lit(x)?, self.as_lit(y)?) {
                    (TyLit::Str(a), TyLit::Str(b)) => TyLit::Str([&a[..], b].concat()),
                    _ => return None,
                }
            }
            (Cons, _) => match (self.as_lit(x)?, self.as_lit(y)?) {
                (TyLit::Char(a), TyLit::Str(b)) => TyLit::Str([&[*a], &b[..]].concat()),
                _ => return None,
            },
            (Head | Tail, _) => match self.as_lit(x)? {
                TyLit::Str(s) if s.is_empty() => return None,
                TyLit::Str(s) if b == Head => TyLit::Char(s[0]),
                TyLit::Str(s) => TyLit::Str(s[1..].to_vec()),
                _ => return None,
            },
            (Ord, _) => match self.as_lit(x)? {
                TyLit::Char(c) => TyLit::Num(*c as u128),
                _ => return None,
            },
            (Chr, (Some(a), _)) if a < 0x110000 => TyLit::Char(a as u32),
            _ => return None,
        };
        Some(self.lit(r))
    }

    fn reduce(&mut self, c: TyConId, args: &[Ty]) -> Option<Ty> {
        if let Some(b) = self.fams.builtin.get(&c) {
            return self.compute(*b, args);
        }
        for i in 0..self.fams.map[&c].eqs.len() {
            let e = &self.fams.map[&c].eqs[i];
            let n = e.lhs.len();
            if args.len() < n {
                continue;
            }
            let (lhs, rhs, after) = (e.lhs.clone(), e.rhs, e.after.clone());
            let mut s = Vec::new();
            self.fams.unsure = false;
            if !lhs.iter().zip(args).all(|(p, t)| self.match_pat(*p, *t, &mut s)) {
                continue;
            }
            let more = self.fams.map[&c].eqs[i].more.clone();
            match self.match_kinds(&more, &args[n..], &mut s) {
                // Without all arguments it is fine if no other equation fits.
                None if n > 0 && args.len() < n + more.len() => self.fams.unsure = true,
                Some(true) if args.is_empty() && !more.is_empty() => return None,
                Some(true) => self.fams.unsure |= args.len() < n + more.len(),
                Some(false) => continue,
                None => return None,
            }
            if self.fams.unsure && self.other_match(c, i, args) {
                return None;
            }
            for j in after {
                if self.may_be(c, j as usize, args) {
                    return None;
                }
            }
            for v in self.fams.map[&c].eqs[i].kvars.clone() {
                let me = self.var(v);
                if !self.mentions(rhs, me) {
                    continue;
                }
                let t = self.from_kinds(v, &s)?;
                s.push((v, t));
            }
            let r = self.inst(rhs, &s);
            return Some(self.apps(r, &args[n..]));
        }
        None
    }

    /// What the kind variable `v` is, from the kind of something that matched. Unknown
    /// if no variable is of a kind with `v`; `None` if that may be known later.
    fn from_kinds(&mut self, v: TvId, s: &[(TvId, Ty)]) -> Option<Ty> {
        let me = self.var(v);
        for (w, t) in s {
            let Some(k) = self.tv_kinds.get(w).copied().filter(|k| self.mentions(*k, me)) else { continue };
            let j = self.kind_of(*t);
            if k == me {
                return (Some(j) != self.any).then_some(j);
            }
            let mut b = Vec::new();
            self.unifiable(k, j, &mut b);
            let r = self.resolve(me, &b, &mut 1000);
            return (r != me && Some(r) != self.any).then_some(r);
        }
        Some(self.any())
    }

    /// Whether `t` is such an application.
    pub(crate) fn by_kind(&self, mut t: Ty) -> bool {
        while let TyNode::App(f, _) = self.node(t) {
            t = f;
        }
        matches!(self.node(t), TyNode::Fam(c, _) if self.fams.kinded.contains(&c))
    }
    /// `f a` where `f` is a family that could not be reduced without the kind of `a`.
    /// Whether `f` waits for the kind of its argument `x`, which is not known, and is `g`
    /// with one that fits. `TyCon f` of a data family with a variable as its result kind
    /// has a kind that only the source says.
    pub(crate) fn kind_may_tell(&mut self, f: Ty, g: Ty, x: Ty) -> bool {
        let TyNode::Fam(c, _) = self.node(f) else { return false };
        let k = self.kind_of(x);
        if !self.by_kind(f) || !matches!(self.node(k), TyNode::Var(_)) || self.data_fam(x).is_none() && !self.is_data_fam_type(x) {
            return false;
        }
        let Some(fam) = self.fams.map.get(&c) else { return false };
        let rhs: Vec<Ty> = fam.eqs.iter().map(|e| e.rhs).collect();
        rhs.into_iter().any(|r| self.unifiable(r, g, &mut Vec::new()))
    }
    fn is_data_fam_type(&self, t: Ty) -> bool {
        matches!(self.node(t), TyNode::Fam(c, _) if self.is_data_fam(c))
    }
    pub(crate) fn fam_by_kinds(&mut self, mut f: Ty, a: Ty) -> Option<Ty> {
        let mut args = vec![a];
        while let TyNode::App(g, b) = self.node(f) {
            args.push(b);
            f = g;
        }
        let TyNode::Fam(c, l) = self.node(f) else { return None };
        if !self.fams.kinded.contains(&c) || !self.fams.ready || self.fams.depth > 400 {
            return None;
        }
        args.reverse();
        let mut l = self.vec(l);
        l.extend(args);
        self.fams.depth += 1;
        let r = self.reduce(c, &l);
        self.fams.depth -= 1;
        r
    }
    /// Whether arguments after the family's own are of these kinds, if that is known.
    fn match_kinds(&mut self, kinds: &[Ty], args: &[Ty], s: &mut Vec<(TvId, Ty)>) -> Option<bool> {
        let mut known = true;
        for (k, a) in kinds.iter().zip(args) {
            let j = self.kind_of(*a);
            if Some(j) == self.any {
                self.fams.unsure = true;
                continue;
            }
            if !self.unifiable(*k, j, &mut Vec::new()) {
                return Some(false);
            }
            if !self.covers(*k, j) || !self.match_pat(*k, j, s) {
                known = false;
            }
        }
        known.then_some(true)
    }

    /// Whether another equation than `i` may do as well.
    fn other_match(&mut self, c: TyConId, i: usize, args: &[Ty]) -> bool {
        let closed = self.fams.map[&c].closed;
        (0..self.fams.map[&c].eqs.len()).filter(|j| *j != i).any(|j| {
            // Of a later equation of a closed family only what is not known yet counts.
            let e = &self.fams.map[&c].eqs;
            let rest = |j: usize| e[j].more.get(args.len().saturating_sub(e[j].lhs.len())..).unwrap_or(&[]).to_vec();
            let (mine, other) = (rest(i), rest(j));
            let settled = closed && j > i && !other.is_empty() && mine.len() == other.len();
            !(settled && mine.into_iter().zip(other).all(|(k, l)| self.covers(k, l))) && self.may_be(c, j, args)
        })
    }
    /// Whether equation `j` may be the one for these arguments, by what is known of them.
    fn may_be(&mut self, c: TyConId, j: usize, args: &[Ty]) -> bool {
        let e = &self.fams.map[&c].eqs[j];
        let (lhs, more) = (e.lhs.clone(), e.more.clone());
        args.len() >= lhs.len()
            && self.may_match(&lhs, args)
            && self.match_kinds(&more, &args[lhs.len()..], &mut Vec::new()) != Some(false)
    }
    /// Whether the kind `j` is an instance of `k` whatever is found out about it.
    pub(crate) fn covers(&mut self, k: Ty, j: Ty) -> bool {
        match (self.node(k), self.node(j)) {
            (TyNode::Var(_), _) => true,
            (TyNode::Con(c, xs), TyNode::Con(d, ys)) if c == d && xs.len == ys.len => {
                let (xs, ys) = (self.vec(xs), self.vec(ys));
                xs.into_iter().zip(ys).all(|(x, y)| self.covers(x, y))
            }
            _ => k == j,
        }
    }
    fn match_pat(&mut self, pat: Ty, t: Ty, s: &mut Vec<(TvId, Ty)>) -> bool {
        match (self.node(pat), self.node(t)) {
            (TyNode::Var(v), _) => match s.iter().find(|(w, _)| *w == v) {
                Some((_, u)) => *u == t,
                None if self.unlike(v, t) => false,
                None => {
                    if let Some(k) = self.tv_kinds.get(&v).copied().filter(|_| self.fams.telling.contains(&v)) {
                        let j = self.kind_of(t);
                        self.fams.unsure |= !self.covers(k, j);
                    }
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
            (TyNode::App(f, x), TyNode::App(g, y)) => {
                self.match_pat(f, g, s) && self.match_pat(x, y, s)
            }
            // A data family stands for a type like any other.
            (TyNode::Fam(c, xs), _) if self.is_data_fam(c) => {
                let Some((d, ys)) = self.data_fam(t) else {
                    return false;
                };
                let xs = self.vec(xs);
                c == d
                    && xs.len() == ys.len()
                    && xs.into_iter().zip(ys).all(|(x, y)| self.match_pat(x, y, s))
            }
            (TyNode::App(f, x), _) => self
                .split_app(t)
                .is_some_and(|(g, y)| self.match_pat(f, g, s) && self.match_pat(x, y, s)),
            _ => pat == t,
        }
    }

    /// A type constructor's or a class's last argument, and what it is given to.
    /// A data type from a data family counts as the family's application.
    pub fn split_app(&mut self, t: Ty) -> Option<(Ty, Ty)> {
        if let Some((d, l)) = self.data_fam(t) {
            let (y, init) = l.split_last()?;
            return Some((self.fam(d, init), *y));
        }
        match self.node(t) {
            TyNode::App(f, x) => Some((f, x)),
            TyNode::Con(c, l) => {
                let l = self.vec(l);
                let (y, init) = l.split_last()?;
                Some((self.con(c, init), *y))
            }
            TyNode::Dict(c, l) => {
                let l = self.vec(l);
                let (y, init) = l.split_last()?;
                Some((self.dict(c, init), *y))
            }
            _ => None,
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
    pub(crate) fn unifiable(&mut self, a: Ty, b: Ty, s: &mut Bind) -> bool {
        let (a, b) = (self.walk(a, s), self.walk(b, s));
        if a == b || [Some(a), Some(b)].contains(&self.any) {
            return true;
        }
        let all = |me: &mut Self, xs: Vec<Ty>, ys: Vec<Ty>, s: &mut Bind| {
            xs.len() == ys.len() && xs.into_iter().zip(ys).all(|(x, y)| me.unifiable(x, y, s))
        };
        match (self.node(a), self.node(b)) {
            (TyNode::Var(v), _) if self.unlike(v, b) => false,
            (_, TyNode::Var(v)) if self.unlike(v, a) => false,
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
            // A data family's type is not a literal, a constraint or a constructor.
            (TyNode::Fam(..), TyNode::Lit(_) | TyNode::Dict(..)) | (TyNode::Lit(_) | TyNode::Dict(..), TyNode::Fam(..)) => false,
            (TyNode::Fam(..), _) | (_, TyNode::Fam(..)) => true,
            (TyNode::Con(c, xs), TyNode::Con(d, ys)) => {
                c == d && all(self, self.vec(xs), self.vec(ys), s)
            }
            (TyNode::Dict(c, xs), TyNode::Dict(d, ys)) => {
                c == d && all(self, self.vec(xs), self.vec(ys), s)
            }
            (TyNode::App(f, x), TyNode::App(g, y)) => {
                self.unifiable(f, g, s) && self.unifiable(x, y, s)
            }
            (TyNode::App(f, x), TyNode::Con(..) | TyNode::Dict(..))
            | (TyNode::Con(..) | TyNode::Dict(..), TyNode::App(f, x)) => {
                let t = if matches!(self.node(a), TyNode::App(..)) {
                    b
                } else {
                    a
                };
                self.split_app(t)
                    .is_some_and(|(g, y)| self.unifiable(f, g, s) && self.unifiable(x, y, s))
            }
            (TyNode::Forall(..), TyNode::Forall(..)) => true,
            _ => false,
        }
    }
    /// Stops after `left` steps: a variable may stand for a type it is part of.
    pub(crate) fn resolve(&mut self, t: Ty, s: &Bind, left: &mut u32) -> Ty {
        let t = self.walk(t, s);
        if *left == 0 || !self.has_var(t) {
            return t;
        }
        *left -= 1;
        self.map_children(t, &mut |ts, c| ts.resolve(c, s, left))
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
        // Told apart by the kinds of what follows.
        let (p, q) = (self.fams.map[&c].eqs[i].more.clone(), self.fams.map[&c].eqs[j].more.clone());
        if !p.iter().zip(&q).all(|(a, b)| self.unifiable(*a, *b, &mut s)) {
            return true;
        }
        let mut left = 5000;
        let same = self.resolve(x, &s, &mut left) == self.resolve(y, &s, &mut left);
        same && left > 0
    }

    /// To be called once every equation is there. Returns the equations that
    /// contradict an earlier one. `known` equations of each family were ready before.
    pub fn families_ready(&mut self, known: &FxMap<TyConId, usize>) -> Vec<(TyConId, usize)> {
        let mut bad = Vec::new();
        let mut ids: Vec<TyConId> = self.fams.map.keys().copied().collect();
        ids.sort_unstable();
        for c in ids {
            let f = &self.fams.map[&c];
            if f.eqs.iter().any(|e| !e.more.is_empty()) {
                self.fams.kinded.insert(c);
            }
            let f = &self.fams.map[&c];
            let closed = f.closed;
            for i in known.get(&c).copied().unwrap_or(0).max(1)..f.eqs.len() {
                let after: Vec<u32> = (0..i).filter(|j| !self.compatible(c, i, *j)).map(|j| j as u32).collect();
                if !closed && !after.is_empty() {
                    bad.push((c, i));
                }
                // One that contradicts others gives way to them too, so that a wrong
                // instance does not make right modules look wrong.
                self.fams.map.get_mut(&c).unwrap().eqs[i].after = after;
            }
        }
        // One that contradicts another must not say anything about the library's types.
        for (c, i) in &bad {
            let nothing = self.lit(TyLit::Str(vec![0]));
            let f = self.fams.map.get_mut(c).unwrap();
            if !f.data {
                f.eqs[*i].lhs.fill(nothing);
            }
        }
        self.fams.ready = true;
        self.doubt_fams();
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
    /// A type as the application of a data family.
    pub fn data_fam(&mut self, t: Ty) -> Option<(TyConId, Vec<Ty>)> {
        match self.node(t) {
            TyNode::Fam(d, ys) if self.is_data_fam(d) => Some((d, self.vec(ys))),
            TyNode::Con(d, ys) => {
                let ys = self.vec(ys);
                self.unrep(d, &ys)
            }
            _ => None,
        }
    }
    pub fn is_data_fam(&self, c: TyConId) -> bool {
        self.fams.map.get(&c).is_some_and(|f| f.data)
    }
}

syntax::save_plain!(Builtin);
syntax::save_struct! {
    Equation { tvs, lhs, rhs, after, kvars, more }
    Family { data, arity, closed, inj, eqs }
    Families { map, kinded, telling, waiting, reps, doubt, ready, too_deep, builtin, depth, steps, unsure }
}
