//! Hash-consed types, shared by the type checker and Core. Equal types have
//! equal ids, so most comparisons are one integer comparison.
use crate::hir::{ClassId, Hir, TyConId};
use syntax::ast::List;
use syntax::intern::{FxMap, Interner, Sym};

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, PartialOrd, Ord)]
pub struct Ty(pub u32);
/// Type variable: quantified or skolem. Every binding site has its own.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, PartialOrd, Ord)]
pub struct TvId(pub u32);

impl From<u32> for Ty {
    fn from(i: u32) -> Ty {
        Ty(i)
    }
}
impl From<u32> for TvId {
    fn from(i: u32) -> TvId {
        TvId(i)
    }
}

#[derive(Clone, Copy, Debug)]
pub enum TyNode {
    Con(TyConId, List<Ty>),
    /// Type of a class dictionary, which is also the constraint itself.
    Dict(ClassId, List<Ty>),
    /// Application of something that is not a known constructor.
    App(Ty, Ty),
    Var(TvId),
    Meta(u32),
    /// Binders, constraints, body.
    Forall(List<TvId>, List<Ty>, Ty),
    /// Equality constraint.
    Eq(Ty, Ty),
    /// Application of a type or data family that cannot be reduced yet.
    Fam(TyConId, List<Ty>),
    /// An index in `Types::lits`.
    Lit(u32),
}

/// A number, string or character in a type.
#[derive(Clone, PartialEq, Eq, Hash, Debug)]
pub enum TyLit {
    Num(u128),
    Str(Vec<u32>),
    Char(u32),
}

impl TyLit {
    pub fn text(&self) -> String {
        let chars = |l: &[u32]| l.iter().map(|c| char::from_u32(*c).unwrap_or('?')).collect::<String>();
        match self {
            TyLit::Num(n) => n.to_string(),
            TyLit::Str(s) => format!("{:?}", chars(s)),
            TyLit::Char(c) => format!("{:?}", char::from_u32(*c).unwrap_or('?')),
        }
    }
}

const META: u8 = 1;
const VAR: u8 = 2;
const FORALL: u8 = 4;
const FAM: u8 = 8;

#[derive(Clone, Default)]
pub struct Types {
    nodes: Vec<TyNode>,
    flags: Vec<u8>,
    args: Vec<u32>,
    /// Finds a node by what it is made of: numbers of nodes plus one, by hash.
    table: Vec<u32>,
    /// Applications of families that could be reduced.
    reduced: FxMap<Box<[u32]>, Ty>,
    key: Vec<u32>,
    pub tv_names: Vec<Sym>,
    /// Variables that some context equates with another type; Core leaves such
    /// equalities implicit.
    pub loose: Vec<bool>,
    /// Kinds of variables of instances and classes, as far as they are known.
    pub tv_kinds: FxMap<TvId, Ty>,
    /// The same of unknown types, for those from signatures with families.
    pub meta_kinds: FxMap<u32, Ty>,
    /// Those whose kind is not completely known.
    pub kinds_open: Vec<u32>,
    /// Kind variables that somebody wrote, by the quantified variable that they are
    /// arguments in front of, as in `f @k @a`.
    pub kind_args: FxMap<TvId, Vec<TvId>>,
    /// Variables of the kind `ZeroBitType`, as far as something says so.
    pub tokens: syntax::intern::FxSet<TvId>,
    /// How many arguments a quantifier stood behind before it moved to the front.
    pub behind: syntax::intern::FxMap<TvId, u32>,
    /// Those written as `forall {a}`.
    pub inferred: syntax::intern::FxSet<TvId>,
    /// By type constructor and by class: the kinds of the parameters and of the
    /// whole. What is not known is `any`.
    pub con_kinds: Vec<(Vec<Ty>, Ty)>,
    pub class_kinds: Vec<(Vec<Ty>, Ty)>,
    /// `Type`, and those of literals.
    pub type_kind: Option<Ty>,
    pub lit_kinds: Option<(Ty, Ty)>,
    pub(crate) any: Option<Ty>,
    /// `->`, set once at the start.
    pub fun: u32,
    /// `World#`, `Ret#` and `(#,#)`, set once at the start.
    pub world: u32,
    pub ret: u32,
    pub pair: u32,
    /// For constraints as types: `Ev#`, the first and the last type
    /// constructor of tuples, and the classes `CUnit#` and `CPair#`.
    pub ev: u32,
    pub tuples: (u32, u32),
    pub cunit: ClassId,
    pub cpair: ClassId,
    pub fams: crate::families::Families,
    pub lits: Vec<TyLit>,
    lit_ids: FxMap<TyLit, Ty>,
}

impl Types {
    #[inline]
    pub fn node(&self, t: Ty) -> TyNode {
        self.nodes[t.0 as usize]
    }
    #[inline]
    pub fn list<T: From<u32>>(
        &self,
        l: List<T>,
    ) -> impl DoubleEndedIterator<Item = T> + ExactSizeIterator + '_ {
        self.args[l.start as usize..(l.start + l.len) as usize].iter().map(|i| T::from(*i))
    }
    pub fn vec<T: From<u32>>(&self, l: List<T>) -> Vec<T> {
        self.list(l).collect()
    }
    pub fn nth<T: From<u32>>(&self, l: List<T>, i: u32) -> T {
        T::from(self.args[(l.start + i) as usize])
    }
    pub fn has_meta(&self, t: Ty) -> bool {
        self.flags[t.0 as usize] & META != 0
    }
    pub fn has_var(&self, t: Ty) -> bool {
        self.flags[t.0 as usize] & VAR != 0
    }
    pub fn has_forall(&self, t: Ty) -> bool {
        self.flags[t.0 as usize] & FORALL != 0
    }
    pub fn has_fam(&self, t: Ty) -> bool {
        self.flags[t.0 as usize] & FAM != 0
    }
    pub fn count(&self) -> usize {
        self.nodes.len()
    }

    /// A type that is equal to every other one.
    pub fn any(&mut self) -> Ty {
        if self.any.is_none() {
            let v = self.new_tv(Sym(0));
            self.loose[v.0 as usize] = true;
            self.any = Some(self.var(v));
        }
        self.any.unwrap()
    }
    /// The types that stand for a token without a value, `State# s` or
    /// `Proxy# a`: parameters of the constructors that `param` tells.
    pub fn token_types(&self, proxy: Option<TyConId>, param: impl Fn(TyConId, usize) -> bool, mut end: impl FnMut(Ty) -> Ty) -> syntax::intern::FxSet<Ty> {
        let mut out = syntax::intern::FxSet::default();
        for (i, n) in self.nodes.iter().enumerate() {
            match *n {
                TyNode::Var(v) if self.tokens.contains(&v) => {
                    out.insert(Ty(i as u32));
                }
                TyNode::Con(c, _) if Some(c) == proxy => {
                    out.insert(Ty(i as u32));
                }
                TyNode::Con(c, l) => {
                    for (j, t) in self.list(l).enumerate().filter(|x| param(c, x.0)) {
                        let t = if j < l.len as usize { end(t) } else { t };
                        if matches!(self.node(t), TyNode::Var(_) | TyNode::Meta(_)) {
                            out.insert(t);
                        }
                    }
                }
                _ => {}
            }
        }
        out
    }
    pub fn is_loose(&self, v: TvId) -> bool {
        self.loose[v.0 as usize]
    }
    pub fn new_tv(&mut self, name: Sym) -> TvId {
        self.tv_names.push(name);
        self.loose.push(false);
        TvId(self.tv_names.len() as u32 - 1)
    }

    /// Whether anything is known about its kind.
    pub fn has_kind(&self, v: TvId) -> bool {
        self.tv_kinds.get(&v).is_some_and(|k| !matches!(self.node(*k), TyNode::Var(_) | TyNode::Meta(_)))
    }
    /// The kind of a type, with `any` for what is not known.
    pub fn kind_of(&mut self, t: Ty) -> Ty {
        let any = self.any();
        match self.node(t) {
            TyNode::Var(v) => self.tv_kinds.get(&v).copied().unwrap_or(any),
            TyNode::Meta(m) => self.meta_kinds.get(&m).copied().unwrap_or(any),
            TyNode::Con(c, _) if self.fams.reps.contains_key(&c) => match self.data_fam(t) {
                Some((d, l)) => match self.con_kinds.get(d.0 as usize).cloned() {
                    Some((ps, r)) => {
                        self.kind_with(ps, r, l)
                    }
                    None => any,
                },
                None => any,
            },
            TyNode::Con(c, l) | TyNode::Fam(c, l) => match self.con_kinds.get(c.0 as usize).cloned() {
                Some((ps, r)) => {
                    let l = self.vec(l);
                    self.kind_with(ps, r, l)
                }
                None => any,
            },
            TyNode::Dict(c, l) => match self.class_kinds.get(c.0 as usize).cloned() {
                Some((ps, r)) => {
                    let l = self.vec(l);
                    self.kind_with(ps, r, l)
                }
                None => any,
            },
            TyNode::App(f, _) => {
                let k = self.kind_of(f);
                self.as_fun(k).map_or(any, |k| k.1)
            }
            TyNode::Lit(_) => match (self.as_lit(t), self.lit_kinds) {
                (Some(TyLit::Num(_)), Some(k)) => k.0,
                (Some(TyLit::Str(_)), Some(k)) => k.1,
                _ => any,
            },
            _ => any,
        }
    }
    /// What is left of a kind after the arguments.
    fn kind_with(&mut self, ps: Vec<Ty>, r: Ty, args: Vec<Ty>) -> Ty {
        let n = args.len().min(ps.len());
        let mut k = self.funcs(&ps[n..], r);
        if self.has_var(k) {
            let mut s = Vec::new();
            for (p, a) in ps.iter().zip(&args) {
                if self.has_var(*p) && Some(*p) != self.any {
                    let a = self.kind_of(*a);
                    self.unifiable(*p, a, &mut s);
                }
            }
            // The other variables of the declaration may be anything at every use, but
            // those from the arguments are what they are.
            let mut free = Vec::new();
            self.free_vars(k, &mut free);
            ps.iter().for_each(|p| self.free_vars(*p, &mut free));
            let any = self.any();
            for v in free {
                let v = self.var(v);
                if v != any && self.resolve(v, &s, &mut 1000) == v {
                    s.push((v, any));
                }
            }
            k = self.resolve(k, &s, &mut 1000);
        }
        for _ in n..args.len() {
            match self.as_fun(k) {
                Some((_, r)) => k = r,
                None => return self.any(),
            }
        }
        k
    }
    /// Whether the kinds of a variable and a type are known to differ.
    pub fn unlike(&mut self, v: TvId, t: Ty) -> bool {
        let Some(k) = self.tv_kinds.get(&v).copied() else { return false };
        let j = self.kind_of(t);
        if matches!(self.node(k), TyNode::Lit(_)) {
            // Types are of kind `Type' if nothing else is known.
            return k != j;
        }
        k != j && !self.unifiable(k, j, &mut Vec::new())
    }

    /// Interns the type spelled by `self.key`; children start at `kids`.
    fn intern(&mut self, own: u8, build: impl FnOnce(&mut Self) -> TyNode, kids: std::ops::Range<usize>) -> Ty {
        let at = match self.find() {
            Ok(t) => return t,
            Err(at) => at,
        };
        let mut f = own;
        for k in &self.key[kids] {
            f |= self.flags[*k as usize];
        }
        let n = build(self);
        self.nodes.push(n);
        self.flags.push(f);
        let t = Ty(self.nodes.len() as u32 - 1);
        self.table[at] = t.0 + 1;
        if self.nodes.len() * 2 > self.table.len() {
            self.grow();
        }
        t
    }
    /// The type spelled by `self.key`, or its place in the table.
    fn find(&mut self) -> Result<Ty, usize> {
        if self.table.is_empty() {
            self.table = vec![0; 1024];
        }
        let mask = self.table.len() - 1;
        let mut i = hash(&self.key) & mask;
        loop {
            match self.table[i] {
                0 => return Err(i),
                t if self.spelled(Ty(t - 1)) => return Ok(Ty(t - 1)),
                _ => i = (i + 1) & mask,
            }
        }
    }
    fn list_is<T>(&self, l: List<T>, k: &[u32]) -> bool {
        self.args[l.start as usize..(l.start + l.len) as usize] == *k
    }
    /// Whether `self.key` spells this node.
    fn spelled(&self, t: Ty) -> bool {
        let k = &self.key[..];
        match self.node(t) {
            TyNode::Con(c, l) => k[0] == 0 && k[1] == c.0 && self.list_is(l, &k[2..]),
            TyNode::Dict(c, l) => k[0] == 1 && k[1] == c.0 && self.list_is(l, &k[2..]),
            TyNode::App(a, b) => k == [2, a.0, b.0],
            TyNode::Var(v) => k == [3, v.0],
            TyNode::Meta(m) => k == [4, m],
            TyNode::Eq(a, b) => k == [5, a.0, b.0],
            TyNode::Forall(vs, ps, b) => {
                let (n, end) = (2 + vs.len as usize, k.len() - 1);
                k[0] == 6 && k[1] == vs.len && k[end] == b.0 && self.list_is(vs, &k[2..n]) && self.list_is(ps, &k[n..end])
            }
            TyNode::Fam(c, l) => k[0] == 7 && k[1] == c.0 && self.list_is(l, &k[2..]),
            TyNode::Lit(n) => k == [8, n],
        }
    }
    /// Sets `self.key` to what spells this node.
    fn spell(&mut self, t: Ty) {
        let n = self.node(t);
        let (key, args) = (&mut self.key, &self.args);
        key.clear();
        let mut list = |head: [u32; 2], start: u32, len: u32| {
            key.extend(head);
            key.extend_from_slice(&args[start as usize..(start + len) as usize]);
        };
        match n {
            TyNode::Con(c, l) => list([0, c.0], l.start, l.len),
            TyNode::Dict(c, l) => list([1, c.0], l.start, l.len),
            TyNode::Fam(c, l) => list([7, c.0], l.start, l.len),
            TyNode::Forall(vs, ps, b) => {
                list([6, vs.len], vs.start, vs.len);
                key.extend_from_slice(&args[ps.start as usize..(ps.start + ps.len) as usize]);
                key.push(b.0);
            }
            TyNode::App(a, b) => key.extend([2, a.0, b.0]),
            TyNode::Eq(a, b) => key.extend([5, a.0, b.0]),
            TyNode::Var(v) => key.extend([3, v.0]),
            TyNode::Meta(m) => key.extend([4, m]),
            TyNode::Lit(n) => key.extend([8, n]),
        }
    }
    #[cold]
    fn grow(&mut self) {
        let mask = self.table.len() * 4 - 1;
        let mut table = vec![0; mask + 1];
        for t in 0..self.nodes.len() as u32 {
            self.spell(Ty(t));
            let mut i = hash(&self.key) & mask;
            while table[i] != 0 {
                i = (i + 1) & mask;
            }
            table[i] = t + 1;
        }
        self.table = table;
    }
    fn store<T>(&mut self, r: std::ops::Range<usize>) -> List<T> {
        let start = self.args.len() as u32;
        self.args.extend_from_slice(&self.key[r]);
        List::new(start, self.args.len() as u32 - start)
    }

    /// `(# World#, a #)` is `Ret# a`: the state of the world has no value.
    pub fn is_world(&self, t: Ty) -> bool {
        matches!(self.node(t), TyNode::Con(c, _) if c.0 == self.world)
    }
    pub fn con(&mut self, c: TyConId, args: &[Ty]) -> Ty {
        if c.0 == self.pair && args.len() == 2 && self.is_world(args[0]) {
            return self.con(TyConId(self.ret), &args[1..]);
        }
        if c.0 == self.ev && args.len() == 1 {
            let p = self.pred(args[0]);
            if matches!(self.node(p), TyNode::Dict(..)) {
                return p;
            }
        }
        self.key.clear();
        self.key.extend([0, c.0]);
        self.key.extend(args.iter().map(|t| t.0));
        let n = self.key.len();
        self.intern(0, |s| TyNode::Con(c, s.store(2..n)), 2..n)
    }
    /// A tuple of constraints as a class constraint.
    pub fn pred(&mut self, p: Ty) -> Ty {
        let TyNode::Con(c, l) = self.node(p) else { return p };
        if c.0 < self.tuples.0 || c.0 >= self.tuples.1 {
            return p;
        }
        if l.len == 0 && c.0 == self.tuples.0 {
            return self.dict(self.cunit, &[]);
        }
        let l = self.vec(l);
        self.pred_tuple(&l)
    }
    fn pred_tuple(&mut self, l: &[Ty]) -> Ty {
        match l {
            [] => self.dict(self.cunit, &[]),
            [p] => self.pred(*p),
            [p, rest @ ..] => {
                let rest = self.pred_tuple(rest);
                self.dict(self.cpair, &[*p, rest])
            }
        }
    }
    /// Whether something at run time proves the constraint.
    pub fn has_ev(&self, p: Ty) -> bool {
        !matches!(self.node(p), TyNode::Eq(..))
    }
    pub fn dict(&mut self, c: ClassId, args: &[Ty]) -> Ty {
        self.key.clear();
        self.key.extend([1, c.0]);
        self.key.extend(args.iter().map(|t| t.0));
        let n = self.key.len();
        self.intern(0, |s| TyNode::Dict(c, s.store(2..n)), 2..n)
    }
    fn fam_key(&mut self, c: TyConId, args: &[Ty]) {
        self.key.clear();
        self.key.extend([7, c.0]);
        self.key.extend(args.iter().map(|t| t.0));
    }
    /// What `fam` found out before.
    pub(crate) fn known_fam(&mut self, c: TyConId, args: &[Ty]) -> Option<Ty> {
        self.fam_key(c, args);
        if let Some(t) = self.reduced.get(&self.key[..]) {
            return Some(*t);
        }
        let t = self.find().ok()?;
        // Tried again once; if it is still stuck, it keeps its number.
        if !self.fams.doubt.is_empty() && self.fams.doubt.remove(&t) {
            return None;
        }
        Some(t)
    }
    pub(crate) fn remember_fam(&mut self, c: TyConId, args: &[Ty], t: Ty) {
        self.fam_key(c, args);
        self.reduced.insert(self.key.clone().into_boxed_slice(), t);
    }
    /// With new equations: what was stuck may not be any more. Types that were built
    /// before contain those applications, so they are not made anew.
    pub(crate) fn doubt_fams(&mut self) {
        self.reduced.clear();
        let all = self.nodes.iter().zip(0..).filter(|(n, _)| matches!(n, TyNode::Fam(..)));
        self.fams.doubt = all.map(|(_, i)| Ty(i)).collect();
    }
    /// Without types and variables, but with what is known about certain constructors by
    /// number. Families and other kinds than of literals have to be added.
    pub fn afresh(&self) -> Types {
        let mut fams = crate::families::Families::default();
        fams.builtin = self.fams.builtin.clone();
        let mut t = Types {
            fun: self.fun,
            world: self.world,
            ret: self.ret,
            pair: self.pair,
            ev: self.ev,
            tuples: self.tuples,
            cunit: self.cunit,
            cpair: self.cpair,
            fams,
            ..Types::default()
        };
        let any = t.any();
        t.con_kinds = vec![(vec![], any); self.con_kinds.len()];
        t.class_kinds = vec![(vec![], any); self.class_kinds.len()];
        let mut plain = |k: Ty| match self.node(k) {
            TyNode::Con(c, _) => t.con(c, &[]),
            _ => any,
        };
        let (lits, star) = (self.lit_kinds.map(|k| (plain(k.0), plain(k.1))), self.type_kind.map(plain));
        t.lit_kinds = lits;
        t.type_kind = star;
        t
    }
    pub fn is_any(&self, t: Ty) -> bool {
        self.any == Some(t)
    }
    /// Tries the families in `t` once more.
    pub fn fams_again(&mut self, t: Ty) -> Ty {
        if !self.has_fam(t) {
            return t;
        }
        if matches!(self.node(t), TyNode::Fam(..)) {
            self.fams.doubt.insert(t);
        }
        self.map_children(t, &mut |me, c| me.fams_again(c))
    }
    pub(crate) fn stuck_fam(&mut self, c: TyConId, args: &[Ty]) -> Ty {
        self.fam_key(c, args);
        let n = self.key.len();
        self.intern(FAM, |s| TyNode::Fam(c, s.store(2..n)), 2..n)
    }
    /// Application, kept in the `Con` form when the head is a constructor.
    pub fn app(&mut self, f: Ty, a: Ty) -> Ty {
        match self.node(f) {
            TyNode::Con(c, l) => {
                let mut v = self.vec(l);
                v.push(a);
                return self.con(c, &v);
            }
            TyNode::Dict(c, l) => {
                let mut v = self.vec(l);
                v.push(a);
                return self.dict(c, &v);
            }
            TyNode::Fam(c, l) if self.is_data_fam(c) => {
                let mut v = self.vec(l);
                v.push(a);
                return self.fam(c, &v);
            }
            TyNode::Fam(..) | TyNode::App(..) if !self.fams.kinded.is_empty() => {
                if let Some(t) = self.fam_by_kinds(f, a) {
                    return t;
                }
            }
            _ => {}
        }
        self.key.clear();
        self.key.extend([2, f.0, a.0]);
        self.intern(0, |_| TyNode::App(f, a), 1..3)
    }
    pub fn apps(&mut self, f: Ty, args: &[Ty]) -> Ty {
        match self.node(f) {
            TyNode::Con(c, l) => {
                let mut v = self.vec(l);
                v.extend_from_slice(args);
                self.con(c, &v)
            }
            _ => args.iter().fold(f, |f, a| self.app(f, *a)),
        }
    }
    pub fn func(&mut self, a: Ty, b: Ty) -> Ty {
        self.con(TyConId(self.fun), &[a, b])
    }
    pub fn funcs(&mut self, args: &[Ty], r: Ty) -> Ty {
        args.iter().rev().fold(r, |r, a| self.func(*a, r))
    }
    pub fn lit(&mut self, l: TyLit) -> Ty {
        if let Some(t) = self.lit_ids.get(&l) {
            return *t;
        }
        self.lits.push(l.clone());
        let n = self.lits.len() as u32 - 1;
        self.key.clear();
        self.key.extend([8, n]);
        let t = self.intern(0, |_| TyNode::Lit(n), 0..0);
        self.lit_ids.insert(l, t);
        t
    }
    pub fn as_lit(&self, t: Ty) -> Option<&TyLit> {
        match self.node(t) {
            TyNode::Lit(i) => Some(&self.lits[i as usize]),
            _ => None,
        }
    }
    pub fn as_num(&self, t: Ty) -> Option<u128> {
        match self.as_lit(t)? {
            TyLit::Num(n) => Some(*n),
            _ => None,
        }
    }
    pub fn var(&mut self, v: TvId) -> Ty {
        self.key.clear();
        self.key.extend([3, v.0]);
        self.intern(VAR, |_| TyNode::Var(v), 0..0)
    }
    pub fn meta(&mut self, m: u32) -> Ty {
        self.key.clear();
        self.key.extend([4, m]);
        self.intern(META, |_| TyNode::Meta(m), 0..0)
    }
    pub fn eq(&mut self, a: Ty, b: Ty) -> Ty {
        self.key.clear();
        self.key.extend([5, a.0, b.0]);
        self.intern(0, |_| TyNode::Eq(a, b), 1..3)
    }
    pub fn forall(&mut self, tvs: &[TvId], preds: &[Ty], body: Ty) -> Ty {
        if tvs.is_empty() && preds.is_empty() {
            return body;
        }
        self.key.clear();
        self.key.extend([6, tvs.len() as u32]);
        self.key.extend(tvs.iter().map(|t| t.0));
        let p = self.key.len();
        self.key.extend(preds.iter().map(|t| t.0));
        let q = self.key.len();
        self.key.push(body.0);
        self.intern(FORALL, |s| TyNode::Forall(s.store(2..p), s.store(p..q), body), p..q + 1)
    }

    /// Argument and result when `t` is a function type.
    #[inline]
    pub fn as_fun(&self, t: Ty) -> Option<(Ty, Ty)> {
        match self.node(t) {
            TyNode::Con(c, l) if c.0 == self.fun && l.len == 2 => {
                let s = l.start as usize;
                Some((Ty(self.args[s]), Ty(self.args[s + 1])))
            }
            _ => None,
        }
    }

    /// Rebuilds `t` with `f` applied to each child.
    pub fn map_children(&mut self, t: Ty, f: &mut impl FnMut(&mut Self, Ty) -> Ty) -> Ty {
        match self.node(t) {
            TyNode::Con(c, l) => {
                let v: Vec<Ty> = self.vec(l);
                let w: Vec<Ty> = v.iter().map(|x| f(self, *x)).collect();
                if v == w { t } else { self.con(c, &w) }
            }
            TyNode::Dict(c, l) => {
                let v: Vec<Ty> = self.vec(l);
                let w: Vec<Ty> = v.iter().map(|x| f(self, *x)).collect();
                if v == w { t } else { self.dict(c, &w) }
            }
            TyNode::App(a, b) => {
                let (a, b) = (f(self, a), f(self, b));
                self.app(a, b)
            }
            TyNode::Eq(a, b) => {
                let (a, b) = (f(self, a), f(self, b));
                self.eq(a, b)
            }
            TyNode::Fam(c, l) => {
                let v: Vec<Ty> = self.vec(l);
                let w: Vec<Ty> = v.iter().map(|x| f(self, *x)).collect();
                self.fam(c, &w)
            }
            TyNode::Forall(vs, ps, b) => {
                let vs = self.vec(vs);
                let ps: Vec<Ty> = self.vec(ps).into_iter().map(|p| f(self, p)).collect();
                let b = f(self, b);
                self.forall(&vs, &ps, b)
            }
            TyNode::Var(_) | TyNode::Meta(_) | TyNode::Lit(_) => t,
        }
    }

    pub fn subst(&mut self, t: Ty, s: &[(TvId, Ty)]) -> Ty {
        if s.is_empty() || !self.has_var(t) {
            return t;
        }
        if let TyNode::Var(v) = self.node(t) {
            return s.iter().find(|(w, _)| *w == v).map_or(t, |(_, u)| *u);
        }
        if let TyNode::Forall(vs, ..) = self.node(t) {
            // Bound here, so not what the substitution means.
            if self.list(vs).any(|v: TvId| s.iter().any(|x| x.0 == v)) {
                let s: Vec<(TvId, Ty)> = s.iter().copied().filter(|x| !self.list(vs).any(|v: TvId| v == x.0)).collect();
                return self.map_children(t, &mut |ts, c| ts.subst(c, &s));
            }
        }
        self.map_children(t, &mut |ts, c| ts.subst(c, s))
    }

    /// Whether `part` is somewhere in `t`.
    pub fn mentions(&self, t: Ty, part: Ty) -> bool {
        if t == part {
            return true;
        }
        match self.node(t) {
            TyNode::Con(_, l) | TyNode::Dict(_, l) | TyNode::Fam(_, l) => self.vec(l).into_iter().any(|x| self.mentions(x, part)),
            TyNode::App(a, b) | TyNode::Eq(a, b) => self.mentions(a, part) || self.mentions(b, part),
            TyNode::Forall(_, ps, b) => self.vec(ps).into_iter().any(|p: Ty| self.mentions(p, part)) || self.mentions(b, part),
            TyNode::Var(_) | TyNode::Meta(_) | TyNode::Lit(_) => false,
        }
    }

    /// Free type variables in order of first appearance.
    pub fn free_vars(&self, t: Ty, out: &mut Vec<TvId>) {
        if !self.has_var(t) {
            return;
        }
        match self.node(t) {
            TyNode::Var(v) => {
                if !out.contains(&v) {
                    out.push(v);
                }
            }
            TyNode::Con(_, l) | TyNode::Dict(_, l) | TyNode::Fam(_, l) => self.list(l).for_each(|t| self.free_vars(t, out)),
            TyNode::App(a, b) | TyNode::Eq(a, b) => {
                self.free_vars(a, out);
                self.free_vars(b, out);
            }
            TyNode::Forall(vs, ps, b) => {
                let mut inner = Vec::new();
                self.list(ps).for_each(|t| self.free_vars(t, &mut inner));
                self.free_vars(b, &mut inner);
                let bound: Vec<TvId> = self.vec(vs);
                for v in inner {
                    if !bound.contains(&v) && !out.contains(&v) {
                        out.push(v);
                    }
                }
            }
            TyNode::Meta(_) | TyNode::Lit(_) => {}
        }
    }
}

/// Prints types the way Haskell writes them. Quantified variables that share a
/// name are told apart by a number.
pub struct TyPrinter<'a> {
    pub tys: &'a Types,
    pub hir: &'a Hir,
    pub names: &'a Interner,
    seen: Vec<TvId>,
    sub: Vec<(TvId, Ty)>,
    /// Leave out `forall` and write contexts as tuples, for the prompt.
    pub plain: bool,
}

impl<'a> TyPrinter<'a> {
    pub fn new(tys: &'a Types, hir: &'a Hir, names: &'a Interner) -> TyPrinter<'a> {
        TyPrinter { tys, hir, names, seen: Vec::new(), sub: Vec::new(), plain: false }
    }
    /// What the argument that `forall a ->` asks for stands for.
    fn required(&self, t: Ty) -> Option<Ty> {
        match self.tys.node(t) {
            TyNode::Con(c, l) if c == self.hir.known.t_required && l.len == 1 => Some(self.tys.vec(l)[0]),
            _ => None,
        }
    }
    pub fn show(&mut self, t: Ty) -> String {
        self.go(t, 0)
    }
    pub fn tv(&mut self, v: TvId) -> String {
        if !self.seen.contains(&v) {
            self.seen.push(v);
        }
        let name = self.tys.tv_names[v.0 as usize];
        let same = self.seen.iter().take_while(|w| **w != v);
        let n = same.filter(|w| self.tys.tv_names[w.0 as usize] == name).count();
        let s = self.names.str(name);
        if n == 0 { s.to_string() } else { format!("{s}{n}") }
    }
    pub fn go(&mut self, t: Ty, prec: u32) -> String {
        let par = |s: String, p: u32| if prec > p { format!("({s})") } else { s };
        match self.tys.node(t) {
            TyNode::Var(v) => match self.sub.iter().rfind(|(w, _)| *w == v) {
                Some((_, t)) => self.go(*t, prec),
                None => self.tv(v),
            },
            TyNode::Fam(c, l) => {
                let args: Vec<Ty> = self.tys.vec(l);
                self.head(self.names.str(self.hir.tycon(c).name), &args, prec)
            }
            // The instance of a data family.
            TyNode::Con(c, l) if self.tys.fams.reps.contains_key(&c) => {
                let (f, i) = self.tys.fams.reps[&c];
                let e = &self.tys.fams.map[&f].eqs[i as usize];
                let args: Vec<Ty> = self.tys.vec(l);
                let n = self.sub.len();
                self.sub.extend(e.tvs.iter().copied().zip(args.iter().copied()));
                let shown: Vec<Ty> = e.lhs.iter().copied().chain(args.into_iter().skip(e.tvs.len())).collect();
                let s = self.head(self.names.str(self.hir.tycon(f).name), &shown, prec);
                self.sub.truncate(n);
                s
            }
            // Never determined, so it does not matter which type it is.
            TyNode::Meta(_) if self.plain => "()".into(),
            TyNode::Meta(m) => format!("?{m}"),
            TyNode::Lit(i) => self.tys.lits[i as usize].text(),
            TyNode::App(f, a) => {
                let s = format!("{} {}", self.go(f, 1), self.go(a, 2));
                par(s, 1)
            }
            TyNode::Eq(a, b) => format!("{} ~ {}", self.go(a, 1), self.go(b, 1)),
            TyNode::Con(c, l) => {
                let args: Vec<Ty> = self.tys.vec(l);
                let name = self.names.str(self.hir.tycon(c).name);
                match (name, &args[..]) {
                    ("->", [a, b]) if self.required(*a).is_some() => {
                        let v = self.required(*a).unwrap();
                        let s = format!("forall {} -> {}", self.go(v, 2), self.go(*b, 0));
                        par(s, 0)
                    }
                    ("->", [a, b]) => {
                        let s = format!("{} -> {}", self.go(*a, 1), self.go(*b, 0));
                        par(s, 0)
                    }
                    ("->", _) => self.head("(->)", &args, prec),
                    ("[]", [a]) => match self.tys.node(*a) {
                        TyNode::Con(c, _) if self.names.str(self.hir.tycon(c).name) == "Char" => "String".into(),
                        _ => format!("[{}]", self.go(*a, 0)),
                    },
                    (n, _) if n.starts_with("(,") && n.len() == args.len() + 1 => {
                        let v: Vec<String> = args.iter().map(|a| self.go(*a, 0)).collect();
                        format!("({})", v.join(", "))
                    }
                    _ => self.head(name, &args, prec),
                }
            }
            TyNode::Dict(c, l) if l.len == 2 && c == self.hir.known.c_equal => {
                let args: Vec<Ty> = self.tys.vec(l);
                let s = format!("{} ~ {}", self.go(args[0], 1), self.go(args[1], 1));
                par(s, 0)
            }
            TyNode::Dict(c, l) if l.len == 2 && c == self.hir.known.c_pair => {
                let args: Vec<Ty> = self.tys.vec(l);
                format!("({}, {})", self.go(args[0], 0), self.go(args[1], 0))
            }
            TyNode::Dict(c, _) if c == self.hir.known.c_unit => "()".into(),
            TyNode::Dict(c, l) => {
                let args: Vec<Ty> = self.tys.vec(l);
                self.head(self.names.str(self.hir.class(c).name), &args, prec)
            }
            TyNode::Forall(vs, ps, b) => {
                let mut s = String::new();
                if self.plain && prec == 0 {
                    let ps: Vec<String> = self.tys.vec(ps).into_iter().map(|p| self.go(p, 0)).collect();
                    let b = self.go(b, 0);
                    return match &ps[..] {
                        [] => b,
                        [p] => format!("{p} => {b}"),
                        _ => format!("({}) => {b}", ps.join(", ")),
                    };
                }
                // `forall a -> ..` binds its variable itself.
                let (mut own, mut r) = (Vec::new(), b);
                while let Some((a, next)) = self.tys.as_fun(r) {
                    own.extend(self.required(a));
                    r = next;
                }
                let own: Vec<TvId> = own.into_iter().filter_map(|t| if let TyNode::Var(v) = self.tys.node(t) { Some(v) } else { None }).collect();
                let vs: Vec<TvId> = self.tys.vec(vs).into_iter().filter(|v| !own.contains(v)).collect();
                if !vs.is_empty() {
                    let vs: Vec<String> = vs.into_iter().map(|v| self.tv(v)).collect();
                    s = format!("forall {}. ", vs.join(" "));
                }
                for p in self.tys.vec(ps) {
                    s += &(self.go(p, 1) + " => ");
                }
                s += &self.go(b, 0);
                par(s, 0)
            }
        }
    }
    fn head(&mut self, name: &str, args: &[Ty], prec: u32) -> String {
        if args.is_empty() {
            return name.to_string();
        }
        let v: Vec<String> = args.iter().map(|a| self.go(*a, 2)).collect();
        let s = format!("{name} {}", v.join(" "));
        if prec > 1 { format!("({s})") } else { s }
    }
}

fn hash(key: &[u32]) -> usize {
    let h = key.iter().fold(key.len() as u64, |h, k| (h.rotate_left(5) ^ *k as u64).wrapping_mul(0x517c_c1b7_2722_0a95));
    (h ^ (h >> 32)) as usize
}

syntax::save_plain!(Ty, TvId, TyNode);
syntax::save_enum! { TyLit { 0 Num(a), 1 Str(a), 2 Char(a) } }
syntax::save_struct! {
    Types { nodes, flags, args, table, reduced, key, tv_names, loose, tv_kinds, meta_kinds, kinds_open, kind_args, tokens, behind, inferred, con_kinds, class_kinds, type_kind, lit_kinds, any, fun, world, ret, pair, ev, tuples, cunit, cpair, fams, lits, lit_ids }
}
