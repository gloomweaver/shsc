//! Kinds of the parameters of types and classes that are written without one, from
//! how the declarations use them. This reports nothing: where uses do not fit
//! together, what was found first stays, and what stays open may be any kind.
//! `check_kinds` goes over the types of a module again when all kinds are known, and
//! reports those that lack arguments or have too many.
use crate::hir::*;
use crate::typecheck::Checker;
use crate::types::*;
use syntax::intern::{FxMap, FxSet, Sym};

#[derive(Clone)]
enum K {
    Open,
    Same(u32),
    Fun(u32, u32),
    Con(TyConId, Vec<u32>),
    /// Anything else, which only fits itself.
    Other(Ty),
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Decl {
    Ty(TyConId),
    Class(ClassId),
}

#[derive(Default)]
struct Infer {
    nodes: Vec<K>,
    /// The group: kinds of the parameters and of the result.
    group: FxMap<Decl, (Vec<u32>, u32)>,
    /// Those of the group whose kinds are all written: uses may differ in the variables.
    known: FxSet<Decl>,
    env: Vec<(Sym, u32)>,
    /// Kind variables of the declaration by name.
    own: Vec<(Sym, TvId)>,
    vars: FxMap<TvId, u32>,
    star: u32,
    constraint: u32,
    /// Uses that do not fit, when they are looked for: the type, the kind that its place
    /// has and its own.
    wrong: Option<Vec<(TId, u32, u32)>>,
}

impl Infer {
    fn node(&mut self, k: K) -> u32 {
        self.nodes.push(k);
        self.nodes.len() as u32 - 1
    }
    fn open(&mut self) -> u32 {
        self.node(K::Open)
    }
    fn root(&self, mut n: u32) -> u32 {
        while let K::Same(m) = self.nodes[n as usize] {
            n = m;
        }
        n
    }
    fn funs(&mut self, ps: &[u32], r: u32) -> u32 {
        ps.iter().rev().fold(r, |r, p| self.node(K::Fun(*p, r)))
    }
    /// Is `v` in `n`?
    fn inside(&self, v: u32, n: u32) -> bool {
        let n = self.root(n);
        n == v
            || match &self.nodes[n as usize] {
                K::Fun(a, b) => self.inside(v, *a) || self.inside(v, *b),
                K::Con(_, l) => l.iter().any(|x| self.inside(v, *x)),
                _ => false,
            }
    }
    /// Whether the two differ in the names of variables at most.
    fn alike(&self, a: u32, b: u32) -> bool {
        match (&self.nodes[self.root(a) as usize], &self.nodes[self.root(b) as usize]) {
            (K::Open, K::Open) => true,
            (K::Fun(a, r), K::Fun(b, t)) => self.alike(*a, *b) && self.alike(*r, *t),
            (K::Con(c, l), K::Con(d, m)) => c == d && l.iter().zip(m).all(|(a, b)| self.alike(*a, *b)),
            (K::Other(a), K::Other(b)) => a == b,
            _ => false,
        }
    }
    fn unify(&mut self, a: u32, b: u32) {
        let (a, b) = (self.root(a), self.root(b));
        if a == b {
            return;
        }
        match (self.nodes[a as usize].clone(), self.nodes[b as usize].clone()) {
            (K::Open, _) if !self.inside(a, b) => self.nodes[a as usize] = K::Same(b),
            (_, K::Open) if !self.inside(b, a) => self.nodes[b as usize] = K::Same(a),
            (K::Fun(a, r), K::Fun(b, s)) => {
                self.unify(a, b);
                self.unify(r, s);
            }
            (K::Con(c, l), K::Con(d, m)) if c == d => l.iter().zip(m).for_each(|(a, b)| self.unify(*a, b)),
            _ => {}
        }
    }
    /// Can the two never be the same kind?
    fn clash(&self, a: u32, b: u32) -> bool {
        let (a, b) = (self.root(a), self.root(b));
        let ground = |n: u32| n == self.root(self.star) || n == self.root(self.constraint) || self.is_same_con(n, self.star) || self.is_same_con(n, self.constraint);
        match (&self.nodes[a as usize], &self.nodes[b as usize]) {
            (K::Fun(a, r), K::Fun(b, s)) => self.clash(*a, *b) || self.clash(*r, *s),
            (K::Fun(..), K::Con(..)) => ground(b),
            (K::Con(..), K::Fun(..)) => ground(a),
            // Tuples may be constraints, and those may be types with ConstraintKinds.
            (K::Con(c, l), K::Con(d, m)) => if c == d { l.iter().zip(m).any(|(a, b)| self.clash(*a, *b)) } else { a != self.root(self.constraint) && !self.is_same_con(a, self.constraint) && !self.is_same_con(b, self.constraint) },
            _ => false,
        }
    }
    fn is_same_con(&self, a: u32, b: u32) -> bool {
        matches!((&self.nodes[self.root(a) as usize], &self.nodes[self.root(b) as usize]), (K::Con(c, _), K::Con(d, _)) if c == d)
    }
    /// `t` is of kind `n`, at a place for kind `k`.
    fn fits(&mut self, t: TId, n: u32, k: u32) {
        if self.wrong.is_some() && self.clash(n, k) {
            self.wrong.as_mut().unwrap().push((t, k, n));
        }
    }
    /// `k` where nothing else is known about `n`.
    fn fallback(&mut self, n: u32, k: u32) {
        let n = self.root(n);
        if matches!(self.nodes[n as usize], K::Open) && n != self.root(k) {
            self.nodes[n as usize] = K::Same(k);
        }
    }
    /// The kind of something of kind `f` with an argument of kind `a`.
    fn apply(&mut self, f: u32, a: u32) -> u32 {
        let f = self.root(f);
        match self.nodes[f as usize] {
            K::Fun(p, r) => {
                self.unify(p, a);
                r
            }
            K::Open => {
                let r = self.open();
                if !self.inside(f, a) {
                    self.nodes[f as usize] = K::Fun(a, r);
                }
                r
            }
            _ => self.open(),
        }
    }
}

impl Checker<'_> {
    /// Fills in the kinds of the declarations from `tycons` and `classes` on.
    pub fn infer_kinds(&mut self, tycons: usize, classes: usize) {
        let h = self.h;
        if Some(self.type_kind()) == self.t.tys.any {
            return;
        }
        let missing = |l: &[Kind]| l.contains(&Kind::Unknown);
        // The types of the class that a family is declared in.
        let mut fams: FxMap<ClassId, Vec<TyConId>> = FxMap::default();
        for (i, c) in h.tycons.iter().enumerate().skip(tycons) {
            if let Some(f) = c.family.filter(|f| (f.class.0 as usize) < h.classes.len()) {
                fams.entry(f.class).or_default().push(TyConId(i as u32));
            }
        }
        // Equations of closed families, which say the kinds of parameters.
        let mut eqns: FxMap<TyConId, Vec<usize>> = FxMap::default();
        for (i, e) in h.eqns.iter().enumerate().filter(|(_, e)| e.fam.0 as usize >= tycons) {
            let c = h.tycon(e.fam);
            if c.family.is_some_and(|f| f.closed) && (missing(&c.kinds) || c.kind == Kind::Unknown) {
                eqns.entry(e.fam).or_default().push(i);
            }
        }
        // What is built in says nothing about its parameters.
        let bare = |c: &TyCon| h.modules[c.module.0 as usize].poly || c.module.0 == 0 || self.names.str(c.name).ends_with('#');
        let mut decls: Vec<Decl> = Vec::new();
        for (i, c) in h.tycons.iter().enumerate().skip(tycons) {
            let plain = c.family.is_none() && !matches!(c.kind, Kind::Data(_));
            if eqns.contains_key(&TyConId(i as u32)) || plain && (c.synonym.is_some() || (!c.cons.is_empty() || !bare(c)) && (missing(&c.kinds) || c.kinds.len() < c.vars.len())) {
                decls.push(Decl::Ty(TyConId(i as u32)));
            }
        }
        for (i, c) in h.classes.iter().enumerate().skip(classes) {
            if missing(&c.kinds) || fams.contains_key(&ClassId(i as u32)) {
                decls.push(Decl::Class(ClassId(i as u32)));
            }
        }
        let mut at: FxMap<Decl, usize> = decls.iter().enumerate().map(|(i, d)| (*d, i)).collect();
        // The kinds of a class's families come with it.
        for (c, l) in &fams {
            if let Some(i) = at.get(&Decl::Class(*c)).copied() {
                at.extend(l.iter().map(|f| (Decl::Ty(*f), i)));
            }
        }
        let edges: Vec<Vec<usize>> = decls
            .iter()
            .map(|d| {
                let mut out = Vec::new();
                self.parts(*d, &eqns, &mut |t| self.uses(t, &at, &mut out));
                out.sort_unstable();
                out.dedup();
                out
            })
            .collect();
        let all: Vec<usize> = (0..decls.len()).collect();
        for group in crate::rename::scc(&edges, &all) {
            let group: Vec<Decl> = group.into_iter().map(|i| decls[i]).collect();
            self.infer_group(&group, &fams, &eqns);
        }
    }

    /// All types in a declaration.
    fn parts(&self, d: Decl, eqns: &FxMap<TyConId, Vec<usize>>, f: &mut dyn FnMut(TId)) {
        let h = self.h;
        match d {
            Decl::Ty(c) => {
                for e in eqns.get(&c).into_iter().flatten() {
                    let e = &h.eqns[*e];
                    e.lhs.iter().copied().for_each(&mut *f);
                    if let EqnRhs::Ty(t) = e.rhs {
                        f(t);
                    }
                }
                let c = h.tycon(c);
                c.synonym.into_iter().for_each(&mut *f);
                for k in &c.cons {
                    let k = h.con(*k);
                    k.args.iter().chain(&k.ctx).copied().chain(k.result).for_each(&mut *f);
                }
            }
            Decl::Class(c) => {
                let c = &h.classes[c.0 as usize];
                c.supers.iter().chain(&c.sigs).copied().for_each(f);
            }
        }
    }
    fn uses(&self, t: TId, at: &FxMap<Decl, usize>, out: &mut Vec<usize>) {
        let h = self.h;
        match h.tys[t.0 as usize] {
            HTy::Con(c) => out.extend(at.get(&Decl::Ty(c))),
            HTy::Class(c) => out.extend(at.get(&Decl::Class(c))),
            HTy::App(f, l) => {
                self.uses(f, at, out);
                h.list(l).for_each(|t| self.uses(t, at, out));
            }
            HTy::Fun(a, b) | HTy::Equal(a, b) => {
                self.uses(a, at, out);
                self.uses(b, at, out);
            }
            HTy::Forall(_, b) => self.uses(b, at, out),
            HTy::Qual(l, b) => {
                h.list(l).for_each(|t| self.uses(t, at, out));
                self.uses(b, at, out);
            }
            HTy::Var(_) | HTy::Star | HTy::Hole => {}
        }
    }

    fn infer_group(&mut self, group: &[Decl], fams: &FxMap<ClassId, Vec<TyConId>>, eqns: &FxMap<TyConId, Vec<usize>>) {
        let h = self.h;
        let mut s = Infer::default();
        let star = self.type_kind();
        s.star = self.kind_node(&mut s, star);
        let constraint = self.constraint_kind();
        s.constraint = self.kind_node(&mut s, constraint);
        let mut members = group.to_vec();
        for d in group {
            if let Decl::Class(c) = d {
                members.extend(fams.get(c).into_iter().flatten().map(|t| Decl::Ty(*t)));
            }
        }
        for d in group {
            let (vars, kinds) = match d {
                Decl::Class(c) => (&h.classes[c.0 as usize].vars, &h.classes[c.0 as usize].kinds),
                Decl::Ty(c) if h.tycon(*c).synonym.is_none() && h.tycon(*c).family.is_none() => (&h.tycon(*c).vars, &h.tycon(*c).kinds),
                _ => continue,
            };
            // In `T k (a :: k)` the second says all about the first.
            let mut named = Vec::new();
            for k in kinds {
                if let Kind::Of(t) = k {
                    self.free_names(*t, &mut Vec::new(), &mut named);
                }
            }
            if !kinds.is_empty() && vars.len() == kinds.len() && vars.iter().zip(kinds).all(|(v, k)| *k != Kind::Unknown || named.contains(v)) {
                s.known.insert(*d);
                self.families_of_known(&mut s, *d, fams);
            }
        }
        // Kind variables of one declaration are not those of another.
        let mut named = FxMap::default();
        for d in &members {
            s.vars.clear();
            let (ps, r) = self.written(*d);
            let ps = ps.iter().map(|k| self.kind_node(&mut s, *k)).collect();
            let r = self.kind_node(&mut s, r);
            named.insert(*d, s.vars.clone());
            s.group.insert(*d, (ps, r));
        }
        for d in &members {
            s.vars.clear();
            s.own.clear();
            s.env.clear();
            let (ps, r) = s.group[d].clone();
            match *d {
                Decl::Ty(c) if h.tycon(c).family.is_some_and(|f| f.class == ClassId::NONE) => {
                    for e in eqns.get(&c).into_iter().flatten() {
                        let e = &h.eqns[*e];
                        s.env.clear();
                        s.own.clear();
                        for (v, kind) in &e.kinds {
                            let mut own = std::mem::take(&mut s.own);
                            let kind = self.kind(*kind, &mut own);
                            s.own = own;
                            let kind = self.kind_node(&mut s, kind);
                            s.env.push((*v, kind));
                        }
                        for (t, p) in e.lhs.iter().zip(&ps) {
                            let k = self.kind_in(&mut s, *t);
                            s.unify(*p, k);
                        }
                        if let EqnRhs::Ty(t) = e.rhs {
                            let k = self.kind_in(&mut s, t);
                            s.unify(r, k);
                        }
                    }
                }
                Decl::Ty(c) if h.tycon(c).family.is_some() => {
                    // Its parameters that are the class's.
                    let class = h.tycon(c).family.unwrap().class;
                    if s.known.contains(&Decl::Class(class)) {
                        continue;
                    }
                    let own = s.group[&Decl::Class(class)].0.clone();
                    for (v, k) in h.tycon(c).vars.iter().zip(ps) {
                        if let Some(i) = h.classes[class.0 as usize].vars.iter().position(|w| w == v) {
                            s.unify(k, own[i]);
                        }
                    }
                }
                Decl::Ty(c) => {
                    let c = h.tycon(c);
                    s.env.extend(c.vars.iter().copied().zip(ps));
                    let n = s.env.len();
                    if let Some(t) = c.synonym {
                        let k = self.kind_in(&mut s, t);
                        s.unify(r, k);
                    }
                    for k in &c.cons {
                        let k = h.con(*k);
                        let outer = k.result.map(|_| std::mem::take(&mut s.env));
                        for v in &k.ex_vars {
                            let o = s.open();
                            s.env.push((*v, o));
                        }
                        for (v, kind) in &k.kinds {
                            let mut own = std::mem::take(&mut s.own);
                            let kind = self.kind(*kind, &mut own);
                            s.own = own;
                            let kind = self.kind_node(&mut s, kind);
                            if let Some(o) = s.env.iter().rev().find(|x| x.0 == *v).map(|x| x.1) {
                                s.unify(o, kind);
                            }
                        }
                        for t in &k.ctx {
                            let x = self.kind_in(&mut s, *t);
                            s.fallback(x, s.constraint);
                        }
                        for t in k.args.iter().copied().chain(k.result) {
                            let x = self.kind_in(&mut s, t);
                            s.fallback(x, s.star);
                        }
                        match outer {
                            Some(e) => s.env = e,
                            None => s.env.truncate(n),
                        }
                    }
                }
                Decl::Class(c) => {
                    let c = &h.classes[c.0 as usize];
                    s.env.extend(c.vars.iter().copied().zip(ps));
                    let n = s.env.len();
                    for t in c.supers.iter().chain(&c.sigs) {
                        self.kind_in(&mut s, *t);
                        s.env.truncate(n);
                    }
                }
            }
        }
        // Without PolyKinds what nothing is known of is `Type`.
        let module = match group[0] {
            Decl::Ty(c) => h.tycon(c).module,
            Decl::Class(c) => h.classes[c.0 as usize].module,
        };
        // The type of a pattern synonym shows only its variables, not what they are of.
        let made = matches!(group[0], Decl::Ty(c) if self.names.str(h.tycon(c).name).starts_with('$'));
        if !h.modules[module.0 as usize].poly && !made {
            let named: Vec<u32> = named.values().flat_map(|l| l.values()).map(|n| s.root(*n)).collect();
            for n in 0..s.nodes.len() as u32 {
                if matches!(s.nodes[n as usize], K::Open) && !named.contains(&n) {
                    s.nodes[n as usize] = K::Same(s.star);
                }
            }
        }
        for d in &members {
            let (ps, r) = s.group[d].clone();
            // Kind variables that are written stay what they are.
            let mut names: FxMap<u32, Ty> = FxMap::default();
            for (v, n) in &named[d] {
                let v = self.t.tys.var(*v);
                names.insert(s.root(*n), v);
            }
            let (kinds, res) = match *d {
                Decl::Ty(c) => (&h.tycon(c).kinds, h.tycon(c).kind),
                Decl::Class(c) => (&h.classes[c.0 as usize].kinds, Kind::Type),
            };
            let old = self.written(*d);
            // With only some of them written, those may share variables with the rest.
            let new: Vec<Ty> = ps.iter().map(|p| self.kind_from(&s, *p, &mut names)).collect();
            let r = self.kind_from(&s, r, &mut names);
            let l = (0..new.len()).map(|i| if kinds.get(i).is_none_or(|k| *k == Kind::Unknown) || self.t.tys.has_var(old.0[i]) && self.t.tys.any != Some(old.0[i]) { new[i] } else { old.0[i] });
            let l: Vec<Ty> = l.collect();
            match *d {
                Decl::Ty(c) => {
                    let r = if res == Kind::Unknown { r } else { old.1 };
                    self.t.tys.con_kinds[c.0 as usize] = (l, r);
                }
                _ if s.known.contains(d) => {}
                Decl::Class(c) => self.t.tys.class_kinds[c.0 as usize].0 = l,
            }
        }
    }
    /// The kinds of a class with all of them written are those of its families, which
    /// mean its kind variables when they name them.
    fn families_of_known(&mut self, s: &mut Infer, d: Decl, fams: &FxMap<ClassId, Vec<TyConId>>) {
        let Decl::Class(class) = d else { return };
        let h = self.h;
        let kinds = self.written(d).0;
        let mut own = Vec::new();
        kinds.iter().for_each(|k| self.t.tys.free_vars(*k, &mut own));
        let any = self.t.tys.any;
        for f in fams.get(&class).into_iter().flatten() {
            let (mut ps, r) = self.written(Decl::Ty(*f));
            for (v, p) in h.tycon(*f).vars.iter().zip(&mut ps) {
                if let Some(i) = h.classes[class.0 as usize].vars.iter().position(|w| w == v).filter(|_| any == Some(*p)) {
                    *p = kinds[i];
                }
            }
            let mut free = Vec::new();
            ps.iter().chain([&r]).for_each(|k| self.t.tys.free_vars(*k, &mut free));
            let name = |t: &Types, v: TvId| t.tv_names[v.0 as usize];
            let mut to: Vec<(TvId, Ty)> = Vec::new();
            for v in free {
                if let Some(o) = own.iter().find(|o| **o != v && name(&self.t.tys, **o) == name(&self.t.tys, v)) {
                    to.push((v, self.t.tys.var(*o)));
                }
            }
            let ps: Vec<Ty> = ps.into_iter().map(|p| self.t.tys.subst(p, &to)).collect();
            let r = self.t.tys.subst(r, &to);
            if !ps.iter().chain([&r]).any(|k| any == Some(*k)) {
                s.known.insert(Decl::Ty(*f));
            }
            self.t.tys.con_kinds[f.0 as usize] = (ps, r);
        }
    }
    fn written(&self, d: Decl) -> (Vec<Ty>, Ty) {
        match d {
            Decl::Ty(c) => self.t.tys.con_kinds[c.0 as usize].clone(),
            Decl::Class(c) => self.t.tys.class_kinds[c.0 as usize].clone(),
        }
    }
    fn kind_node(&mut self, s: &mut Infer, k: Ty) -> u32 {
        if let Some((a, b)) = self.t.tys.as_fun(k) {
            let (a, b) = (self.kind_node(s, a), self.kind_node(s, b));
            return s.node(K::Fun(a, b));
        }
        match self.t.tys.node(k) {
            TyNode::Forall(..) => s.node(K::Other(k)),
            TyNode::Var(_) if self.t.tys.any == Some(k) => s.open(),
            TyNode::Var(v) => match s.vars.get(&v) {
                Some(n) => *n,
                None => {
                    let n = s.open();
                    s.vars.insert(v, n);
                    n
                }
            },
            TyNode::Con(c, l) => {
                let l = self.t.tys.vec(l).into_iter().map(|t| self.kind_node(s, t)).collect();
                s.node(K::Con(c, l))
            }
            _ if self.t.tys.has_var(k) => s.open(),
            _ => s.node(K::Other(k)),
        }
    }
    fn kind_from(&mut self, s: &Infer, n: u32, names: &mut FxMap<u32, Ty>) -> Ty {
        let n = s.root(n);
        match s.nodes[n as usize].clone() {
            K::Open | K::Same(_) => {
                if let Some(t) = names.get(&n) {
                    return *t;
                }
                let k = self.names.intern("k");
                let v = self.new_tv(k);
                let t = self.t.tys.var(v);
                names.insert(n, t);
                t
            }
            K::Fun(a, b) => {
                let (a, b) = (self.kind_from(s, a, names), self.kind_from(s, b, names));
                self.t.tys.func(a, b)
            }
            K::Con(c, l) => {
                let l: Vec<Ty> = l.into_iter().map(|x| self.kind_from(s, x, names)).collect();
                self.t.tys.con(c, &l)
            }
            K::Other(t) => t,
        }
    }
    /// The kind of a type that is used, with new variables for those of its kind.
    fn kind_use(&mut self, s: &mut Infer, d: Decl) -> u32 {
        let (ps, r) = match s.group.get(&d).filter(|_| !s.known.contains(&d)) {
            Some(g) => g.clone(),
            None => {
                let (ps, r) = self.written(d);
                let saved = std::mem::take(&mut s.vars);
                let ps = ps.into_iter().map(|k| self.kind_node(s, k)).collect::<Vec<_>>();
                let r = self.kind_node(s, r);
                s.vars = saved;
                (ps, r)
            }
        };
        s.funs(&ps, r)
    }
    /// The kind of the family in `F @k a`.
    fn kind_use_at(&mut self, s: &mut Infer, fam: TyConId, args: &[Kind], scope: &[(Sym, TvId)]) -> u32 {
        let (ps, r) = self.written(Decl::Ty(fam));
        let saved = std::mem::take(&mut s.vars);
        let mut free = Vec::new();
        ps.iter().chain([&r]).for_each(|k| self.t.tys.free_vars(*k, &mut free));
        let ps: Vec<u32> = ps.into_iter().map(|k| self.kind_node(s, k)).collect();
        let r = self.kind_node(s, r);
        let own = std::mem::replace(&mut s.vars, saved);
        let any = self.t.tys.any;
        free.retain(|v| Some(self.t.tys.var(*v)) != any && !self.t.tys.inferred.contains(v));
        let mut scope = scope.to_vec();
        for (v, k) in free.into_iter().zip(args) {
            let k = self.kind(*k, &mut scope);
            let k = self.kind_node(s, k);
            s.unify(own[&v], k);
        }
        s.funs(&ps, r)
    }
    fn kind_written(&mut self, s: &mut Infer, t: TId, v: Sym, n: u32) {
        let Some(k) = self.h.var_kinds.get(&(t.0, v)).copied() else { return };
        let mut own = std::mem::take(&mut s.own);
        let k = self.kind(k, &mut own);
        s.own = own;
        let k = self.kind_node(s, k);
        s.unify(n, k);
    }
    fn kind_in(&mut self, s: &mut Infer, t: TId) -> u32 {
        let h = self.h;
        match h.tys[t.0 as usize] {
            HTy::Var(v) => {
                let n = match s.env.iter().rev().find(|x| x.0 == v) {
                    Some(x) => x.1,
                    None => {
                        let n = s.open();
                        s.env.push((v, n));
                        n
                    }
                };
                self.kind_written(s, t, v, n);
                n
            }
            HTy::Con(c) if h.tycon(c).lit.is_some() => {
                let t = self.ty(t);
                let k = self.t.tys.kind_of(t);
                self.kind_node(s, k)
            }
            HTy::Con(c) => self.kind_use(s, Decl::Ty(c)),
            HTy::Class(c) => self.kind_use(s, Decl::Class(c)),
            HTy::App(f, l) => {
                // `(Show a, Eq a)` is written like a type.
                let tuple = matches!(h.tys[f.0 as usize], HTy::Con(c) if self.names.str(h.tycon(c).name).starts_with("(,"));
                let args: Vec<TId> = h.list(l).collect();
                let l: Vec<u32> = args.iter().map(|a| self.kind_in(s, *a)).collect();
                let constraint = s.root(s.constraint);
                if tuple && l.iter().any(|a| s.is_same_con(*a, constraint)) {
                    l.iter().for_each(|a| s.fallback(*a, s.constraint));
                    return s.constraint;
                }
                let mut k = self.kind_in(s, f);
                for (i, a) in l.into_iter().enumerate() {
                    let of = s.root(k);
                    k = s.apply(k, a);
                    if s.wrong.is_some() {
                        match s.nodes[of as usize] {
                            K::Fun(p, _) => s.fits(args[i], a, p),
                            K::Con(..) => {
                                let p = s.open();
                                let r = s.open();
                                let p = s.node(K::Fun(p, r));
                                s.fits(f, of, p);
                            }
                            _ => {}
                        }
                    }
                }
                k
            }
            HTy::Fun(a, b) => {
                for x in [a, b] {
                    let k = self.kind_in(s, x);
                    s.fallback(k, s.star);
                    s.fits(x, k, s.star);
                }
                s.star
            }
            HTy::Forall(vs, b) => {
                let mark = s.env.len();
                for v in h.list(vs) {
                    let n = s.open();
                    s.env.push((v, n));
                    self.kind_written(s, t, v, n);
                }
                let bound = s.env.len();
                let k = self.kind_in(s, b);
                // Free variables that were met inside stay.
                s.env.drain(mark..bound);
                k
            }
            HTy::Qual(l, b) => {
                for p in h.list(l) {
                    let k = self.kind_in(s, p);
                    s.fallback(k, s.constraint);
                    s.fits(p, k, s.constraint);
                }
                self.kind_in(s, b)
            }
            HTy::Equal(a, b) => {
                let (a, b) = (self.kind_in(s, a), self.kind_in(s, b));
                s.unify(a, b);
                s.constraint
            }
            HTy::Star => s.star,
            HTy::Hole => s.open(),
        }
    }
}

/// Mistakes with kinds.
impl Checker<'_> {
    /// Reports types that lack arguments or have too many in the modules `from` to `to`.
    pub fn check_kinds(&mut self, from: usize, to: usize) {
        if Some(self.type_kind()) == self.t.tys.any {
            return;
        }
        let h = self.h;
        for m in from..to {
            let (a, z) = (h.mark(m), h.mark(m + 1));
            self.module = ModId(m as u32);
            // Pattern synonyms have types of their own, for what a match gives: `$rP`.
            for c in (a.tycons..z.tycons).map(TyConId) {
                let d = h.tycon(c);
                if d.family.is_some() || self.names.str(d.name).starts_with('$') || matches!(d.kind, Kind::Data(_)) || d.synonym.is_none() && d.cons.is_empty() {
                    continue;
                }
                let mut s = self.strict();
                self.params(&mut s, Decl::Ty(c), &d.vars);
                if let Some(t) = d.synonym {
                    self.kind_in(&mut s, t);
                }
                for k in &d.cons {
                    let k = h.con(*k);
                    let saved = (s.env.clone(), s.vars.clone(), s.own.clone());
                    if k.result.is_some() {
                        s.env.clear();
                        s.vars.clear();
                        s.own.clear();
                    }
                    for v in &k.ex_vars {
                        let o = s.open();
                        s.env.push((*v, o));
                    }
                    self.with_written(&mut s, &k.kinds);
                    self.all_of(&mut s, &k.ctx, true);
                    self.all_of(&mut s, &k.args, false);
                    self.all_of(&mut s, k.result.as_slice(), false);
                    (s.env, s.vars, s.own) = saved;
                }
                self.report_kinds(s);
            }
            for c in (a.classes..z.classes).map(ClassId) {
                let d = &h.classes[c.0 as usize];
                let mut s = self.strict();
                self.params(&mut s, Decl::Class(c), &d.vars);
                self.all_of(&mut s, &d.supers, true);
                let n = s.env.len();
                for t in &d.sigs {
                    self.all_of(&mut s, &[*t], false);
                    s.env.truncate(n);
                }
                self.report_kinds(s);
            }
            // Those from `deriving` get their types from the class.
            for i in h.insts[a.insts as usize..z.insts as usize].iter().filter(|i| i.class != ClassId::NONE && !i.infer_ctx && !i.via_newtype) {
                let mut s = self.strict();
                self.with_written(&mut s, &i.kinds);
                let mut k = self.kind_use(&mut s, Decl::Class(i.class));
                for t in &i.args {
                    let x = self.kind_in(&mut s, *t);
                    let K::Fun(p, r) = s.nodes[s.root(k) as usize] else { break };
                    s.unify(p, x);
                    s.fits(*t, x, p);
                    k = r;
                }
                self.all_of(&mut s, &i.ctx, true);
                self.report_kinds(s);
            }
            for e in h.eqns[a.eqns as usize..z.eqns as usize].iter().filter(|e| e.kind_args.is_empty()) {
                let mut s = self.strict();
                self.with_written(&mut s, &e.kinds);
                let mut k = self.kind_use(&mut s, Decl::Ty(e.fam));
                for t in &e.lhs {
                    let x = self.kind_in(&mut s, *t);
                    let K::Fun(p, r) = s.nodes[s.root(k) as usize] else { break };
                    s.unify(p, x);
                    s.fits(*t, x, p);
                    k = r;
                }
                if let EqnRhs::Ty(t) = e.rhs {
                    let x = self.kind_in(&mut s, t);
                    s.unify(k, x);
                    s.fits(t, x, k);
                }
                self.report_kinds(s);
            }
            for e in a.exprs..z.exprs {
                if let HExpr::Sig(_, t) = h.exprs[e as usize] {
                    let mut s = self.strict();
                    self.all_of(&mut s, &[t], false);
                    self.report_kinds(s);
                }
            }
            for v in a.vars..z.vars {
                if let Some(t) = h.sigs.get(&VarId(v)) {
                    let mut s = self.strict();
                    self.all_of(&mut s, &[*t], false);
                    self.report_kinds(s);
                }
            }
        }
    }
    fn strict(&mut self) -> Infer {
        let mut s = Infer { wrong: Some(Vec::new()), ..Infer::default() };
        let (star, constraint) = (self.type_kind(), self.constraint_kind());
        s.star = self.kind_node(&mut s, star);
        s.constraint = self.kind_node(&mut s, constraint);
        s
    }
    fn params(&mut self, s: &mut Infer, d: Decl, vars: &[Sym]) {
        for (v, k) in vars.iter().zip(self.written(d).0) {
            let k = self.kind_node(s, k);
            s.env.push((*v, k));
        }
    }
    fn with_written(&mut self, s: &mut Infer, kinds: &[(Sym, Kind)]) {
        for (v, kind) in kinds {
            let mut own = std::mem::take(&mut s.own);
            let kind = self.kind(*kind, &mut own);
            s.own = own;
            let kind = self.kind_node(s, kind);
            match s.env.iter().rev().find(|x| x.0 == *v).map(|x| x.1) {
                Some(o) => s.unify(o, kind),
                None => s.env.push((*v, kind)),
            }
        }
    }
    /// Types, or constraints, which take no more arguments.
    fn all_of(&mut self, s: &mut Infer, l: &[TId], constraints: bool) {
        let k = if constraints { s.constraint } else { s.star };
        for t in l {
            let n = self.kind_in(s, *t);
            s.fallback(n, k);
            s.fits(*t, n, k);
        }
    }
    fn report_kinds(&mut self, mut s: Infer) {
        // One mistake makes others.
        let Some((t, want, got)) = s.wrong.take().and_then(|l| l.first().copied()) else { return };
        let (w, g) = (s.root(want), s.root(got));
        let depth = |s: &Infer, mut n: u32| {
            let mut i = 0;
            while let K::Fun(_, r) = s.nodes[s.root(n) as usize] {
                (n, i) = (r, i + 1);
            }
            i
        };
        let (a, b) = (depth(&s, w), depth(&s, g));
        let h = self.h;
        let name = match h.tys[t.0 as usize] {
            HTy::Var(v) => Some(v),
            HTy::Con(c) => Some(h.tycon(c).name),
            HTy::Class(c) => Some(h.classes[c.0 as usize].name),
            _ => None,
        };
        let what = name.map_or("this type".to_string(), |n| format!("`{}'", self.names.str(n)));
        let mut names = FxMap::default();
        let (w, g) = (self.kind_from(&s, w, &mut names), self.kind_from(&s, g, &mut names));
        let (w, g) = (self.show(w), self.show(g));
        let m = if b > a && a == 0 {
            let n = b - a;
            format!("{what} needs {n} more argument{}: it has kind `{g}'", if n == 1 { "" } else { "s" })
        } else {
            format!("expected a type of kind `{w}', but {what} has kind `{g}'")
        };
        self.err(h.tspans[t.0 as usize], m);
    }
}

/// Kinds in signatures, and of the unknown types that uses of them make. Only
/// signatures with type families have them, where a kind can decide.
impl Checker<'_> {
    /// Notes the kinds of the variables in a signature.
    pub fn sigma_kinds(&mut self, t: Ty) {
        let star = self.type_kind();
        if Some(star) == self.t.tys.any {
            return;
        }
        let mut s = Infer::default();
        s.star = self.kind_node(&mut s, star);
        let constraint = self.constraint_kind();
        s.constraint = self.kind_node(&mut s, constraint);
        let mut env = FxMap::default();
        let mut order = Vec::new();
        self.kind_ty(&mut s, t, &mut env, &mut order);
        let mut names = self.kinds_named(&s);
        for v in order {
            let old = self.t.tys.tv_kinds.get(&v).copied();
            if old.is_none_or(|k| self.t.tys.has_var(k)) {
                let k = self.kind_from(&s, env[&v], &mut names);
                self.t.tys.tv_kinds.insert(v, k);
            }
        }
    }
    /// Kind variables that were there before keep their names.
    fn kinds_named(&mut self, s: &Infer) -> FxMap<u32, Ty> {
        // One that turned out to be a kind that is known is no variable any more.
        let open = |n: &u32| matches!(s.nodes[*n as usize], K::Open);
        let mut l: Vec<(TvId, u32)> = s.vars.iter().map(|(v, n)| (*v, s.root(*n))).filter(|x| open(&x.1)).collect();
        l.sort_unstable_by_key(|x| std::cmp::Reverse(x.0));
        l.into_iter().map(|(v, n)| (n, self.t.tys.var(v))).collect()
    }
    /// Kinds of the variables in a family's equation. Returns those of the arguments
    /// after the family's own, if instances may differ in them.
    pub fn equation_kinds(&mut self, fam: TyConId, lhs: &[Ty], rhs: TId, args: &[Kind], scope: &[(Sym, TvId)]) -> Vec<Ty> {
        let star = self.type_kind();
        if Some(star) == self.t.tys.any || self.t.tys.fams.map[&fam].data {
            return vec![];
        }
        let mut s = Infer::default();
        s.star = self.kind_node(&mut s, star);
        let constraint = self.constraint_kind();
        s.constraint = self.kind_node(&mut s, constraint);
        let mut env = FxMap::default();
        let mut order = Vec::new();
        let l = self.kind_use(&mut s, Decl::Ty(fam));
        // What the family itself asks for says nothing about whether this one fits.
        let mut free = Vec::new();
        lhs.iter().for_each(|t| self.t.tys.free_vars(*t, &mut free));
        let own: Vec<(TvId, Ty)> = free.iter().filter_map(|v| Some((*v, self.t.tys.tv_kinds.remove(v)?))).collect();
        let mut plain = FxMap::default();
        self.kind_args(&mut s, l, lhs.to_vec(), &mut plain, &mut vec![]);
        self.t.tys.tv_kinds.extend(own);
        let l = if args.is_empty() { self.kind_use(&mut s, Decl::Ty(fam)) } else { self.kind_use_at(&mut s, fam, args, scope) };
        let l = self.kind_args(&mut s, l, lhs.to_vec(), &mut env, &mut order);
        // As it is written, with synonyms, which can ask for more than what they are for.
        // Those of `_` have a name too, which may be that of another.
        s.env = self.tvs.iter().filter_map(|(s, v)| Some((*s, *env.get(v)?))).collect();
        let r = self.kind_in(&mut s, rhs);
        s.unify(l, r);
        let mut names = self.kinds_named(&s);
        let written: Vec<u32> = names.keys().copied().collect();
        for v in order {
            let n = env[&v];
            let same = plain.get(&v).is_some_and(|p| s.alike(*p, n));
            if !same || written.iter().any(|w| s.inside(*w, n)) {
                self.t.tys.fams.telling.insert(v);
            }
            let k = self.kind_from(&s, n, &mut names);
            self.t.tys.tv_kinds.insert(v, k);
        }
        // With `type family Sing :: k -> Type` the kind has more than the parameters.
        let (ps, r) = self.written(Decl::Ty(fam));
        // Only what the parameters do not settle makes a difference.
        let mut settled = Vec::new();
        ps.iter().take(lhs.len()).for_each(|k| self.t.tys.free_vars(*k, &mut settled));
        let rest = ps.get(lhs.len()..).unwrap_or(&[]).to_vec();
        let mut k = rest.into_iter().rev().fold(r, |r, p| self.t.tys.func(p, r));
        let mut n = s.root(l);
        let mut more = Vec::new();
        while let (Some((a, b)), K::Fun(p, q)) = (self.t.tys.as_fun(k), s.nodes[n as usize].clone()) {
            let mut free = Vec::new();
            self.t.tys.free_vars(a, &mut free);
            if free.iter().all(|v| settled.contains(v)) {
                break;
            }
            more.push(self.kind_from(&s, p, &mut names));
            (k, n) = (b, s.root(q));
        }
        // `type family Empty :: k` has equations for lists and others.
        let mut free = Vec::new();
        self.t.tys.free_vars(k, &mut free);
        if self.t.tys.as_fun(k).is_none() && free.iter().any(|v| !settled.contains(v)) {
            more.push(self.kind_from(&s, n, &mut names));
        }
        more
    }
    fn kind_ty(&mut self, s: &mut Infer, t: Ty, env: &mut FxMap<TvId, u32>, order: &mut Vec<TvId>) -> u32 {
        match self.t.tys.node(t) {
            TyNode::Var(v) => {
                if let Some(n) = env.get(&v) {
                    return *n;
                }
                let n = match self.t.tys.tv_kinds.get(&v).copied() {
                    Some(k) => self.kind_node(s, k),
                    None => s.open(),
                };
                env.insert(v, n);
                order.push(v);
                n
            }
            TyNode::Con(c, l) | TyNode::Fam(c, l) => {
                let l = self.t.tys.vec(l);
                if let Some((a, b)) = self.t.tys.as_fun(t) {
                    for x in [a, b] {
                        let k = self.kind_ty(s, x, env, order);
                        s.fallback(k, s.star);
                    }
                    return s.star;
                }
                let k = self.kind_use(s, Decl::Ty(c));
                self.kind_args(s, k, l, env, order)
            }
            TyNode::Dict(c, l) => {
                let l = self.t.tys.vec(l);
                let k = self.kind_use(s, Decl::Class(c));
                self.kind_args(s, k, l, env, order)
            }
            TyNode::App(f, x) => {
                let k = self.kind_ty(s, f, env, order);
                self.kind_args(s, k, vec![x], env, order)
            }
            TyNode::Eq(a, b) => {
                let (a, b) = (self.kind_ty(s, a, env, order), self.kind_ty(s, b, env, order));
                s.unify(a, b);
                s.constraint
            }
            TyNode::Forall(_, ps, b) => {
                for p in self.t.tys.vec(ps) {
                    let k = self.kind_ty(s, p, env, order);
                    s.fallback(k, s.constraint);
                }
                self.kind_ty(s, b, env, order)
            }
            TyNode::Meta(_) => s.open(),
            TyNode::Lit(_) => {
                let k = self.t.tys.kind_of(t);
                self.kind_node(s, k)
            }
        }
    }
    fn kind_args(&mut self, s: &mut Infer, mut k: u32, l: Vec<Ty>, env: &mut FxMap<TvId, u32>, order: &mut Vec<TvId>) -> u32 {
        for a in l {
            let a = self.kind_ty(s, a, env, order);
            k = s.apply(k, a);
        }
        k
    }

    /// The kind variables `ks` are the first arguments of `t`; where the signature
    /// has no `forall`, each is just in front of the first that is of such a kind.
    pub fn kinds_first(&mut self, t: Ty, ks: &[TvId], explicit: bool) {
        let TyNode::Forall(vs, ..) = self.t.tys.node(t) else { return };
        let vs = self.t.tys.vec(vs);
        for k in ks.iter().filter(|k| !vs.contains(k)) {
            let mut at = vs[0];
            if !explicit {
                let var = self.t.tys.var(*k);
                let of = |v: &&TvId| self.t.tys.tv_kinds.get(v).is_some_and(|t| self.t.tys.mentions(*t, var));
                at = vs.iter().find(of).copied().unwrap_or(at);
            }
            self.t.tys.kind_args.entry(at).or_default().push(*k);
        }
    }
    /// Type arguments with those that are kinds in between.
    pub fn with_kinds(&self, l: Vec<Ty>, kinds: bool) -> Vec<Ty> {
        let mut out = Vec::new();
        for t in l {
            if let TyNode::Meta(m) = self.t.tys.node(t) {
                if kinds {
                    out.extend(self.step_kinds.get(&m).into_iter().flatten());
                }
                if self.step_hidden.contains(&m) {
                    continue;
                }
            }
            out.push(t);
        }
        out
    }

    /// Gives the unknown types for the variables in `s` their kinds. What `body`
    /// binds itself may be of such a kind too; it is returned with that.
    pub fn meta_kinds(&mut self, s: &mut Vec<(TvId, Ty)>, body: Ty) -> Ty {
        let kinds: Vec<(Ty, Ty)> = s.iter().filter_map(|(v, m)| Some((*m, *self.t.tys.tv_kinds.get(v)?))).collect();
        if kinds.is_empty() {
            return body;
        }
        let mut free = Vec::new();
        kinds.iter().for_each(|k| self.t.tys.free_vars(k.1, &mut free));
        let mut ks: Vec<(TvId, Ty)> = Vec::new();
        let any = self.t.tys.any();
        for v in free {
            if any == self.t.tys.var(v) || ks.iter().any(|k| k.0 == v) {
                continue;
            }
            let m = s.iter().find(|x| x.0 == v).map(|x| x.1);
            let m = m.unwrap_or_else(|| self.fresh());
            ks.push((v, m));
        }
        for (v, m) in s.iter() {
            let (Some(l), TyNode::Meta(m)) = (self.t.tys.kind_args.get(v).cloned(), self.t.tys.node(*m)) else { continue };
            let mut out = Vec::new();
            for k in l {
                if self.t.tys.inferred.contains(&k) {
                    continue;
                }
                match ks.iter().find(|x| x.0 == k) {
                    Some(x) => out.push(x.1),
                    None => out.push(self.fresh()),
                }
            }
            self.step_kinds.insert(m, out);
        }
        for (m, k) in kinds {
            let k = self.t.tys.subst(k, &ks);
            let TyNode::Meta(m) = self.t.tys.node(m) else { continue };
            self.t.tys.meta_kinds.insert(m, k);
            if self.t.tys.has_meta(k) {
                self.t.tys.kinds_open.push(m);
            }
        }
        if ks.is_empty() { body } else { self.rebind(body, &ks) }
    }
    /// The type of a class's method with its kind variables as they are for an instance
    /// with the types `s`.
    pub fn with_head_kinds(&mut self, m: Ty, s: &[(TvId, Ty)], written: &[(u32, Ty)]) -> Ty {
        let mut b = Vec::new();
        let mut free = Vec::new();
        for (i, (v, t)) in s.iter().enumerate() {
            let Some(k) = self.t.tys.tv_kinds.get(v).copied().filter(|k| self.t.tys.has_var(*k)) else { continue };
            let j = match written.iter().find(|w| w.0 as usize == i) {
                Some(w) => w.1,
                None => self.t.tys.kind_of(*t),
            };
            self.t.tys.unifiable(k, j, &mut b);
            self.t.tys.free_vars(k, &mut free);
        }
        // `class C k` may use `k` as a kind too.
        let mut ks = s.to_vec();
        for v in free {
            let me = self.t.tys.var(v);
            let k = self.t.tys.resolve(me, &b, &mut 1000);
            if k != me && Some(me) != self.t.tys.any && !ks.contains(&(v, k)) {
                ks.push((v, k));
            }
        }
        if self.t.tys.tv_kinds.is_empty() { m } else { self.rebind(m, &ks) }
    }
    /// With `C :: forall a (b :: K a). T b` the kind of the `b` in `T b` says what `a` is.
    /// The last `n` of `s` are the constructor's own types.
    pub fn hidden_in_kinds(&mut self, s: &[(TvId, Ty)], n: usize, ctx: &mut Vec<Ty>) {
        let (univ, own) = s.split_at(s.len() - n);
        for (v, t) in univ {
            let Some(k) = self.t.tys.tv_kinds.get(v).copied() else { continue };
            let mut free = Vec::new();
            self.t.tys.free_vars(k, &mut free);
            if !own.iter().any(|x| free.contains(&x.0)) {
                continue;
            }
            let t = self.zonk(*t);
            let j = self.t.tys.kind_of(t);
            let mut b = Vec::new();
            if !self.t.tys.unifiable(k, j, &mut b) {
                continue;
            }
            for (v, w) in own.iter().filter(|x| free.contains(&x.0)) {
                let me = self.t.tys.var(*v);
                let r = self.t.tys.resolve(me, &b, &mut 1000);
                if r != me && Some(r) != self.t.tys.any {
                    ctx.push(self.t.tys.eq(*w, r));
                }
            }
        }
    }
    pub fn rebind(&mut self, t: Ty, ks: &[(TvId, Ty)]) -> Ty {
        if let TyNode::Forall(vs, ps, b) = self.t.tys.node(t) {
            let (vs, ps) = (self.t.tys.vec(vs), self.t.tys.vec(ps));
            let mut s = Vec::new();
            let mut ws = Vec::new();
            for v in vs {
                let k = self.t.tys.tv_kinds.get(&v).copied();
                let new = k.map(|k| self.t.tys.subst(k, ks)).filter(|n| Some(*n) != k);
                let Some(n) = new else {
                    ws.push(v);
                    continue;
                };
                let w = self.copy_tv(v);
                self.t.tys.tv_kinds.insert(w, n);
                self.open_kinds.push(w);
                s.push((v, self.t.tys.var(w)));
                ws.push(w);
            }
            let ps: Vec<Ty> = ps.into_iter().map(|p| self.rebind(p, ks)).collect();
            let ps: Vec<Ty> = ps.into_iter().map(|p| self.t.tys.subst(p, &s)).collect();
            let b = self.rebind(b, ks);
            let b = self.t.tys.subst(b, &s);
            return self.t.tys.forall(&ws, &ps, b);
        }
        let mut l = Vec::new();
        self.t.tys.map_children(t, &mut |_, c| {
            l.push(c);
            c
        });
        let mut l = l.into_iter().map(|c| self.rebind(c, ks)).collect::<Vec<_>>().into_iter();
        self.t.tys.map_children(t, &mut |_, c| l.next().unwrap_or(c))
    }
    /// `m` was found to be `t`, so they are of the same kind.
    pub fn kind_solved(&mut self, m: u32, t: Ty) {
        let Some(k) = self.t.tys.meta_kinds.get(&m).copied() else { return };
        let t = self.zonk(t);
        if let TyNode::Meta(n) = self.t.tys.node(t) {
            if !self.t.tys.meta_kinds.contains_key(&n) {
                self.t.tys.meta_kinds.insert(n, k);
                if self.t.tys.has_meta(k) {
                    self.t.tys.kinds_open.push(n);
                }
                return;
            }
        }
        let j = self.t.tys.kind_of(t);
        if self.same_kind(k, j) {
            for i in 0..self.open_kinds.len() {
                let v = self.open_kinds[i];
                let k = self.zonk(self.t.tys.tv_kinds[&v]);
                self.t.tys.tv_kinds.insert(v, k);
            }
            for m in std::mem::take(&mut self.t.tys.kinds_open) {
                let k = self.zonk(self.t.tys.meta_kinds[&m]);
                self.t.tys.meta_kinds.insert(m, k);
                if self.t.tys.has_meta(k) && self.t.metas[m as usize].sol.is_none() {
                    self.t.tys.kinds_open.push(m);
                }
            }
            let waiting = std::mem::take(&mut self.t.tys.fams.waiting);
            self.t.tys.fams.doubt.extend(waiting);
            let open = std::mem::take(&mut self.open_kinds);
            self.open_kinds = open.into_iter().filter(|v| self.t.tys.has_meta(self.t.tys.tv_kinds[v])).collect();
        }
    }
    /// Makes two kinds the same as far as that is possible. Says whether it found
    /// something out.
    fn same_kind(&mut self, a: Ty, b: Ty) -> bool {
        let (a, b) = (self.zonk(a), self.zonk(b));
        if a == b || [Some(a), Some(b)].contains(&self.t.tys.any) {
            return false;
        }
        match (self.t.tys.node(a), self.t.tys.node(b)) {
            (TyNode::Meta(m), _) => self.solve_kind(m, b),
            (_, TyNode::Meta(m)) => self.solve_kind(m, a),
            (TyNode::Con(c, l), TyNode::Con(d, m)) if c == d && l.len == m.len => {
                let (l, m) = (self.t.tys.vec(l), self.t.tys.vec(m));
                l.into_iter().zip(m).fold(false, |r, (a, b)| self.same_kind(a, b) || r)
            }
            _ => false,
        }
    }
    /// The kinds of what is not known in a constraint. A type constructor for it does not
    /// say which one of its kinds is meant.
    pub fn note_want(&mut self, p: Ty, ev: crate::typecheck::EvId) {
        let TyNode::Dict(_, l) = self.t.tys.node(p) else { return };
        let mut out = Vec::new();
        for (a, i) in self.t.tys.vec(l).into_iter().zip(0..) {
            let TyNode::Meta(m) = self.t.tys.node(a) else { continue };
            if let Some(k) = self.t.tys.meta_kinds.get(&m).copied().filter(|k| self.t.tys.has_meta(*k)) {
                out.push((i, k));
            }
        }
        if !out.is_empty() {
            self.want_kinds.insert(ev.0, out);
        }
    }
    /// The variables of an instance that only the kinds in its head have.
    pub fn head_vars(&mut self, written: &[(u32, Ty)], ev: crate::typecheck::EvId, s: &mut Vec<(TvId, Ty)>) {
        let wanted = self.want_kinds.get(&ev.0).cloned().unwrap_or_default();
        for (i, k) in written {
            let mut free = Vec::new();
            self.t.tys.free_vars(*k, &mut free);
            for v in free {
                if !s.iter().any(|x| x.0 == v) && Some(self.t.tys.var(v)) != self.t.tys.any {
                    s.push((v, self.fresh()));
                }
            }
            if let Some((_, j)) = wanted.iter().find(|w| w.0 == *i) {
                let k = self.t.tys.subst(*k, s);
                self.same_kind(k, *j);
            }
        }
    }
    fn solve_kind(&mut self, m: u32, k: Ty) -> bool {
        let mut ms = Vec::new();
        self.free_metas(k, &mut ms);
        if ms.contains(&m) {
            return false;
        }
        self.t.metas[m as usize].sol = Some(k);
        true
    }
}
