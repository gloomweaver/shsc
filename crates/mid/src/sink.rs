//! Moves bindings into the branch that uses them, so that the other branches do not
//! build them:
//!
//! ```text
//! let x = f a in case b of { True -> g x; False -> 0 }
//! case b of { True -> let x = f a in g x; False -> 0 }
//! ```
//!
//! Also into join points, and into other lazy bindings, which may never be evaluated.
//! Never into functions, which may run many times. What is small and takes hardly any
//! work goes into several branches, if there is one that does without.
use crate::core::*;
use syntax::ast::List;

/// Where an expression stands, to put bindings around it.
#[derive(Clone, Copy)]
enum Place {
    /// Position in `Core::alts`.
    Alt(u32),
    /// Right-hand side of this join point.
    Join(E),
    /// Right-hand side of this binding.
    Let(E),
    /// Position in `Core::extra`.
    Elem(u32),
    Nowhere,
}
/// A part of a definition that may or may not run once what is around it runs.
struct Node {
    parent: u32,
    depth: u32,
    /// May run many times: nothing moves in here.
    many: bool,
    place: Place,
}
struct Sink<'a, 'h> {
    c: &'a mut Core<'h>,
    nodes: Vec<Node>,
    /// The innermost node that has all uses of a variable.
    at: Vec<u32>,
    /// Bindings that are somewhere else now, inner ones first.
    gone: Vec<E>,
}
const NONE: u32 = u32::MAX;
/// What is used deeper than this stays where it is. In a long chain of bindings, each used by the next,
/// all would end up in one function, which takes clang very long.
const DEEPEST: u32 = 40;

pub fn sink(c: &mut Core) {
    let n = c.vars.len();
    let mut s = Sink { c, nodes: vec![], at: vec![NONE; n], gone: vec![] };
    for i in 0..s.c.tops.len() {
        s.nodes.clear();
        s.nodes.push(Node { parent: 0, depth: 0, many: false, place: Place::Nowhere });
        let e = s.body(s.c.tops[i].1);
        s.spread(e);
        s.walk(e, 0);
        for e in std::mem::take(&mut s.gone) {
            let (CE::Let(_, _, b) | CE::Rec(_, _, b)) = s.c.at(e) else { unreachable!() };
            let b = s.c.at(b);
            s.c.set(e, b);
        }
    }
}

/// Largest binding that is copied into branches, and how many copies.
const SMALL: u32 = 14;
const COPIES: u32 = 6;

impl Sink<'_, '_> {
    // ----- copies for several branches -----

    fn spread(&mut self, e: E) {
        let mut kids = Vec::new();
        self.c.children(e, &mut |x| kids.push(x));
        kids.into_iter().for_each(|x| self.spread(x));
        let CE::Let(v, r, b) = self.c.at(e) else { return };
        let mut size = 0;
        if !self.slight(r, &mut size) {
            return;
        }
        let mut fuel = 3000;
        let mut copies = 0;
        let without = self.without(v, b, &mut copies, &mut fuel);
        if without && copies <= COPIES && copies > 1 && fuel > 0 {
            let mut first = true;
            let b = self.place(v, r, b, &mut first);
            let b = self.c.at(b);
            self.c.set(e, b);
        }
    }
    /// A value, or what is computed in a few steps.
    fn slight(&self, e: E, n: &mut u32) -> bool {
        *n += 1;
        *n <= SMALL
            && match self.c.at(e) {
                CE::Var(_) | CE::Lit(..) => {
                    *n -= 1;
                    true
                }
                CE::TyApp(f, _) => matches!(self.c.at(f), CE::Var(_)),
                CE::Con(_, _, l) | CE::Prim(_, _, l) => self.c.list(l).all(|x| self.slight(x, n)),
                CE::Case(s, _, _, alts) => {
                    alts.len == 1 && !matches!(self.c.at(s), CE::Var(_)) && self.slight(s, n) && {
                        *n -= 1;
                        self.slight(self.c.alts(alts)[0].body, n)
                    }
                }
                _ => false,
            }
    }
    fn mentions(&self, v: V, e: E, fuel: &mut u32) -> bool {
        if *fuel == 0 {
            return true;
        }
        *fuel -= 1;
        if let CE::Var(w) = self.c.at(e) {
            return v == w;
        }
        let mut found = false;
        self.c.children(e, &mut |x| found = found || self.mentions(v, x, fuel));
        found
    }
    /// Is there a way through `e` that does not need `v`? Counts the places where it
    /// would be bound.
    fn without(&self, v: V, e: E, copies: &mut u32, fuel: &mut u32) -> bool {
        if !self.mentions(v, e, fuel) {
            return true;
        }
        match self.c.at(e) {
            CE::Let(_, s, b) if !self.mentions(v, s, fuel) => self.without(v, b, copies, fuel),
            CE::Rec(_, l, b) if !self.c.list(l).any(|s| self.mentions(v, s, fuel)) => {
                self.without(v, b, copies, fuel)
            }
            CE::Case(s, _, _, alts) if !self.mentions(v, s, fuel) => {
                let mut any = false;
                for a in self.c.alts(alts) {
                    any |= self.without(v, a.body, copies, fuel);
                }
                any
            }
            CE::Join(_, _, r, b, rec) if !rec || !self.mentions(v, r, fuel) => {
                self.without(v, r, copies, fuel) & self.without(v, b, copies, fuel)
            }
            _ => {
                *copies += 1;
                false
            }
        }
    }
    /// Binds `v` to `r` as `without` found.
    fn place(&mut self, v: V, r: E, e: E, first: &mut bool) -> E {
        let mut fuel = u32::MAX;
        if !self.mentions(v, e, &mut fuel) {
            return e;
        }
        let new = match self.c.at(e) {
            CE::Let(w, s, b) if !self.mentions(v, s, &mut fuel) => CE::Let(w, s, self.place(v, r, b, first)),
            CE::Rec(vs, l, b) if !self.c.list(l).any(|s| self.mentions(v, s, &mut fuel)) => {
                CE::Rec(vs, l, self.place(v, r, b, first))
            }
            CE::Case(s, w, t, alts) if !self.mentions(v, s, &mut fuel) => {
                let mut out = self.c.alts(alts).to_vec();
                for a in &mut out {
                    a.body = self.place(v, r, a.body, first);
                }
                CE::Case(s, w, t, self.c.mk_alts(&out))
            }
            CE::Join(j, vs, s, b, rec) if !rec || !self.mentions(v, s, &mut fuel) => {
                CE::Join(j, vs, self.place(v, r, s, first), self.place(v, r, b, first), rec)
            }
            _ if *first => {
                *first = false;
                CE::Let(v, r, e)
            }
            _ => {
                let w = self.again(v);
                let mut names = vec![];
                let r = self.copy(r, &mut names);
                CE::Let(w, r, self.c.replace(e, v, w))
            }
        };
        self.c.e(new)
    }
    fn again(&mut self, v: V) -> V {
        let x = self.c.vars[v.0 as usize];
        let w = self.c.new_var(x.name, x.ty);
        self.at.resize(self.c.vars.len(), NONE);
        w
    }
    /// A copy of something slight.
    fn copy(&mut self, e: E, names: &mut Vec<(V, V)>) -> E {
        let list = |s: &mut Self, l: List<E>, names: &mut Vec<(V, V)>| {
            let x: Vec<E> = s.c.vec(l).into_iter().map(|x| s.copy(x, names)).collect();
            s.c.mk(&x)
        };
        let n = match self.c.at(e) {
            CE::Var(v) => CE::Var(names.iter().find(|n| n.0 == v).map_or(v, |n| n.1)),
            CE::Con(k, t, l) => CE::Con(k, t, list(self, l, names)),
            CE::Prim(k, t, l) => CE::Prim(k, t, list(self, l, names)),
            CE::Case(s, b, t, alts) => {
                let s = self.copy(s, names);
                let w = self.again(b);
                names.push((b, w));
                let mut a = self.c.alts(alts)[0];
                let mut vars = self.c.vec(a.vars);
                for x in &mut vars {
                    let y = self.again(*x);
                    names.push((*x, y));
                    *x = y;
                }
                a.vars = self.c.mk(&vars);
                a.body = self.copy(a.body, names);
                CE::Case(s, w, t, self.c.mk_alts(&[a]))
            }
            _ => return e,
        };
        self.c.e(n)
    }

    // ----- into one branch -----

    fn node(&mut self, parent: u32, many: bool, place: Place) -> u32 {
        let depth = self.nodes[parent as usize].depth + 1;
        self.nodes.push(Node { parent, depth, many, place });
        self.nodes.len() as u32 - 1
    }
    fn used(&mut self, v: V, n: u32) {
        if self.c.vars[v.0 as usize].global {
            return;
        }
        let (mut a, mut b) = (self.at[v.0 as usize], n);
        if a == NONE {
            a = b;
        }
        while a != b {
            let (x, y) = (&self.nodes[a as usize], &self.nodes[b as usize]);
            if x.depth >= y.depth {
                a = x.parent;
            } else {
                b = y.parent;
            }
        }
        self.at[v.0 as usize] = a;
    }
    /// The best place for something at `n` that is used at `at`.
    fn target(&self, at: u32, n: u32) -> u32 {
        if self.nodes[at as usize].depth > DEEPEST {
            return n;
        }
        let (mut x, mut best) = (at, at);
        while x != n {
            let node = &self.nodes[x as usize];
            if node.many {
                best = node.parent;
            }
            x = node.parent;
        }
        best
    }
    /// Moves the binding `e` from `n` to `t`, and gives where it is then.
    fn put(&mut self, e: E, n: u32, t: u32) -> E {
        if n == t {
            return e;
        }
        self.gone.push(e);
        let binding = self.c.at(e);
        let around = |c: &mut Core, x: E| {
            c.e(match binding {
                CE::Let(v, r, _) => CE::Let(v, r, x),
                CE::Rec(vs, rs, _) => CE::Rec(vs, rs, x),
                _ => unreachable!(),
            })
        };
        match self.nodes[t as usize].place {
            Place::Alt(i) => {
                let new = around(self.c, self.c.alts[i as usize].body);
                self.c.alts[i as usize].body = new;
                new
            }
            Place::Join(j) => {
                let CE::Join(v, vs, r, b, rec) = self.c.at(j) else { unreachable!() };
                let new = around(self.c, r);
                self.c.set(j, CE::Join(v, vs, new, b, rec));
                new
            }
            Place::Let(l) => {
                let CE::Let(v, r, b) = self.c.at(l) else { unreachable!() };
                let new = around(self.c, r);
                self.c.set(l, CE::Let(v, new, b));
                new
            }
            Place::Elem(i) => {
                let new = around(self.c, E(self.c.extra[i as usize]));
                self.c.extra[i as usize] = new.0;
                new
            }
            Place::Nowhere => unreachable!(),
        }
    }
    /// Is something built or run right away where `e` stands, rather than later?
    fn now(&mut self, e: E) -> bool {
        if let CE::Con(..) | CE::Var(_) | CE::Lit(..) | CE::TyApp(..) = self.c.at(e) {
            return true;
        }
        let t = self.c.type_of(e);
        // A call with a function as its result is most often a partial application.
        self.c.rep(t) != Rep::Lifted || matches!(self.c.at(e), CE::App(..)) && self.c.as_fun(t).is_some()
    }
    /// What is inside of all parameters.
    fn body(&self, mut e: E) -> E {
        while let CE::TyLam(_, b) | CE::Lam(_, b) = self.c.at(e) {
            e = b;
        }
        e
    }
    /// Something bound or handed over at `n`.
    fn value(&mut self, e: E, n: u32, place: Place) {
        let n = if let CE::Lam(..) | CE::TyLam(..) = self.c.at(e) {
            n
        } else if self.now(e) {
            n
        } else {
            self.node(n, false, place)
        };
        self.walk(e, n);
    }
    fn args(&mut self, l: List<E>, n: u32) {
        for i in l.start..l.start + l.len {
            self.value(E(self.c.extra[i as usize]), n, Place::Elem(i));
        }
    }
    fn walk(&mut self, e: E, n: u32) {
        match self.c.at(e) {
            CE::Var(v) => self.used(v, n),
            CE::Lit(..) => {}
            CE::App(f, l) => {
                self.walk(f, n);
                self.args(l, n);
            }
            CE::TyApp(f, _) => self.walk(f, n),
            CE::Lam(..) | CE::TyLam(..) => {
                let n = self.node(n, true, Place::Nowhere);
                self.walk(self.body(e), n);
            }
            CE::Con(_, _, l) | CE::Prim(_, _, l) | CE::Jump(_, l, _) => self.args(l, n),
            CE::Let(v, _, b) => {
                self.walk(b, n);
                let at = self.at[v.0 as usize];
                let t = if at == NONE { n } else { self.target(at, n) };
                let e = self.put(e, n, t);
                let CE::Let(_, r, _) = self.c.at(e) else { unreachable!() };
                self.value(r, t, Place::Let(e));
            }
            CE::Rec(vs, rs, b) => {
                self.walk(b, n);
                let mut at = NONE;
                for v in self.c.vec(vs) {
                    let x = self.at[v.0 as usize];
                    if x != NONE {
                        // As if the first one were used wherever another is.
                        let first = self.c.nth(vs, 0);
                        self.used(first, x);
                        at = self.at[first.0 as usize];
                    }
                }
                let t = if at == NONE { n } else { self.target(at, n) };
                self.put(e, n, t);
                for r in self.c.vec(rs) {
                    let n = self.node(t, true, Place::Nowhere);
                    self.walk(r, n);
                }
            }
            CE::Case(s, _, _, alts) => {
                self.walk(s, n);
                for i in alts.start..alts.start + alts.len {
                    let n = if alts.len == 1 { n } else { self.node(n, false, Place::Alt(i)) };
                    self.walk(self.c.alts[i as usize].body, n);
                }
            }
            CE::Join(_, _, r, b, rec) => {
                self.walk(b, n);
                let n = self.node(n, rec, Place::Join(e));
                self.walk(r, n);
            }
        }
    }
}
