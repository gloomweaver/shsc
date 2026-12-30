//! Leaves behind what passes no longer need. A pass writes new expressions next
//! to the old ones, so after a few of them most of the arenas is waste, and
//! every table with a place for each variable is too large as well.
use crate::core::*;
use syntax::ast::{List, NONE};

/// Where things went, `NONE` for what is gone.
pub struct Moved {
    pub vars: Vec<u32>,
    pub exprs: Vec<u32>,
}
impl Moved {
    pub fn var(&self, v: V) -> Option<V> {
        self.vars.get(v.0 as usize).filter(|w| **w != NONE).map(|w| V(*w))
    }
    pub fn expr(&self, e: E) -> Option<E> {
        self.exprs.get(e.0 as usize).filter(|w| **w != NONE).map(|w| E(*w))
    }
}

struct Go {
    vars: Vec<Var>,
    exprs: Vec<CE>,
    alts: Vec<Alt>,
    extra: Vec<u32>,
    to: Moved,
    /// Definitions by variable, and which are needed.
    top_of: Vec<u32>,
    need: Vec<u32>,
}

/// Does nothing while less than half of the expressions can be waste.
pub fn compact(c: &mut Core) -> Option<Moved> {
    if c.exprs.len() < 2 * c.dense {
        return None;
    }
    let mut top_of = vec![NONE; c.vars.len()];
    for (i, t) in c.tops.iter().enumerate() {
        top_of[t.0.0 as usize] = i as u32;
    }
    for (i, x) in c.ext.iter().enumerate() {
        top_of[x.v.0 as usize] = (c.tops.len() + i) as u32;
    }
    let to = Moved { vars: vec![NONE; c.vars.len()], exprs: vec![NONE; c.exprs.len()] };
    let mut g = Go { vars: vec![], exprs: vec![], alts: vec![], extra: vec![], to, top_of, need: vec![] };
    if c.main != V::NONE {
        c.main = g.var(c, c.main);
    }
    for i in 0..c.keep.len() {
        c.keep[i] = g.var(c, c.keep[i]);
    }
    let mut new = vec![E(NONE); c.tops.len()];
    let mut ext = vec![];
    loop {
        let Some(i) = g.need.pop() else {
            // Copies that other parts have stay as long as they could be of use. What a copy of
            // this part was made from stays with it, or nobody could tell what it is.
            let there = |v: &u32| g.to.vars[*v as usize] != NONE;
            let other = |v: &u32| top_of_ext(&g.top_of, V(*v), c.tops.len());
            let mut more: Vec<V> = Vec::new();
            for (k, s) in &c.specs {
                let mut from = k[..1].iter().chain(&k[k.len() - s.dicts..]);
                if !there(&s.to.0) {
                    if other(&s.to.0) && from.all(there) {
                        more.push(s.to);
                    }
                } else if from.clone().all(|v| there(v) || other(v)) {
                    more.extend(from.filter(|v| !there(v)).map(|v| V(*v)));
                }
            }
            if more.is_empty() {
                break;
            }
            for v in more {
                g.var(c, v);
            }
            continue;
        };
        if let Some(i) = (i as usize).checked_sub(c.tops.len()) {
            let x = &c.ext[i];
            let body = x.body.map(|e| g.expr(c, e));
            ext.push((i, Ext { v: V(g.to.vars[x.v.0 as usize]), body, fact: x.fact.clone(), con: x.con }));
            continue;
        }
        new[i as usize] = g.expr(c, c.tops[i as usize].1);
    }
    let tops = c.tops.iter().zip(new).filter(|(_, e)| e.0 != NONE);
    c.tops = tops.map(|((v, _), e)| (V(g.to.vars[v.0 as usize]), e)).collect();
    ext.sort_by_key(|x| x.0);
    c.ext = ext.into_iter().map(|x| x.1).collect();
    c.labels = c.labels.iter().filter_map(|(v, l)| Some((g.to.var(*v)?, *l))).collect();
    c.homes.clear();
    let specs = std::mem::take(&mut c.specs).into_iter().filter_map(|(mut k, s)| {
        let from = k.len() - s.dicts;
        for (i, x) in k.iter_mut().enumerate() {
            if i == 0 || i >= from {
                *x = g.to.var(V(*x))?.0;
            }
        }
        Some((k, Copied { to: g.to.var(s.to)?, ..s }))
    });
    c.specs = specs.collect();
    c.assert = c.assert.and_then(|v| g.to.var(v));
    (c.vars, c.exprs, c.alts, c.extra) = (g.vars, g.exprs, g.alts, g.extra);
    c.dense = c.exprs.len();
    Some(g.to)
}

fn top_of_ext(top_of: &[u32], v: V, tops: usize) -> bool {
    let i = top_of[v.0 as usize];
    i != NONE && i as usize >= tops
}

impl Go {
    fn var(&mut self, c: &Core, v: V) -> V {
        let i = v.0 as usize;
        if self.to.vars[i] == NONE {
            self.to.vars[i] = self.vars.len() as u32;
            self.vars.push(c.vars[i]);
            if self.top_of[i] != NONE {
                self.need.push(self.top_of[i]);
            }
        }
        V(self.to.vars[i])
    }
    fn vars(&mut self, c: &Core, l: List<V>) -> List<V> {
        let at = self.extra.len() as u32;
        for v in c.list(l) {
            let v = self.var(c, v);
            self.extra.push(v.0);
        }
        List::new(at, l.len)
    }
    /// Types and their variables stay where they are.
    fn same<T>(&mut self, c: &Core, l: List<T>) -> List<T> {
        let at = self.extra.len() as u32;
        self.extra.extend_from_slice(&c.extra[l.start as usize..(l.start + l.len) as usize]);
        List::new(at, l.len)
    }
    fn exprs(&mut self, c: &Core, l: List<E>) -> List<E> {
        let at = self.extra.len();
        self.extra.resize(at + l.len as usize, 0);
        for i in 0..l.len as usize {
            self.extra[at + i] = self.expr(c, c.nth(l, i)).0;
        }
        List::new(at as u32, l.len)
    }
    fn expr(&mut self, c: &Core, e: E) -> E {
        if let Some(e) = self.to.expr(e) {
            return e;
        }
        let at = self.exprs.len();
        self.exprs.push(c.at(e));
        self.to.exprs[e.0 as usize] = at as u32;
        self.exprs[at] = match c.at(e) {
            CE::Var(v) => CE::Var(self.var(c, v)),
            CE::Lit(l, t) => CE::Lit(l, t),
            CE::App(f, l) => CE::App(self.expr(c, f), self.exprs(c, l)),
            CE::TyApp(f, l) => CE::TyApp(self.expr(c, f), self.same(c, l)),
            CE::Lam(vs, b) => CE::Lam(self.vars(c, vs), self.expr(c, b)),
            CE::TyLam(vs, b) => CE::TyLam(self.same(c, vs), self.expr(c, b)),
            CE::Con(k, t, l) => CE::Con(k, self.same(c, t), self.exprs(c, l)),
            CE::Prim(k, t, l) => CE::Prim(k, self.same(c, t), self.exprs(c, l)),
            CE::Let(v, r, b) => CE::Let(self.var(c, v), self.expr(c, r), self.expr(c, b)),
            CE::Rec(vs, rs, b) => CE::Rec(self.vars(c, vs), self.exprs(c, rs), self.expr(c, b)),
            CE::Case(s, b, t, alts) => {
                let (s, b) = (self.expr(c, s), self.var(c, b));
                let from = self.alts.len();
                self.alts.extend_from_slice(c.alts(alts));
                for i in from..from + alts.len as usize {
                    let a = self.alts[i];
                    self.alts[i] = Alt { con: a.con, tvs: self.same(c, a.tvs), vars: self.vars(c, a.vars), body: self.expr(c, a.body) };
                }
                CE::Case(s, b, t, List::new(from as u32, alts.len))
            }
            CE::Join(j, vs, r, b, rec) => CE::Join(self.var(c, j), self.vars(c, vs), self.expr(c, r), self.expr(c, b), rec),
            CE::Jump(j, l, t) => CE::Jump(self.var(c, j), self.exprs(c, l), t),
        };
        E(at as u32)
    }
}
