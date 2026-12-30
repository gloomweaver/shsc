//! Occurrence analysis: how often and where each variable is used, which
//! local functions are only ever tail-called, and which definitions are live.
use crate::core::*;
use syntax::ast::List;

#[derive(Clone, Copy, PartialEq, Debug, Default)]
pub struct Occ {
    pub n: u32,
    /// Some use is under a lambda (or in a loop) that the binding is not.
    pub in_lam: bool,
    /// Every use is a tail call with this many arguments, plus one.
    pub tail: u32,
}

pub struct Analysis {
    /// Live top-level definitions, as indices into `Core::tops`.
    pub live: Vec<u32>,
    /// Direct references between them, as positions in `live`.
    pub refs: Vec<Vec<u32>>,
}

/// Per-variable tables, kept between runs.
#[derive(Default)]
pub struct Tables {
    pub occ: Vec<Occ>,
    /// Parameters of a join point that some jump passes a constructor for, as a bit set.
    pub built: Vec<u32>,
    depth: Vec<u32>,
    /// Tail contexts in which a call of the function is a jump.
    ctx: Vec<[u32; 2]>,
    /// The run in which the variable was last bound.
    run: Vec<u32>,
    now: u32,
}
impl Tables {
    pub fn grow(&mut self, n: usize) {
        self.occ.resize(n, Occ::default());
        self.built.resize(n, 0);
        self.depth.resize(n, 0);
        self.ctx.resize(n, [0; 2]);
        self.run.resize(n, 0);
    }
    /// Recomputes the counts of everything bound inside `e`.
    pub fn local(&mut self, c: &Core, e: E) {
        self.grow(c.vars.len());
        self.now += 1;
        let mut g = Go { c, t: self, local: true, lam: 1, next: 1, seen: vec![] };
        let k = g.fresh();
        g.go(e, k);
    }
}

struct Go<'a, 'b> {
    c: &'a Core<'b>,
    t: &'a mut Tables,
    local: bool,
    lam: u32,
    next: u32,
    seen: Vec<V>,
}

const BAD: u32 = u32::MAX;

pub fn analyse(c: &Core, t: &mut Tables) -> Analysis {
    let n = c.vars.len();
    t.grow(n);
    t.occ.fill(Occ::default());
    t.now += 1;
    let mut top_of = vec![u32::MAX; n];
    for (i, (v, _)) in c.tops.iter().enumerate() {
        top_of[v.0 as usize] = i as u32;
    }
    let mut g = Go { c, t, local: false, lam: 0, next: 1, seen: vec![] };
    let mut pos = vec![u32::MAX; c.tops.len()];
    let mut live = Vec::new();
    let mut refs = Vec::new();
    if c.main != V::NONE {
        live.push(top_of[c.main.0 as usize]);
        pos[live[0] as usize] = 0;
        g.t.occ[c.main.0 as usize].n = 1;
    }
    for v in &c.keep {
        pos[top_of[v.0 as usize] as usize] = live.len() as u32;
        live.push(top_of[v.0 as usize]);
        // One use may not take the definition with it.
        g.t.occ[v.0 as usize].n = 1;
    }
    let mut i = 0;
    while i < live.len() {
        let (_, e) = c.tops[live[i] as usize];
        g.lam = 1;
        let ctx = g.fresh();
        g.go(e, ctx);
        let mut out = Vec::new();
        for v in std::mem::take(&mut g.seen) {
            let t = top_of[v.0 as usize];
            if t == u32::MAX {
                continue;
            }
            if pos[t as usize] == u32::MAX {
                pos[t as usize] = live.len() as u32;
                live.push(t);
            }
            out.push(pos[t as usize]);
        }
        refs.push(out);
        i += 1;
    }
    Analysis { live, refs }
}

impl Go<'_, '_> {
    fn fresh(&mut self) -> u32 {
        self.next += 1;
        self.next
    }
    fn used(&mut self, v: V, at: u32, args: u32) {
        let i = v.0 as usize;
        if self.c.vars[i].global {
            self.seen.push(v);
        }
        if self.local && self.t.run[i] != self.t.now {
            return;
        }
        let depth = self.t.depth[i];
        let ctx = self.t.ctx[i];
        let o = &mut self.t.occ[i];
        let tail = if ctx.contains(&at) && args > 0 { args + 1 } else { BAD };
        o.tail = if o.n == 0 || o.tail == tail { tail } else { BAD };
        o.n += 1;
        o.in_lam |= self.lam > depth;
    }
    fn bind(&mut self, v: V) {
        self.t.depth[v.0 as usize] = self.lam;
        self.t.run[v.0 as usize] = self.t.now;
        self.t.occ[v.0 as usize] = Occ::default();
        self.t.built[v.0 as usize] = 0;
    }
    fn args(&mut self, l: List<E>) {
        for x in self.c.list(l) {
            let k = self.fresh();
            self.go(x, k);
        }
    }
    /// A right-hand side; for a lambda, `own` learns the body's context.
    fn rhs(&mut self, r: E, ctx: u32) {
        if let CE::Lam(vs, b) = self.c.at(r) {
            self.lam += 1;
            self.c.list(vs).for_each(|v| self.bind(v));
            self.go(b, ctx);
            self.lam -= 1;
        } else {
            self.go(r, ctx);
        }
    }

    fn go(&mut self, e: E, ctx: u32) {
        let c = self.c;
        match c.at(e) {
            CE::Var(v) => self.used(v, ctx, 0),
            CE::Lit(..) => {}
            CE::App(f, l) => {
                match c.at(f) {
                    CE::Var(v) => self.used(v, ctx, l.len),
                    _ => {
                        let k = self.fresh();
                        self.go(f, k);
                    }
                }
                self.args(l);
            }
            CE::TyApp(f, _) => {
                let k = self.fresh();
                self.go(f, k);
            }
            CE::Lam(..) => {
                let k = self.fresh();
                self.rhs(e, k);
            }
            CE::TyLam(_, b) => {
                let k = self.fresh();
                self.go(b, k);
            }
            CE::Con(_, _, l) | CE::Prim(_, _, l) => self.args(l),
            CE::Let(v, r, b) => {
                self.bind(v);
                self.t.ctx[v.0 as usize] = [ctx, ctx];
                self.go(b, ctx);
                if self.t.occ[v.0 as usize].n > 0 {
                    let k = self.fresh();
                    self.rhs(r, k);
                }
            }
            CE::Rec(vs, rs, b) => {
                let vs = c.vec(vs);
                let rs = c.vec(rs);
                let single = vs.len() == 1;
                let k = self.fresh();
                for v in &vs {
                    self.bind(*v);
                    self.t.ctx[v.0 as usize] = [ctx, if single { k } else { ctx }];
                }
                self.go(b, ctx);
                let mut done = vec![false; vs.len()];
                while let Some(i) = (0..vs.len()).find(|i| !done[*i] && self.t.occ[vs[*i].0 as usize].n > 0) {
                    done[i] = true;
                    let k = if single { k } else { self.fresh() };
                    // Uses in here may run again.
                    self.lam += 1;
                    self.rhs(rs[i], k);
                    self.lam -= 1;
                }
            }
            CE::Case(s, b, _, alts) => {
                self.bind(b);
                let k = self.fresh();
                self.go(s, k);
                for a in c.alts(alts) {
                    c.list(a.vars).for_each(|v| self.bind(v));
                    self.go(a.body, ctx);
                }
            }
            CE::Join(j, vs, r, b, rec) => {
                self.bind(j);
                self.go(b, ctx);
                if self.t.occ[j.0 as usize].n > 0 {
                    self.lam += rec as u32;
                    c.list(vs).for_each(|v| self.bind(v));
                    self.go(r, ctx);
                    self.lam -= rec as u32;
                }
            }
            CE::Jump(j, l, _) => {
                self.used(j, 0, 0);
                for (i, a) in c.list(l).take(32).enumerate() {
                    self.t.built[j.0 as usize] |= (matches!(c.at(a), CE::Con(..)) as u32) << i;
                }
                self.args(l);
            }
        }
    }
}

/// Strongly connected components of a graph, callees first.
pub fn sccs(refs: &[Vec<u32>], keep: &[bool]) -> Vec<Vec<u32>> {
    let all: Vec<u32> = (0..refs.len() as u32).collect();
    Search::new(refs.len()).sccs(refs, keep, &all)
}

/// The search for components, which can go on within one of them.
struct Search {
    /// When a node was found; 0 is not yet.
    index: Vec<u32>,
    low: Vec<u32>,
    on: Vec<bool>,
    next: u32,
}
impl Search {
    fn new(n: usize) -> Search {
        Search { index: vec![0; n], low: vec![0; n], on: vec![false; n], next: 1 }
    }
    /// Components among `nodes`. Either these are all there are, or they are a
    /// component that an earlier search found: the others count as done then.
    fn sccs(&mut self, refs: &[Vec<u32>], keep: &[bool], nodes: &[u32]) -> Vec<Vec<u32>> {
        nodes.iter().for_each(|v| self.index[*v as usize] = 0);
        let Search { index, low, on, next } = self;
        let (mut stack, mut out) = (Vec::new(), Vec::new());
        let mut work: Vec<(u32, usize)> = Vec::new();
        for s in nodes {
            if index[*s as usize] != 0 || !keep[*s as usize] {
                continue;
            }
            work.push((*s, 0));
            while let Some((v, i)) = work.pop() {
                let v0 = v as usize;
                if i == 0 {
                    index[v0] = *next;
                    low[v0] = *next;
                    *next += 1;
                    stack.push(v);
                    on[v0] = true;
                } else {
                    let w = refs[v0][i - 1] as usize;
                    if keep[w] {
                        low[v0] = low[v0].min(low[w]);
                    }
                }
                let mut j = i;
                let mut down = false;
                while j < refs[v0].len() {
                    let w = refs[v0][j] as usize;
                    j += 1;
                    if !keep[w] {
                        continue;
                    }
                    if index[w] == 0 {
                        work.push((v, j));
                        work.push((w as u32, 0));
                        down = true;
                        break;
                    }
                    if on[w] {
                        low[v0] = low[v0].min(index[w]);
                    }
                }
                if down {
                    continue;
                }
                if low[v0] == index[v0] {
                    let mut c = Vec::new();
                    loop {
                        let w = stack.pop().unwrap();
                        on[w as usize] = false;
                        c.push(w);
                        if w == v {
                            break;
                        }
                    }
                    out.push(c);
                }
            }
        }
        out
    }
}

/// A processing order with callees first, and the definitions that must not be
/// inlined because they keep a cycle going.
pub fn order(refs: &[Vec<u32>], cost: impl Fn(u32) -> u32) -> (Vec<u32>, Vec<bool>) {
    let n = refs.len();
    let mut breaker = vec![false; n];
    let mut keep = vec![true; n];
    let mut search = Search::new(n);
    let groups = search.sccs(refs, &keep, &(0..n as u32).collect::<Vec<_>>());
    // Without its breaker a cycle may still hold smaller ones.
    let mut cycles = groups.clone();
    while let Some(c) = cycles.pop() {
        if c.len() == 1 && !refs[c[0] as usize].contains(&c[0]) {
            continue;
        }
        let b = c.iter().copied().max_by_key(|v| (cost(*v), *v)).unwrap();
        breaker[b as usize] = true;
        keep[b as usize] = false;
        let rest: Vec<u32> = c.into_iter().filter(|v| *v != b).collect();
        cycles.extend(search.sccs(refs, &keep, &rest));
    }
    let mut order: Vec<u32> = sccs(refs, &keep).into_iter().flatten().collect();
    order.extend((0..n as u32).filter(|i| breaker[*i as usize]));
    // Only within its cycle does a definition come before what it uses.
    let mut group = vec![0; n];
    for (i, c) in groups.into_iter().enumerate() {
        c.into_iter().for_each(|v| group[v as usize] = i);
    }
    order.sort_by_key(|v| group[*v as usize]);
    (order, breaker)
}
