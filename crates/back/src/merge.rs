//! Keeps one of equal functions and constant objects.
//!
//! Specialised copies, thunks that select a field, and instances for types that look alike
//! at run time often come out the same. Two functions are equal if they differ in names of
//! variables only, where what they call and refer to is equal in turn. So this starts from
//! classes that look equal apart from their references, and splits those whose members refer
//! to different classes, until none is left. Functions that call each other can be equal too.
//!
//! Constants that are computed on first use stay apart, as two `IORef`s must.
use crate::stg::{Alloc, Atom, Kind, Program, Static, Stg};
use mid::core::{AltCon, ConId, Lit, V};
use mid::prim::Op;
use std::hash::{Hash, Hasher};
use syntax::intern::FxMap;

pub fn merge(p: &mut Program) {
    let codes = p.codes.len();
    let at: FxMap<V, u32> = p.statics.iter().enumerate().map(|(i, s)| (s.0, (codes + i) as u32)).collect();
    let mut strs: FxMap<&[u8], u32> = FxMap::default();
    let strs = p.strs.iter().enumerate().map(|(i, s)| *strs.entry(s).or_insert(i as u32)).collect();
    let mut t = Text { p, at: &at, strs, out: vec![], refs: vec![], local: vec![(0, 0); p.raw.len()], code: 0, next: 0 };
    let mut looks: FxMap<Vec<u64>, u32> = FxMap::default();
    let mut class = Vec::new();
    let mut refs = Vec::new();
    for i in 0..codes + p.statics.len() {
        t.thing(i);
        let n = looks.len() as u32;
        class.push(*looks.entry(std::mem::take(&mut t.out)).or_insert(n));
        refs.push(std::mem::take(&mut t.refs));
    }
    drop(looks);
    split(&mut class, &refs);
    drop(refs);

    // The one that others know by a name, or else the first.
    let named = |i: usize| if i < codes { p.codes[i].symbol.is_some() } else { p.symbols.contains_key(&p.statics[i - codes].0) || p.statics[i - codes].0 == p.main };
    let mut first: Vec<Option<u32>> = vec![None; class.iter().max().map_or(0, |m| *m as usize + 1)];
    for (i, c) in class.iter().enumerate() {
        let f = &mut first[*c as usize];
        if f.is_none_or(|f| named(i) && !named(f as usize)) {
            *f = Some(i as u32);
        }
    }
    let one = |i: usize| first[class[i] as usize].unwrap() as usize;
    let stays: Vec<bool> = (0..class.len()).map(|i| one(i) == i || i >= codes && named(i)).collect();
    // Codes move up; several names can be left for one.
    let mut place = vec![0; codes];
    let mut n = 0;
    for i in (0..codes).filter(|i| stays[*i]) {
        place[i] = n;
        n += 1;
    }
    let mut also = Vec::new();
    for (i, c) in p.codes.iter().enumerate().filter(|c| !stays[c.0]) {
        also.extend(c.symbol.clone().map(|s| (s, place[one(i)])));
    }
    let to = Change {
        codes: (0..codes).map(|i| place[one(i)]).collect(),
        statics: at.iter().filter(|(_, i)| one(**i as usize) != **i as usize).map(|(v, i)| (*v, p.statics[one(*i as usize) - codes].0)).collect(),
    };
    let mut i = 0;
    p.codes.retain(|_| (stays[i], i += 1).0);
    p.statics.retain(|_| (stays[i], i += 1).0);
    p.also = also;
    p.codes.iter_mut().for_each(|c| to.stg(&mut c.body));
    for (_, s) in &mut p.statics {
        match s {
            Static::Con(_, l) => to.atoms(l),
            Static::Fun(c) | Static::Caf(c) => *c = to.codes[*c as usize],
        }
    }
    to.atoms(&mut p.keep);
}

/// Splits classes until the members of each refer to the same classes. The largest piece of a
/// class keeps its number, so what refers to a thing is looked at again only few times.
fn split(class: &mut [u32], refs: &[Vec<u32>]) {
    let n = class.iter().max().map_or(0, |m| *m as usize + 1);
    let mut members = vec![vec![]; n];
    class.iter().enumerate().for_each(|(i, c)| members[*c as usize].push(i as u32));
    let mut users = vec![vec![]; class.len()];
    for (i, l) in refs.iter().enumerate() {
        l.iter().for_each(|r| users[*r as usize].push(i as u32));
    }
    let mut waits = vec![true; n];
    let mut todo: Vec<u32> = (0..n as u32).rev().collect();
    while let Some(c) = todo.pop() {
        waits[c as usize] = false;
        if members[c as usize].len() < 2 {
            continue;
        }
        let mut groups: FxMap<Vec<u32>, usize> = FxMap::default();
        let mut pieces: Vec<Vec<u32>> = Vec::new();
        for i in std::mem::take(&mut members[c as usize]) {
            let key = refs[i as usize].iter().map(|r| class[*r as usize]).collect();
            let g = *groups.entry(key).or_insert(pieces.len());
            if g == pieces.len() {
                pieces.push(vec![]);
            }
            pieces[g].push(i);
        }
        let largest = (0..pieces.len()).max_by_key(|g| pieces[*g].len()).unwrap();
        members[c as usize] = pieces.swap_remove(largest);
        // All get their numbers first: they may refer to each other.
        let new = members.len();
        for piece in pieces {
            piece.iter().for_each(|i| class[*i as usize] = members.len() as u32);
            waits.push(false);
            members.push(piece);
        }
        for u in members[new..].iter().flatten().flat_map(|i| &users[*i as usize]) {
            let k = class[*u as usize];
            if !std::mem::replace(&mut waits[k as usize], true) {
                todo.push(k);
            }
        }
    }
}

/// Writes things down without names, and lists what they refer to.
struct Text<'a> {
    p: &'a Program,
    at: &'a FxMap<V, u32>,
    /// The first of equal strings.
    strs: Vec<u32>,
    out: Vec<u64>,
    refs: Vec<u32>,
    /// For each variable: the thing in which it has a number, and that number.
    local: Vec<(u32, u32)>,
    code: u32,
    next: u32,
}
impl Text<'_> {
    fn thing(&mut self, i: usize) {
        let p = self.p;
        self.code = i as u32 + 1;
        self.next = 0;
        if let Some(c) = p.codes.get(i) {
            if c.outside {
                return self.out.extend([0, i as u64]);
            }
            self.out.extend([1, c.thunk as u64, c.params.len() as u64, c.captures.len() as u64]);
            self.bind(c.me);
            c.params.iter().chain(&c.captures).for_each(|v| self.bind(*v));
            return self.stg(&c.body);
        }
        match &p.statics[i - p.codes.len()].1 {
            Static::Caf(_) => self.out.extend([2, i as u64]),
            Static::Fun(c) => {
                self.out.push(3);
                self.refs.push(*c);
            }
            Static::Con(k, l) => {
                self.out.push(4);
                self.con(*k);
                self.atoms(l);
            }
        }
    }
    fn bind(&mut self, v: V) {
        let i = v.0 as usize;
        self.out.push(self.p.raw[i] as u64 | (self.p.double[i] as u64) << 1);
        self.local[i] = (self.code, self.next);
        self.next += 1;
    }
    /// What the code for a constructor depends on.
    fn con(&mut self, k: ConId) {
        let c = &self.p.cons[k.0 as usize];
        self.out.extend([c.tag as u64, c.family as u64, c.fields as u64, c.ptrs as u64]);
        self.out.extend(c.slots.iter().map(|s| *s as u64));
    }
    fn var(&mut self, v: V) {
        // As the back ends have it: what is at top level comes first.
        if let Some(i) = self.at.get(&v) {
            self.out.push(0);
            return self.refs.push(*i);
        }
        let (code, n) = self.local[v.0 as usize];
        self.out.extend(if code == self.code { [1, n as u64] } else { [2, v.0 as u64] });
    }
    fn atom(&mut self, a: Atom) {
        match a {
            Atom::Var(v) | Atom::Static(v) => self.var(v),
            Atom::Int(n) => self.out.extend([3, n as u64]),
            Atom::Double(n) => self.out.extend([4, n]),
            Atom::Str(i) => self.out.extend([5, self.strs[i as usize] as u64]),
            Atom::Nullary(k) => {
                self.out.push(6);
                self.con(k);
            }
        }
    }
    fn atoms(&mut self, l: &[Atom]) {
        self.out.push(l.len() as u64);
        l.iter().for_each(|a| self.atom(*a));
    }
    fn op(&mut self, o: Op) {
        /// The operation itself, not a hash of it.
        #[derive(Default)]
        struct Words(Vec<u64>);
        impl Hasher for Words {
            fn write(&mut self, b: &[u8]) {
                self.0.extend(b.iter().map(|b| *b as u64));
            }
            fn finish(&self) -> u64 {
                0
            }
        }
        let mut w = Words::default();
        o.hash(&mut w);
        self.out.push(w.0.len() as u64);
        self.out.extend(w.0);
    }
    fn stg(&mut self, s: &Stg) {
        let kind = |k: Kind| k as u64;
        match s {
            Stg::Atom(a) => {
                self.out.push(0);
                self.atom(*a);
            }
            Stg::Eval(a) => {
                self.out.push(1);
                self.atom(*a);
            }
            Stg::Con(k, l) => {
                self.out.push(2);
                self.con(*k);
                self.atoms(l);
            }
            Stg::Prim(o, l) => {
                self.out.push(3);
                self.op(*o);
                self.atoms(l);
            }
            Stg::CCall(f, l, r) => {
                self.out.extend([4, *f as u64, kind(*r), l.len() as u64]);
                for (a, k) in l {
                    self.out.push(kind(*k));
                    self.atom(*a);
                }
            }
            Stg::Call(c, own, l) => {
                self.out.extend([5, own.is_some() as u64]);
                self.refs.push(*c);
                own.iter().for_each(|a| self.atom(*a));
                self.atoms(l);
            }
            Stg::Apply(f, l) => {
                self.out.push(6);
                self.atom(*f);
                self.atoms(l);
            }
            Stg::Let(bs, b) => {
                self.out.extend([7, bs.len() as u64]);
                bs.iter().for_each(|b| self.bind(b.0));
                for (_, a) in bs {
                    match a {
                        Alloc::Con(k, l) => {
                            self.out.push(0);
                            self.con(*k);
                            self.atoms(l);
                        }
                        Alloc::Fun(c, l) | Alloc::Thunk(c, l) => {
                            self.out.extend([if matches!(a, Alloc::Fun(..)) { 1 } else { 2 }, l.len() as u64]);
                            self.refs.push(*c);
                            l.iter().for_each(|v| self.var(*v));
                        }
                        Alloc::Pap(f, n, l) => {
                            self.out.extend([3, *n as u64]);
                            self.atom(*f);
                            self.atoms(l);
                        }
                    }
                }
                self.stg(b);
            }
            Stg::Case(s, v, alts, d) => {
                self.out.extend([8, alts.len() as u64, d.is_some() as u64]);
                self.stg(s);
                self.bind(*v);
                for a in alts {
                    match a.con {
                        AltCon::Default => self.out.push(0),
                        AltCon::Con(k) => {
                            self.out.push(1);
                            self.con(k);
                        }
                        AltCon::Lit(Lit::Int(n)) => self.out.extend([2, n as u64]),
                        AltCon::Lit(Lit::Double(n)) => self.out.extend([3, n]),
                        AltCon::Lit(Lit::Str(i)) => self.out.extend([4, self.strs[i as usize] as u64]),
                    }
                    for v in &a.vars {
                        self.out.push(v.is_some() as u64);
                        v.iter().for_each(|v| self.bind(*v));
                    }
                    self.stg(&a.body);
                }
                d.iter().for_each(|d| self.stg(d));
            }
            Stg::Join(j, vs, r, b, again) => {
                self.out.extend([9, vs.len() as u64, *again as u64]);
                self.bind(*j);
                vs.iter().for_each(|v| self.bind(*v));
                self.stg(r);
                self.stg(b);
            }
            Stg::Jump(j, l) => {
                self.out.push(10);
                self.var(*j);
                self.atoms(l);
            }
        }
    }
}

/// What stands for each code and top-level object from now on.
struct Change {
    codes: Vec<u32>,
    statics: FxMap<V, V>,
}
impl Change {
    fn atom(&self, a: &mut Atom) {
        if let Atom::Var(v) | Atom::Static(v) = a {
            if let Some(w) = self.statics.get(v) {
                *a = Atom::Static(*w);
            }
        }
    }
    fn atoms(&self, l: &mut [Atom]) {
        l.iter_mut().for_each(|a| self.atom(a));
    }
    fn stg(&self, s: &mut Stg) {
        match s {
            Stg::Atom(a) | Stg::Eval(a) => self.atom(a),
            Stg::Con(_, l) | Stg::Prim(_, l) | Stg::Jump(_, l) => self.atoms(l),
            Stg::CCall(_, l, _) => l.iter_mut().for_each(|a| self.atom(&mut a.0)),
            Stg::Call(c, own, l) => {
                *c = self.codes[*c as usize];
                own.iter_mut().for_each(|a| self.atom(a));
                self.atoms(l);
            }
            Stg::Apply(f, l) => {
                self.atom(f);
                self.atoms(l);
            }
            Stg::Let(bs, b) => {
                for (_, a) in bs {
                    match a {
                        Alloc::Con(_, l) => self.atoms(l),
                        Alloc::Fun(c, _) | Alloc::Thunk(c, _) => *c = self.codes[*c as usize],
                        Alloc::Pap(f, _, l) => {
                            self.atom(f);
                            self.atoms(l);
                        }
                    }
                }
                self.stg(b);
            }
            Stg::Case(s, _, alts, d) => {
                self.stg(s);
                alts.iter_mut().for_each(|a| self.stg(&mut a.body));
                d.iter_mut().for_each(|d| self.stg(d));
            }
            Stg::Join(_, _, r, b, _) => {
                self.stg(r);
                self.stg(b);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    /// Against the obvious way, on many small graphs.
    #[test]
    fn splits_like_the_slow_way() {
        let mut x = 1u64;
        let mut next = |n: usize| {
            x ^= x << 13;
            x ^= x >> 7;
            x ^= x << 17;
            (x >> 20) as usize % n
        };
        for _ in 0..20000 {
            let n = 1 + next(12);
            let looks: Vec<u32> = (0..n).map(|_| next(2) as u32).collect();
            let refs: Vec<Vec<u32>> = looks.iter().map(|l| (0..1 + l % 2).map(|_| next(n) as u32).collect()).collect();
            let mut slow = looks.clone();
            for _ in 0..n {
                let keys: Vec<_> = (0..n).map(|i| (slow[i], refs[i].iter().map(|r| slow[*r as usize]).collect::<Vec<_>>())).collect();
                slow = keys.iter().map(|k| keys.iter().position(|l| l == k).unwrap() as u32).collect();
            }
            let mut class = looks.clone();
            super::split(&mut class, &refs);
            for i in 0..n {
                for j in 0..n {
                    assert_eq!(class[i] == class[j], slow[i] == slow[j], "{looks:?} {refs:?}");
                }
            }
        }
    }
}
