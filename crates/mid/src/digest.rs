//! What a program is made of, as bytes that are the same for the same program: numbers
//! that depend on what else was loaded are replaced by the order in which things are
//! reached from `main`. Two programs with equal bytes do the same.
use crate::core::*;
use crate::prim::Op;
use front::hir::{ClassId, ModId, TyConId};
use front::types::*;
use std::hash::Hash;
use syntax::ast::List;
use syntax::intern::{FxMap, Sym};

/// Things by the order in which they were first met.
struct Seen<T>(FxMap<T, u32>);
impl<T: Hash + Eq> Seen<T> {
    /// Its number, and whether it is new.
    fn number(&mut self, t: T) -> (u32, bool) {
        let n = self.0.len() as u32;
        let at = *self.0.entry(t).or_insert(n);
        (at, at == n)
    }
}
impl<T> Default for Seen<T> {
    fn default() -> Self {
        Seen(FxMap::default())
    }
}

struct Go<'a, 'b> {
    c: &'a Core<'b>,
    out: Vec<u8>,
    vars: Seen<V>,
    tys: Seen<Ty>,
    tvs: Seen<TvId>,
    names: Seen<Sym>,
    mods: Seen<ModId>,
    tycons: Seen<TyConId>,
    classes: Seen<ClassId>,
    cons: Seen<ConId>,
    prims: Seen<PrimId>,
    strs: Seen<u32>,
    top_of: FxMap<V, E>,
    /// Definitions and constructors that were met and still have to be written.
    tops: Vec<V>,
    defs: Vec<ConId>,
}

pub fn digest(c: &Core) -> Vec<u8> {
    let mut g = Go {
        c,
        out: Vec::with_capacity(c.exprs.len() * 8),
        vars: Seen::default(),
        tys: Seen::default(),
        tvs: Seen::default(),
        names: Seen::default(),
        mods: Seen::default(),
        tycons: Seen::default(),
        classes: Seen::default(),
        cons: Seen::default(),
        prims: Seen::default(),
        strs: Seen::default(),
        top_of: c.tops.iter().copied().collect(),
        tops: vec![],
        defs: vec![],
    };
    g.var(c.main);
    g.n(c.keep.len() as u32);
    c.keep.iter().for_each(|v| g.var(*v));
    g.n(c.exports.len() as u32);
    for (at, name, kinds) in &c.exports {
        g.n(*at as u32);
        g.text(name.as_bytes());
        g.text(kinds.as_bytes());
    }
    g.n(c.capi.len() as u32);
    for (m, header, text) in &c.capi {
        g.module(*m);
        g.text(header.as_bytes());
        g.text(text.as_bytes());
    }
    loop {
        if let Some(v) = g.tops.pop() {
            match g.top_of.get(&v) {
                Some(e) => g.expr(*e),
                None => g.n(NOTHING),
            }
        } else if let Some(k) = g.defs.pop() {
            g.con_def(k);
        } else {
            break;
        }
    }
    if let Some(v) = c.assert.filter(|v| g.vars.0.contains_key(v)) {
        g.var(v);
    }
    g.out
}

const NOTHING: u32 = u32::MAX;

impl Go<'_, '_> {
    fn n(&mut self, n: u32) {
        self.out.extend(n.to_le_bytes());
    }
    fn tag(&mut self, n: u8) {
        self.out.push(n);
    }
    fn text(&mut self, s: &[u8]) {
        self.n(s.len() as u32);
        self.out.extend(s);
    }

    fn name(&mut self, s: Sym) {
        let (n, new) = self.names.number(s);
        self.n(n);
        if new {
            self.text(self.c.names.str(s).as_bytes());
        }
    }
    fn module(&mut self, m: ModId) {
        let (n, new) = self.mods.number(m);
        self.n(n);
        if new {
            let m = &self.c.h.modules[m.0 as usize];
            self.text(m.file.as_bytes());
            self.name(m.name);
        }
    }

    // ----- types -----

    fn tv(&mut self, v: TvId) {
        let (n, new) = self.tvs.number(v);
        self.n(n);
        if new {
            self.name(self.c.tys.tv_names[v.0 as usize]);
            self.tag(self.c.tys.is_loose(v) as u8);
        }
    }
    fn tycon(&mut self, t: TyConId) {
        let (n, new) = self.tycons.number(t);
        self.n(n);
        if new {
            let d = self.c.h.tycon(t);
            self.module(d.module);
            self.name(d.name);
            self.tag(d.newtype as u8);
            self.n(d.cons.len() as u32);
            d.cons.iter().for_each(|k| self.con(ConId(k.0)));
            // What applications of a family become once their arguments are known.
            let fams = &self.c.tys.fams;
            if let Some(f) = fams.map.get(&t) {
                self.out.extend([f.data as u8, f.closed as u8]);
                self.n(f.arity as u32);
                self.out.extend(f.inj.to_le_bytes());
                self.n(f.eqs.len() as u32);
                for e in &f.eqs {
                    self.n(e.tvs.len() as u32);
                    e.tvs.iter().for_each(|v| self.tv(*v));
                    self.types(e.lhs.iter().copied());
                    self.ty(e.rhs);
                    self.n(e.after.len() as u32);
                    e.after.iter().for_each(|i| self.n(*i));
                }
            }
            if let Some((f, i)) = fams.reps.get(&t) {
                self.tycon(*f);
                self.n(*i);
            }
        }
    }
    fn class(&mut self, k: ClassId) {
        let (n, new) = self.classes.number(k);
        self.n(n);
        if new {
            let d = self.c.h.class(k);
            self.module(d.module);
            self.name(d.name);
        }
    }
    fn types(&mut self, l: impl ExactSizeIterator<Item = Ty>) {
        self.n(l.len() as u32);
        l.for_each(|t| self.ty(t));
    }
    fn ty(&mut self, t: Ty) {
        let (n, new) = self.tys.number(t);
        self.n(n);
        if !new {
            return;
        }
        let c = self.c;
        match c.tys.node(t) {
            TyNode::Con(k, l) => {
                self.tag(0);
                self.tycon(k);
                self.types(c.tys.list(l));
            }
            TyNode::Dict(k, l) => {
                self.tag(1);
                self.class(k);
                self.types(c.tys.list(l));
            }
            TyNode::App(a, b) => {
                self.tag(2);
                self.ty(a);
                self.ty(b);
            }
            TyNode::Var(v) => {
                self.tag(3);
                self.tv(v);
            }
            TyNode::Meta(_) => self.tag(4),
            TyNode::Forall(vs, ps, b) => {
                self.tag(5);
                self.n(vs.len);
                c.tys.list(vs).for_each(|v| self.tv(v));
                self.types(c.tys.list(ps));
                self.ty(b);
            }
            TyNode::Eq(a, b) => {
                self.tag(6);
                self.ty(a);
                self.ty(b);
            }
            TyNode::Fam(k, l) => {
                self.tag(7);
                self.tycon(k);
                self.types(c.tys.list(l));
            }
            TyNode::Lit(i) => {
                self.tag(8);
                self.text(c.tys.lits[i as usize].text().as_bytes());
            }
        }
    }

    // ----- constructors, primitives -----

    fn con(&mut self, k: ConId) {
        let (n, new) = self.cons.number(k);
        self.n(n);
        if new {
            self.defs.push(k);
        }
    }
    fn con_def(&mut self, k: ConId) {
        let c = self.c.con_of(k);
        self.name(c.name);
        self.n(c.tag);
        self.n(c.family);
        self.n(c.univ.len() as u32);
        self.n(c.ex.len() as u32);
        c.univ.iter().chain(&c.ex).for_each(|v| self.tv(*v));
        self.types(c.fields.iter().copied());
        self.ty(c.result);
        for l in [&c.strict, &c.unpack] {
            self.n(l.len() as u32);
            self.out.extend(l.iter().map(|b| *b as u8));
        }
        self.out.extend([c.newtype, c.dict, c.gadt].map(|b| b as u8));
    }
    fn prim(&mut self, p: PrimId) {
        let (n, new) = self.prims.number(p);
        self.n(n);
        if new {
            let p = &self.c.prims[p.0 as usize];
            match p.op {
                Op::C(i) => self.text(format!("c:{}", self.c.cfuns[i as usize]).as_bytes()),
                op => self.text(format!("{op:?}").as_bytes()),
            }
            self.name(p.name);
            self.ty(p.ty);
        }
    }
    fn lit(&mut self, l: Lit) {
        match l {
            Lit::Int(n) => {
                self.tag(0);
                self.out.extend(n.to_le_bytes());
            }
            Lit::Double(n) => {
                self.tag(1);
                self.out.extend(n.to_le_bytes());
            }
            Lit::Str(i) => {
                self.tag(2);
                let (n, new) = self.strs.number(i);
                self.n(n);
                if new {
                    self.text(&self.c.strs[i as usize]);
                }
            }
        }
    }

    // ----- expressions -----

    fn var(&mut self, v: V) {
        let (n, new) = self.vars.number(v);
        self.n(n);
        if new {
            let x = self.c.vars[v.0 as usize];
            self.name(x.name);
            self.ty(x.ty);
            self.out.extend([x.global as u8, x.own as u8, x.inline]);
            if x.global {
                self.tops.push(v);
            }
        }
    }
    fn vars(&mut self, l: List<V>) {
        self.n(l.len);
        self.c.list(l).for_each(|v| self.var(v));
    }
    fn exprs(&mut self, l: List<E>) {
        self.n(l.len);
        self.c.list(l).for_each(|e| self.expr(e));
    }
    fn expr(&mut self, e: E) {
        let c = self.c;
        match c.at(e) {
            CE::Var(v) => {
                self.tag(0);
                self.var(v);
            }
            CE::Lit(l, t) => {
                self.tag(1);
                self.lit(l);
                self.ty(t);
            }
            CE::App(f, l) => {
                self.tag(2);
                self.expr(f);
                self.exprs(l);
            }
            CE::TyApp(f, l) => {
                self.tag(3);
                self.expr(f);
                self.types(c.list(l));
            }
            CE::Lam(vs, b) => {
                self.tag(4);
                self.vars(vs);
                self.expr(b);
            }
            CE::TyLam(vs, b) => {
                self.tag(5);
                self.n(vs.len);
                c.list(vs).for_each(|v| self.tv(v));
                self.expr(b);
            }
            CE::Con(k, ts, l) => {
                self.tag(6);
                self.con(k);
                self.types(c.list(ts));
                self.exprs(l);
            }
            CE::Prim(p, ts, l) => {
                self.tag(7);
                self.prim(p);
                self.types(c.list(ts));
                self.exprs(l);
            }
            CE::Let(v, r, b) => {
                self.tag(8);
                self.var(v);
                self.expr(r);
                self.expr(b);
            }
            CE::Rec(vs, rs, b) => {
                self.tag(9);
                self.vars(vs);
                self.exprs(rs);
                self.expr(b);
            }
            CE::Case(s, b, t, alts) => {
                self.tag(10);
                self.expr(s);
                self.var(b);
                self.ty(t);
                self.n(alts.len);
                for a in c.alts(alts) {
                    match a.con {
                        AltCon::Default => self.tag(0),
                        AltCon::Con(k) => {
                            self.tag(1);
                            self.con(k);
                        }
                        AltCon::Lit(l) => {
                            self.tag(2);
                            self.lit(l);
                        }
                    }
                    self.n(a.tvs.len);
                    c.list(a.tvs).for_each(|v| self.tv(v));
                    self.vars(a.vars);
                    self.expr(a.body);
                }
            }
            CE::Join(j, vs, r, b, rec) => {
                self.tag(11);
                self.var(j);
                self.vars(vs);
                self.tag(rec as u8);
                self.expr(r);
                self.expr(b);
            }
            CE::Jump(j, l, t) => {
                self.tag(12);
                self.var(j);
                self.exprs(l);
                self.ty(t);
            }
        }
    }
}
