//! A program in parts, for builds that keep what they made before.
//!
//! A part is a module, or several that refer to each other. Each is optimised by itself, with
//! what the parts before it show of their definitions: as much of a body as may be put in place
//! of a name, and some facts. So a part has to be made again only if its own definitions
//! changed, or something that it can see of others.
//!
//! What goes into a part, and what it shows, is written as bytes that do not depend on numbers
//! which the compiler gave to things in this run. Things that others can refer to have labels,
//! which are hashes of their names. A part is made from these bytes and from nothing else, so
//! equal bytes give an equal part.
use crate::core::*;
use crate::prim::Op;
use crate::{compact, constants, lint, occur, simplify, strict, unpack, PASSES, PRAGMAS};
use front::families::{Equation, Family};
use front::hir::{ClassId, Hir, TyConId};
use front::types::*;
use std::hash::Hasher;
use std::sync::Arc;
use syntax::ast::List;
use syntax::intern::{FxMap, FxSet, Interner, Sym};
use syntax::save::{In, Out, Save};
use syntax::save_struct;

pub type Label = u64;

fn sip(seed: u64, b: &[u8]) -> u64 {
    // Always starts from the same keys.
    #[allow(deprecated)]
    let mut h = std::hash::SipHasher::new_with_keys(seed, 0x7368_7363);
    h.write(b);
    h.finish()
}
pub fn hash(b: &[u8]) -> u128 {
    (sip(1, b) as u128) << 64 | sip(2, b) as u128
}
fn label(parts: &[&[u8]]) -> Label {
    let mut all = Vec::new();
    for p in parts {
        all.extend((p.len() as u32).to_le_bytes());
        all.extend(*p);
    }
    sip(3, &all)
}

/// Several things may have the same name, as the types of a data family's instances. These
/// are told apart by their order.
fn nth(count: &mut FxMap<Label, u32>, l: Label) -> Label {
    let n = count.entry(l).or_default();
    *n += 1;
    if *n == 1 { l } else { label(&[&l.to_le_bytes(), &n.to_le_bytes()]) }
}

/// Labels of type constructors, classes and constructors.
pub struct Tags {
    modules: Vec<Label>,
    tycons: Vec<Label>,
    classes: Vec<Label>,
    /// Those of dictionaries come after the others.
    cons: Vec<Label>,
    def_of: FxMap<Label, Def>,
    con_of: FxMap<Label, ConId>,
}
/// Something that has to be known where a type or constructor is mentioned.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Def {
    Type(TyConId),
    Class(ClassId),
}

impl Tags {
    /// `packages` tells for each module which one it is from.
    fn new(h: &Hir, names: &Interner, packages: &[&str]) -> Tags {
        let mut count: FxMap<Label, u32> = FxMap::default();
        // Not the file: some are written by programs, to folders with any name.
        let module = |(i, m): (usize, &front::hir::Module)| {
            let l = label(&[b"module", packages.get(i).unwrap_or(&"").as_bytes(), names.str(m.name).as_bytes()]);
            nth(&mut count, l)
        };
        let modules: Vec<Label> = h.modules.iter().enumerate().map(module).collect();
        let mut one = |kind: u8, m: u32, name: Sym| {
            let m = modules.get(m as usize).copied().unwrap_or(0);
            let l = label(&[&[kind], &m.to_le_bytes(), names.str(name).as_bytes()]);
            nth(&mut count, l)
        };
        let known = |s: Sym| if s.0 == syntax::ast::NONE { Sym(0) } else { s };
        let tycons: Vec<Label> = h.tycons.iter().map(|t| one(0, t.module.0, known(t.name))).collect();
        let classes: Vec<Label> = h.classes.iter().map(|t| one(1, t.module.0, known(t.name))).collect();
        let mut cons: Vec<Label> = h.cons.iter().map(|t| one(2, t.module.0, known(t.name))).collect();
        cons.extend(classes.iter().map(|l| label(&[b"dictionary", &l.to_le_bytes()])));
        let types = tycons.iter().zip(0..).map(|(l, i)| (*l, Def::Type(TyConId(i))));
        let def_of = types.chain(classes.iter().zip(0..).map(|(l, i)| (*l, Def::Class(ClassId(i))))).collect();
        let con_of = cons.iter().zip(0..).map(|(l, i)| (*l, ConId(i))).collect();
        Tags { modules, tycons, classes, cons, def_of, con_of }
    }
    fn def(&self, d: Def) -> Label {
        match d {
            Def::Type(t) => self.tycons[t.0 as usize],
            Def::Class(k) => self.classes[k.0 as usize],
        }
    }
    pub fn con(&self, k: ConId) -> Label {
        self.cons[k.0 as usize]
    }
    pub fn con_of(&self, l: Label) -> ConId {
        self.con_of[&l]
    }
}

/// What a constructor belongs to.
fn owner(h: &Hir, k: ConId) -> Def {
    match h.cons.get(k.0 as usize) {
        Some(c) => Def::Type(c.tycon),
        None => Def::Class(ClassId(k.0 - h.cons.len() as u32)),
    }
}

/// A definition, or a type's, as bytes.
#[derive(Clone, Default)]
struct Text {
    bytes: Vec<u8>,
    /// Definitions that it mentions, and types.
    uses: Vec<Label>,
    defs: Vec<Label>,
}
save_struct! { Text { bytes, uses, defs } }

// ----- writing -----

struct Write<'a, 'b> {
    c: &'a Core<'b>,
    tags: &'a Tags,
    labels: &'a FxMap<V, Label>,
    out: Text,
    vars: FxMap<V, u32>,
    tys: FxMap<Ty, u32>,
    tvs: FxMap<TvId, u32>,
    names: FxMap<Sym, u32>,
    used: FxSet<Label>,
    defs: FxSet<Def>,
}

impl<'a, 'b> Write<'a, 'b> {
    fn new(c: &'a Core<'b>, tags: &'a Tags, labels: &'a FxMap<V, Label>) -> Write<'a, 'b> {
        Write {
            c,
            tags,
            labels,
            out: Text::default(),
            vars: FxMap::default(),
            tys: FxMap::default(),
            tvs: FxMap::default(),
            names: FxMap::default(),
            used: FxSet::default(),
            defs: FxSet::default(),
        }
    }
    fn done(&mut self) -> Text {
        self.vars.clear();
        self.tys.clear();
        self.tvs.clear();
        self.names.clear();
        self.used.clear();
        self.defs.clear();
        std::mem::take(&mut self.out)
    }
    /// A definition: what is needed to mention it, and its body.
    fn top(&mut self, v: V, body: Option<E>) -> Text {
        let x = self.c.vars[v.0 as usize];
        self.name(x.name);
        self.ty(x.ty);
        self.out.bytes.extend([x.own as u8, x.inline, body.is_some() as u8]);
        if let Some(e) = body {
            self.expr(e);
        }
        self.done()
    }

    fn n(&mut self, n: u32) {
        // Most are small.
        let mut n = n;
        while n >= 128 {
            self.out.bytes.push(n as u8 | 128);
            n >>= 7;
        }
        self.out.bytes.push(n as u8);
    }
    fn tag(&mut self, n: u8) {
        self.out.bytes.push(n);
    }
    fn word(&mut self, n: u64) {
        self.out.bytes.extend(n.to_le_bytes());
    }
    fn text(&mut self, s: &[u8]) {
        self.n(s.len() as u32);
        self.out.bytes.extend(s);
    }
    fn name(&mut self, s: Sym) {
        let new = self.names.len() as u32;
        let n = *self.names.entry(s).or_insert(new);
        self.n(n);
        if n == new {
            self.text(self.c.names.str(s).as_bytes());
        }
    }
    fn def(&mut self, d: Def) {
        if self.defs.insert(d) {
            self.out.defs.push(self.tags.def(d));
        }
    }
    fn tycon(&mut self, t: TyConId) {
        self.def(Def::Type(t));
        self.word(self.tags.tycons[t.0 as usize]);
    }

    fn tv(&mut self, v: TvId) {
        let new = self.tvs.len() as u32;
        let n = *self.tvs.entry(v).or_insert(new);
        self.n(n);
        if n == new {
            let t = &self.c.tys;
            self.name(t.tv_names[v.0 as usize]);
            self.tag(t.is_loose(v) as u8);
            let k = t.tv_kinds.get(&v).copied();
            self.tag(k.is_some() as u8);
            if let Some(k) = k {
                self.ty(k);
            }
            self.tag(self.c.tys.fams.telling.contains(&v) as u8);
        }
    }
    /// The kinds of parameters and of the whole.
    fn kinds(&mut self, k: Option<&'a (Vec<Ty>, Ty)>) {
        self.tag(k.is_some() as u8);
        if let Some((ps, r)) = k {
            self.types(ps.iter().copied());
            self.ty(*r);
        }
    }
    fn tvs(&mut self, l: impl ExactSizeIterator<Item = TvId>) {
        self.n(l.len() as u32);
        l.for_each(|v| self.tv(v));
    }
    fn types(&mut self, l: impl ExactSizeIterator<Item = Ty>) {
        self.n(l.len() as u32);
        l.for_each(|t| self.ty(t));
    }
    fn ty(&mut self, t: Ty) {
        let new = self.tys.len() as u32;
        let n = *self.tys.entry(t).or_insert(new);
        self.n(n);
        if n != new {
            return;
        }
        let c = self.c;
        if c.tys.is_any(t) {
            return self.tag(9);
        }
        match c.tys.node(t) {
            TyNode::Con(k, l) => {
                self.tag(0);
                self.tycon(k);
                self.types(c.tys.list(l));
            }
            TyNode::Dict(k, l) => {
                self.tag(1);
                self.def(Def::Class(k));
                self.word(self.tags.classes[k.0 as usize]);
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
                self.tvs(c.tys.list(vs));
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
                match &c.tys.lits[i as usize] {
                    TyLit::Num(n) => {
                        self.tag(0);
                        self.out.bytes.extend(n.to_le_bytes());
                    }
                    TyLit::Str(s) => {
                        self.tag(1);
                        self.n(s.len() as u32);
                        s.iter().for_each(|x| self.n(*x));
                    }
                    TyLit::Char(x) => {
                        self.tag(2);
                        self.n(*x);
                    }
                }
            }
        }
    }

    /// What passes ask about a type or class.
    fn definition(&mut self, d: Def) -> Text {
        let h = self.c.h;
        match d {
            Def::Class(k) => {
                self.kinds(self.c.tys.class_kinds.get(k.0 as usize));
                self.con_def(self.c.dict_con(k));
            }
            Def::Type(t) => {
                let d = h.tycon(t);
                self.name(d.name);
                self.tag(d.newtype as u8);
                self.tag(self.c.tc_rep[t.0 as usize] as u8);
                self.kinds(self.c.tys.con_kinds.get(t.0 as usize));
                self.n(d.cons.len() as u32);
                for k in &d.cons {
                    self.word(self.tags.cons[k.0 as usize]);
                    self.con_def(ConId(k.0));
                }
                let fams = &self.c.tys.fams;
                let f = fams.map.get(&t);
                self.tag(f.is_some() as u8);
                if let Some(f) = f {
                    self.tag(f.data as u8);
                    self.tag(f.closed as u8);
                    self.n(f.arity as u32);
                    self.word(f.inj);
                    self.tag(fams.kinded.contains(&t) as u8);
                    self.n(f.eqs.len() as u32);
                    for e in &f.eqs {
                        self.tvs(e.tvs.iter().copied());
                        self.types(e.lhs.iter().copied());
                        self.ty(e.rhs);
                        self.n(e.after.len() as u32);
                        e.after.iter().for_each(|i| self.n(*i));
                        self.tvs(e.kvars.iter().copied());
                        self.types(e.more.iter().copied());
                    }
                }
                let r = fams.reps.get(&t);
                self.tag(r.is_some() as u8);
                if let Some((f, i)) = r {
                    self.tycon(*f);
                    self.n(*i);
                }
            }
        }
        self.done()
    }
    fn con_def(&mut self, k: ConId) {
        let c = self.c.con_of(k);
        self.name(c.name);
        self.n(c.tag);
        self.n(c.family);
        self.tvs(c.univ.iter().copied());
        self.tvs(c.ex.iter().copied());
        self.types(c.fields.iter().copied());
        self.ty(c.result);
        for l in [&c.strict, &c.unpack] {
            self.n(l.len() as u32);
            l.iter().for_each(|b| self.tag(*b as u8));
        }
        [c.newtype, c.dict, c.gadt].iter().for_each(|b| self.tag(*b as u8));
    }

    fn con(&mut self, k: ConId) {
        self.def(owner(self.c.h, k));
        self.word(self.tags.con(k));
    }
    fn prim(&mut self, p: PrimId) {
        let p = &self.c.prims[p.0 as usize];
        match p.op {
            Op::C(i) => {
                self.tag(255);
                self.text(self.c.cfuns[i as usize].as_bytes());
            }
            op => self.tag(op.number()),
        }
        self.name(p.name);
        self.ty(p.ty);
    }
    fn lit(&mut self, l: Lit) {
        match l {
            Lit::Int(n) => {
                self.tag(0);
                self.word(n as u64);
            }
            Lit::Double(n) => {
                self.tag(1);
                self.word(n);
            }
            Lit::Str(i) => {
                self.tag(2);
                self.text(&self.c.strs[i as usize]);
            }
        }
    }

    fn bind(&mut self, v: V) {
        let n = self.vars.len() as u32;
        self.vars.insert(v, n);
        let x = self.c.vars[v.0 as usize];
        self.name(x.name);
        self.ty(x.ty);
        self.tag(x.inline);
    }
    fn binds(&mut self, l: List<V>) {
        self.n(l.len);
        self.c.list(l).for_each(|v| self.bind(v));
    }
    fn exprs(&mut self, l: List<E>) {
        self.n(l.len);
        self.c.list(l).for_each(|e| self.expr(e));
    }
    fn expr(&mut self, e: E) {
        let c = self.c;
        match c.at(e) {
            CE::Var(v) => match self.vars.get(&v) {
                Some(n) => {
                    let n = *n;
                    self.tag(0);
                    self.n(n);
                }
                None => {
                    let l = self.labels[&v];
                    if self.used.insert(l) {
                        self.out.uses.push(l);
                    }
                    self.tag(13);
                    self.word(l);
                }
            },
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
                self.binds(vs);
                self.expr(b);
            }
            CE::TyLam(vs, b) => {
                self.tag(5);
                self.tvs(c.list(vs));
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
                self.expr(r);
                self.bind(v);
                self.expr(b);
            }
            CE::Rec(vs, rs, b) => {
                self.tag(9);
                self.binds(vs);
                self.exprs(rs);
                self.expr(b);
            }
            CE::Case(s, b, t, alts) => {
                self.tag(10);
                self.expr(s);
                self.bind(b);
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
                    self.tvs(c.list(a.tvs));
                    self.binds(a.vars);
                    self.expr(a.body);
                }
            }
            CE::Join(j, vs, r, b, rec) => {
                self.tag(11);
                self.tag(rec as u8);
                self.bind(j);
                self.binds(vs);
                self.expr(r);
                self.expr(b);
            }
            CE::Jump(j, l, t) => {
                self.tag(12);
                self.n(self.vars[&j]);
                self.exprs(l);
                self.ty(t);
            }
        }
    }
}

// ----- reading -----

struct Read<'a, 'b, 'c> {
    c: &'a mut Core<'b>,
    tags: &'a Tags,
    /// Definitions by label.
    tops: FxMap<Label, V>,
    prims: FxMap<(Op, Sym, Ty), PrimId>,
    cfuns: FxMap<String, u32>,
    i: In<'c>,
    vars: Vec<V>,
    tys: Vec<Ty>,
    tvs: Vec<TvId>,
    names: Vec<Sym>,
}

impl<'c> Read<'_, '_, 'c> {
    fn start(&mut self, b: &'c [u8]) {
        self.i = In::new(b);
        self.vars.clear();
        self.tys.clear();
        self.tvs.clear();
        self.names.clear();
    }
    fn global(&mut self, l: Label) -> V {
        if let Some(v) = self.tops.get(&l) {
            return *v;
        }
        let v = self.c.new_var(Sym(0), Ty(syntax::ast::NONE));
        self.c.vars[v.0 as usize].global = true;
        self.c.labels.insert(v, l);
        self.tops.insert(l, v);
        v
    }
    fn top(&mut self, l: Label, b: &'c [u8]) -> (V, Option<E>) {
        self.start(b);
        let v = self.global(l);
        let (name, ty) = (self.name(), self.ty());
        let (own, inline, body) = (self.flag(), self.tag(), self.flag());
        self.c.vars[v.0 as usize] = Var { name, ty, global: true, own, inline };
        (v, body.then(|| self.expr()))
    }

    fn tag(&mut self) -> u8 {
        self.i.take(1)[0]
    }
    fn flag(&mut self) -> bool {
        self.tag() != 0
    }
    fn n(&mut self) -> u32 {
        let (mut n, mut at) = (0, 0);
        loop {
            let b = self.tag();
            n |= (b as u32 & 127) << at;
            at += 7;
            if b < 128 {
                return n;
            }
        }
    }
    fn word(&mut self) -> u64 {
        u64::from_le_bytes(self.i.take(8).try_into().unwrap())
    }
    fn text(&mut self) -> &'c [u8] {
        let n = self.n();
        self.i.take(n as usize)
    }
    fn name(&mut self) -> Sym {
        let n = self.n() as usize;
        if n == self.names.len() {
            let s = std::str::from_utf8(self.text()).expect("a name");
            self.names.push(self.c.names.intern(s));
        }
        self.names[n]
    }
    fn tycon(&mut self) -> TyConId {
        let l = self.word();
        match self.tags.def_of[&l] {
            Def::Type(t) => t,
            Def::Class(_) => unreachable!(),
        }
    }
    fn tv(&mut self) -> TvId {
        let n = self.n() as usize;
        if n == self.tvs.len() {
            let name = self.name();
            let v = self.c.tys.new_tv(name);
            self.tvs.push(v);
            self.c.tys.loose[v.0 as usize] = self.flag();
            if self.flag() {
                let k = self.ty();
                self.c.tys.tv_kinds.insert(v, k);
            }
            if self.flag() {
                self.c.tys.fams.telling.insert(v);
            }
        }
        self.tvs[n]
    }
    fn kinds(&mut self) -> Option<(Vec<Ty>, Ty)> {
        self.flag().then(|| (self.types(), self.ty()))
    }
    fn many<T>(&mut self, mut one: impl FnMut(&mut Self) -> T) -> Vec<T> {
        let n = self.n();
        (0..n).map(|_| one(self)).collect()
    }
    fn types(&mut self) -> Vec<Ty> {
        self.many(|s| s.ty())
    }
    fn ty_list(&mut self) -> List<Ty> {
        let l = self.types();
        self.c.mk_tys(&l)
    }
    fn ty(&mut self) -> Ty {
        let n = self.n() as usize;
        if n < self.tys.len() {
            return self.tys[n];
        }
        self.tys.push(Ty(syntax::ast::NONE));
        let t = match self.tag() {
            0 => {
                let (k, l) = (self.tycon(), self.types());
                self.c.tys.con(k, &l)
            }
            1 => {
                let l = self.word();
                let Def::Class(k) = self.tags.def_of[&l] else { unreachable!() };
                let l = self.types();
                self.c.tys.dict(k, &l)
            }
            2 => {
                let (a, b) = (self.ty(), self.ty());
                self.c.tys.app(a, b)
            }
            3 => {
                let v = self.tv();
                self.c.tys.var(v)
            }
            4 => self.c.tys.meta(0),
            5 => {
                let (vs, ps, b) = (self.many(|s| s.tv()), self.types(), self.ty());
                self.c.tys.forall(&vs, &ps, b)
            }
            6 => {
                let (a, b) = (self.ty(), self.ty());
                self.c.tys.eq(a, b)
            }
            7 => {
                let (k, l) = (self.tycon(), self.types());
                self.c.tys.fam(k, &l)
            }
            9 => self.c.tys.any(),
            _ => {
                let l = match self.tag() {
                    0 => TyLit::Num(u128::from_le_bytes(self.i.take(16).try_into().unwrap())),
                    1 => TyLit::Str(self.many(|s| s.n())),
                    _ => TyLit::Char(self.n()),
                };
                self.c.tys.lit(l)
            }
        };
        self.tys[n] = t;
        t
    }

    fn definition(&mut self, d: Def, b: &'c [u8]) {
        self.start(b);
        let t = match d {
            Def::Class(k) => {
                if let Some(x) = self.kinds() {
                    self.c.tys.class_kinds[k.0 as usize] = x;
                }
                let k = self.c.dict_con(k);
                return self.con_def(k);
            }
            Def::Type(t) => t,
        };
        self.name();
        self.i.take(2);
        if let Some(x) = self.kinds() {
            self.c.tys.con_kinds[t.0 as usize] = x;
        }
        for _ in 0..self.n() {
            let l = self.word();
            self.con_def(self.tags.con_of[&l]);
        }
        if self.flag() {
            let (data, closed, arity, inj) = (self.flag(), self.flag(), self.n() as usize, self.word());
            if self.flag() {
                self.c.tys.fams.kinded.insert(t);
            }
            let eqs = self.many(|s| Equation {
                tvs: s.many(|s| s.tv()),
                lhs: s.types(),
                rhs: s.ty(),
                after: s.many(|s| s.n()),
                kvars: s.many(|s| s.tv()),
                more: s.types(),
            });
            self.c.tys.fams.map.insert(t, Family { data, arity, closed, inj, eqs });
        }
        if self.flag() {
            let r = (self.tycon(), self.n());
            self.c.tys.fams.reps.insert(t, r);
        }
    }
    fn con_def(&mut self, k: ConId) {
        let c = Con {
            name: self.name(),
            tag: self.n(),
            family: self.n(),
            univ: self.many(|s| s.tv()),
            ex: self.many(|s| s.tv()),
            fields: self.types(),
            result: self.ty(),
            strict: self.many(|s| s.flag()),
            unpack: self.many(|s| s.flag()),
            newtype: self.flag(),
            dict: self.flag(),
            gadt: self.flag(),
        };
        self.c.cons[k.0 as usize] = c;
    }

    fn con(&mut self) -> ConId {
        let l = self.word();
        self.tags.con_of[&l]
    }
    fn prim(&mut self) -> PrimId {
        let op = match self.tag() {
            255 => {
                let s = String::from_utf8(self.text().to_vec()).expect("a name");
                let new = self.c.cfuns.len() as u32;
                let n = *self.cfuns.entry(s.clone()).or_insert(new);
                if n == new {
                    self.c.cfuns.push(s);
                }
                Op::C(n)
            }
            n => Op::ALL[n as usize],
        };
        let (name, ty) = (self.name(), self.ty());
        let new = PrimId(self.c.prims.len() as u32);
        let p = *self.prims.entry((op, name, ty)).or_insert(new);
        if p == new {
            self.c.prims.push(Prim { op, name, ty });
        }
        p
    }
    fn lit(&mut self) -> Lit {
        match self.tag() {
            0 => Lit::Int(self.word() as i64),
            1 => Lit::Double(self.word()),
            _ => {
                let s = self.text();
                Lit::Str(self.c.str_lit(s))
            }
        }
    }

    fn bind(&mut self) -> V {
        let (name, ty, inline) = (self.name(), self.ty(), self.tag());
        let v = self.c.new_var(name, ty);
        self.c.vars[v.0 as usize].inline = inline;
        self.vars.push(v);
        v
    }
    fn binds(&mut self) -> List<V> {
        let l = self.many(|s| s.bind());
        self.c.mk(&l)
    }
    fn exprs(&mut self) -> List<E> {
        let l = self.many(|s| s.expr());
        self.c.mk(&l)
    }
    fn tv_list(&mut self) -> List<TvId> {
        let l = self.many(|s| s.tv());
        self.c.mk_tvs(&l)
    }
    fn local(&mut self) -> V {
        let n = self.n();
        self.vars[n as usize]
    }
    fn expr(&mut self) -> E {
        let e = match self.tag() {
            0 => CE::Var(self.local()),
            1 => CE::Lit(self.lit(), self.ty()),
            2 => CE::App(self.expr(), self.exprs()),
            3 => CE::TyApp(self.expr(), self.ty_list()),
            4 => CE::Lam(self.binds(), self.expr()),
            5 => CE::TyLam(self.tv_list(), self.expr()),
            6 => CE::Con(self.con(), self.ty_list(), self.exprs()),
            7 => CE::Prim(self.prim(), self.ty_list(), self.exprs()),
            8 => {
                let r = self.expr();
                CE::Let(self.bind(), r, self.expr())
            }
            9 => CE::Rec(self.binds(), self.exprs(), self.expr()),
            10 => {
                let (s, b, t) = (self.expr(), self.bind(), self.ty());
                let alts = self.many(|s| {
                    let con = match s.tag() {
                        0 => AltCon::Default,
                        1 => AltCon::Con(s.con()),
                        _ => AltCon::Lit(s.lit()),
                    };
                    Alt { con, tvs: s.tv_list(), vars: s.binds(), body: s.expr() }
                });
                CE::Case(s, b, t, self.c.mk_alts(&alts))
            }
            11 => {
                let rec = self.flag();
                CE::Join(self.bind(), self.binds(), self.expr(), self.expr(), rec)
            }
            12 => CE::Jump(self.local(), self.exprs(), self.ty()),
            _ => {
                let l = self.word();
                CE::Var(self.global(l))
            }
        };
        self.c.e(e)
    }
}

// ----- parts -----

/// What a part shows of a definition.
pub struct Item {
    pub label: Label,
    /// For the linker.
    pub symbol: String,
    text: Text,
    pub fact: Arc<Fact>,
    /// If it is a copy of an overloaded function: that function with types and dictionaries.
    copy: Option<Text>,
}
impl Item {
    fn hash(&self) -> u128 {
        let mut o = Out::default();
        self.text.bytes.put(&mut o);
        self.fact.put(&mut o);
        self.copy.put(&mut o);
        hash(&o.bytes)
    }
}
impl Save for Item {
    fn put(&self, o: &mut Out) {
        self.label.put(o);
        self.symbol.put(o);
        self.text.put(o);
        self.fact.put(o);
        self.copy.put(o);
    }
    fn get(i: &mut In) -> Item {
        Item { label: Label::get(i), symbol: String::get(i), text: Text::get(i), fact: Arc::new(Fact::get(i)), copy: Save::get(i) }
    }
}
/// Items of the parts that are done.
#[derive(Default)]
pub struct Shown {
    /// By label, each with its hash.
    items: FxMap<Label, (Arc<Item>, u128)>,
    /// Copies of an overloaded function: part, place among its items, and label.
    copies: FxMap<Label, Vec<(usize, usize, Label)>>,
}
impl Shown {
    pub fn symbol(&self, l: Label) -> &str {
        &self.items[&l].0.symbol
    }
}

pub fn show(shown: &mut Shown, part: usize, items: Vec<Item>) {
    for (i, x) in items.into_iter().enumerate() {
        if let Some(t) = &x.copy {
            shown.copies.entry(t.uses[0]).or_default().push((part, i, x.label));
        }
        let h = x.hash();
        shown.items.insert(x.label, (Arc::new(x), h));
    }
}

struct Top {
    label: Label,
    text: Text,
    /// Some other part needs it.
    wanted: bool,
}
pub struct Part {
    label: Label,
    tops: Vec<Top>,
    /// Parts that it uses, which come before it.
    pub after: Vec<usize>,
    /// These and all that come before them, a bit for each.
    before: Vec<u64>,
    pub modules: Vec<u32>,
}
/// A program that was taken apart.
pub struct Parts<'h> {
    pub parts: Vec<Part>,
    pub tags: Tags,
    pub main: Label,
    pub keep: Vec<Label>,
    h: &'h Hir,
    names: Arc<Interner>,
    /// An empty one with all that types need to be known by number.
    tys: Types,
    tc_rep: Vec<Rep>,
    ret_con: ConId,
    cons: usize,
    defs: FxMap<Label, Text>,
    /// Types that passes use although no definition may mention them.
    always: Vec<Label>,
}

/// Strongly connected components, those that are used first.
fn sccs(refs: &[Vec<u32>]) -> Vec<Vec<u32>> {
    let n = refs.len();
    let (mut index, mut low, mut on) = (vec![0u32; n], vec![0u32; n], vec![false; n]);
    let (mut stack, mut out, mut next) = (vec![], vec![], 1);
    for r in 0..n as u32 {
        if index[r as usize] != 0 {
            continue;
        }
        let mut work = vec![(r, 0usize)];
        while let Some((v, i)) = work.last_mut() {
            let u = *v as usize;
            if *i == 0 {
                (index[u], low[u], on[u]) = (next, next, true);
                next += 1;
                stack.push(*v);
            }
            if let Some(w) = refs[u].get(*i) {
                *i += 1;
                let w = *w as usize;
                if index[w] == 0 {
                    work.push((w as u32, 0));
                } else if on[w] {
                    low[u] = low[u].min(index[w]);
                }
                continue;
            }
            work.pop();
            if let Some((p, _)) = work.last() {
                low[*p as usize] = low[*p as usize].min(low[u]);
            }
            if low[u] == index[u] {
                let mut c = vec![];
                loop {
                    let w = stack.pop().unwrap();
                    on[w as usize] = false;
                    c.push(w);
                    if w as usize == u {
                        break;
                    }
                }
                out.push(c);
            }
        }
    }
    out
}

/// Gives every definition its label.
fn name_all(c: &mut Core, tags: &Tags) {
    let mut count: FxMap<Label, u32> = FxMap::default();
    let mut order: Vec<usize> = (0..c.tops.len()).collect();
    order.sort_by_key(|i| c.homes.get(&c.tops[*i].0).copied());
    let none = FxMap::default();
    let mut w = Write::new(c, tags, &none);
    let mut labels = FxMap::default();
    for i in order {
        let v = c.tops[i].0;
        let x = c.vars[v.0 as usize];
        let name = c.names.str(x.name).as_bytes();
        // Dictionaries and the like are told apart by their types.
        let l = match c.homes.get(&v) {
            Some(h) => label(&[b"top", &tags.modules[h.0 as usize].to_le_bytes(), name]),
            None => {
                w.ty(x.ty);
                let t = w.done().bytes;
                label(&[b"made", name, &t])
            }
        };
        labels.insert(v, nth(&mut count, l));
    }
    c.labels = labels;
}

/// Works on `l` with several threads.
fn each<T: Sync, R: Send>(l: &[T], f: impl Fn(&[T]) -> Vec<R> + Sync) -> Vec<R> {
    let threads = std::thread::available_parallelism().map_or(1, |n| n.get()).min(8);
    let size = l.len().div_ceil(threads).max(64);
    std::thread::scope(|s| {
        let f = &f;
        let start = |x| std::thread::Builder::new().stack_size(1 << 28).spawn_scoped(s, move || f(x)).unwrap();
        let all: Vec<_> = l.chunks(size).map(start).collect();
        all.into_iter().flat_map(|t| t.join().unwrap()).collect()
    })
}

/// Takes a program apart, which is empty afterwards.
pub fn split<'h>(c: &mut Core<'h>, packages: &[&str]) -> Parts<'h> {
    unpack::unpack(c);
    let tags = Tags::new(c.h, c.names, packages);
    name_all(c, &tags);
    let c = &*c;
    let texts: Vec<Text> = each(&c.tops, |l| {
        let mut w = Write::new(c, &tags, &c.labels);
        l.iter().map(|(v, e)| w.top(*v, Some(*e))).collect()
    });

    // The graph of definitions and modules, a module being one with what it defines.
    let n = c.tops.len();
    let labels: Vec<Label> = c.tops.iter().map(|t| c.labels[&t.0]).collect();
    let at: FxMap<Label, u32> = labels.iter().zip(0..).map(|(l, i)| (*l, i)).collect();
    let homes: Vec<Option<Home>> = c.tops.iter().map(|t| c.homes.get(&t.0).copied()).collect();
    let mut refs: Vec<Vec<u32>> = vec![vec![]; n + c.h.modules.len()];
    for (i, t) in texts.iter().enumerate() {
        refs[i] = t.uses.iter().map(|l| at[l]).collect();
        if let Some(h) = homes[i] {
            refs[i].push(n as u32 + h.0);
            refs[n + h.0 as usize].push(i as u32);
        }
    }
    let mut part = vec![0; refs.len()];
    let mut parts: Vec<Part> = vec![];
    for s in sccs(&refs) {
        let mut modules: Vec<u32> = s.iter().filter_map(|x| x.checked_sub(n as u32)).collect();
        modules.sort_unstable();
        let p = if s.iter().all(|x| refs[*x as usize].is_empty()) {
            0
        } else if modules.is_empty() {
            // Made for some type: goes where all that it uses is known.
            s.iter().flat_map(|x| &refs[*x as usize]).filter(|x| !s.contains(x)).map(|x| part[*x as usize]).max().unwrap_or(0)
        } else {
            let name: Vec<u8> = modules.iter().flat_map(|m| tags.modules[*m as usize].to_le_bytes()).collect();
            parts.push(Part { label: label(&[b"part", &name]), tops: vec![], after: vec![], before: vec![], modules });
            parts.len() - 1
        };
        s.iter().for_each(|x| part[*x as usize] = p);
    }
    let mut wanted: FxSet<Label> = c.keep.iter().chain([&c.main]).map(|v| c.labels[v]).collect();
    let mut after: Vec<FxSet<usize>> = vec![FxSet::default(); parts.len()];
    for i in 0..n {
        for r in refs[i].iter().map(|r| *r as usize).filter(|r| *r < n && part[*r] != part[i]) {
            wanted.insert(labels[r]);
            after[part[i]].insert(part[r]);
        }
    }
    for (p, a) in parts.iter_mut().zip(after) {
        p.after = a.into_iter().collect();
        p.after.sort_unstable();
    }
    for i in 0..parts.len() {
        let mut before = vec![0; parts.len().div_ceil(64)];
        for a in &parts[i].after {
            before[a / 64] |= 1 << (a % 64);
            before.iter_mut().zip(&parts[*a].before).for_each(|(x, y)| *x |= y);
        }
        parts[i].before = before;
    }
    let mut texts: Vec<Option<Text>> = texts.into_iter().map(Some).collect();
    // In the order of the source, then what was made for types.
    let mut order: Vec<usize> = (0..n).collect();
    order.sort_by_key(|i| (homes[*i].is_none(), homes[*i], labels[*i]));
    for i in order {
        let top = Top { label: labels[i], text: texts[i].take().unwrap(), wanted: wanted.contains(&labels[i]) };
        parts[part[i]].tops.push(top);
    }

    let k = &c.h.known;
    let always = [k.int_h, k.world, k.t_unit, k.float_h, c.h.cons[c.ret_con.0 as usize].tycon];
    let kinds = c.tys.lit_kinds.iter().flat_map(|k| [k.0, k.1]).chain(c.tys.type_kind);
    let kinds = kinds.filter_map(|k| if let TyNode::Con(t, _) = c.tys.node(k) { Some(t) } else { None });
    let always: Vec<Label> = always.into_iter().chain(kinds).map(|t| tags.tycons[t.0 as usize]).collect();
    // All types that are reached from there.
    let mut defs: FxMap<Label, Text> = FxMap::default();
    let mut seen: FxSet<Label> = FxSet::default();
    let tops = parts.iter().flat_map(|p| &p.tops);
    let mut todo: Vec<Label> = always.iter().chain(tops.flat_map(|t| &t.text.defs)).copied().filter(|l| seen.insert(*l)).collect();
    while !todo.is_empty() {
        let made = each(&todo, |l| {
            let mut w = Write::new(c, &tags, &c.labels);
            l.iter().map(|d| w.definition(tags.def_of[d])).collect()
        });
        let more: Vec<Label> = made.iter().flat_map(|t| &t.defs).copied().filter(|l| seen.insert(*l)).collect();
        defs.extend(std::mem::replace(&mut todo, more).into_iter().zip(made));
    }
    Parts {
        parts,
        main: c.labels[&c.main],
        keep: c.keep.iter().map(|v| c.labels[v]).collect(),
        tags,
        h: c.h,
        names: Arc::new(Interner::default()),
        tys: c.tys.afresh(),
        tc_rep: c.tc_rep.clone(),
        ret_con: c.ret_con,
        cons: c.cons.len(),
        defs,
        always,
    }
}

/// All that a part is made of.
pub struct Input<'p> {
    /// Stands for all of it.
    pub key: u128,
    ext: Vec<Arc<Item>>,
    defs: Vec<(Label, &'p Text)>,
    /// Those of `ext` that are copies this part could have made.
    copies: Vec<Arc<Item>>,
}

impl<'h> Parts<'h> {
    /// Stands for all of the program as it was before anything was optimised. Without what C
    /// calls, which comes from elsewhere.
    pub fn digest(&self) -> u128 {
        let mut o = Out::default();
        (self.main, self.keep.clone()).put(&mut o);
        for p in &self.parts {
            p.label.put(&mut o);
            for t in &p.tops {
                (t.label, hash(&t.text.bytes)).put(&mut o);
            }
        }
        let mut defs: Vec<(Label, u128)> = self.defs.iter().map(|(l, t)| (*l, hash(&t.bytes))).collect();
        defs.sort_unstable();
        defs.put(&mut o);
        hash(&o.bytes)
    }
    /// Lets all parts share the names of the program until `take_names`.
    pub fn give_names(&mut self, names: Interner) {
        self.names = Arc::new(names);
    }
    pub fn take_names(self) -> Interner {
        Arc::into_inner(self.names).expect("all parts are done")
    }

    /// Collects what a part is made of. All parts that it uses have to be done.
    pub fn input(&self, p: usize, shown: &Shown) -> Input<'_> {
        let p = &self.parts[p];
        #[allow(deprecated)]
        let mut hs = [1, 2].map(|n| std::hash::SipHasher::new_with_keys(n, 0x7061_7274));
        let mut hash = |b: &[u8]| hs.iter_mut().for_each(|h| h.write(b));
        hash(&p.label.to_le_bytes());
        let own: FxSet<Label> = p.tops.iter().map(|t| t.label).collect();
        let mut seen: FxSet<Label> = FxSet::default();
        let mut seen_defs: FxSet<Label> = FxSet::default();
        let mut defs: Vec<Label> = Vec::new();
        let mut ext: Vec<Arc<Item>> = Vec::new();
        let look = |t: &Text, ext: &mut Vec<Arc<Item>>, hashes: &mut Vec<u128>, defs: &mut Vec<Label>, seen: &mut FxSet<Label>, seen_defs: &mut FxSet<Label>| {
            for l in t.uses.iter().filter(|l| !own.contains(l) && seen.insert(**l)) {
                let (x, h) = &shown.items[l];
                ext.push(x.clone());
                hashes.push(*h);
            }
            defs.extend(t.defs.iter().filter(|d| seen_defs.insert(**d)));
        };
        let mut hashes = Vec::new();
        look(&Text { defs: self.always.clone(), ..Default::default() }, &mut ext, &mut hashes, &mut defs, &mut seen, &mut seen_defs);
        for t in &p.tops {
            hash(&t.label.to_le_bytes());
            hash(&[t.wanted as u8]);
            hash(&(t.text.bytes.len() as u64).to_le_bytes());
            hash(&t.text.bytes);
            look(&t.text, &mut ext, &mut hashes, &mut defs, &mut seen, &mut seen_defs);
        }
        let (mut i, mut d) = (0, 0);
        let mut all = Vec::new();
        let mut copies: Vec<Arc<Item>> = Vec::new();
        let mut have: FxSet<&[u8]> = FxSet::default();
        // Copies whose types or dictionaries are not known here so far.
        let mut wait: Vec<(usize, usize, Label)> = Vec::new();
        loop {
            while i < ext.len() {
                hash(&ext[i].label.to_le_bytes());
                hash(&hashes[i].to_le_bytes());
                let x = ext[i].clone();
                look(&x.text, &mut ext, &mut hashes, &mut defs, &mut seen, &mut seen_defs);
                // Only parts that this one waits for anyway, so it does not matter which others
                // are done. Of equal copies all take the first.
                let of = shown.copies.get(&x.label).into_iter().flatten();
                wait.extend(of.filter(|c| p.before[c.0 / 64] >> (c.0 % 64) & 1 == 1));
                i += 1;
            }
            while d < defs.len() {
                let t = &self.defs[&defs[d]];
                hash(&defs[d].to_le_bytes());
                hash(&(t.bytes.len() as u64).to_le_bytes());
                hash(&t.bytes);
                all.push((defs[d], t));
                defs.extend(t.defs.iter().filter(|d| seen_defs.insert(**d)));
                d += 1;
            }
            wait.sort_unstable();
            wait.retain(|c| {
                let (x, h) = &shown.items[&c.2];
                let t = x.copy.as_ref().unwrap();
                if !t.uses.iter().all(|l| seen.contains(l)) || !t.defs.iter().all(|l| seen_defs.contains(l)) {
                    return true;
                }
                if have.insert(&t.bytes) {
                    hash(&c.2.to_le_bytes());
                    copies.push(x.clone());
                    if seen.insert(c.2) {
                        ext.push(x.clone());
                        hashes.push(*h);
                    }
                }
                false
            });
            if i == ext.len() && d == defs.len() {
                break;
            }
        }
        Input { key: (hs[0].finish() as u128) << 64 | hs[1].finish() as u128, ext, defs: all, copies }
    }

    /// The names of the modules of a part.
    pub fn modules(&self, p: usize) -> impl Iterator<Item = &str> {
        self.parts[p].modules.iter().map(|m| self.names.str(self.h.modules[*m as usize].name))
    }
    /// Optimises a part and hands it to `then`, with what it will show. The facts about
    /// these lack their form.
    pub fn make<R>(&self, p: usize, input: Input, check: bool, then: impl FnOnce(&mut Core, Vec<Item>) -> R) -> Result<R, String> {
        let part = &self.parts[p];
        let mut names = Interner::over(self.names.clone());
        let mut c = Core::empty(self.h, &mut names, self.tys.afresh(), self.cons, self.tc_rep.clone(), self.ret_con);
        let mut r = Read {
            c: &mut c,
            tags: &self.tags,
            tops: FxMap::default(),
            prims: FxMap::default(),
            cfuns: FxMap::default(),
            i: In::new(&[]),
            vars: vec![],
            tys: vec![],
            tvs: vec![],
            names: vec![],
        };
        // Equations of families may mention others.
        for (l, _) in &input.defs {
            if let Def::Type(t) = self.tags.def_of[l] {
                if let Some(f) = self.h.tycon(t).family {
                    r.c.tys.fams.map.insert(t, Family { data: f.data, closed: f.closed, inj: f.inj, ..Default::default() });
                }
            }
        }
        for (l, t) in &input.defs {
            r.definition(self.tags.def_of[l], &t.bytes);
        }
        r.c.tys.fams.ready = true;
        for t in &part.tops {
            let (v, e) = r.top(t.label, &t.text.bytes);
            r.c.tops.push((v, e.unwrap()));
            if t.wanted {
                r.c.keep.push(v);
            }
        }
        for x in &input.ext {
            let (v, body) = r.top(x.label, &x.text.bytes);
            let con = if let Form::Nullary(l) = x.fact.form { Some(self.tags.con_of(l)) } else { None };
            r.c.ext.push(Ext { v, body, fact: x.fact.clone(), con });
        }
        for x in &input.copies {
            let to = r.global(x.label);
            r.start(&x.copy.as_ref().unwrap().bytes);
            let mut e = r.expr();
            let mut dicts = vec![];
            if let CE::App(f, l) = r.c.at(e) {
                dicts = r.c.vec(l);
                e = f;
            }
            let (mut tys, mut layers) = (vec![], vec![]);
            while let CE::TyApp(f, l) = r.c.at(e) {
                tys.splice(0..0, r.c.list(l).map(|t| t.0));
                layers.insert(0, l.len);
                e = f;
            }
            let CE::Var(f) = r.c.at(e) else { unreachable!() };
            let mut key = vec![f.0];
            key.extend(tys);
            key.extend(dicts.iter().map(|d| if let CE::Var(d) = r.c.at(*d) { d.0 } else { unreachable!() }));
            r.c.specs.insert(key.into(), Copied { to, layers, dicts: dicts.len() });
        }
        c.dense = c.exprs.len();

        let checked = |c: &mut Core, name: &str| match if check { lint::lint(c) } else { vec![] } {
            l if l.is_empty() => Ok(()),
            l => Err(l.into_iter().map(|e| format!("after {name}: {e}")).collect::<Vec<_>>().join("\n")),
        };
        checked(&mut c, "splitting")?;
        for (name, f) in PASSES.into_iter().chain([PRAGMAS]) {
            compact::compact(&mut c);
            f(&mut c);
            checked(&mut c, name)?;
        }
        compact::compact(&mut c);
        // What is seen from outside does not have its constants apart: their types may
        // mention variables that are bound in the definition.
        let items = self.items(&mut c, part.label);
        c.specs.clear();
        constants::constants(&mut c);
        checked(&mut c, "constants")?;
        c.ext.iter_mut().for_each(|x| x.body = None);
        compact::compact(&mut c);
        Ok(then(&mut c, items))
    }

    /// Completes what `make` told, in the same order.
    pub fn formed(&self, items: &mut [Item], forms: Vec<Form>) {
        for (x, form) in items.iter_mut().zip(forms) {
            if let Form::Nullary(l) = form {
                let d = self.tags.def(owner(self.h, self.tags.con_of(l)));
                if !x.text.defs.contains(&d) {
                    x.text.defs.push(d);
                }
            }
            x.fact = Arc::new(Fact { form, ..(*x.fact).clone() });
        }
    }

    /// What others will see, which is then kept.
    fn items(&self, c: &mut Core, part: Label) -> Vec<Item> {
        let mut count: FxMap<Sym, u32> = FxMap::default();
        for (v, _) in &c.tops {
            if !c.labels.contains_key(v) {
                let name = c.vars[v.0 as usize].name;
                let n = count.entry(name).or_default();
                *n += 1;
                c.labels.insert(*v, label(&[b"new", &part.to_le_bytes(), c.names.str(name).as_bytes(), &n.to_le_bytes()]));
            }
        }
        let breakers = breakers(c);
        let all = simplify::summaries(c, &breakers);
        let strict = strict::signatures(c);
        let mut copies: FxMap<Label, E> = FxMap::default();
        let others: FxSet<Label> = c.ext.iter().map(|x| c.labels[&x.v]).collect();
        let mut wait: Vec<(Label, Vec<Label>)> = vec![];
        for (k, s) in std::mem::take(&mut c.specs) {
            let names: Option<Vec<Label>> = k[..1].iter().chain(&k[k.len() - s.dicts..]).map(|v| c.labels.get(&V(*v)).copied()).collect();
            let (Some(l), Some(names)) = (c.labels.get(&s.to).copied(), names) else { continue };
            let e = c.copied(&k, &s);
            if !others.contains(&l) && c.type_of(e) == c.vars[s.to.0 as usize].ty {
                copies.insert(l, e);
                wait.push((l, names));
            }
        }
        wait.sort_unstable();
        let at: FxMap<Label, usize> = c.tops.iter().enumerate().map(|(i, t)| (c.labels[&t.0], i)).collect();
        let mut todo: Vec<Label> = c.keep.iter().map(|v| c.labels[v]).collect();
        let mut seen: FxSet<Label> = todo.iter().copied().collect();
        let mut w = Write::new(c, &self.tags, &c.labels);
        let (mut out, mut keep) = (Vec::new(), Vec::new());
        let mut i = 0;
        loop {
            if i == todo.len() {
                // Copies that others could make.
                wait.retain(|(l, names)| {
                    let of_use = names.iter().all(|n| seen.contains(n) || others.contains(n));
                    if of_use && seen.insert(*l) {
                        todo.push(*l);
                    }
                    !of_use
                });
                if i == todo.len() {
                    break;
                }
            }
            let l = todo[i];
            i += 1;
            let Some(k) = at.get(&l).copied() else { continue };
            let ((v, e), s) = (c.tops[k], &all[k]);
            let text = w.top(v, s.body.then_some(e));
            todo.extend(text.uses.iter().filter(|l| seen.insert(**l)));
            let copy = copies.get(&l).map(|e| {
                w.expr(*e);
                w.done()
            });
            let (strict, never) = strict[k].clone();
            let fact = Fact { arity: s.arity, full: s.full, bottom: s.bottom, breaker: breakers.contains(&v), strict, never, form: Form::Late };
            out.push(Item { label: l, symbol: symbol(c, v).unwrap(), text, fact: Arc::new(fact), copy });
            keep.push(v);
        }
        c.keep = keep;
        out
    }
}

/// The name for the linker of a definition that other parts can see.
pub fn symbol(c: &Core, v: V) -> Option<String> {
    let l = c.labels.get(&v)?;
    // Linkers take what follows an `@` for a version. The label alone tells names apart.
    Some(format!("{}.{l:016x}", c.names.str(c.vars[v.0 as usize].name).replace('@', "_")))
}

/// The definitions that keep cycles going.
fn breakers(c: &Core) -> FxSet<V> {
    let a = occur::analyse(c, &mut occur::Tables::default());
    let tops: Vec<(V, E)> = a.live.iter().map(|i| c.tops[*i as usize]).collect();
    let cost: Vec<u32> = tops.iter().map(|(_, e)| cost(c, *e)).collect();
    let (_, b) = occur::order(&a.refs, |i| cost[i as usize]);
    tops.iter().zip(b).filter(|x| x.1).map(|x| x.0 .0).collect()
}
/// How large it is, and nothing for a dictionary or what makes one.
fn cost(c: &Core, e: E) -> u32 {
    let mut b = e;
    while let CE::TyLam(_, x) | CE::Lam(_, x) = c.at(b) {
        b = x;
    }
    let dict = |e| matches!(c.at(e), CE::Con(k, ..) if c.con_of(k).dict);
    if dict(b) || matches!(c.at(b), CE::Rec(_, rs, x) if rs.len == 1 && matches!(c.at(x), CE::Var(_)) && dict(c.nth(rs, 0))) {
        return 0;
    }
    let (mut n, mut todo) = (1, vec![e]);
    while n < 500 {
        let Some(e) = todo.pop() else { break };
        n += 1;
        c.children(e, &mut |x| todo.push(x));
    }
    n
}
