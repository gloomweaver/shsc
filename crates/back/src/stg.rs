//! The last tree form before machine code: types are gone, every argument is
//! atomic, allocation and evaluation are explicit, and closures list what they
//! capture.
//!
//! A pointer of lifted type may lead to a thunk; one that is known to be
//! evaluated points directly at the value.
use front::types::{Ty, TyNode};
use mid::core::{Form, AltCon, ConId, Core, Lit, Rep, CE, E, V};
use mid::prim::Op;
use std::fmt::Write;
use syntax::ast::List;
use syntax::intern::FxMap;

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Atom {
    Var(V),
    Int(i64),
    Double(u64),
    Str(u32),
    /// Address of a top-level object.
    Static(V),
    /// The one object of a constructor without fields.
    Nullary(ConId),
}

/// How C passes a value.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Kind {
    Int,
    Double,
    Float,
}
impl Kind {
    /// From the letters in `Core::exports`.
    pub fn of(c: char) -> Kind {
        match c {
            'f' => Kind::Float,
            'd' => Kind::Double,
            _ => Kind::Int,
        }
    }
}

#[derive(Debug)]
pub enum Stg {
    /// As it is, without evaluation.
    Atom(Atom),
    Eval(Atom),
    Con(ConId, Vec<Atom>),
    Prim(Op, Vec<Atom>),
    /// C function: argument kinds follow from the atoms' variables.
    CCall(u32, Vec<(Atom, Kind)>, Kind),
    /// Known function with exactly its number of arguments, and its closure.
    Call(u32, Option<Atom>, Vec<Atom>),
    /// Unknown function, which is evaluated first.
    Apply(Atom, Vec<Atom>),
    Let(Vec<(V, Alloc)>, Box<Stg>),
    Case(Box<Stg>, V, Vec<Alt>, Option<Box<Stg>>),
    Join(V, Vec<V>, Box<Stg>, Box<Stg>, bool),
    Jump(V, Vec<Atom>),
}
#[derive(Debug)]
pub enum Alloc {
    Con(ConId, Vec<Atom>),
    Fun(u32, Vec<V>),
    Thunk(u32, Vec<V>),
    /// Function, missing arguments, given ones.
    Pap(Atom, u32, Vec<Atom>),
}
impl Alloc {
    /// Size of the object.
    pub fn words(&self) -> usize {
        match self {
            Alloc::Con(_, l) => l.len() + 1,
            Alloc::Fun(_, l) => l.len() + 2,
            Alloc::Thunk(_, l) => l.len().max(1) + 2,
            Alloc::Pap(_, _, l) => l.len() + 4,
        }
    }
}
/// A bit for each argument that is not a pointer.
pub fn raw_bits(p: &Program, l: &[Atom]) -> i64 {
    let raw = |a: &Atom| match a {
        Atom::Var(v) => p.raw[v.0 as usize],
        Atom::Int(_) | Atom::Double(_) | Atom::Str(_) => true,
        Atom::Static(_) | Atom::Nullary(_) => false,
    };
    assert!(l.len() <= 47, "partial application to {} arguments", l.len());
    l.iter().enumerate().map(|(i, a)| (raw(a) as i64) << i).sum()
}
#[derive(Debug)]
pub struct Alt {
    pub con: AltCon,
    /// Fields that are used.
    pub vars: Vec<Option<V>>,
    pub body: Stg,
}

pub struct Code {
    pub name: String,
    /// The closure itself, under the name its body uses.
    pub me: V,
    pub params: Vec<V>,
    /// Pointers first.
    pub captures: Vec<V>,
    pub thunk: bool,
    pub body: Stg,
    /// Its name for the linker, if other parts of the program use it.
    pub symbol: Option<String>,
    /// Another part has it, and only the number of parameters is known.
    pub outside: bool,
}
#[derive(Debug)]
pub enum Static {
    Con(ConId, Vec<Atom>),
    Fun(u32),
    /// Constant that is computed on first use.
    Caf(u32),
}

impl Stg {
    /// Calls `f` for every expression inside, but not inside other codes.
    pub fn visit(&self, f: &mut impl FnMut(&Stg)) {
        f(self);
        match self {
            Stg::Let(_, b) => b.visit(f),
            Stg::Case(s, _, alts, d) => {
                s.visit(f);
                alts.iter().for_each(|a| a.body.visit(f));
                if let Some(d) = d {
                    d.visit(f);
                }
            }
            Stg::Join(_, _, r, b, _) => {
                r.visit(f);
                b.visit(f);
            }
            _ => {}
        }
    }
}

pub struct Program {
    pub unit: ConId,
    pub codes: Vec<Code>,
    pub statics: Vec<(V, Static)>,
    pub main: V,
    /// What each of `Core::keep` has become.
    pub keep: Vec<Atom>,
    pub exports: Vec<(usize, String, String)>,
    pub strs: Vec<Vec<u8>>,
    pub cfuns: Vec<String>,
    /// Which variables hold doubles.
    pub double: Vec<bool>,
    /// Which variables hold something that is not a pointer.
    pub raw: Vec<bool>,
    pub cons: Vec<ConInfo>,
    pub names: Vec<String>,
    /// Constructors without fields that are used.
    pub bare: Vec<bool>,
    /// Names for the linker of what other parts use.
    pub symbols: FxMap<V, String>,
    /// Objects of other parts.
    pub outside: Vec<(V, String)>,
    /// For each of `keep`: the number of parameters if it is a function, and whether it
    /// is evaluated from the start.
    pub forms: Vec<(Option<u32>, bool)>,
    /// More names for the linker, and which code each is for.
    pub also: Vec<(String, u32)>,
}
impl Program {
    /// Calls `f` for every atom in codes, objects and `keep`.
    pub fn each_atom(&self, f: &mut impl FnMut(&Atom)) {
        self.keep.iter().for_each(&mut *f);
        for (_, s) in &self.statics {
            if let Static::Con(_, l) = s {
                l.iter().for_each(&mut *f);
            }
        }
        for c in &self.codes {
            c.body.visit(&mut |s| match s {
                Stg::Atom(a) | Stg::Eval(a) => f(a),
                Stg::Con(_, l) | Stg::Prim(_, l) | Stg::Jump(_, l) => l.iter().for_each(&mut *f),
                Stg::CCall(_, l, _) => l.iter().for_each(|a| f(&a.0)),
                Stg::Call(_, own, l) => own.iter().chain(l).for_each(&mut *f),
                Stg::Apply(g, l) => std::iter::once(g).chain(l).for_each(&mut *f),
                Stg::Let(bs, _) => bs.iter().for_each(|b| match &b.1 {
                    Alloc::Con(_, l) => l.iter().for_each(&mut *f),
                    Alloc::Pap(g, _, l) => std::iter::once(g).chain(l).for_each(&mut *f),
                    Alloc::Fun(..) | Alloc::Thunk(..) => {}
                }),
                Stg::Case(..) | Stg::Join(..) => {}
            });
        }
    }
    /// Without any code.
    pub fn empty() -> Program {
        Program {
            unit: ConId(0),
            codes: vec![],
            statics: vec![],
            main: V::NONE,
            keep: vec![],
            exports: vec![],
            strs: vec![],
            cfuns: vec![],
            double: vec![],
            raw: vec![],
            cons: vec![],
            names: vec![],
            bare: vec![],
            symbols: FxMap::default(),
            outside: vec![],
            forms: vec![],
            also: vec![],
        }
    }
}
pub struct ConInfo {
    pub name: String,
    pub tag: u32,
    pub family: u32,
    pub fields: u32,
    /// Where each field is: pointers come first.
    pub slots: Vec<u32>,
    pub ptrs: u32,
}

struct Lower<'a, 'b> {
    c: &'a mut Core<'b>,
    codes: Vec<Option<Code>>,
    statics: Vec<(V, Static)>,
    alias: FxMap<V, Atom>,
    /// Inside of a recursive binding: the fields of dictionaries may not evaluate anything.
    lazy: bool,
    /// Functions whose code is known, with their arity.
    known: FxMap<V, (u32, u32)>,
    evald: Vec<bool>,
    used: Vec<bool>,
    cafs: Vec<bool>,
    bare: Vec<bool>,
}

/// Bindings that have to surround an expression.
enum Bind {
    Let(V, Alloc),
    Eval(V, Stg),
}

/// Objects that are made one after the other become one group, which takes a single
/// look at how much memory is left. More than this would need too many registers.
fn group(e: &mut Stg, p: &mut Program) {
    let most = 12;
    let mut e = e;
    loop {
        match e {
            Stg::Let(bs, b) => {
                let mut n: usize = bs.iter().map(|b| b.1.words()).sum();
                loop {
                    match &mut **b {
                        Stg::Let(more, rest) => {
                            let m: usize = more.iter().map(|b| b.1.words()).sum();
                            if bs.len() + more.len() > most || n + m > crate::clif::MOST {
                                break;
                            }
                            n += m;
                            bs.append(more);
                            let rest = std::mem::replace(&mut **rest, Stg::Atom(Atom::Int(0)));
                            **b = rest;
                        }
                        Stg::Con(k, l) if !l.is_empty() && bs.len() < most && n + l.len() < crate::clif::MOST => {
                            let v = V(p.raw.len() as u32);
                            p.raw.push(false);
                            p.double.push(false);
                            p.names.push("con".to_string());
                            bs.push((v, Alloc::Con(*k, std::mem::take(l))));
                            **b = Stg::Atom(Atom::Var(v));
                            break;
                        }
                        _ => break,
                    }
                }
                e = b;
            }
            Stg::Case(s, _, alts, d) => {
                group(s, p);
                alts.iter_mut().for_each(|a| group(&mut a.body, p));
                let Some(d) = d else { return };
                e = d;
            }
            Stg::Join(_, _, r, b, _) => {
                group(r, p);
                e = b;
            }
            _ => return,
        }
    }
}

pub fn lower(c: &mut Core) -> Program {
    let mut p = lower_all(c);
    let mut codes = std::mem::take(&mut p.codes);
    codes.iter_mut().for_each(|c| group(&mut c.body, &mut p));
    p.codes = codes;
    p
}

fn lower_all(c: &mut Core) -> Program {
    let n = c.vars.len();
    let tops = c.tops.clone();
    let main = c.main;
    let cons = c.cons.len();
    // Only parts of programs have labels.
    let symbols: FxMap<V, String> = c.keep.iter().filter_map(|v| Some((*v, mid::parts::symbol(c, *v)?))).collect();
    let others = std::mem::take(&mut c.ext);
    let mut l = Lower {
        c,
        codes: vec![],
        statics: vec![],
        alias: FxMap::default(),
        lazy: false,
        known: FxMap::default(),
        evald: vec![false; n],
        used: vec![false; n],
        cafs: vec![false; n],
        bare: vec![false; cons],
    };
    let mut outside = Vec::new();
    for x in &others {
        let v = x.v;
        let a = match &x.fact.form {
            Form::Int(n) => Atom::Int(*n as i64),
            Form::Double(n) => Atom::Double(*n),
            Form::Str(s) => Atom::Str(l.c.str_lit(s)),
            Form::Nullary(_) => l.bare(x.con.unwrap()),
            form => {
                let symbol = mid::parts::symbol(l.c, v).unwrap();
                if let Form::Fun(n) = form {
                    let name = l.c.names.str(l.c.vars[v.0 as usize].name).to_string();
                    l.known.insert(v, (l.codes.len() as u32, *n));
                    let params = vec![v; *n as usize];
                    let symbol = Some(format!("{symbol}.c"));
                    l.codes.push(Some(Code { name, me: v, params, captures: vec![], thunk: false, body: Stg::Atom(Atom::Int(0)), symbol, outside: true }));
                }
                l.evald[v.0 as usize] = *form != Form::Late;
                outside.push((v, symbol));
                continue;
            }
        };
        l.evald[v.0 as usize] = true;
        l.alias.insert(v, a);
    }
    // What each top-level name is, before looking at any code.
    let mut work = Vec::new();
    for (v, e) in tops {
        let e = l.strip(e);
        let i = v.0 as usize;
        match l.c.at(e) {
            CE::Lit(x, _) => {
                let a = l.lit(x);
                l.alias.insert(v, a);
                continue;
            }
            CE::Lam(..) => {
                let n = l.lam(e).unwrap().0.len() as u32;
                l.codes.push(None);
                l.known.insert(v, (l.codes.len() as u32 - 1, n));
                l.evald[i] = true;
            }
            CE::Con(k, _, args) if args.len == 0 => {
                let a = l.bare(k);
                l.alias.insert(v, a);
                l.evald[i] = true;
            }
            CE::Con(_, _, args) if l.c.vec(args).into_iter().all(|a| l.is_static(a)) => l.evald[i] = true,
            _ => l.cafs[i] = true,
        }
        work.push((v, e));
    }
    for (v, e) in work {
        match l.c.at(e) {
            CE::Lam(..) => {
                let (ps, b) = l.lam(e).unwrap();
                let id = l.known[&v].0;
                let caps = l.code(id, v, ps, b, false);
                assert!(caps.is_empty(), "top-level function with free variables {caps:?}");
                l.statics.push((v, Static::Fun(id)));
            }
            CE::Con(k, _, args) if !l.cafs[v.0 as usize] => {
                let args = l.c.vec(args).into_iter().map(|a| l.static_atom(a)).collect();
                l.statics.push((v, Static::Con(k, args)));
            }
            _ => {
                l.codes.push(None);
                let id = l.codes.len() as u32 - 1;
                let caps = l.code(id, v, vec![], e, true);
                assert!(caps.is_empty(), "constant with free variables {caps:?}");
                l.statics.push((v, Static::Caf(id)));
            }
        }
    }
    for (v, s) in &symbols {
        if let Some((id, _)) = l.known.get(v) {
            l.codes[*id as usize].as_mut().unwrap().symbol = Some(format!("{s}.c"));
        }
    }
    let forms = l.c.keep.iter().map(|v| (l.known.get(v).map(|k| k.1), l.evald[v.0 as usize])).collect();
    let double = l.c.vars.iter().map(|v| l.c.rep(v.ty) == Rep::Double).collect();
    let raw = l.c.vars.iter().map(|v| matches!(l.c.rep(v.ty), Rep::Int | Rep::Double)).collect();
    let keep = l.c.keep.clone().into_iter().map(|v| l.atom(v)).collect();
    let mut cons = Vec::new();
    for k in &l.c.cons {
        let raw: Vec<bool> = k.fields.iter().map(|t| matches!(l.c.rep(*t), Rep::Int | Rep::Double)).collect();
        let ptrs = raw.iter().filter(|r| !**r).count() as u32;
        let mut next = [0, ptrs];
        let mut slot = |r: &bool| {
            next[*r as usize] += 1;
            next[*r as usize] - 1
        };
        let slots = raw.iter().map(&mut slot).collect();
        cons.push(ConInfo {
            name: l.c.names.str(k.name).to_string(),
            tag: k.tag,
            family: k.family,
            fields: k.fields.len() as u32,
            slots,
            ptrs,
        });
    }
    let unit = ConId(cons.iter().position(|c| c.name == "()").unwrap() as u32);
    let mut bare = l.bare;
    bare[unit.0 as usize] = true;
    Program {
        unit,
        bare,
        symbols,
        outside,
        forms,
        also: vec![],
        codes: l.codes.into_iter().map(|c| c.unwrap()).collect(),
        statics: l.statics,
        main,
        keep,
        exports: l.c.exports.clone(),
        strs: std::mem::take(&mut l.c.strs),
        cfuns: l.c.cfuns.clone(),
        double,
        raw,
        cons,
        names: l.c.vars.iter().map(|v| l.c.names.str(v.name).to_string()).collect(),
    }
}

impl Lower<'_, '_> {
    /// Types do not exist at run time.
    fn strip(&self, mut e: E) -> E {
        while let CE::TyLam(_, b) | CE::TyApp(b, _) = self.c.at(e) {
            e = b;
        }
        e
    }
    /// Parameters and body of a function. Types between parameters do not matter:
    /// `\x -> /\a -> \y -> e` takes two arguments.
    fn lam(&self, e: E) -> Option<(Vec<V>, E)> {
        let mut e = self.strip(e);
        let mut ps = Vec::new();
        while let CE::Lam(l, b) = self.c.at(e) {
            ps.extend(self.c.list(l));
            let next = self.strip(b);
            e = if matches!(self.c.at(next), CE::Lam(..)) { next } else { b };
        }
        (!ps.is_empty()).then_some((ps, e))
    }
    /// Function and all arguments of a call.
    fn app(&self, e: E) -> Option<(E, Vec<E>)> {
        let mut e = self.strip(e);
        let mut parts = Vec::new();
        while let CE::App(f, l) = self.c.at(e) {
            parts.push(l);
            e = self.strip(f);
        }
        let args: Vec<E> = parts.iter().rev().flat_map(|l| self.c.vec(*l)).collect();
        (!args.is_empty()).then_some((e, args))
    }
    fn bare(&mut self, k: ConId) -> Atom {
        self.bare[k.0 as usize] = true;
        Atom::Nullary(k)
    }
    fn lit(&self, l: Lit) -> Atom {
        match l {
            Lit::Int(n) => Atom::Int(n),
            Lit::Double(d) => Atom::Double(d),
            Lit::Str(s) => Atom::Str(s),
        }
    }
    fn is_static(&self, e: E) -> bool {
        match self.c.at(self.strip(e)) {
            CE::Var(v) => self.c.vars[v.0 as usize].global,
            CE::Lit(..) => true,
            CE::Con(_, _, l) => l.len == 0,
            _ => false,
        }
    }
    fn static_atom(&mut self, e: E) -> Atom {
        match self.c.at(self.strip(e)) {
            CE::Var(v) => self.atom(v),
            CE::Lit(l, _) => self.lit(l),
            CE::Con(k, ..) => self.bare(k),
            _ => unreachable!(),
        }
    }
    fn atom(&mut self, v: V) -> Atom {
        if let Some(a) = self.alias.get(&v).copied() {
            if let Atom::Var(w) = a {
                self.used[w.0 as usize] = true;
            }
            return a;
        }
        if self.c.vars[v.0 as usize].global {
            return Atom::Static(v);
        }
        self.used[v.0 as usize] = true;
        Atom::Var(v)
    }
    fn is_evald(&self, a: Atom) -> bool {
        match a {
            Atom::Var(v) | Atom::Static(v) => self.evald[v.0 as usize],
            _ => true,
        }
    }
    fn new_var(&mut self, name: &str, t: Ty) -> V {
        let v = self.c.fresh(name, t);
        self.evald.push(false);
        self.used.push(false);
        self.cafs.push(false);
        v
    }

    /// Lowers a function or thunk body; returns what it captures.
    fn code(&mut self, id: u32, me: V, params: Vec<V>, b: E, thunk: bool) -> Vec<V> {
        for p in &params {
            if self.c.var_rep(*p) != Rep::Lifted {
                self.evald[p.0 as usize] = true;
            }
        }
        let lazy = std::mem::take(&mut self.lazy);
        let body = self.expr(b);
        self.lazy = lazy;
        let mut fv = Free { bound: params.clone(), out: vec![] };
        fv.bound.push(me);
        fv.go(&body);
        let mut captures = fv.out;
        captures.sort_by_key(|v| matches!(self.c.var_rep(*v), Rep::Int | Rep::Double));
        let name = self.c.names.str(self.c.vars[me.0 as usize].name).to_string();
        self.codes[id as usize] =
            Some(Code { name, me, params, captures: captures.clone(), thunk, body, symbol: None, outside: false });
        captures
    }
    fn new_code(&mut self) -> u32 {
        self.codes.push(None);
        self.codes.len() as u32 - 1
    }

    fn wrap(&mut self, bs: Vec<Bind>, mut e: Stg) -> Stg {
        for b in bs.into_iter().rev() {
            e = match b {
                Bind::Let(v, a) => Stg::Let(vec![(v, a)], Box::new(e)),
                Bind::Eval(v, s) => Stg::Case(Box::new(s), v, vec![], Some(Box::new(e))),
            };
        }
        e
    }

    /// An argument as an atom, with the bindings it needs.
    fn arg(&mut self, e: E, bs: &mut Vec<Bind>) -> Atom {
        let t = self.c.type_of(e);
        let e = self.strip(e);
        match self.c.at(e) {
            CE::Var(v) => {
                let a = self.atom(v);
                if self.c.rep(t) == Rep::Dict && !self.is_evald(a) {
                    let w = self.new_var("d", t);
                    self.evald[w.0 as usize] = true;
                    bs.push(Bind::Eval(w, Stg::Eval(a)));
                    return self.atom(w);
                }
                a
            }
            CE::Lit(l, _) => self.lit(l),
            CE::Con(k, _, l) if l.len == 0 => self.bare(k),
            _ => {
                let t = self.c.type_of(e);
                if self.c.strict_ty(t) && !matches!(self.c.at(e), CE::Con(k, ..) if k != self.c.ret_con) {
                    let s = self.expr(e);
                    let v = self.new_var("x", t);
                    self.evald[v.0 as usize] = true;
                    bs.push(Bind::Eval(v, s));
                    return self.atom(v);
                }
                let v = self.new_var("t", t);
                self.bind(v, e, bs);
                self.atom(v)
            }
        }
    }
    /// A field of a dictionary, which may stay unevaluated.
    fn field(&mut self, e: E, bs: &mut Vec<Bind>) -> Atom {
        let x = self.strip(e);
        let t = self.c.type_of(e);
        if self.c.rep(t) != Rep::Dict {
            let waits = self.lazy
                && match self.c.at(x) {
                    CE::Con(j, _, m) if j != self.c.ret_con => m.len > 0 && self.computes(j, m),
                    CE::App(..) if self.partial(x).is_some() => {
                        let l = self.app(x).unwrap().1;
                        let l = self.c.mk(&l);
                        self.needs(l)
                    }
                    _ => false,
                };
            if waits {
                let v = self.new_var("t", t);
                let id = self.new_code();
                let caps = self.code(id, v, vec![], x, true);
                bs.push(Bind::Let(v, Alloc::Thunk(id, caps)));
                return self.atom(v);
            }
            return self.arg(e, bs);
        }
        match self.c.at(x) {
            CE::Var(v) => self.atom(v),
            _ => {
                let v = self.new_var("t", t);
                self.bind(v, x, bs);
                self.atom(v)
            }
        }
    }
    fn con_args(&mut self, k: ConId, l: List<E>, bs: &mut Vec<Bind>) -> Vec<Atom> {
        let dict = self.c.con_of(k).dict;
        let l = self.c.vec(l);
        l.into_iter().map(|a| if dict { self.field(a, bs) } else { self.arg(a, bs) }).collect()
    }
    fn fixed(&self, a: Atom) -> bool {
        !matches!(a, Atom::Var(_))
    }

    /// `v = e`, allocated but not evaluated.
    fn bind(&mut self, v: V, e: E, bs: &mut Vec<Bind>) {
        let e = self.strip(e);
        let i = v.0 as usize;
        match self.c.at(e) {
            CE::Var(w) => {
                let a = self.atom(w);
                self.alias.insert(v, a);
            }
            CE::Lit(l, _) => {
                let a = self.lit(l);
                self.alias.insert(v, a);
            }
            CE::Lam(..) => {
                let (ps, b) = self.lam(e).unwrap();
                let id = self.new_code();
                self.known.insert(v, (id, ps.len() as u32));
                self.evald[i] = true;
                let caps = self.code(id, v, ps, b, false);
                if caps.is_empty() {
                    self.statics.push((v, Static::Fun(id)));
                    self.alias.insert(v, Atom::Static(v));
                } else {
                    bs.push(Bind::Let(v, Alloc::Fun(id, caps)));
                }
            }
            CE::Con(k, _, l) => {
                if l.len == 0 {
                    let a = self.bare(k);
                    self.alias.insert(v, a);
                    return;
                }
                let args = self.con_args(k, l, bs);
                self.evald[i] = true;
                if args.iter().all(|a| self.fixed(*a)) {
                    self.statics.push((v, Static::Con(k, args)));
                    self.alias.insert(v, Atom::Static(v));
                } else {
                    bs.push(Bind::Let(v, Alloc::Con(k, args)));
                }
            }
            CE::App(..) if self.partial(e).is_some() => {
                let missing = self.partial(e).unwrap();
                let (f, l) = self.app(e).unwrap();
                let CE::Var(g) = self.c.at(f) else { unreachable!() };
                let g = self.atom(g);
                let args = l.into_iter().map(|a| self.arg(a, bs)).collect();
                self.evald[i] = true;
                bs.push(Bind::Let(v, Alloc::Pap(g, missing, args)));
            }
            _ => {
                let id = self.new_code();
                let caps = self.code(id, v, vec![], e, true);
                bs.push(Bind::Let(v, Alloc::Thunk(id, caps)));
            }
        }
    }
    /// How many arguments a call lacks.
    fn partial(&self, e: E) -> Option<u32> {
        let (f, l) = self.app(e)?;
        let n = l.len() as u32;
        let CE::Var(g) = self.c.at(f) else { return None };
        let g = match self.alias.get(&g) {
            Some(Atom::Var(w) | Atom::Static(w)) => *w,
            Some(_) => return None,
            None => g,
        };
        let (_, arity) = *self.known.get(&g)?;
        (arity > n).then(|| arity - n)
    }

    fn expr(&mut self, e: E) -> Stg {
        let e = self.strip(e);
        match self.c.at(e) {
            CE::Var(v) => {
                let a = self.atom(v);
                let lazy = matches!(self.c.var_rep(v), Rep::Lifted | Rep::Dict);
                if lazy && !self.is_evald(a) { Stg::Eval(a) } else { Stg::Atom(a) }
            }
            CE::Lit(l, _) => Stg::Atom(self.lit(l)),
            CE::Lam(..) => {
                let t = self.c.type_of(e);
                let v = self.new_var("f", t);
                let mut bs = Vec::new();
                self.bind(v, e, &mut bs);
                let a = self.atom(v);
                self.wrap(bs, Stg::Atom(a))
            }
            CE::Con(k, _, l) => {
                let mut bs = Vec::new();
                if k == self.c.ret_con {
                    let a = self.c.nth(l, 0);
                    let a = self.arg(a, &mut bs);
                    return self.wrap(bs, Stg::Atom(a));
                }
                if l.len == 0 {
                    return Stg::Atom(self.bare(k));
                }
                let args = self.con_args(k, l, &mut bs);
                if args.iter().all(|a| self.fixed(*a)) {
                    let t = self.c.type_of(e);
                    let v = self.new_var("k", t);
                    self.evald[v.0 as usize] = true;
                    self.statics.push((v, Static::Con(k, args)));
                    self.alias.insert(v, Atom::Static(v));
                    return self.wrap(bs, Stg::Atom(Atom::Static(v)));
                }
                self.wrap(bs, Stg::Con(k, args))
            }
            CE::Prim(p, _, l) => self.prim(p, l),
            CE::App(..) => {
                if self.partial(e).is_some() {
                    let t = self.c.type_of(e);
                    let v = self.new_var("p", t);
                    let mut bs = Vec::new();
                    self.bind(v, e, &mut bs);
                    let a = self.atom(v);
                    return self.wrap(bs, Stg::Atom(a));
                }
                let mut bs = Vec::new();
                let (f, l) = self.app(e).unwrap();
                let (fa, known) = match self.c.at(f) {
                    CE::Var(g) => {
                        let a = self.atom(g);
                        let k = match a {
                            Atom::Var(w) | Atom::Static(w) => self.known.get(&w).copied(),
                            _ => None,
                        };
                        (a, k)
                    }
                    _ => {
                        let t = self.c.type_of(f);
                        let s = self.expr(f);
                        let v = self.new_var("f", t);
                        self.evald[v.0 as usize] = true;
                        bs.push(Bind::Eval(v, s));
                        (self.atom(v), None)
                    }
                };
                let mut args: Vec<Atom> = l.into_iter().map(|a| self.arg(a, &mut bs)).collect();
                let s = match known {
                    Some((id, n)) => {
                        let own = (!self.fixed(fa)).then_some(fa);
                        let rest = args.split_off(n as usize);
                        let call = Stg::Call(id, own, args);
                        if rest.is_empty() {
                            call
                        } else {
                            let t = self.c.tys.con(self.c.h.known.t_unit, &[]);
                            let v = self.new_var("f", t);
                            self.evald[v.0 as usize] = true;
                            bs.push(Bind::Eval(v, call));
                            Stg::Apply(self.atom(v), rest)
                        }
                    }
                    None => Stg::Apply(fa, args),
                };
                self.wrap(bs, s)
            }
            CE::Let(v, r, b) => {
                let mut bs = Vec::new();
                self.bind(v, r, &mut bs);
                let b = self.expr(b);
                self.wrap(bs, b)
            }
            CE::Rec(vs, rs, b) => self.rec(vs, rs, b),
            CE::Case(s, b, _, alts) => self.case(s, b, alts),
            CE::Join(j, vs, r, b, rec) => {
                let vs = self.c.vec(vs);
                for p in &vs {
                    if self.c.var_rep(*p) != Rep::Lifted {
                        self.evald[p.0 as usize] = true;
                    }
                }
                let r = self.expr(r);
                let b = self.expr(b);
                Stg::Join(j, vs, Box::new(r), Box::new(b), rec)
            }
            CE::Jump(j, l, _) => {
                let mut bs = Vec::new();
                let args = self.c.vec(l).into_iter().map(|a| self.arg(a, &mut bs)).collect();
                self.wrap(bs, Stg::Jump(j, args))
            }
            CE::TyApp(..) | CE::TyLam(..) => unreachable!(),
        }
    }

    /// Whether something has to be evaluated before this can be put together.
    fn computes(&mut self, k: ConId, l: List<E>) -> bool {
        if self.c.con_of(k).dict {
            // See `field`.
            return self.c.vec(l).into_iter().any(|a| {
                let t = self.c.type_of(a);
                let x = self.strip(a);
                self.c.rep(t) != Rep::Dict && self.c.strict_ty(t) && !matches!(self.c.at(x), CE::Var(_) | CE::Lit(..))
            });
        }
        self.needs(l)
    }
    fn needs(&mut self, l: List<E>) -> bool {
        self.c.vec(l).into_iter().any(|a| {
            let t = self.c.type_of(a);
            let is_dict = self.c.rep(t) == Rep::Dict;
            let x = self.strip(a);
            match self.c.at(x) {
                CE::Var(v) => {
                    let a = self.atom(v);
                    is_dict && !self.is_evald(a)
                }
                CE::Lit(..) | CE::Lam(..) => false,
                CE::Con(j, _, m) if j != self.c.ret_con => m.len > 0 && self.computes(j, m),
                CE::App(..) if self.partial(x).is_some() => {
                    let l = self.app(x).unwrap().1;
                    let l = self.c.mk(&l);
                    self.needs(l)
                }
                _ => self.c.strict_ty(t),
            }
        })
    }
    fn rec(&mut self, vs: List<V>, rs: List<E>, b: E) -> Stg {
        let vs = self.c.vec(vs);
        let rs: Vec<E> = self.c.vec(rs).into_iter().map(|r| self.strip(r)).collect();
        for (v, r) in vs.iter().zip(&rs) {
            let i = v.0 as usize;
            match self.c.at(*r) {
                CE::Lam(..) => {
                    let n = self.lam(*r).unwrap().0.len() as u32;
                    let id = self.new_code();
                    self.known.insert(*v, (id, n));
                    self.evald[i] = true;
                }
                CE::Con(_, _, l) if l.len > 0 => self.evald[i] = true,
                _ => {}
            }
        }
        // What needs a value that is not there yet has to wait, and so does what needs that.
        while let Some(v) = vs.iter().zip(&rs).find_map(|(v, r)| match self.c.at(*r) {
            CE::Con(k, _, l) if self.evald[v.0 as usize] && self.computes(k, l) => Some(*v),
            _ => None,
        }) {
            self.evald[v.0 as usize] = false;
        }
        // Arguments of constructors and applications come first; they are
        // part of the same knot.
        let mut group = Vec::new();
        for (v, r) in vs.iter().zip(&rs) {
            let mut bs = Vec::new();
            match self.c.at(*r) {
                CE::Lam(..) => {
                    let (ps, b) = self.lam(*r).unwrap();
                    let id = self.known[v].0;
                    let caps = self.code(id, *v, ps, b, false);
                    if caps.is_empty() && vs.len() == 1 {
                        self.statics.push((*v, Static::Fun(id)));
                        self.alias.insert(*v, Atom::Static(*v));
                        continue;
                    }
                    bs.push(Bind::Let(*v, Alloc::Fun(id, caps)));
                }
                CE::Con(k, _, l) if l.len > 0 && self.evald[v.0 as usize] => {
                    let lazy = std::mem::replace(&mut self.lazy, true);
                    let args = self.con_args(k, l, &mut bs);
                    self.lazy = lazy;
                    bs.push(Bind::Let(*v, Alloc::Con(k, args)));
                }
                _ => {
                    let id = self.new_code();
                    let caps = self.code(id, *v, vec![], *r, true);
                    bs.push(Bind::Let(*v, Alloc::Thunk(id, caps)));
                }
            }
            for b in bs {
                match b {
                    Bind::Let(v, a) => group.push((v, a)),
                    // An unlifted argument inside a recursive constructor.
                    Bind::Eval(..) => panic!("recursive binding needs an evaluated argument"),
                }
            }
        }
        let b = self.expr(b);
        if group.is_empty() { b } else { Stg::Let(group, Box::new(b)) }
    }

    fn case(&mut self, s: E, b: V, alts: List<mid::core::Alt>) -> Stg {
        let s = self.strip(s);
        let alts = self.c.alts(alts).to_vec();
        let scrut = self.expr(s);
        let brep = self.c.var_rep(b);
        self.evald[b.0 as usize] = true;
        // From here on the scrutinised variable is the evaluated value.
        let mut saved = None;
        let mut b = b;
        if let CE::Var(x) = self.c.at(s) {
            saved = Some((x, self.alias.get(&x).copied()));
            if let Stg::Atom(a) = scrut {
                // No evaluation, no new name.
                self.alias.insert(b, a);
                if alts[0].con == AltCon::Default {
                    return self.expr(alts[0].body);
                }
                let t = self.c.vars[b.0 as usize].ty;
                b = self.new_var("_", t);
                saved = None;
            } else {
                self.alias.insert(x, Atom::Var(b));
            }
        }
        let mut out = Vec::new();
        let mut default = None;
        if brep == Rep::Ret {
            // The value of `Ret# x` is `x` itself.
            let a = alts[0];
            if a.con != AltCon::Default {
                let x = self.c.nth(a.vars, 0);
                self.evald[x.0 as usize] = !matches!(self.c.var_rep(x), Rep::Lifted | Rep::Dict);
                self.alias.insert(b, Atom::Var(x));
                b = x;
            }
            default = Some(Box::new(self.expr(a.body)));
        } else {
            for a in alts {
                let vs = self.c.vec(a.vars);
                if let AltCon::Con(k) = a.con {
                    let strict = self.c.con_of(k).strict.clone();
                    for (v, s) in vs.iter().zip(strict) {
                        let r = self.c.var_rep(*v);
                        self.evald[v.0 as usize] = s || !matches!(r, Rep::Lifted | Rep::Dict);
                    }
                }
                let body = self.expr(a.body);
                if a.con == AltCon::Default {
                    default = Some(Box::new(body));
                } else {
                    let vars = vs.iter().map(|v| self.used[v.0 as usize].then_some(*v)).collect();
                    out.push(Alt { con: a.con, vars, body });
                }
            }
        }
        if let Some((x, old)) = saved {
            match old {
                Some(a) => self.alias.insert(x, a),
                None => self.alias.remove(&x),
            };
        }
        Stg::Case(Box::new(scrut), b, out, default)
    }

    fn kind(&self, t: Ty) -> Kind {
        match self.c.tys.node(t) {
            TyNode::Con(c, _) if c == self.c.h.known.float_h => Kind::Float,
            _ if self.c.rep(t) == Rep::Double => Kind::Double,
            _ => Kind::Int,
        }
    }
    fn prim(&mut self, p: mid::core::PrimId, l: List<E>) -> Stg {
        let mut bs = Vec::new();
        let op = self.c.prims[p.0 as usize].op;
        let es = self.c.vec(l);
        let args: Vec<Atom> = es.iter().map(|a| self.arg(*a, &mut bs)).collect();
        let s = match op {
            Op::C(i) => {
                // World tokens are not passed.
                let mut t = self.c.prims[p.0 as usize].ty;
                if let TyNode::Forall(_, _, b) = self.c.tys.node(t) {
                    t = b;
                }
                let mut out = Vec::new();
                for a in args {
                    let (x, r) = self.c.as_fun(t).unwrap();
                    t = r;
                    if !matches!(self.c.tys.node(x), TyNode::Con(c, _) if c == self.c.h.known.world) {
                        out.push((a, self.kind(x)));
                    }
                }
                if self.c.rep(t) == Rep::Ret {
                    let TyNode::Con(_, l) = self.c.tys.node(t) else { unreachable!() };
                    t = self.c.tys.vec(l)[0];
                }
                Stg::CCall(i, out, self.kind(t))
            }
            Op::UnsafeCoerce => {
                let lifted = {
                    let t = self.c.type_of(es[0]);
                    self.c.rep(t) == Rep::Lifted
                };
                if lifted && !self.is_evald(args[0]) { Stg::Eval(args[0]) } else { Stg::Atom(args[0]) }
            }
            Op::Cast | Op::FloatToDouble => Stg::Atom(args[0]),
            Op::World => Stg::Atom(Atom::Int(0)),
            _ => Stg::Prim(op, args),
        };
        self.wrap(bs, s)
    }
}

/// Free variables of a body, in order of first use.
struct Free {
    bound: Vec<V>,
    out: Vec<V>,
}
impl Free {
    fn v(&mut self, v: V) {
        if !self.bound.contains(&v) && !self.out.contains(&v) {
            self.out.push(v);
        }
    }
    fn atoms(&mut self, l: &[Atom]) {
        for a in l {
            if let Atom::Var(v) = a {
                self.v(*v);
            }
        }
    }
    fn go(&mut self, s: &Stg) {
        let n = self.bound.len();
        match s {
            Stg::Atom(a) | Stg::Eval(a) => self.atoms(&[*a]),
            Stg::Con(_, l) | Stg::Prim(_, l) | Stg::Jump(_, l) => self.atoms(l),
            Stg::CCall(_, l, _) => l.iter().for_each(|a| self.atoms(&[a.0])),
            Stg::Call(_, f, l) => {
                if let Some(f) = f {
                    self.atoms(&[*f]);
                }
                self.atoms(l);
            }
            Stg::Apply(f, l) => {
                self.atoms(&[*f]);
                self.atoms(l);
            }
            Stg::Let(bs, b) => {
                self.bound.extend(bs.iter().map(|b| b.0));
                for (_, a) in bs {
                    match a {
                        Alloc::Con(_, l) => self.atoms(l),
                        Alloc::Fun(_, l) | Alloc::Thunk(_, l) => l.iter().for_each(|v| self.v(*v)),
                        Alloc::Pap(f, _, l) => {
                            self.atoms(&[*f]);
                            self.atoms(l);
                        }
                    }
                }
                self.go(b);
            }
            Stg::Case(s, b, alts, d) => {
                self.go(s);
                self.bound.push(*b);
                for a in alts {
                    let m = self.bound.len();
                    self.bound.extend(a.vars.iter().flatten());
                    self.go(&a.body);
                    self.bound.truncate(m);
                }
                if let Some(d) = d {
                    self.go(d);
                }
            }
            Stg::Join(_, vs, r, b, _) => {
                self.bound.extend(vs);
                self.go(r);
                self.bound.truncate(n);
                self.go(b);
            }
        }
        self.bound.truncate(n);
    }
}

// ----- text -----

pub fn dump(p: &Program, only: impl Fn(V) -> bool) -> String {
    let mut d = Dump { p, ids: FxMap::default(), used: FxMap::default(), out: String::new() };
    let mut show = vec![false; p.codes.len()];
    for (v, s) in &p.statics {
        if only(*v) {
            d.ids.clear();
            d.used.clear();
            d.fixed(*v, s, &mut show);
        }
    }
    d.out
}
struct Dump<'a> {
    p: &'a Program,
    ids: FxMap<V, u32>,
    used: FxMap<&'a str, u32>,
    out: String,
}
impl Dump<'_> {
    fn fixed(&mut self, v: V, s: &Static, _show: &mut [bool]) {
        let n = self.v(v);
        match s {
            Static::Con(k, l) => {
                let l = self.atoms(l);
                writeln!(self.out, "{n} = {}{l}\n", self.p.cons[k.0 as usize].name).unwrap();
            }
            Static::Fun(c) | Static::Caf(c) => {
                write!(self.out, "{n} = ").unwrap();
                self.code(*c, 0);
                self.out.push_str("\n\n");
            }
        }
    }
    fn code(&mut self, c: u32, ind: usize) {
        let c = &self.p.codes[c as usize];
        self.out.push_str(if c.thunk { "thunk" } else { "fun" });
        for v in &c.params {
            let n = self.v(*v);
            write!(self.out, " {n}{}", if self.p.double[v.0 as usize] { "##" } else { "" }).unwrap();
        }
        if !c.captures.is_empty() {
            let l: Vec<String> = c.captures.iter().map(|v| self.v(*v)).collect();
            write!(self.out, " [{}]", l.join(" ")).unwrap();
        }
        self.out.push_str(" ->");
        self.nl(ind + 1);
        self.s(&c.body, ind + 1);
    }
    fn v(&mut self, v: V) -> String {
        let p = self.p;
        let name = &p.names[v.0 as usize][..];
        let used = &mut self.used;
        let n = *self.ids.entry(v).or_insert_with(|| {
            let n = used.entry(name).or_default();
            *n += 1;
            *n - 1
        });
        if n == 0 { name.to_string() } else { format!("{name}_{n}") }
    }
    fn a(&mut self, a: Atom) -> String {
        match a {
            Atom::Var(v) | Atom::Static(v) => self.v(v),
            Atom::Int(n) => format!("{n}#"),
            Atom::Double(b) => format!("{:?}##", f64::from_bits(b)),
            Atom::Str(i) => format!("{:?}#", String::from_utf8_lossy(&self.p.strs[i as usize])),
            Atom::Nullary(k) => self.p.cons[k.0 as usize].name.clone(),
        }
    }
    fn atoms(&mut self, l: &[Atom]) -> String {
        l.iter().map(|a| " ".to_string() + &self.a(*a)).collect()
    }
    fn nl(&mut self, ind: usize) {
        self.out.push('\n');
        self.out.extend(std::iter::repeat_n("  ", ind));
    }
    fn s(&mut self, s: &Stg, ind: usize) {
        match s {
            Stg::Atom(a) => {
                let a = self.a(*a);
                self.out.push_str(&a);
            }
            Stg::Eval(a) => {
                let a = self.a(*a);
                write!(self.out, "eval {a}").unwrap();
            }
            Stg::Con(k, l) => {
                let l = self.atoms(l);
                write!(self.out, "{}{l}", self.p.cons[k.0 as usize].name).unwrap();
            }
            Stg::Prim(op, l) => {
                let l = self.atoms(l);
                write!(self.out, "{op:?}{l}").unwrap();
            }
            Stg::CCall(f, l, _) => {
                let l: Vec<Atom> = l.iter().map(|a| a.0).collect();
                let l = self.atoms(&l);
                write!(self.out, "ccall {}{l}", self.p.cfuns[*f as usize]).unwrap();
            }
            Stg::Call(c, _, l) => {
                let n = self.v(self.p.codes[*c as usize].me);
                let l = self.atoms(l);
                write!(self.out, "call {n}{l}").unwrap();
            }
            Stg::Apply(f, l) => {
                let f = self.a(*f);
                let l = self.atoms(l);
                write!(self.out, "apply {f}{l}").unwrap();
            }
            Stg::Let(bs, b) => {
                for (i, (v, a)) in bs.iter().enumerate() {
                    let n = self.v(*v);
                    write!(self.out, "{} {n} = ", if i == 0 { "let" } else { "and" }).unwrap();
                    match a {
                        Alloc::Con(k, l) => {
                            let l = self.atoms(l);
                            write!(self.out, "{}{l}", self.p.cons[k.0 as usize].name).unwrap();
                        }
                        Alloc::Fun(c, _) | Alloc::Thunk(c, _) => self.code(*c, ind),
                        Alloc::Pap(f, n, l) => {
                            let f = self.a(*f);
                            let l = self.atoms(l);
                            write!(self.out, "partial/{n} {f}{l}").unwrap();
                        }
                    }
                    self.nl(ind);
                }
                self.s(b, ind);
            }
            Stg::Case(s, v, alts, d) => {
                self.out.push_str("case ");
                self.s(s, ind + 1);
                let n = self.v(*v);
                write!(self.out, " of {n}").unwrap();
                if let (true, Some(d)) = (alts.is_empty(), d) {
                    self.out.push_str(" ->");
                    self.nl(ind);
                    return self.s(d, ind);
                }
                for a in alts {
                    self.nl(ind + 1);
                    match a.con {
                        AltCon::Con(k) => self.out.push_str(&self.p.cons[k.0 as usize].name),
                        AltCon::Lit(Lit::Int(n)) => write!(self.out, "{n}#").unwrap(),
                        AltCon::Lit(l) => write!(self.out, "{l:?}").unwrap(),
                        AltCon::Default => unreachable!(),
                    }
                    for v in &a.vars {
                        let n = v.map_or("_".into(), |v| self.v(v));
                        write!(self.out, " {n}").unwrap();
                    }
                    self.out.push_str(" ->");
                    self.nl(ind + 2);
                    self.s(&a.body, ind + 2);
                }
                if let Some(d) = d {
                    self.nl(ind + 1);
                    self.out.push_str("_ ->");
                    self.nl(ind + 2);
                    self.s(d, ind + 2);
                }
            }
            Stg::Join(j, vs, r, b, rec) => {
                let n = self.v(*j);
                write!(self.out, "join{} {n}", if *rec { "rec" } else { "" }).unwrap();
                for v in vs {
                    let n = self.v(*v);
                    write!(self.out, " {n}").unwrap();
                }
                self.out.push_str(" =");
                self.nl(ind + 1);
                self.s(r, ind + 1);
                self.nl(ind);
                self.s(b, ind);
            }
            Stg::Jump(j, l) => {
                let n = self.v(*j);
                let l = self.atoms(l);
                write!(self.out, "jump {n}{l}").unwrap();
            }
        }
    }
}
