//! Readable text for Core. Variables that share a name get a number in order
//! of appearance, so output does not depend on ids.
use crate::core::*;
use front::types::*;
use std::fmt::Write;
use syntax::ast::List;
use syntax::intern::{FxMap, Sym};

pub fn dump(c: &Core, only: impl Fn(V) -> bool) -> String {
    let mut d = Dump { c, out: String::new(), ids: FxMap::default(), used: FxMap::default(), t: TyPrinter::new(&c.tys, c.h, c.names) };
    for (v, e) in &c.tops {
        if only(*v) {
            d.t = TyPrinter::new(&c.tys, c.h, c.names);
            let ty = d.t.show(c.vars[v.0 as usize].ty);
            let n = d.v(*v);
            write!(d.out, "{n} :: {ty}\n{n} = ").unwrap();
            d.e(*e, 1, 0);
            d.out.push_str("\n\n");
        }
    }
    d.out
}

struct Dump<'a> {
    c: &'a Core<'a>,
    out: String,
    ids: FxMap<V, u32>,
    used: FxMap<Sym, u32>,
    t: TyPrinter<'a>,
}

impl Dump<'_> {
    fn v(&mut self, v: V) -> String {
        let name = self.c.vars[v.0 as usize].name;
        let used = &mut self.used;
        let n = *self.ids.entry(v).or_insert_with(|| {
            let n = used.entry(name).or_default();
            *n += 1;
            *n - 1
        });
        let s = self.c.names.str(name);
        if n == 0 { s.to_string() } else { format!("{s}_{n}") }
    }
    fn nl(&mut self, ind: usize) {
        self.out.push('\n');
        self.out.extend(std::iter::repeat_n("  ", ind));
    }
    fn lit(&mut self, l: Lit) {
        match l {
            Lit::Int(n) => write!(self.out, "{n}#"),
            Lit::Double(b) => write!(self.out, "{:?}##", f64::from_bits(b)),
            Lit::Str(i) => write!(self.out, "{:?}#", String::from_utf8_lossy(&self.c.strs[i as usize])),
        }
        .unwrap()
    }
    fn args(&mut self, l: List<E>, ind: usize) {
        for x in self.c.vec(l) {
            self.out.push(' ');
            self.e(x, ind, 2);
        }
    }
    fn tys(&mut self, l: List<Ty>) {
        for t in self.c.vec(l) {
            let s = self.t.go(t, 2);
            write!(self.out, " @{s}").unwrap();
        }
    }
    fn binder(&mut self, v: V) {
        let n = self.v(v);
        let t = self.t.show(self.c.vars[v.0 as usize].ty);
        write!(self.out, "({n} :: {t})").unwrap();
    }
    fn binders(&mut self, l: List<V>) {
        for v in self.c.vec(l) {
            self.out.push(' ');
            self.binder(v);
        }
    }
    /// `prec`: 0 anywhere, 1 function position, 2 argument.
    fn e(&mut self, e: E, ind: usize, prec: u32) {
        let c = self.c;
        let node = c.at(e);
        let own = match node {
            CE::Var(_) | CE::Lit(..) => 2,
            CE::Con(_, t, a) | CE::Prim(_, t, a) if t.len + a.len == 0 => 2,
            CE::App(..) | CE::TyApp(..) | CE::Con(..) | CE::Prim(..) => 1,
            _ => 0,
        };
        let par = own < prec;
        if par {
            self.out.push('(');
        }
        match node {
            CE::Var(v) => {
                let n = self.v(v);
                self.out.push_str(&n);
            }
            CE::Lit(l, _) => self.lit(l),
            CE::App(f, l) => {
                self.e(f, ind, 1);
                self.args(l, ind);
            }
            CE::TyApp(f, l) => {
                self.e(f, ind, 1);
                self.tys(l);
            }
            CE::Lam(vs, b) => {
                self.out.push('\\');
                self.binders(vs);
                self.out.push_str(" ->");
                self.nl(ind);
                self.e(b, ind, 0);
            }
            CE::TyLam(vs, b) => {
                self.out.push_str("/\\");
                for v in c.vec(vs) {
                    let s = self.t.tv(v);
                    self.out.push(' ');
                    self.out.push_str(&s);
                }
                self.out.push_str(" -> ");
                self.e(b, ind, 0);
            }
            CE::Con(k, t, l) => {
                self.out.push_str(c.names.str(c.con_of(k).name));
                self.tys(t);
                self.args(l, ind);
            }
            CE::Prim(p, t, l) => {
                self.out.push_str(c.names.str(c.prims[p.0 as usize].name));
                self.tys(t);
                self.args(l, ind);
            }
            CE::Let(v, r, b) => {
                self.out.push_str("let ");
                self.bind(v, r, ind);
                self.nl(ind);
                self.e(b, ind, 0);
            }
            CE::Rec(vs, rs, b) => {
                self.out.push_str("letrec ");
                for (i, (v, r)) in c.vec(vs).into_iter().zip(c.vec(rs)).enumerate() {
                    if i > 0 {
                        self.nl(ind);
                        self.out.push_str("and ");
                    }
                    self.bind(v, r, ind);
                }
                self.nl(ind);
                self.e(b, ind, 0);
            }
            CE::Case(s, b, _, alts) => {
                self.out.push_str("case ");
                self.e(s, ind, 0);
                self.out.push_str(" of ");
                let n = self.v(b);
                self.out.push_str(&n);
                for a in c.alts(alts).to_vec() {
                    self.nl(ind + 1);
                    match a.con {
                        AltCon::Default => self.out.push('_'),
                        AltCon::Lit(l) => self.lit(l),
                        AltCon::Con(k) => self.out.push_str(c.names.str(c.con_of(k).name)),
                    }
                    for v in c.vec(a.tvs) {
                        let s = self.t.tv(v);
                        write!(self.out, " @{s}").unwrap();
                    }
                    self.binders(a.vars);
                    self.out.push_str(" -> ");
                    if self.big(a.body) {
                        self.nl(ind + 2);
                    }
                    self.e(a.body, ind + 2, 0);
                }
            }
            CE::Join(j, vs, r, b, rec) => {
                let n = self.v(j);
                write!(self.out, "join{} {n}", if rec { "rec" } else { "" }).unwrap();
                self.binders(vs);
                self.out.push_str(" =");
                self.nl(ind + 1);
                self.e(r, ind + 1, 0);
                self.nl(ind);
                self.e(b, ind, 0);
            }
            CE::Jump(j, l, _) => {
                let n = self.v(j);
                write!(self.out, "jump {n}").unwrap();
                self.args(l, ind);
            }
        }
        if par {
            self.out.push(')');
        }
    }
    fn big(&self, e: E) -> bool {
        matches!(self.c.at(e), CE::Let(..) | CE::Rec(..) | CE::Case(..) | CE::Join(..))
    }
    fn bind(&mut self, v: V, r: E, ind: usize) {
        self.binder(v);
        self.out.push_str(" = ");
        if self.big(r) {
            self.nl(ind + 1);
        }
        self.e(r, ind + 1, 0);
    }
}
