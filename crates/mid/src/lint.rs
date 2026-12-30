//! Checks Core after a pass: every variable is in scope, jumps go to live join
//! points, and types agree up to newtype unfolding. Under a GADT alternative,
//! whose equalities Core does not record, types are taken on trust.
use crate::core::*;
use front::types::*;
use syntax::ast::List;

struct Lint<'a, 'b> {
    c: &'a mut Core<'b>,
    /// 0 unbound, 1 variable, 2 join point.
    scope: Vec<u8>,
    trust: u32,
    top: V,
    errors: Vec<String>,
}

pub fn lint(c: &mut Core) -> Vec<String> {
    let n = c.vars.len();
    let mut l = Lint { c, scope: vec![0; n], trust: 0, top: V::NONE, errors: vec![] };
    let tops = l.c.tops.clone();
    for (v, _) in &tops {
        if l.scope[v.0 as usize] != 0 {
            l.err(format!("top-level `{}' is defined twice", l.name(*v)));
        }
        l.scope[v.0 as usize] = 1;
    }
    for x in &l.c.ext {
        l.scope[x.v.0 as usize] = 1;
    }
    for (v, e) in tops {
        l.top = v;
        let t = l.expr(e, &[]);
        let want = l.ty(v);
        l.same(want, t, || format!("definition of `{}'", ""));
    }
    l.errors
}

impl Lint<'_, '_> {
    fn name(&self, v: V) -> String {
        format!("{}#{}", self.c.names.str(self.c.vars[v.0 as usize].name), v.0)
    }
    fn err(&mut self, m: String) {
        let top = if self.top == V::NONE { String::new() } else { self.name(self.top) };
        self.errors.push(format!("in {top}: {m}"));
    }
    fn ty(&self, v: V) -> Ty {
        self.c.vars[v.0 as usize].ty
    }
    fn show(&self, t: Ty) -> String {
        TyPrinter::new(&self.c.tys, self.c.h, self.c.names).show(t)
    }
    fn proof(&self, e: E) -> bool {
        let CE::Case(_, _, _, alts) = self.c.at(e) else { return false };
        matches!(self.c.alts[alts.start as usize].con, AltCon::Con(k) if self.c.con_of(k).gadt)
    }
    fn same(&mut self, want: Ty, got: Ty, what: impl FnOnce() -> String) {
        if self.trust == 0 && !self.eq(want, got, 0) {
            let m = format!("{}: expected {}, found {}", what(), self.show(want), self.show(got));
            self.err(m);
        }
    }
    fn eq(&mut self, a: Ty, b: Ty, depth: u32) -> bool {
        // Recursive newtypes: equal as far as we looked.
        if a == b || depth > 60 {
            return true;
        }
        let (a1, b1) = (self.c.expose(a), self.c.expose(b));
        if a1 != a || b1 != b {
            if let (TyNode::Con(c, _), TyNode::Con(d, _)) = (self.c.tys.node(a), self.c.tys.node(b)) {
                if c == d && self.eq_node(a, b, depth) {
                    return true;
                }
            }
            return self.eq(a1, b1, depth + 1);
        }
        self.eq_node(a, b, depth)
    }
    fn eq_node(&mut self, a: Ty, b: Ty, depth: u32) -> bool {
        let list = |s: &mut Self, xs: List<Ty>, ys: List<Ty>| {
            xs.len == ys.len && {
                let (xs, ys) = (s.c.tys.vec(xs), s.c.tys.vec(ys));
                xs.into_iter().zip(ys).all(|(x, y)| s.eq(x, y, depth + 1))
            }
        };
        if self.loose(a) || self.loose(b) {
            return true;
        }
        match (self.c.tys.node(a), self.c.tys.node(b)) {
            (TyNode::Con(c, xs), TyNode::Con(d, ys)) => c == d && list(self, xs, ys),
            (TyNode::Dict(c, xs), TyNode::Dict(d, ys)) => c == d && list(self, xs, ys),
            (TyNode::App(f, x), TyNode::App(g, y)) => self.eq(f, g, depth + 1) && self.eq(x, y, depth + 1),
            (TyNode::Forall(vs, _, x), TyNode::Forall(ws, _, y)) => {
                vs.len == ws.len && {
                    let vs: Vec<Ty> = self.c.tys.vec(vs).into_iter().map(|v| self.c.tys.var(v)).collect();
                    let s: Vec<(TvId, Ty)> = self.c.tys.list(ws).zip(vs).collect();
                    let y = self.c.tys.subst(y, &s);
                    self.eq(x, y, depth + 1)
                }
            }
            (TyNode::Con(c, l), _) if c == self.c.h.known.ev_h => {
                let p = self.c.tys.nth(l, 0);
                self.eq(p, b, depth + 1)
            }
            (_, TyNode::Con(c, l)) if c == self.c.h.known.ev_h => {
                let p = self.c.tys.nth(l, 0);
                self.eq(a, p, depth + 1)
            }
            // Stuck families may be equal by a context.
            (x, y) => matches!(x, TyNode::Fam(..)) || matches!(y, TyNode::Fam(..)),
        }
    }
    /// Can it be any type, or anything applied to something?
    fn loose(&self, t: Ty) -> bool {
        match self.c.tys.node(t) {
            TyNode::Var(v) => self.c.tys.is_loose(v),
            TyNode::App(f, _) => self.loose(f) || matches!(self.c.tys.node(f), TyNode::Fam(..)),
            _ => false,
        }
    }
    fn bind(&mut self, v: V, kind: u8) {
        if self.scope[v.0 as usize] != 0 {
            let m = format!("`{}' is bound twice", self.name(v));
            self.err(m);
        }
        self.scope[v.0 as usize] = kind;
    }
    fn unbind(&mut self, v: V) {
        self.scope[v.0 as usize] = 0;
    }

    /// `joins`: join points that may be jumped to from here.
    fn expr(&mut self, e: E, joins: &[V]) -> Ty {
        match self.c.at(e) {
            CE::Var(v) => {
                if self.scope[v.0 as usize] != 1 {
                    let m = format!("`{}' is not in scope", self.name(v));
                    self.err(m);
                }
                self.ty(v)
            }
            CE::Lit(_, t) => t,
            CE::App(f, l) => {
                let ft = self.expr(f, &[]);
                self.args(ft, l, "argument")
            }
            CE::TyApp(f, l) => {
                let t = self.expr(f, &[]);
                let args = self.c.vec(l);
                let t = self.c.expose(t);
                match self.c.tys.node(t) {
                    TyNode::Forall(vs, ..) if vs.len == l.len => {}
                    _ if self.trust > 0 || self.loose(t) => return t,
                    _ => {
                        let m = format!("type application to {} types of {}", l.len, self.show(t));
                        self.err(m);
                    }
                }
                self.c.inst_ty(t, &args)
            }
            CE::Lam(vs, b) => {
                let vs = self.c.vec(vs);
                vs.iter().for_each(|v| self.bind(*v, 1));
                let r = self.expr(b, &[]);
                vs.iter().for_each(|v| self.unbind(*v));
                let ts: Vec<Ty> = vs.iter().map(|v| self.ty(*v)).collect();
                self.c.tys.funcs(&ts, r)
            }
            CE::TyLam(vs, b) => {
                let r = self.expr(b, &[]);
                let vs = self.c.vec(vs);
                self.c.tys.forall(&vs, &[], r)
            }
            CE::Con(k, tys, l) => {
                let tys = self.c.vec(tys);
                let c = self.c.con_of(k);
                if c.fields.len() != l.len as usize || c.univ.len() + c.ex.len() != tys.len() {
                    let m = format!("constructor `{}' is not saturated", self.c.names.str(c.name));
                    self.err(m);
                }
                let gadt = self.c.con_of(k).gadt;
                self.trust += gadt as u32;
                let s = self.c.con_subst(k, &tys);
                for (i, x) in self.c.vec(l).into_iter().enumerate() {
                    let t = self.expr(x, &[]);
                    // Whoever takes it out does not evaluate it again.
                    let con = self.c.con_of(k);
                    let lazy = matches!(self.c.at(x), CE::Case(..) | CE::Let(..) | CE::Rec(..) | CE::Join(..) | CE::App(..) | CE::Prim(..));
                    if lazy && con.strict.get((i + con.strict.len()).wrapping_sub(l.len as usize)) == Some(&true) && !self.c.strict_ty(t) {
                        let m = format!("strict field {i} of `{}' has to be evaluated first", self.c.names.str(con.name));
                        self.err(m);
                    }
                    let Some(f) = self.c.con_of(k).fields.get(i).copied() else { continue };
                    let f = self.c.tys.subst(f, &s);
                    let name = self.c.con_of(k).name;
                    let name = self.c.names.str(name).to_string();
                    // The type of a match on a proof may be the one that holds
                    // inside of it.
                    if !self.proof(x) {
                        self.same(f, t, || format!("field {i} of {name}"));
                    }
                }
                self.trust -= gadt as u32;
                let r = self.c.con_of(k).result;
                self.c.tys.subst(r, &s)
            }
            CE::Prim(p, tys, l) => {
                let mut t = self.c.prims[p.0 as usize].ty;
                if tys.len > 0 {
                    let tys = self.c.vec(tys);
                    t = self.c.inst_ty(t, &tys);
                }
                let r = self.args(t, l, "primitive argument");
                if self.c.as_fun(r).is_some() && matches!(self.c.tys.node(t), TyNode::Con(..)) {
                    // A primitive may return a function only through a variable.
                    let own = self.c.prims[p.0 as usize].ty;
                    if self.arity(own) != l.len {
                        self.err("primitive is not saturated".into());
                    }
                }
                r
            }
            CE::Let(v, r, b) => {
                let t = self.expr(r, &[]);
                let want = self.ty(v);
                if self.c.strict_ty(want) && !matches!(self.c.at(r), CE::Con(..)) {
                    let m = format!("lazy binding of the unlifted `{}'", self.name(v));
                    self.err(m);
                }
                let n = self.name(v);
                self.same(want, t, || format!("binding of `{n}'"));
                self.bind(v, 1);
                let t = self.expr(b, joins);
                self.unbind(v);
                t
            }
            CE::Rec(vs, rs, b) => {
                let vs = self.c.vec(vs);
                vs.iter().for_each(|v| self.bind(*v, 1));
                for (v, r) in vs.iter().zip(self.c.vec(rs)) {
                    let t = self.expr(r, &[]);
                    let want = self.ty(*v);
                    let n = self.name(*v);
                    self.same(want, t, || format!("binding of `{n}'"));
                }
                let t = self.expr(b, joins);
                vs.iter().for_each(|v| self.unbind(*v));
                t
            }
            CE::Case(s, b, t, alts) => {
                let st = self.expr(s, &[]);
                let bt = self.ty(b);
                self.same(bt, st, || "scrutinee".into());
                self.bind(b, 1);
                for i in 0..alts.len {
                    let a = self.c.alts[(alts.start + i) as usize];
                    let vs = self.c.vec(a.vars);
                    let mut trust = 0;
                    if let AltCon::Con(k) = a.con {
                        trust = self.c.con_of(k).gadt as u32;
                        self.trust += trust;
                        // Of the variable: evidence for a family has another type.
                        let st = self.c.expose(bt);
                        let args = match self.c.tys.node(st) {
                            TyNode::Con(_, l) | TyNode::Dict(_, l) => self.c.tys.vec(l),
                            _ if self.loose(st) => vec![self.c.tys.any(); self.c.con_of(k).univ.len()],
                            _ => vec![],
                        };
                        let mut args = args;
                        args.extend(self.c.vec(a.tvs).into_iter().map(|v| self.c.tys.var(v)));
                        let s = self.c.con_subst(k, &args);
                        let c = self.c.con_of(k);
                        if c.fields.len() != vs.len() || s.len() != c.univ.len() + c.ex.len() {
                            self.err("pattern does not fit its constructor".into());
                        }
                        for (i, v) in vs.iter().enumerate() {
                            let Some(f) = self.c.con_of(k).fields.get(i).copied() else { continue };
                            let f = self.c.tys.subst(f, &s);
                            let (vt, n) = (self.ty(*v), self.name(*v));
                            self.same(f, vt, || format!("pattern variable `{n}'"));
                        }
                    }
                    vs.iter().for_each(|v| self.bind(*v, 1));
                    let at = self.expr(a.body, joins);
                    self.same(t, at, || "alternative".into());
                    vs.iter().for_each(|v| self.unbind(*v));
                    self.trust -= trust;
                }
                self.unbind(b);
                t
            }
            CE::Join(j, vs, r, b, rec) => {
                let vs = self.c.vec(vs);
                let mut inner = joins.to_vec();
                inner.push(j);
                vs.iter().for_each(|v| self.bind(*v, 1));
                if rec {
                    self.bind(j, 2);
                }
                let rt = self.expr(r, if rec { &inner } else { joins });
                vs.iter().for_each(|v| self.unbind(*v));
                if !rec {
                    self.bind(j, 2);
                }
                let t = self.expr(b, &inner);
                self.unbind(j);
                self.same(t, rt, || "join point".into());
                t
            }
            CE::Jump(j, l, t) => {
                if self.scope[j.0 as usize] != 2 || !joins.contains(&j) {
                    let m = format!("jump to `{}', which is not reachable from here", self.name(j));
                    self.err(m);
                }
                for x in self.c.vec(l) {
                    self.expr(x, &[]);
                }
                t
            }
        }
    }
    fn arity(&mut self, mut t: Ty) -> u32 {
        if let TyNode::Forall(_, _, b) = self.c.tys.node(t) {
            t = b;
        }
        let mut n = 0;
        while let Some((_, r)) = self.c.as_fun(t) {
            n += 1;
            t = r;
        }
        n
    }
    fn args(&mut self, mut t: Ty, l: List<E>, what: &str) -> Ty {
        for (i, x) in self.c.vec(l).into_iter().enumerate() {
            let xt = self.expr(x, &[]);
            match self.c.as_fun(t) {
                Some((a, r)) => {
                    self.same(a, xt, || format!("{what} {i}"));
                    t = r;
                }
                None if self.trust > 0 || self.loose(t) => return t,
                None => {
                    let m = format!("{what} {i} given to a value of type {}", self.show(t));
                    self.err(m);
                    return t;
                }
            }
        }
        t
    }
}
