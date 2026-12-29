//! Readable HIR dump. Locals carry a number that makes them unique, counted
//! from the first variable of the dumped module so that snapshots stay stable.
use crate::hir::*;
use syntax::ast::List;
use syntax::dump::lit_text;
use syntax::intern::{Interner, Sym};

pub struct HirDump<'a> {
    pub h: &'a Hir,
    pub names: &'a Interner,
    pub out: String,
    ind: usize,
    first: u32,
}

/// Dumps the declarations of one module.
pub fn dump(h: &Hir, names: &Interner, m: ModId) -> String {
    let first = h.vars.iter().position(|v| v.module == m).unwrap_or(0) as u32;
    let mut d = HirDump { h, names, out: String::new(), ind: 0, first };
    for (i, t) in h.tycons.iter().enumerate().filter(|(_, t)| t.module == m) {
        d.tycon(TyConId(i as u32), t);
    }
    for c in h.classes.iter().filter(|c| c.module == m) {
        d.p("class ");
        d.ctx(&c.supers);
        d.sym(c.name);
        for v in &c.vars {
            d.p(" ");
            d.sym(*v);
        }
        d.ind = 1;
        for (i, v) in c.methods.iter().enumerate() {
            d.nl();
            d.var(*v);
            d.p(" :: ");
            d.ty(c.sigs[i], 0);
        }
        for b in c.defaults.iter().flatten() {
            d.nl();
            d.bind(*b);
        }
        d.ind = 0;
        d.p("\n");
    }
    for g in &h.top {
        if h.parts(*g).iter().flatten().any(|b| h.bind(*b).module == m) {
            d.group(*g);
            d.p("\n");
        }
    }
    for i in h.insts.iter().filter(|i| i.module == m && i.class.some().is_some()) {
        d.p(if i.infer_ctx { "derived instance " } else { "instance " });
        d.ctx(&i.ctx);
        d.sym(h.class(i.class).name);
        for t in &i.args {
            d.p(" ");
            d.ty(*t, 2);
        }
        d.ind = 1;
        for b in i.methods.iter().flatten() {
            d.nl();
            d.bind(*b);
        }
        d.ind = 0;
        d.p("\n");
    }
    d.out
}

impl HirDump<'_> {
    fn p(&mut self, s: &str) {
        self.out += s;
    }
    fn nl(&mut self) {
        self.out.push('\n');
        self.out += &"  ".repeat(self.ind);
    }
    fn sym(&mut self, s: Sym) {
        self.out += self.names.str(s);
    }
    fn var(&mut self, v: VarId) {
        if v == VarId::NONE {
            return self.p("<error>");
        }
        let x = self.h.var(v);
        self.sym(x.name);
        if x.kind == VarKind::Local {
            self.out += &format!("_{}", v.0.wrapping_sub(self.first));
        }
    }
    fn ctx(&mut self, c: &[TId]) {
        for t in c {
            self.ty(*t, 1);
            self.p(" => ");
        }
    }
    fn tycon(&mut self, id: TyConId, t: &TyCon) {
        self.p(if t.synonym.is_some() {
            "type "
        } else if t.newtype {
            "newtype "
        } else {
            "data "
        });
        self.sym(self.h.tycon(id).name);
        for v in &t.vars {
            self.p(" ");
            self.sym(*v);
        }
        if let Some(s) = t.synonym {
            self.p(" = ");
            self.ty(s, 0);
        }
        self.ind = 1;
        for c in &t.cons {
            let c = self.h.con(*c);
            self.nl();
            self.sym(c.name);
            for v in &c.ex_vars {
                self.p(" @");
                self.sym(*v);
            }
            self.ctx(&c.ctx);
            for (i, a) in c.args.iter().enumerate() {
                self.p(if c.strict[i] { " !" } else { " " });
                self.ty(*a, 2);
            }
            if let Some(r) = c.result {
                self.p(" -> ");
                self.ty(r, 0);
            }
        }
        self.ind = 0;
        self.p("\n");
    }

    pub fn ty(&mut self, t: TId, prec: u32) {
        let open = |d: &mut Self, p: u32| {
            if prec > p {
                d.p("(");
            }
        };
        let close = |d: &mut Self, p: u32| {
            if prec > p {
                d.p(")");
            }
        };
        match self.h.tys[t.0 as usize] {
            HTy::Var(s) => self.sym(s),
            HTy::Con(c) => self.sym(self.h.tycon(c).name),
            HTy::Class(c) => self.sym(self.h.class(c).name),
            HTy::Star => self.p("*"),
            HTy::Hole => self.p("_"),
            HTy::App(f, l) => {
                open(self, 1);
                self.ty(f, 1);
                for a in self.h.list(l) {
                    self.p(" ");
                    self.ty(a, 2);
                }
                close(self, 1);
            }
            HTy::Fun(a, b) => {
                open(self, 0);
                self.ty(a, 1);
                self.p(" -> ");
                self.ty(b, 0);
                close(self, 0);
            }
            HTy::Forall(vs, t) => {
                open(self, 0);
                self.p("forall");
                for v in self.h.list(vs) {
                    self.p(" ");
                    self.sym(v);
                }
                self.p(". ");
                self.ty(t, 0);
                close(self, 0);
            }
            HTy::Qual(c, t) => {
                open(self, 0);
                let c: Vec<TId> = self.h.list(c).collect();
                self.ctx(&c);
                self.ty(t, 0);
                close(self, 0);
            }
            HTy::Equal(a, b) => {
                self.ty(a, 1);
                self.p(" ~ ");
                self.ty(b, 1);
            }
        }
    }

    fn group(&mut self, g: GroupId) {
        let gr = self.h.group(g);
        let parts = self.h.parts(g);
        if gr.rec {
            self.p("rec ");
        }
        self.ind += gr.rec as usize;
        let mut first = !gr.rec;
        for part in &parts {
            for b in part {
                if !first {
                    self.nl();
                }
                first = false;
                self.bind(*b);
            }
        }
        self.ind -= gr.rec as usize;
    }
    fn groups(&mut self, l: List<GroupId>) {
        self.ind += 1;
        for g in self.h.list(l) {
            self.nl();
            self.group(g);
        }
        self.ind -= 1;
    }
    pub fn bind(&mut self, b: BindId) {
        match self.h.bind(b).kind {
            BindKind::Fun(v, ms) => {
                if let Some(t) = self.h.sigs.get(&v) {
                    self.var(v);
                    self.p(" :: ");
                    self.ty(*t, 0);
                    self.nl();
                }
                for (i, m) in self.h.list(ms).enumerate() {
                    if i > 0 {
                        self.nl();
                    }
                    self.var(v);
                    self.mtch(m, " =");
                }
            }
            BindKind::Pat(p, r) => {
                self.pat(p);
                self.rhs(r, " =");
            }
        }
    }
    fn mtch(&mut self, m: MatchId, sep: &str) {
        let m = self.h.matches[m.0 as usize];
        for p in self.h.list(m.pats) {
            self.p(" ");
            self.pat(p);
        }
        self.rhs(m.rhs, sep);
    }
    fn rhs(&mut self, r: RId, sep: &str) {
        let r = self.h.rhss[r.0 as usize];
        self.ind += 1;
        for (g, e) in self.h.guards(r) {
            if !g.is_empty() {
                self.nl();
                self.p("|");
            }
            for s in self.h.list(g) {
                self.p(" ");
                match self.h.stmts[s.0 as usize] {
                    HStmt::Bind(p, e) => {
                        self.pat(p);
                        self.p(" <- ");
                        self.expr(e);
                    }
                    HStmt::Let(gs) => {
                        self.p("let");
                        self.groups(gs);
                    }
                    HStmt::Guard(e) => self.expr(e),
                }
            }
            self.p(sep);
            self.p(" ");
            self.expr(e);
        }
        if !r.wheres.is_empty() {
            self.nl();
            self.p("where");
            self.groups(r.wheres);
        }
        self.ind -= 1;
    }

    pub fn pat(&mut self, p: PId) {
        match self.h.pats[p.0 as usize] {
            HPat::Wild => self.p("_"),
            HPat::Var(v) => self.var(v),
            HPat::Lit(l, neg) => {
                if neg {
                    self.p("-");
                }
                let s = lit_text(&self.h.lits[l as usize], self.names);
                self.p(&s);
            }
            HPat::Con(c, l) => {
                if !l.is_empty() {
                    self.p("(");
                }
                self.sym(self.h.con(c).name);
                for p in self.h.list(l) {
                    self.p(" ");
                    self.pat(p);
                }
                if !l.is_empty() {
                    self.p(")");
                }
            }
            HPat::As(v, p) => {
                self.var(v);
                self.p("@");
                self.pat(p);
            }
            HPat::Lazy(p) => {
                self.p("~");
                self.pat(p);
            }
            HPat::Bang(p) => {
                self.p("!");
                self.pat(p);
            }
            HPat::Sig(p, t) => {
                self.p("(");
                self.pat(p);
                self.p(" :: ");
                self.ty(t, 0);
                self.p(")");
            }
            HPat::View(e, p) => {
                self.p("(");
                self.expr(e);
                self.p(" -> ");
                self.pat(p);
                self.p(")");
            }
        }
    }

    pub fn expr(&mut self, e: EId) {
        match self.h.exprs[e.0 as usize] {
            HExpr::Var(v) => return self.var(v),
            HExpr::Con(c) => return self.sym(self.h.con(c).name),
            HExpr::Lit(l) => {
                let s = lit_text(&self.h.lits[l as usize], self.names);
                return self.p(&s);
            }
            HExpr::App(f, l) => {
                self.p("(");
                self.expr(f);
                for a in self.h.list(l) {
                    self.p(" ");
                    self.expr(a);
                }
            }
            HExpr::Lam(ps, b) => {
                self.p("(\\");
                for p in self.h.list(ps) {
                    self.pat(p);
                    self.p(" ");
                }
                self.p("-> ");
                self.expr(b);
            }
            HExpr::Let(gs, b) => {
                self.p("(let");
                self.groups(gs);
                self.nl();
                self.p("in ");
                self.expr(b);
            }
            HExpr::If(c, t, f) => {
                self.p("(if ");
                self.expr(c);
                self.p(" ");
                self.expr(t);
                self.p(" ");
                self.expr(f);
            }
            HExpr::Case(s, ms) => {
                self.p("(case ");
                self.expr(s);
                self.p(" of");
                self.ind += 1;
                for m in self.h.list(ms) {
                    self.nl();
                    self.p("|");
                    self.mtch(m, " ->");
                }
                self.ind -= 1;
            }
            HExpr::Guarded(r) => {
                self.p("(if");
                self.rhs(r, " ->");
            }
            HExpr::Sig(e, t) => {
                self.p("(");
                self.expr(e);
                self.p(" :: ");
                self.ty(t, 0);
            }
            HExpr::TyApp(e, t) => {
                self.p("(");
                self.expr(e);
                self.p(" @");
                self.ty(t, 2);
            }
        }
        self.p(")");
    }
}
