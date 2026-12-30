//! Readable AST dump: S-expressions, one declaration per line, with nested
//! declarations, alternatives and statements indented below.
use crate::ast::*;
use crate::intern::{Interner, Sym};
use crate::lexer::{Lit, Tok};

pub struct Dumper<'a> {
    a: &'a Ast,
    names: &'a Interner,
    out: String,
    ind: usize,
}

pub fn dump(a: &Ast, names: &Interner) -> String {
    let mut d = Dumper { a, names, out: String::new(), ind: 0 };
    d.module();
    d.out
}

pub fn lit_text(l: &Lit, names: &Interner) -> String {
    match l {
        Lit::Int(n) => n.to_string(),
        Lit::BigInt(s) => format!("0x{}", names.str(*s)),
        Lit::Frac(s) => names.str(*s).to_string(),
        Lit::Char(c) => format!("{:?}", char::from_u32(*c).unwrap_or('\u{fffd}')),
        Lit::Prim(Tok::WordHash | Tok::DoubleHash, l) => lit_text(l, names) + "##",
        Lit::Prim(_, l) => lit_text(l, names) + "#",
        Lit::Str(s) => {
            format!("{:?}", s.iter().map(|c| char::from_u32(*c).unwrap_or('\u{fffd}')).collect::<String>())
        }
    }
}

impl Dumper<'_> {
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
    fn name(&mut self, n: Name) {
        if n.q != Sym(0) {
            self.sym(n.q);
            self.p(".");
        }
        self.sym(n.n);
    }
    fn lit(&mut self, l: LitId) {
        let s = lit_text(&self.a.lits[l.0 as usize], self.names);
        self.p(&s);
    }
    fn many<T: From<u32>>(&mut self, l: List<T>, f: fn(&mut Self, T)) {
        for i in self.a.raw(l).to_vec() {
            self.p(" ");
            f(self, T::from(i));
        }
    }
    fn nest<T: From<u32>>(&mut self, l: List<T>, f: fn(&mut Self, T)) {
        self.ind += 1;
        for i in self.a.raw(l).to_vec() {
            self.nl();
            f(self, T::from(i));
        }
        self.ind -= 1;
    }

    fn items(&mut self, l: &[Item]) {
        self.p(" (");
        for (i, it) in l.iter().enumerate() {
            if i > 0 {
                self.p(", ");
            }
            if it.module {
                self.p("module ");
            }
            if it.pattern {
                self.p("pattern ");
            }
            self.name(it.name);
            match it.subs {
                Subs::None => {}
                Subs::All => self.p("(..)"),
                Subs::Some(s, n) | Subs::Both(s, n) => {
                    self.p(if matches!(it.subs, Subs::Both(..)) { "(.." } else { "(" });
                    let l: List<Sym> = List::new(s, n);
                    self.many(l, Self::sym);
                    self.p(" )");
                }
            }
        }
        self.p(")");
    }

    fn module(&mut self) {
        let a = self.a;
        self.p("module ");
        self.sym(a.name);
        if let Some(e) = &a.exports {
            self.items(e);
        }
        for i in &a.imports {
            self.nl();
            self.p("import ");
            if i.qualified {
                self.p("qualified ");
            }
            if i.c {
                self.p("C ");
            }
            self.sym(i.module);
            if let Some(s) = i.alias {
                self.p(" as ");
                self.sym(s);
            }
            if i.hiding {
                self.p(" hiding");
            }
            if let Some(l) = &i.items {
                self.items(l);
            }
        }
        for (n, k) in &a.kind_sigs {
            self.nl();
            self.p("(kind ");
            self.sym(*n);
            self.p(" :: ");
            self.ty(*k);
            self.p(")");
        }
        for d in &a.decls {
            self.nl();
            self.decl(*d);
        }
        self.p("\n");
    }

    fn decl(&mut self, d: DeclId) {
        match self.a[d] {
            Decl::Sig(vs, t) => {
                self.p("(sig");
                self.many(vs, Self::sym);
                self.p(" :: ");
                self.ty(t);
            }
            Decl::Fixity(a, p, ops) => {
                self.p(&format!("(fixity {a:?} {p}"));
                self.many(ops, Self::sym);
            }
            Decl::Clause(f, ps, r) => {
                self.p("(clause ");
                self.sym(f);
                self.many(ps, Self::pat);
                self.rhs(r);
            }
            Decl::PatBind(p, r) => {
                self.p("(patbind ");
                self.pat(p);
                self.rhs(r);
            }
            Decl::Data(i) | Decl::DataInst(i) => {
                if matches!(self.a[d], Decl::DataInst(_)) {
                    self.p("(instance ");
                }
                let inst = matches!(self.a[d], Decl::DataInst(_));
                let d = pick(&self.a.data, &self.a.quoted.data, i);
                self.p(if d.newtype { "(newtype " } else { "(data " });
                self.sym(d.name);
                self.many(d.vars, Self::ty);
                self.ctx(d.ctx);
                self.nest(d.cons, Self::con);
                if !d.deriv.is_empty() {
                    self.ind += 1;
                    self.nl();
                    self.p("(deriving");
                    for c in self.a.raw(d.deriv).chunks(3) {
                        let s = [" ", " stock ", " newtype ", " anyclass ", " "][c[0] as usize];
                        self.p(s);
                        self.ty(TypeId(c[1]));
                        if c[2] != NONE {
                            self.p(" via ");
                            self.ty(TypeId(c[2]));
                        }
                    }
                    self.p(")");
                    self.ind -= 1;
                }
                if inst {
                    self.p(")");
                }
            }
            Decl::TypeSyn(n, vs, t) => {
                self.p("(type ");
                self.sym(n);
                self.many(vs, Self::ty);
                self.p(" = ");
                self.ty(t);
            }
            Decl::Class(i) => {
                let c = pick(&self.a.class, &self.a.quoted.class, i);
                self.p("(class ");
                self.sym(c.name);
                self.many(c.vars, Self::ty);
                self.ctx(c.ctx);
                self.nest(c.decls, Self::decl);
            }
            Decl::Instance(i) => {
                let c = pick(&self.a.inst, &self.a.quoted.inst, i);
                self.p("(instance ");
                self.ty(c.head);
                self.nest(c.decls, Self::decl);
            }
            Decl::Deriving(s, t, via) => {
                self.p(&format!("(deriving {s:?} "));
                self.ty(t);
                if via != NONE {
                    self.p(" via ");
                    self.ty(TypeId(via));
                }
            }
            Decl::Family(i) => {
                let f = pick(&self.a.family, &self.a.quoted.family, i);
                self.p(if f.data { "(data family " } else { "(type family " });
                self.sym(f.name);
                self.many(f.vars, Self::ty);
                if f.kind.0 != NONE {
                    self.p(" :: ");
                    self.ty(f.kind);
                }
                if f.closed {
                    self.p(" closed");
                }
                self.nest(f.eqs, Self::decl);
            }
            Decl::TyInst(l, r) => {
                self.p("(type instance ");
                self.ty(l);
                self.p(" = ");
                self.ty(r);
            }
            Decl::DefaultSig(vs, t) | Decl::PatSig(vs, t) => {
                self.p(if matches!(self.a[d], Decl::PatSig(..)) { "(pattern sig" } else { "(default sig" });
                self.many(vs, Self::sym);
                self.p(" :: ");
                self.ty(t);
            }
            Decl::PatSyn(i) => {
                let s = pick(&self.a.patsyn, &self.a.quoted.patsyn, i);
                self.p(if s.record { "(pattern record " } else { "(pattern " });
                self.sym(s.name);
                self.many(s.args, Self::sym);
                self.p(match s.dir {
                    PatDir::Both => " = ",
                    _ => " <- ",
                });
                self.pat(s.pat);
                self.nest(s.build, Self::decl);
            }
            Decl::Splice(e) => {
                self.p("(splice ");
                self.expr(e);
            }
            Decl::Default(l) => {
                self.p("(default");
                self.many(l, Self::ty);
            }
            Decl::Export(n, e, t) => {
                self.p("(export ");
                self.sym(n.n);
                self.p(" ");
                if e != NONE {
                    self.lit(LitId(e));
                }
                self.p(" :: ");
                self.ty(t);
                self.p(")");
            }
            Decl::Foreign(n, e, t) => {
                self.p("(foreign ");
                self.sym(n);
                self.p(" ");
                if e != NONE {
                    self.lit(LitId(e));
                }
                self.p(" :: ");
                self.ty(t);
            }
        }
        self.p(")");
    }
    fn ctx(&mut self, l: List<TypeId>) {
        if !l.is_empty() {
            self.p(" <=");
            self.many(l, Self::ty);
        }
    }
    fn con(&mut self, c: ConId) {
        let c = self.a[c];
        self.p("(con ");
        self.sym(c.name);
        if !c.forall.is_empty() {
            self.p(" forall");
            self.many(c.forall, Self::ty);
        }
        self.ctx(c.ctx);
        if c.labels.is_empty() {
            self.many(c.args, Self::ty);
        } else {
            let ls: Vec<Sym> = self.a.list(c.labels).collect();
            let ts: Vec<TypeId> = self.a.list(c.args).collect();
            for (l, t) in ls.into_iter().zip(ts) {
                self.p(" ");
                self.sym(l);
                self.p("::");
                self.ty(t);
            }
        }
        if c.result != NONE {
            self.p(" -> ");
            self.ty(TypeId(c.result));
        }
        self.p(")");
    }

    fn rhs(&mut self, r: RhsId) {
        let r = self.a[r];
        let alts: Vec<_> = self.a.guards(r).collect();
        for (g, e) in alts {
            if g.is_empty() {
                self.p(" = ");
                self.expr(e);
            } else {
                self.ind += 1;
                self.nl();
                self.p("|");
                self.many(g, Self::stmt);
                self.p(" = ");
                self.expr(e);
                self.ind -= 1;
            }
        }
        if !r.wheres.is_empty() {
            self.ind += 1;
            self.nl();
            self.p("where");
            self.nest(r.wheres, Self::decl);
            self.ind -= 1;
        }
    }

    fn stmt(&mut self, s: StmtId) {
        match self.a[s] {
            Stmt::Bind(p, e) => {
                self.p("(<- ");
                self.pat(p);
                self.p(" ");
                self.expr(e);
                self.p(")");
            }
            Stmt::Let(ds) => {
                self.p("(let");
                self.nest(ds, Self::decl);
                self.p(")");
            }
            Stmt::Expr(e) => self.expr(e),
        }
    }
    fn alt(&mut self, a: AltId) {
        let a = self.a[a];
        self.p("(alt ");
        self.pat(a.pat);
        self.rhs(a.rhs);
        self.p(")");
    }
    fn field_e(&mut self, f: FieldId) {
        self.field(f, |d, i| d.expr(ExprId(i)))
    }
    fn field_p(&mut self, f: FieldId) {
        self.field(f, |d, i| d.pat(PatId(i)))
    }
    fn field(&mut self, f: FieldId, val: fn(&mut Self, u32)) {
        let f = self.a[f];
        if f.name.n == Sym(0) {
            return self.p("..");
        }
        self.name(f.name);
        if f.val != NONE {
            self.p("=");
            val(self, f.val);
        }
    }

    pub fn expr(&mut self, e: ExprId) {
        match self.a[e] {
            Expr::Var(n) | Expr::Con(n) => return self.name(n),
            Expr::Lit(l) => return self.lit(l),
            Expr::NegMark => return self.p("neg"),
            Expr::Wild => return self.p("_"),
            Expr::Bad => return self.p("<error>"),
            Expr::Quote(q, l) => {
                self.p(match q {
                    Quote::Exp => "(quote ",
                    Quote::Typed => "(quote-typed ",
                    Quote::Pat => "(quote-pat ",
                    Quote::Type => "(quote-type ",
                    Quote::Decls => "(quote-decls",
                });
                for i in self.a.raw(l) {
                    match q {
                        Quote::Exp | Quote::Typed => self.expr(ExprId(*i)),
                        Quote::Pat => self.pat(PatId(*i)),
                        Quote::Type => self.ty(TypeId(*i)),
                        Quote::Decls => self.decl(DeclId(*i)),
                    }
                }
            }
            Expr::NameOf(n, t) => {
                self.p(if t { "(type-name " } else { "(name " });
                self.name(n);
            }
            Expr::Splice(e, t) => {
                self.p(if t { "(splice-typed " } else { "(splice " });
                self.expr(e);
            }
            Expr::Quasi(n, l) => {
                self.p("(quasi ");
                self.name(n);
                self.p(" ");
                self.lit(l);
            }
            Expr::Paren(e) => return self.expr(e),
            Expr::App(f, args) => {
                self.p("(");
                self.expr(f);
                self.many(args, Self::expr);
            }
            Expr::Ops(l) => {
                self.p("(ops");
                self.many(l, Self::expr);
            }
            Expr::Lam(ps, e) => {
                self.p("(\\");
                self.many(ps, Self::pat);
                self.p(" -> ");
                self.expr(e);
            }
            Expr::Let(ds, e) => {
                self.p("(let");
                self.nest(ds, Self::decl);
                self.nl();
                self.p("in ");
                self.expr(e);
            }
            Expr::If(c, t, e) => {
                self.p("(if ");
                self.expr(c);
                self.p(" ");
                self.expr(t);
                self.p(" ");
                self.expr(e);
            }
            Expr::MultiIf(r) => {
                self.p("(multiif");
                self.rhs(r);
            }
            Expr::Case(e, alts) => {
                self.p("(case ");
                self.expr(e);
                self.nest(alts, Self::alt);
            }
            Expr::LamCase(alts) => {
                self.p("(\\case");
                self.nest(alts, Self::alt);
            }
            Expr::LamCases(ds) => {
                self.p("(\\cases");
                self.nest(ds, Self::decl);
            }
            Expr::Sum(e, i, n) => {
                self.p(&format!("(#sum {i}/{n} "));
                self.expr(e);
                self.p(")");
            }
            Expr::Unboxed(l) => {
                self.p("(#tuple");
                self.many(l, Self::expr);
            }
            Expr::Do(ss) => {
                self.p("(do");
                self.nest(ss, Self::stmt);
            }
            Expr::Tuple(l) | Expr::TupleSection(l) => {
                self.p("(tuple");
                self.many(l, Self::expr);
            }
            Expr::List(l) => {
                self.p("(list");
                self.many(l, Self::expr);
            }
            Expr::Seq(a, b, c) => {
                self.p("(seq ");
                self.expr(a);
                for x in [b, c] {
                    self.p(" ");
                    if x.0 == NONE { self.p("-") } else { self.expr(x) }
                }
            }
            Expr::ListComp(e, ss) => {
                self.p("(comp ");
                self.expr(e);
                self.many(ss, Self::stmt);
            }
            Expr::SectionL(a, b) => {
                self.p("(sectl ");
                self.expr(a);
                self.p(" ");
                self.expr(b);
            }
            Expr::SectionR(a, b) => {
                self.p("(sectr ");
                self.expr(a);
                self.p(" ");
                self.expr(b);
            }
            Expr::RecCon(n, fs) => {
                self.p("(rec ");
                self.name(n);
                self.many(fs, Self::field_e);
            }
            Expr::RecUpd(e, fs) => {
                self.p("(upd ");
                self.expr(e);
                self.many(fs, Self::field_e);
            }
            Expr::Sig(e, t) => {
                self.p("(:: ");
                self.expr(e);
                self.p(" ");
                self.ty(t);
            }
            Expr::TyArg(t) => {
                self.p("(@ ");
                self.ty(t);
            }
            Expr::As(n, e) => {
                self.p("(as ");
                self.sym(n);
                self.p(" ");
                self.expr(e);
            }
            Expr::Lazy(e) => {
                self.p("(~ ");
                self.expr(e);
            }
            Expr::Bang(e) => {
                self.p("(! ");
                self.expr(e);
            }
            Expr::View(f, e) => {
                self.p("(view ");
                self.expr(f);
                self.p(" ");
                self.expr(e);
            }
        }
        self.p(")");
    }

    fn pat(&mut self, p: PatId) {
        match self.a[p] {
            Pat::Wild => return self.p("_"),
            Pat::Var(s) => return self.sym(s),
            Pat::Lit(l) => return self.lit(l),
            Pat::NegLit(l) => {
                self.p("-");
                return self.lit(l);
            }
            Pat::Con(n, l) if l.is_empty() => return self.name(n),
            Pat::Paren(p) => return self.pat(p),
            Pat::Con(n, l) => {
                self.p("(");
                self.name(n);
                self.many(l, Self::pat);
            }
            Pat::Ops(l) => {
                self.p("(ops");
                self.many(l, Self::pat);
            }
            Pat::Rec(n, fs, rest) => {
                self.p("(rec ");
                self.name(n);
                self.many(fs, Self::field_p);
                if rest {
                    self.p(" ..");
                }
            }
            Pat::Sum(p, i, n) => {
                self.p(&format!("(#sum {i}/{n} "));
                self.pat(p);
                self.p(")");
            }
            Pat::Unboxed(l) => {
                self.p("(#tuple");
                self.many(l, Self::pat);
            }
            Pat::Tuple(l) => {
                self.p("(tuple");
                self.many(l, Self::pat);
            }
            Pat::List(l) => {
                self.p("(list");
                self.many(l, Self::pat);
            }
            Pat::As(n, p) => {
                self.p("(as ");
                self.sym(n);
                self.p(" ");
                self.pat(p);
            }
            Pat::Lazy(p) => {
                self.p("(~ ");
                self.pat(p);
            }
            Pat::TyArg(t) => {
                self.p("(@ ");
                self.ty(t);
                self.p(")");
            }
            Pat::Bang(p) => {
                self.p("(! ");
                self.pat(p);
            }
            Pat::Sig(p, t) => {
                self.p("(:: ");
                self.pat(p);
                self.p(" ");
                self.ty(t);
            }
            Pat::Splice(e) => {
                self.p("(splice ");
                self.expr(e);
            }
            Pat::View(e, p) => {
                self.p("(view ");
                self.expr(e);
                self.p(" ");
                self.pat(p);
            }
        }
        self.p(")");
    }

    fn ty(&mut self, t: TypeId) {
        match self.a[t] {
            Type::Var(s) => return self.sym(s),
            Type::Con(n) => return self.name(n),
            Type::ListCon => return self.p("[]"),
            Type::FunCon => return self.p("(->)"),
            Type::Star => return self.p("*"),
            Type::TupleCon(n) => {
                let s = format!("({})", ",".repeat(n.saturating_sub(1) as usize));
                return self.p(&s);
            }
            Type::List(t) => {
                self.p("[");
                self.ty(t);
                return self.p("]");
            }
            Type::Bang(t) => {
                self.p("!");
                return self.ty(t);
            }
            Type::Wild => return self.p("_"),
            Type::Splice(e) => {
                self.p("(splice ");
                self.expr(e);
            }
            Type::Lit(l) => return self.lit(l),
            Type::Promoted(n) => {
                self.p("'");
                return self.name(n);
            }
            Type::Ops(l) => {
                self.p("(ops");
                self.many(l, Self::ty);
            }
            Type::PromotedList(l) => {
                self.p("('list");
                self.many(l, Self::ty);
            }
            Type::PromotedTuple(l) => {
                self.p("('tuple");
                self.many(l, Self::ty);
            }
            Type::Sum(l) => {
                self.p("(#sum");
                self.many(l, Self::ty);
            }
            Type::Unboxed(l) => {
                self.p("(#tuple");
                self.many(l, Self::ty);
            }
            Type::App(f, l) => {
                self.p("(");
                self.ty(f);
                self.many(l, Self::ty);
            }
            Type::Fun(a, b) => {
                self.p("(-> ");
                self.ty(a);
                self.p(" ");
                self.ty(b);
            }
            Type::Tuple(l) => {
                self.p("(tuple");
                self.many(l, Self::ty);
            }
            Type::Forall(vs, t) => {
                self.p("(forall");
                self.many(vs, Self::ty);
                self.p(". ");
                self.ty(t);
            }
            Type::Qual(c, t) => {
                self.p("(=>");
                self.many(c, Self::ty);
                self.p(" ");
                self.ty(t);
            }
            Type::Kinded(t, k) => {
                self.p("(:: ");
                self.ty(t);
                self.p(" ");
                self.ty(k);
            }
            Type::Equal(a, b) => {
                self.p("(~ ");
                self.ty(a);
                self.p(" ");
                self.ty(b);
            }
        }
        self.p(")");
    }
}
