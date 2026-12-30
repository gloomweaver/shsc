//! Template Haskell quotes. `[| f x |]` becomes an expression that builds the
//! syntax tree of `f x` with the types of `Language.Haskell.TH.Syntax`.
//!
//! What a quote has to do first (make names for its variables, run the splices
//! in it, turn local variables into expressions) goes into a list of effects.
//! The rest is one constructor application: `newName "x" >>= \x -> quoted (..)`.
//! A variable of a quote stands for its `Name` in the code that builds the tree.
use crate::hir::*;
use crate::load::{BASE, LIB};
use crate::splice::Kind;
use crate::rename::{OpTok, Ref, Renamer, Ty, Val, DEFAULT_FIXITY};
use syntax::ast::*;
use syntax::intern::{FxMap, FxSet, Sym};
use syntax::lexer::{Lit, Tok};
use syntax::span::Span;

/// The module with what quotes need besides the syntax trees.
pub const MODULE: &str = "Shsc.Quote";
const SYNTAX: &str = "Language.Haskell.TH.Syntax";

type Fix = (Assoc, u32);

#[derive(Default)]
pub struct State {
    /// Inside of a quote: what to do before the tree, in order.
    effects: Option<Vec<(VarId, EId)>>,
    /// Number of quotes around.
    depth: u32,
    /// Variables that hold the `Name` of a variable of a quote.
    names: FxSet<VarId>,
    /// The same for types with their variables, and for constructors.
    types: FxMap<Sym, VarId>,
    cons: FxMap<Sym, VarId>,
    fixity: FxMap<Sym, Fix>,
    /// The class whose methods an instance defines.
    class: Option<ClassId>,
    /// The body of a typed quote is being renamed for its type only. This
    /// variable stands for the monad.
    typing: Option<VarId>,
    known: FxMap<&'static str, Val>,
}

/// Part of a list of declarations.
enum Part {
    One(EId),
    Many(EId),
}

pub fn used(a: &Ast) -> bool {
    a.expr.nodes.iter().any(|e| matches!(e, Expr::Quote(..) | Expr::NameOf(..) | Expr::Quasi(..)))
}

impl Renamer<'_> {
    // ----- building -----

    fn th(&mut self, s: &'static str, span: Span) -> EId {
        if !self.q.known.contains_key(s) {
            let n = self.names.intern(s);
            let found = [MODULE, SYNTAX, BASE].iter().find_map(|m| {
                let m = self.names.intern(m);
                let i = self.mods[..self.m].iter().position(|x| x.name == m && x.unit == LIB)?;
                self.scopes[i].tops.vals.get(&n).copied()
            });
            let Some(v) = found else {
                self.err(span, format!("internal error: no `{s}' for quotes"));
                return self.e(HExpr::Var(VarId::NONE), span);
            };
            self.q.known.insert(s, v);
        }
        match self.q.known[s] {
            Val::Var(v) => self.evar(v, span),
            Val::Con(c) => self.e(HExpr::Con(c), span),
        }
    }
    fn node(&mut self, s: &'static str, args: &[EId], span: Span) -> EId {
        let f = self.th(s, span);
        if args.is_empty() { f } else { self.app(f, args, span) }
    }
    fn items(&mut self, l: Vec<EId>, span: Span) -> EId {
        let mut e = self.e(HExpr::Con(self.h.known.nil), span);
        for a in l.into_iter().rev() {
            e = self.con_app(self.h.known.cons, &[a, e], span);
        }
        e
    }
    fn maybe(&mut self, e: Option<EId>, span: Span) -> EId {
        match e {
            Some(e) => self.node("Just", &[e], span),
            None => self.node("Nothing", &[], span),
        }
    }
    fn product(&mut self, l: &[EId], span: Span) -> EId {
        match self.tuple_con(l.len() as u32, span) {
            Some(c) => self.con_app(c, l, span),
            None => l[0],
        }
    }
    fn literal(&mut self, l: Lit, span: Span) -> EId {
        self.h.lits.push(l);
        self.e(HExpr::Lit(self.h.lits.len() as u32 - 1), span)
    }
    fn number(&mut self, n: usize, span: Span) -> EId {
        self.literal(Lit::Int(n as u64), span)
    }
    fn text(&mut self, s: Sym, span: Span) -> EId {
        let s = self.names.str(s).to_string();
        self.string(&s, span)
    }

    /// Does `e` before the tree is built and stands for its result.
    fn effect(&mut self, e: EId, span: Span) -> EId {
        let v = self.fresh(self.s_v, span);
        self.q.effects.as_mut().unwrap().push((v, e));
        self.evar(v, span)
    }
    fn new_name(&mut self, s: Sym, v: VarId, span: Span) {
        let t = self.text(s, span);
        let e = self.node("newName", &[t], span);
        self.q.effects.as_mut().unwrap().push((v, e));
        self.q.names.insert(v);
    }
    fn bind_name(&mut self, s: Sym, span: Span) {
        let v = self.declare(s, span);
        self.new_name(s, v, span);
    }
    fn bind_names(&mut self, ps: &[PatId]) {
        let mut vs = Vec::new();
        for p in ps {
            self.pat_vars(*p, &mut vs);
        }
        self.check_distinct(&vs);
        for (s, sp) in vs {
            self.bind_name(s, sp);
        }
    }
    fn bind_type(&mut self, s: Sym, span: Span) -> VarId {
        let v = self.fresh(s, span);
        self.new_name(s, v, span);
        self.q.types.insert(s, v);
        v
    }

    /// Code of the program itself inside of a quote.
    fn outside(&mut self, e: ExprId) -> EId {
        let fx = self.q.effects.take();
        let r = self.expr(e);
        self.q.effects = fx;
        r
    }

    // ----- entry points -----

    pub fn quote(&mut self, q: Quote, l: List<u32>, span: Span) -> EId {
        let first = ExprId(self.a.raw(l).first().copied().unwrap_or(0));
        if self.q.typing.is_some() {
            return match q {
                Quote::Typed => self.typed(first, None, span),
                _ => self.node("noQuote", &[], span),
            };
        }
        let tree = self.tree(q, l, span);
        match q {
            Quote::Typed if self.q.depth == 0 => self.typed(first, Some(tree), span),
            Quote::Typed => self.node("unsafeCodeCoerce", &[tree], span),
            _ => tree,
        }
    }
    /// The quoted expression as a function from nothing gives the type.
    fn typed(&mut self, e: ExprId, tree: Option<EId>, span: Span) -> EId {
        let v = self.fresh(self.s_v, span);
        let old = self.q.typing.replace(v);
        let body = self.expr(e);
        self.q.typing = old;
        let p = self.p(HPat::Var(v), span);
        let ps = self.mk([p]);
        let f = self.e(HExpr::Lam(ps, body), span);
        match tree {
            Some(t) => self.node("typedQuote", &[f, t], span),
            None => self.node("typeOfQuote", &[f], span),
        }
    }
    /// A splice in an editor, which does not run it: only its names are looked at.
    pub fn unrun(&mut self, e: ExprId) {
        if !self.a.unrun {
            self.err(self.a.expr_span(e), "internal error: a splice was not run");
        }
        match self.a[e] {
            Expr::Quasi(n, l) => drop(self.quasi("quoteExp", n, l, self.a.expr_span(e))),
            _ => drop(self.expr(e)),
        }
    }
    pub fn splice(&mut self, e: ExprId, typed: bool, span: Span) -> EId {
        match self.q.typing {
            Some(v) if typed => {
                let e = self.expr(e);
                let v = self.evar(v, span);
                self.node("typeOfSplice", &[v, e], span)
            }
            _ => {
                self.unrun(e);
                self.e(HExpr::Var(VarId::NONE), span)
            }
        }
    }
    /// `'f` and `''T`.
    pub fn name_of(&mut self, n: Name, typ: bool, span: Span) -> EId {
        if typ {
            return self.type_name(n, true, span);
        }
        if self.is_local_there(n, span) {
            return self.free_name(n, span);
        }
        if let Some(v) = self.local.get(&n.n).copied().filter(|v| n.q == Sym(0) && !self.q.names.contains(v)) {
            let m = format!("`{}' is a local variable, so its name means nothing elsewhere", self.names.str(n.n));
            self.err(span, m);
            return self.evar(v, span);
        }
        self.val_name(n, true, span)
    }
    /// A variable of a quote in the code of a splice.
    pub fn check_level(&mut self, v: VarId, span: Span) {
        if self.q.names.contains(&v) && self.q.effects.is_none() {
            let m = format!("the quote gives `{}' a value only later, so a splice cannot use it", self.names.str(self.h.var(v).name));
            self.err(span, m);
        }
    }

    fn tree(&mut self, q: Quote, l: List<u32>, span: Span) -> EId {
        let old = self.q.effects.replace(Vec::new());
        self.q.depth += 1;
        let (types, cons) = (self.q.types.clone(), self.q.cons.clone());
        let mark = self.undo.len();
        let ids = self.a.raw(l).to_vec();
        let tree = match q {
            Quote::Exp | Quote::Typed => self.q_expr(ExprId(ids[0])),
            Quote::Pat => {
                // The variables are for the code around the splice.
                let mut vs = Vec::new();
                self.pat_vars(PatId(ids[0]), &mut vs);
                for (s, sp) in vs {
                    let v = self.declare(s, sp);
                    let t = self.text(s, sp);
                    let e = self.node("mkName", &[t], sp);
                    let e = self.node("quoted", &[e], sp);
                    self.q.effects.as_mut().unwrap().push((v, e));
                    self.q.names.insert(v);
                }
                self.q_pat(PatId(ids[0]))
            }
            Quote::Type => self.q_type(TypeId(ids[0])),
            Quote::Decls => {
                let ds: Vec<DeclId> = ids.into_iter().map(DeclId).collect();
                self.q_decls(&ds, span)
            }
        };
        self.restore(mark);
        (self.q.types, self.q.cons) = (types, cons);
        self.q.depth -= 1;
        let effects = std::mem::replace(&mut self.q.effects, old).unwrap();
        let mut r = self.node("quoted", &[tree], span);
        for (v, e) in effects.into_iter().rev() {
            let p = self.p(HPat::Var(v), span);
            let ps = self.mk([p]);
            let f = self.e(HExpr::Lam(ps, r), span);
            r = self.call(self.h.known.bind, &[e, f], span);
        }
        r
    }

    // ----- names -----

    /// The package as in GHC's names: `main` for the program.
    fn global_name(&mut self, make: &'static str, m: ModId, extra: Option<Sym>, n: Sym, span: Span) -> EId {
        let src = &self.mods[m.0 as usize];
        let package = match src.unit {
            0 => "main".to_string(),
            LIB => "base".to_string(),
            n => format!("package{n}"),
        };
        let mut args = vec![self.string(&package, span), self.text(src.name, span)];
        if let Some(c) = extra {
            args.push(self.text(c, span));
        }
        args.push(self.text(n, span));
        self.node(make, &args, span)
    }
    fn free_name(&mut self, n: Name, span: Span) -> EId {
        let s = self.show_name(n);
        let s = self.string(&s, span);
        self.node("mkName", &[s], span)
    }
    /// The `Name` of a variable or constructor.
    fn val_name(&mut self, n: Name, must: bool, span: Span) -> EId {
        if n.q == Sym(0) {
            let v = self.local.get(&n.n).or(self.q.cons.get(&n.n)).copied();
            if let Some(v) = v.filter(|v| self.q.names.contains(v)) {
                return self.evar(v, span);
            }
            let s = self.names.str(n.n);
            if s.starts_with("(,") || s == "()" {
                let k = if s == "()" { 0 } else { s.len() - 1 };
                let k = self.number(k, span);
                return self.node("tupleDataName", &[k], span);
            }
        }
        if self.is_local_there(n, span) {
            return self.free_name(n, span);
        }
        if self.runs_splices() && self.find_val(n).is_empty() {
            if let Some(e) = self.own_val(n, span) {
                return e;
            }
        }
        let must = must && !self.runs_splices();
        let val = if must { self.global(n, span, "variable") } else { self.find_val(n).first().copied() };
        let val = val.or_else(|| self.builtin_con(n.n).filter(|_| n.q == Sym(0)).map(Val::Con));
        let Some(val) = val else { return self.free_name(n, span) };
        self.note(span, Ref::Val(val));
        match val {
            Val::Var(v) => {
                let v = self.h.var(v);
                let (m, name) = (v.module, v.name);
                match v.kind {
                    VarKind::Selector(t) => {
                        let c = self.h.con(self.h.tycon(t).cons[0]).name;
                        self.global_name("mkNameG_fld", m, Some(c), name, span)
                    }
                    _ if self.is_syn(val) => self.global_name("mkNameG_d", m, None, name, span),
                    _ => self.global_name("mkNameG_v", m, None, name, span),
                }
            }
            Val::Con(c) => {
                let c = self.h.con(c);
                self.global_name("mkNameG_d", c.module, None, c.name, span)
            }
        }
    }
    fn is_own(&self, n: Name) -> bool {
        n.q == Sym(0) || n.q == self.mods[self.m].name
    }
    /// The name of something that the module with the splice defines.
    fn own_val(&mut self, n: Name, span: Span) -> Option<EId> {
        if !self.is_own(n) {
            return None;
        }
        let k = *self.mods[self.m].own.as_ref()?.vals.get(&n.n)?;
        let m = self.own_module();
        Some(match k {
            Kind::Var => self.global_name("mkNameG_v", m, None, n.n, span),
            Kind::Con => self.global_name("mkNameG_d", m, None, n.n, span),
            Kind::Field(c) => self.global_name("mkNameG_fld", m, Some(c), n.n, span),
        })
    }
    fn type_name(&mut self, n: Name, must: bool, span: Span) -> EId {
        if n.q == Sym(0) {
            if let Some(v) = self.q.types.get(&n.n) {
                return self.evar(*v, span);
            }
            let s = self.names.str(n.n);
            if s.starts_with("(,") || s == "()" {
                let k = if s == "()" { 0 } else { s.len() - 1 };
                let k = self.number(k, span);
                return self.node("tupleTypeName", &[k], span);
            }
        }
        if self.is_local_there(n, span) {
            return self.free_name(n, span);
        }
        let mut found = self.find_ty(n).first().copied();
        if found.is_none() && self.runs_splices() && self.is_own(n) {
            let own = self.mods[self.m].own.as_ref();
            if own.is_some_and(|o| o.types.contains(&n.n)) {
                let m = self.own_module();
                return self.global_name("mkNameG_tc", m, None, n.n, span);
            }
        }
        let must = must && !self.runs_splices();
        if found.is_none() && n.q == Sym(0) && matches!(self.names.str(n.n), "[]" | "->") {
            found = self.scopes[0].tops.types.get(&n.n).copied();
        }
        if found.is_none() && must && !self.excused(n) {
            self.err(span, format!("type constructor or class not in scope: `{}'", self.show_name(n)));
        }
        let Some(t) = found else { return self.free_name(n, span) };
        self.note(span, Ref::Ty(t));
        let (m, name) = match t {
            Ty::Con(c) => (self.h.tycon(c).module, self.h.tycon(c).name),
            Ty::Class(c) => (self.h.class(c).module, self.h.class(c).name),
        };
        self.global_name("mkNameG_tc", m, None, name, span)
    }
    /// What a declaration in an instance or signature defines.
    fn defined(&mut self, s: Sym, span: Span) -> EId {
        if let Some(c) = self.q.class {
            let m = self.h.class(c).methods.iter().copied().find(|v| self.h.var(*v).name == s);
            if let Some(v) = m {
                let m = self.h.var(v).module;
                return self.global_name("mkNameG_v", m, None, s, span);
            }
        }
        self.val_name(Name::unqual(s), false, span)
    }
    fn fixity_of(&self, n: Name) -> Fix {
        if n.q == Sym(0) {
            if let Some(f) = self.q.fixity.get(&n.n) {
                return *f;
            }
            if self.local.contains_key(&n.n) || self.q.cons.contains_key(&n.n) {
                return DEFAULT_FIXITY;
            }
        }
        if let Some(f) = self.mods[self.m].own.as_ref().and_then(|o| o.fixity.get(&n.n)).filter(|_| self.is_own(n)) {
            return *f;
        }
        let v = self.find_val(n).first().copied().or_else(|| self.builtin_con(n.n).map(Val::Con));
        match v {
            Some(Val::Var(v)) => self.h.var(v).fixity,
            Some(Val::Con(c)) => self.h.con(c).fixity,
            None => None,
        }
        .unwrap_or(DEFAULT_FIXITY)
    }

    // ----- expressions -----

    fn q_lit(&mut self, l: LitId, neg: bool, span: Span) -> EId {
        let lit = self.a.lits[l.0 as usize].clone();
        let (con, mut e) = match lit {
            Lit::Int(_) | Lit::BigInt(_) => ("IntegerL", self.literal(lit, span)),
            Lit::Frac(_) => ("RationalL", self.literal(lit, span)),
            Lit::Char(_) => ("CharL", self.literal(lit, span)),
            Lit::Str(_) => ("StringL", self.literal(lit, span)),
            Lit::Prim(k, inner) => match (k, *inner) {
                (Tok::IntHash, Lit::Int(n)) => {
                    let e = self.literal(Lit::Int((n as i64).unsigned_abs()), span);
                    ("IntPrimL", if (n as i64) < 0 { self.call(self.h.known.negate, &[e], span) } else { e })
                }
                (Tok::StrHash, Lit::Str(s)) => {
                    let bytes = s.iter().map(|c| self.number(*c as usize & 255, span)).collect();
                    ("StringPrimL", self.items(bytes, span))
                }
                (Tok::DoubleHash | Tok::FloatHash, Lit::Frac(s)) => {
                    let s = self.names.str(s).to_string();
                    let abs = self.names.intern(s.trim_start_matches('-'));
                    let e = self.literal(Lit::Frac(abs), span);
                    let e = if s.starts_with('-') { self.call(self.h.known.negate, &[e], span) } else { e };
                    (if k == Tok::FloatHash { "FloatPrimL" } else { "DoublePrimL" }, e)
                }
                (Tok::CharHash, l) => ("CharPrimL", self.literal(l, span)),
                (_, l) => ("WordPrimL", self.literal(l, span)),
            },
        };
        if neg {
            e = self.call(self.h.known.negate, &[e], span);
        }
        self.node(con, &[e], span)
    }
    fn q_var(&mut self, n: Name, span: Span) -> EId {
        if n.q == Sym(0) {
            if let Some(v) = self.local.get(&n.n).copied().filter(|v| !self.q.names.contains(v)) {
                self.note(span, Ref::Val(Val::Var(v)));
                let x = self.evar(v, span);
                let e = self.node("lift", &[x], span);
                return self.effect(e, span);
            }
        }
        let known = self.local.contains_key(&n.n) && n.q == Sym(0) || !self.find_val(n).is_empty() || self.mods[self.m].own.as_ref().is_some_and(|o| o.vals.contains_key(&n.n) || o.is_local(n.n, span));
        let x = self.val_name(n, false, span);
        self.node(if known { "VarE" } else { "UnboundVarE" }, &[x], span)
    }
    fn q_exprs(&mut self, l: List<ExprId>) -> Vec<EId> {
        let v: Vec<ExprId> = self.a.list(l).collect();
        v.into_iter().map(|e| self.q_expr(e)).collect()
    }
    /// The parts of a tuple, some of which may be missing.
    fn q_parts(&mut self, l: List<ExprId>, span: Span) -> EId {
        let v: Vec<ExprId> = self.a.list(l).collect();
        let mut out = Vec::new();
        for e in v {
            let e = if let Expr::Wild = self.a[e] { None } else { Some(self.q_expr(e)) };
            out.push(self.maybe(e, span));
        }
        self.items(out, span)
    }
    fn q_infix(&mut self, a: Option<EId>, op: EId, b: Option<EId>, span: Span) -> EId {
        let a = self.maybe(a, span);
        let b = self.maybe(b, span);
        self.node("InfixE", &[a, op, b], span)
    }
    /// A negated operand, when a tree is being built.
    pub fn q_negated(&mut self, e: EId, span: Span) -> Option<EId> {
        self.q.effects.as_ref()?;
        let v = self.h.var(self.h.known.negate);
        let n = self.global_name("mkNameG_v", v.module, None, v.name, span);
        let f = self.node("VarE", &[n], span);
        Some(self.node("AppE", &[f, e], span))
    }
    fn q_fields(&mut self, con: Option<Name>, fs: List<FieldId>, span: Span) -> EId {
        let v: Vec<FieldId> = self.a.list(fs).collect();
        let mut out = Vec::new();
        for f in v {
            let sp = self.a.field_span(f);
            let f = self.a[f];
            if f.name.n == self.empty {
                for (s, _) in con.map_or(vec![], |c| self.wildcard_fields(c, fs)) {
                    if self.local.contains_key(&s) {
                        let e = self.q_var(Name::unqual(s), sp);
                        let n = self.field_name(Name::unqual(s), sp);
                        out.push(self.product(&[n, e], sp));
                    }
                }
                continue;
            }
            let e = if f.val == NONE { self.q_var(Name::unqual(f.name.n), sp) } else { self.q_expr(ExprId(f.val)) };
            let n = self.field_name(f.name, sp);
            out.push(self.product(&[n, e], sp));
        }
        self.items(out, span)
    }
    /// A field, whatever local variable has the same name.
    fn field_name(&mut self, n: Name, span: Span) -> EId {
        let hidden = self.local.remove(&n.n);
        let r = self.val_name(n, false, span);
        if let Some(v) = hidden {
            // Fields that the quote declares are variables too.
            if self.find_val(n).is_empty() && self.q.names.contains(&v) {
                self.local.insert(n.n, v);
                return self.val_name(n, false, span);
            }
            self.local.insert(n.n, v);
        }
        r
    }
    fn quasi(&mut self, field: &'static str, n: Name, l: LitId, span: Span) -> EId {
        let fx = self.q.effects.take();
        let node = self.var(n, span);
        let q = self.e(node, span);
        self.q.effects = fx;
        let t = self.literal(self.a.lits[l.0 as usize].clone(), span);
        self.node(field, &[q, t], span)
    }
    fn q_splice(&mut self, e: ExprId, field: &'static str, span: Span) -> EId {
        let e = match self.a[e] {
            Expr::Quasi(n, l) => self.quasi(field, n, l, span),
            _ => self.outside(e),
        };
        self.effect(e, span)
    }

    fn q_expr(&mut self, e: ExprId) -> EId {
        let span = self.a.expr_span(e);
        let node = |s: &mut Self, c, args: &[EId]| s.node(c, args, span);
        match self.a[e] {
            Expr::Bad => self.e(HExpr::Var(VarId::NONE), span),
            Expr::Var(n) => self.q_var(n, span),
            Expr::Con(n) => {
                let n = self.val_name(n, false, span);
                node(self, "ConE", &[n])
            }
            Expr::Lit(l) => {
                let l = self.q_lit(l, false, span);
                node(self, "LitE", &[l])
            }
            Expr::Paren(x) if self.required && matches!(self.a[x], Expr::TyArg(_)) => {
                let Expr::TyArg(t) = self.a[x] else { unreachable!() };
                let t = self.q_type(t);
                node(self, "TypeE", &[t])
            }
            Expr::Paren(x) if self.required && matches!(self.a[x], Expr::View(..)) => match self.a.view_types.iter().find(|v| v.0 == e.0) {
                Some(v) => {
                    let t = self.q_type(TypeId(v.1));
                    node(self, "TypeE", &[t])
                }
                None => self.q_expr(x),
            },
            Expr::Paren(e) => self.q_expr(e),
            Expr::App(f, args) => {
                let mut f = self.q_expr(f);
                let v: Vec<ExprId> = self.a.list(args).collect();
                for a in v {
                    f = if let Expr::TyArg(t) = self.a[a] {
                        let t = self.q_type(t);
                        node(self, "AppTypeE", &[f, t])
                    } else {
                        let a = self.q_expr(a);
                        node(self, "AppE", &[f, a])
                    };
                }
                f
            }
            Expr::Ops(l) => {
                let v: Vec<ExprId> = self.a.list(l).collect();
                let mut toks = Vec::with_capacity(v.len());
                let mut operand = true;
                for x in v {
                    if let Expr::NegMark = self.a[x] {
                        toks.push(OpTok::Neg(self.a.expr_span(x)));
                        continue;
                    }
                    let e = self.q_expr(x);
                    toks.push(match self.a[x] {
                        _ if operand => OpTok::Operand(e.0),
                        Expr::Var(n) | Expr::Con(n) => OpTok::Op(e.0, self.fixity_of(n)),
                        _ => OpTok::Op(e.0, DEFAULT_FIXITY),
                    });
                    operand = !operand;
                }
                EId(self.resolve(toks, span, |r, op, a, b| {
                    let span = r.h.espans[a as usize].to(r.h.espans[b as usize]);
                    r.q_infix(Some(EId(a)), EId(op), Some(EId(b)), span).0
                }))
            }
            Expr::Lam(ps, b) => {
                let mark = self.undo.len();
                let ps: Vec<PatId> = self.a.list(ps).collect();
                self.bind_names(&ps);
                let ps = self.q_pats(ps, span);
                let b = self.q_expr(b);
                self.restore(mark);
                node(self, "LamE", &[ps, b])
            }
            Expr::Let(ds, b) => {
                let mark = self.undo.len();
                let ds = self.q_local(ds, span);
                let b = self.q_expr(b);
                self.restore(mark);
                node(self, "LetE", &[ds, b])
            }
            Expr::If(c, t, f) => {
                let args = [c, t, f].map(|e| self.q_expr(e));
                node(self, "CondE", &args)
            }
            Expr::MultiIf(r) => {
                let l = self.q_guards(self.a[r], span);
                node(self, "MultiIfE", &[l])
            }
            Expr::Case(s, alts) => {
                let s = self.q_expr(s);
                let l = self.q_alts(alts, span);
                node(self, "CaseE", &[s, l])
            }
            Expr::LamCase(alts) => {
                let l = self.q_alts(alts, span);
                node(self, "LamCaseE", &[l])
            }
            Expr::LamCases(ds) => {
                let ds: Vec<DeclId> = self.a.list(ds).collect();
                let l = ds.into_iter().map(|d| self.q_clause(d)).collect();
                let l = self.items(l, span);
                node(self, "LamCasesE", &[l])
            }
            Expr::Do(ss) => {
                let mark = self.undo.len();
                let l = self.q_stmts(ss);
                self.restore(mark);
                let l = self.items(l, span);
                let from = self.a.do_from.iter().find(|d| d.0 == e).map(|d| self.names.str(d.1).to_string());
                let from = from.map(|m| self.string(&m, span)).map(|s| self.node("ModName", &[s], span));
                let m = self.maybe(from, span);
                node(self, "DoE", &[m, l])
            }
            Expr::ListComp(e, ss) => {
                let mark = self.undo.len();
                let mut l = self.q_stmts(ss);
                let e = self.q_expr(e);
                self.restore(mark);
                l.push(node(self, "NoBindS", &[e]));
                let l = self.items(l, span);
                node(self, "CompE", &[l])
            }
            Expr::Tuple(l) | Expr::TupleSection(l) => {
                let l = self.q_parts(l, span);
                node(self, "TupE", &[l])
            }
            Expr::Sum(x, i, n) => {
                let x = self.q_expr(x);
                let (i, n) = (self.number(i as usize + 1, span), self.number(n as usize, span));
                node(self, "UnboxedSumE", &[x, i, n])
            }
            Expr::Unboxed(l) => {
                let l = self.q_parts(l, span);
                node(self, "UnboxedTupE", &[l])
            }
            Expr::List(l) => {
                if l.is_empty() {
                    let n = Name::unqual(self.names.intern("[]"));
                    let n = self.val_name(n, false, span);
                    return node(self, "ConE", &[n]);
                }
                let l = self.q_exprs(l);
                let l = self.items(l, span);
                node(self, "ListE", &[l])
            }
            Expr::Seq(a, b, c) => {
                let con = match (b.0 == NONE, c.0 == NONE) {
                    (true, true) => "FromR",
                    (false, true) => "FromThenR",
                    (true, false) => "FromToR",
                    (false, false) => "FromThenToR",
                };
                let args: Vec<EId> = [a, b, c].into_iter().filter(|e| e.0 != NONE).map(|e| self.q_expr(e)).collect();
                let r = node(self, con, &args);
                node(self, "ArithSeqE", &[r])
            }
            Expr::SectionL(a, op) => {
                let a = self.q_expr(a);
                let op = self.q_expr(op);
                self.q_infix(Some(a), op, None, span)
            }
            Expr::SectionR(op, b) => {
                let op = self.q_expr(op);
                let b = self.q_expr(b);
                self.q_infix(None, op, Some(b), span)
            }
            Expr::RecCon(n, fs) => {
                let l = self.q_fields(Some(n), fs, span);
                let n = self.val_name(n, false, span);
                node(self, "RecConE", &[n, l])
            }
            Expr::RecUpd(e, fs) => {
                let e = self.q_expr(e);
                let l = self.q_fields(None, fs, span);
                node(self, "RecUpdE", &[e, l])
            }
            Expr::Sig(e, t) => {
                let e = self.q_expr(e);
                let t = self.q_sig(t);
                node(self, "SigE", &[e, t])
            }
            Expr::Splice(e, false) => self.q_splice(e, "quoteExp", span),
            Expr::Splice(e, true) => {
                let e = self.outside(e);
                let e = node(self, "unTypeCode", &[e]);
                self.effect(e, span)
            }
            Expr::Quasi(..) => self.q_splice(e, "quoteExp", span),
            Expr::NameOf(n, t) => {
                // Not in GHC either.
                self.err(span, "a quoted name in a quote is not supported");
                self.name_of(n, t, span)
            }
            Expr::Quote(..) => {
                self.err(span, "a quote in a quote is not supported");
                self.e(HExpr::Var(VarId::NONE), span)
            }
            Expr::Wild => {
                let s = self.string("_", span);
                let n = node(self, "mkName", &[s]);
                node(self, "UnboundVarE", &[n])
            }
            Expr::NegMark | Expr::TyArg(_) | Expr::As(..) | Expr::Lazy(_) | Expr::Bang(_) | Expr::View(..) => {
                self.err(span, "pattern syntax in an expression");
                self.e(HExpr::Var(VarId::NONE), span)
            }
        }
    }

    fn q_alts(&mut self, l: List<AltId>, span: Span) -> EId {
        let v: Vec<AltId> = self.a.list(l).collect();
        let mut out = Vec::new();
        for a in v {
            let sp = self.a.alt_span(a);
            let a = self.a[a];
            let mark = self.undo.len();
            self.bind_names(&[a.pat]);
            let p = self.q_pat(a.pat);
            let (b, w) = self.q_rhs(a.rhs);
            self.restore(mark);
            out.push(self.node("Match", &[p, b, w], sp));
        }
        self.items(out, span)
    }
    /// Body and local declarations.
    fn q_rhs(&mut self, r: RhsId) -> (EId, EId) {
        let span = self.a.rhs_span(r);
        let r = self.a[r];
        let mark = self.undo.len();
        let w = self.q_local(r.wheres, span);
        let first = self.a.guards(r).next();
        let b = match first {
            Some((g, e)) if g.is_empty() => {
                let e = self.q_expr(e);
                self.node("NormalB", &[e], span)
            }
            _ => {
                let l = self.q_guards(r, span);
                self.node("GuardedB", &[l], span)
            }
        };
        self.restore(mark);
        (b, w)
    }
    fn q_guards(&mut self, r: Rhs, span: Span) -> EId {
        let alts: Vec<_> = self.a.guards(r).collect();
        let mut out = Vec::new();
        for (g, e) in alts {
            let mark = self.undo.len();
            let only = self.a.list(g).next().filter(|_| g.len == 1).map(|s| self.a[s]);
            let g = if let Some(Stmt::Expr(c)) = only {
                let c = self.q_expr(c);
                self.node("NormalG", &[c], span)
            } else {
                let l = self.q_stmts(g);
                let l = self.items(l, span);
                self.node("PatG", &[l], span)
            };
            let e = self.q_expr(e);
            self.restore(mark);
            out.push(self.product(&[g, e], span));
        }
        self.items(out, span)
    }
    /// The variables stay in scope.
    fn q_stmts(&mut self, l: List<StmtId>) -> Vec<EId> {
        let v: Vec<StmtId> = self.a.list(l).collect();
        let mut out = Vec::new();
        for s in v {
            let span = self.a.stmt_span(s);
            out.push(match self.a[s] {
                Stmt::Expr(e) => {
                    let e = self.q_expr(e);
                    self.node("NoBindS", &[e], span)
                }
                Stmt::Let(ds) => {
                    let l = self.q_local(ds, span);
                    self.node("LetS", &[l], span)
                }
                Stmt::Bind(p, e) => {
                    let e = self.q_expr(e);
                    self.bind_names(&[p]);
                    let p = self.q_pat(p);
                    self.node("BindS", &[p, e], span)
                }
            });
        }
        out
    }

    // ----- patterns -----

    fn q_pats(&mut self, ps: Vec<PatId>, span: Span) -> EId {
        let l = ps.into_iter().map(|p| self.q_pat(p)).collect();
        self.items(l, span)
    }
    fn q_pat(&mut self, p: PatId) -> EId {
        let span = self.a.pat_span(p);
        let node = |s: &mut Self, c, args: &[EId]| s.node(c, args, span);
        match self.a[p] {
            Pat::Paren(q) if self.required && matches!(self.a[q], Pat::TyArg(_)) => {
                let Pat::TyArg(t) = self.a[q] else { unreachable!() };
                let t = self.q_type(t);
                node(self, "TypeP", &[t])
            }
            Pat::Wild => node(self, "WildP", &[]),
            Pat::Var(s) => {
                let v = self.evar(self.local[&s], span);
                node(self, "VarP", &[v])
            }
            Pat::Lit(l) => {
                let l = self.q_lit(l, false, span);
                node(self, "LitP", &[l])
            }
            Pat::NegLit(l) => {
                let l = self.q_lit(l, true, span);
                node(self, "LitP", &[l])
            }
            Pat::Con(n, l) => {
                let (types, l): (Vec<PatId>, Vec<PatId>) = self.a.list(l).partition(|p| matches!(self.a[*p], Pat::TyArg(_)));
                let n = self.val_name(n, false, span);
                let types = types.into_iter().map(|p| match self.a[p] {
                    Pat::TyArg(t) => self.q_type(t),
                    _ => unreachable!(),
                });
                let types = types.collect();
                let types = self.items(types, span);
                let l = self.q_pats(l, span);
                node(self, "ConP", &[n, types, l])
            }
            Pat::Ops(l) => {
                let v: Vec<PatId> = self.a.list(l).collect();
                let mut toks = Vec::new();
                for (i, p) in v.iter().enumerate() {
                    if i % 2 == 0 {
                        toks.push(OpTok::Operand(self.q_pat(*p).0));
                    } else {
                        let sp = self.a.pat_span(*p);
                        let Pat::Con(n, _) = self.a[*p] else { unreachable!() };
                        toks.push(OpTok::Op(self.val_name(n, false, sp).0, self.fixity_of(n)));
                    }
                }
                EId(self.resolve(toks, span, |r, op, a, b| {
                    let span = r.h.espans[a as usize].to(r.h.espans[b as usize]);
                    r.node("InfixP", &[EId(a), EId(op), EId(b)], span).0
                }))
            }
            Pat::Rec(c, fs, rest) => {
                let v: Vec<FieldId> = self.a.list(fs).collect();
                let mut out = Vec::new();
                for f in v {
                    let sp = self.a.field_span(f);
                    let f = self.a[f];
                    let p = if f.val == NONE {
                        let v = self.evar(self.local[&f.name.n], sp);
                        self.node("VarP", &[v], sp)
                    } else {
                        self.q_pat(PatId(f.val))
                    };
                    let n = self.field_name(f.name, sp);
                    out.push(self.product(&[n, p], sp));
                }
                if rest {
                    for (s, _) in self.wildcard_fields(c, fs) {
                        let v = self.evar(self.local[&s], span);
                        let p = node(self, "VarP", &[v]);
                        let n = self.field_name(Name::unqual(s), span);
                        out.push(self.product(&[n, p], span));
                    }
                }
                let c = self.val_name(c, false, span);
                let l = self.items(out, span);
                node(self, "RecP", &[c, l])
            }
            Pat::Sum(x, i, n) => {
                let x = self.q_pat(x);
                let (i, n) = (self.number(i as usize + 1, span), self.number(n as usize, span));
                node(self, "UnboxedSumP", &[x, i, n])
            }
            Pat::Tuple(l) | Pat::Unboxed(l) | Pat::List(l) => {
                let con = match self.a[p] {
                    Pat::Tuple(_) => "TupP",
                    Pat::Unboxed(_) => "UnboxedTupP",
                    _ => "ListP",
                };
                let l = self.q_pats(self.a.list(l).collect(), span);
                node(self, con, &[l])
            }
            Pat::As(s, p) => {
                let v = self.evar(self.local[&s], span);
                let p = self.q_pat(p);
                node(self, "AsP", &[v, p])
            }
            Pat::Lazy(p) => {
                let p = self.q_pat(p);
                node(self, "TildeP", &[p])
            }
            Pat::Bang(p) => {
                let p = self.q_pat(p);
                node(self, "BangP", &[p])
            }
            Pat::Sig(p, t) => {
                let p = self.q_pat(p);
                let t = self.q_sig(t);
                node(self, "SigP", &[p, t])
            }
            Pat::View(e, p) => {
                let e = self.q_expr(e);
                let p = self.q_pat(p);
                node(self, "ViewP", &[e, p])
            }
            Pat::Paren(p) => self.q_pat(p),
            Pat::TyArg(t) => {
                let t = self.q_type(t);
                node(self, "InvisP", &[t])
            }
            Pat::Splice(e) => self.q_splice(e, "quotePat", span),
        }
    }

    // ----- types -----

    /// Variables that nothing binds, also below contexts.
    fn free_types(&self, t: TypeId, bound: &mut Vec<Sym>, out: &mut Vec<Sym>) {
        match self.a[t] {
            Type::Forall(vs, t) => {
                let n = bound.len();
                bound.extend(self.binder_syms(vs));
                self.free_types(t, bound, out);
                bound.truncate(n);
            }
            Type::Qual(c, t) => {
                for t in self.a.list(c) {
                    self.free_types(t, bound, out);
                }
                self.free_types(t, bound, out);
            }
            Type::Var(s) => {
                if !bound.contains(&s) && !out.contains(&s) && !self.q.types.contains_key(&s) {
                    out.push(s);
                }
            }
            Type::App(f, l) => {
                self.free_types(f, bound, out);
                self.a.list(l).for_each(|t| self.free_types(t, bound, out));
            }
            Type::Fun(a, b) | Type::Equal(a, b) | Type::Kinded(a, b) => {
                self.free_types(a, bound, out);
                self.free_types(b, bound, out);
            }
            Type::List(t) | Type::Bang(t) => self.free_types(t, bound, out),
            Type::Tuple(l) | Type::Ops(l) | Type::PromotedList(l) | Type::PromotedTuple(l) | Type::Unboxed(l) | Type::Sum(l) => {
                self.a.list(l).for_each(|t| self.free_types(t, bound, out))
            }
            _ => {}
        }
    }
    /// Names for the variables that these types do not bind themselves.
    fn implicit(&mut self, ts: &[TypeId], span: Span) {
        let mut out = Vec::new();
        for t in ts {
            self.free_types(*t, &mut vec![], &mut out);
        }
        for s in out {
            self.bind_type(s, span);
        }
    }
    /// A signature, with its own variables.
    fn q_sig(&mut self, t: TypeId) -> EId {
        let old = self.q.types.clone();
        self.implicit(&[t], self.a.type_span(t));
        let r = self.q_type(t);
        self.q.types = old;
        r
    }
    fn q_types(&mut self, l: List<TypeId>, span: Span) -> EId {
        let v: Vec<TypeId> = self.a.list(l).collect();
        let l = v.into_iter().map(|t| self.q_type(t)).collect();
        self.items(l, span)
    }
    /// Binders, which come into scope.
    fn q_binders(&mut self, l: List<TypeId>, flag: Option<&'static str>, span: Span) -> EId {
        self.binders(l, flag, false, span)
    }
    /// With `keep` variables that are in scope mean the same here.
    fn binders(&mut self, l: List<TypeId>, flag: Option<&'static str>, keep: bool, span: Span) -> EId {
        let v: Vec<TypeId> = self.a.list(l).collect();
        let mut out = Vec::new();
        for t in v {
            let sp = self.a.type_span(t);
            let (v, k) = match self.a[t] {
                Type::Kinded(v, k) => (v, Some(k)),
                _ => (t, None),
            };
            let Type::Var(s) = self.a[v] else { continue };
            let k = k.map(|k| self.q_type(k));
            let v = match self.q.types.get(&s) {
                Some(v) if keep => *v,
                _ => self.bind_type(s, sp),
            };
            let v = self.evar(v, sp);
            let f = match flag {
                Some(f) => self.node(f, &[], sp),
                None => match self.tuple_con(0, sp) {
                    Some(c) => self.con_app(c, &[], sp),
                    None => v,
                },
            };
            out.push(match k {
                Some(k) => self.node("KindedTV", &[v, f, k], sp),
                None => self.node("PlainTV", &[v, f], sp),
            });
        }
        self.items(out, span)
    }
    fn apply_types(&mut self, f: EId, args: Vec<EId>, span: Span) -> EId {
        args.into_iter().fold(f, |f, a| self.node("AppT", &[f, a], span))
    }
    fn q_type(&mut self, t: TypeId) -> EId {
        let span = self.a.type_span(t);
        let node = |s: &mut Self, c, args: &[EId]| s.node(c, args, span);
        let sized = |s: &mut Self, c, n: u32| {
            let n = s.number(n as usize, span);
            s.node(c, &[n], span)
        };
        let (head, l) = match self.a[t] {
            Type::Var(s) => {
                let v = match self.q.types.get(&s) {
                    Some(v) => self.evar(*v, span),
                    None => self.free_name(Name::unqual(s), span),
                };
                return node(self, "VarT", &[v]);
            }
            Type::Con(n) => {
                let data = !self.q.types.contains_key(&n.n) && self.find_ty(n).is_empty() && matches!(self.find_val(n)[..], [Val::Con(_)]);
                let v = if data { self.val_name(n, false, span) } else { self.type_name(n, false, span) };
                return node(self, if data { "PromotedT" } else { "ConT" }, &[v]);
            }
            Type::App(f, l) => (self.q_type(f), l),
            Type::Fun(a, b) => {
                let f = node(self, "ArrowT", &[]);
                let args = [a, b].map(|t| self.q_type(t)).to_vec();
                return self.apply_types(f, args, span);
            }
            Type::List(e) => {
                let f = node(self, "ListT", &[]);
                let e = self.q_type(e);
                return node(self, "AppT", &[f, e]);
            }
            Type::Tuple(l) => (sized(self, "TupleT", l.len), l),
            Type::Unboxed(l) => (sized(self, "UnboxedTupleT", l.len), l),
            Type::Sum(l) => (sized(self, "UnboxedSumT", l.len), l),
            Type::PromotedTuple(l) => (sized(self, "PromotedTupleT", l.len), l),
            Type::ListCon => return node(self, "ListT", &[]),
            Type::FunCon => return node(self, "ArrowT", &[]),
            Type::TupleCon(n) => return sized(self, "TupleT", n),
            Type::Forall(vs, t) if matches!(self.a[t], Type::Fun(a, _) if self.a.is_required(a, self.names)) => {
                let old = self.q.types.clone();
                let vs = self.q_binders(vs, Some("()"), span);
                let mut t = t;
                while let Type::Fun(a, b) = self.a[t] {
                    if !self.a.is_required(a, self.names) {
                        break;
                    }
                    t = b;
                }
                let t = self.q_type(t);
                self.q.types = old;
                return node(self, "ForallVisT", &[vs, t]);
            }
            Type::Forall(vs, t) => {
                let old = self.q.types.clone();
                let vs = self.q_binders(vs, Some("SpecifiedSpec"), span);
                let (c, t) = match self.a[t] {
                    Type::Qual(c, t) => (c, t),
                    _ => (List::empty(), t),
                };
                let c = self.q_types(c, span);
                let t = self.q_type(t);
                self.q.types = old;
                return node(self, "ForallT", &[vs, c, t]);
            }
            Type::Qual(c, t) => {
                let vs = self.items(vec![], span);
                let c = self.q_types(c, span);
                let t = self.q_type(t);
                return node(self, "ForallT", &[vs, c, t]);
            }
            Type::Kinded(t, k) => {
                let args = [t, k].map(|t| self.q_type(t));
                return node(self, "SigT", &args);
            }
            Type::Bang(t) => return self.q_type(t),
            Type::Equal(a, b) => {
                let f = node(self, "EqualityT", &[]);
                let args = [a, b].map(|t| self.q_type(t)).to_vec();
                return self.apply_types(f, args, span);
            }
            Type::Star => return node(self, "StarT", &[]),
            Type::Ops(l) => {
                let mut toks = Vec::new();
                for (i, t) in self.a.list(l).collect::<Vec<_>>().into_iter().enumerate() {
                    let e = self.q_type(t);
                    toks.push(match self.a[t] {
                        _ if i % 2 == 0 => OpTok::Operand(e.0),
                        Type::Con(n) => {
                            let fix = match self.find_ty(n).first() {
                                _ if n.q == Sym(0) && self.q.fixity.contains_key(&n.n) => self.q.fixity.get(&n.n).copied(),
                                Some(Ty::Con(c)) => self.h.tycon(*c).fixity,
                                Some(Ty::Class(c)) => self.h.class(*c).fixity,
                                None => None,
                            };
                            OpTok::Op(e.0, fix.unwrap_or(DEFAULT_FIXITY))
                        }
                        Type::Promoted(n) => OpTok::Op(e.0, self.fixity_of(n)),
                        _ => OpTok::Op(e.0, DEFAULT_FIXITY),
                    });
                }
                return EId(self.resolve(toks, span, |r, op, a, b| {
                    let span = r.h.espans[a as usize].to(r.h.espans[b as usize]);
                    r.apply_types(EId(op), vec![EId(a), EId(b)], span).0
                }));
            }
            Type::Promoted(n) => {
                let v = self.val_name(n, false, span);
                return node(self, "PromotedT", &[v]);
            }
            Type::PromotedList(l) => {
                let mut r = node(self, "PromotedNilT", &[]);
                for t in self.a.list(l).collect::<Vec<_>>().into_iter().rev() {
                    let t = self.q_type(t);
                    let c = node(self, "PromotedConsT", &[]);
                    r = self.apply_types(c, vec![t, r], span);
                }
                return r;
            }
            Type::Lit(l) => {
                let lit = self.a.lits[l.0 as usize].clone();
                let con = match lit {
                    Lit::Str(_) => "StrTyLit",
                    Lit::Char(_) => "CharTyLit",
                    _ => "NumTyLit",
                };
                let l = self.literal(lit, span);
                let l = node(self, con, &[l]);
                return node(self, "LitT", &[l]);
            }
            Type::Wild => return node(self, "WildCardT", &[]),
            Type::Splice(e) => return self.q_splice(e, "quoteType", span),
        };
        let v: Vec<TypeId> = self.a.list(l).collect();
        let args = v.into_iter().map(|t| self.q_type(t)).collect();
        self.apply_types(head, args, span)
    }

    // ----- declarations -----

    /// Local declarations; their variables stay in scope.
    fn q_local(&mut self, l: List<DeclId>, span: Span) -> EId {
        let ds: Vec<DeclId> = self.a.list(l).collect();
        self.q_decls(&ds, span)
    }
    /// All names first, since declarations can refer to each other.
    fn q_decls(&mut self, ds: &[DeclId], span: Span) -> EId {
        let mut vals: Vec<(Sym, Span)> = Vec::new();
        for d in ds {
            self.declared(*d, &mut vals);
        }
        for (s, sp) in vals {
            self.bind_name(s, sp);
        }
        let parts = self.q_group(ds);
        self.joined(parts, span)
    }
    fn joined(&mut self, parts: Vec<Part>, span: Span) -> EId {
        let mut r = self.e(HExpr::Con(self.h.known.nil), span);
        for p in parts.into_iter().rev() {
            r = match p {
                Part::One(e) => self.con_app(self.h.known.cons, &[e, r], span),
                Part::Many(e) => self.node("append", &[e, r], span),
            };
        }
        r
    }
    fn declared(&mut self, d: DeclId, vals: &mut Vec<(Sym, Span)>) {
        let span = self.a.decl_span(d);
        match self.a[d] {
            Decl::Clause(s, ..) | Decl::Foreign(s, ..) => {
                if !vals.iter().any(|v| v.0 == s) {
                    vals.push((s, span));
                }
            }
            Decl::PatBind(p, _) => self.pat_vars(p, vals),
            Decl::Fixity(a, p, ops) => {
                for s in self.a.list(ops) {
                    self.q.fixity.insert(s, (a, p));
                }
            }
            Decl::TypeSyn(s, ..) => {
                self.bind_type(s, span);
            }
            Decl::Family(i) => {
                self.bind_type(pick(&self.a.family, &self.a.quoted.family, i).name, span);
            }
            Decl::Data(i) | Decl::DataInst(i) => {
                let data = pick(&self.a.data, &self.a.quoted.data, i);
                if matches!(self.a[d], Decl::Data(_)) {
                    self.bind_type(data.name, span);
                }
                for c in self.a.list(data.cons).collect::<Vec<_>>() {
                    let sp = self.a.con_span(c);
                    let c = self.a[c];
                    self.bind_con(c.name, sp);
                    for l in self.a.list(c.labels) {
                        if !vals.iter().any(|v| v.0 == l) {
                            vals.push((l, sp));
                        }
                    }
                }
            }
            Decl::Class(i) => {
                let c = pick(&self.a.class, &self.a.quoted.class, i);
                self.bind_type(c.name, span);
                for d in self.a.list(c.decls).collect::<Vec<_>>() {
                    match self.a[d] {
                        Decl::Sig(vs, _) => vals.extend(self.a.list(vs).map(|s| (s, span))),
                        Decl::Family(_) | Decl::Fixity(..) => self.declared(d, vals),
                        _ => {}
                    }
                }
            }
            Decl::PatSyn(i) => {
                let p = pick(&self.a.patsyn, &self.a.quoted.patsyn, i);
                self.bind_con(p.name, span);
                if p.record {
                    vals.extend(self.a.list(p.args).map(|s| (s, span)));
                }
            }
            _ => {}
        }
    }
    fn bind_con(&mut self, s: Sym, span: Span) {
        let v = self.fresh(s, span);
        self.new_name(s, v, span);
        self.q.cons.insert(s, v);
    }
    fn q_clause(&mut self, d: DeclId) -> EId {
        let span = self.a.decl_span(d);
        let Decl::Clause(_, ps, r) = self.a[d] else { unreachable!() };
        let mark = self.undo.len();
        let ps: Vec<PatId> = self.a.list(ps).collect();
        self.bind_names(&ps);
        let ps = self.q_pats(ps, span);
        let (b, w) = self.q_rhs(r);
        self.restore(mark);
        self.node("Clause", &[ps, b, w], span)
    }
    fn q_group(&mut self, ds: &[DeclId]) -> Vec<Part> {
        let mut out = Vec::new();
        let mut i = 0;
        while i < ds.len() {
            let d = ds[i];
            i += 1;
            let span = self.a.decl_span(d);
            // Types in a declaration have their own variables.
            let old = self.q.types.clone();
            match self.a[d] {
                Decl::Clause(s, ps, r) => {
                    let name = self.defined(s, span);
                    if ps.is_empty() {
                        let p = self.node("VarP", &[name], span);
                        let (b, w) = self.q_rhs(r);
                        out.push(Part::One(self.node("ValD", &[p, b, w], span)));
                        continue;
                    }
                    let mut cs = vec![self.q_clause(d)];
                    while let Some(Decl::Clause(t, ps, _)) = ds.get(i).map(|d| self.a[*d]) {
                        if t != s || ps.is_empty() {
                            break;
                        }
                        cs.push(self.q_clause(ds[i]));
                        i += 1;
                    }
                    let cs = self.items(cs, span);
                    out.push(Part::One(self.node("FunD", &[name, cs], span)));
                }
                Decl::Splice(e) => {
                    let e = self.q_splice(e, "quoteDec", span);
                    out.push(Part::Many(e));
                }
                Decl::Sig(vs, t) | Decl::DefaultSig(vs, t) | Decl::PatSig(vs, t) => {
                    let con = match self.a[d] {
                        Decl::Sig(..) => "SigD",
                        Decl::DefaultSig(..) => "DefaultSigD",
                        _ => "PatSynSigD",
                    };
                    for s in self.a.list(vs).collect::<Vec<_>>() {
                        let t = self.q_sig(t);
                        let s = self.defined(s, span);
                        out.push(Part::One(self.node(con, &[s, t], span)));
                    }
                }
                Decl::Fixity(a, p, ops) => {
                    let dir = match a {
                        Assoc::Left => "InfixL",
                        Assoc::Right => "InfixR",
                        Assoc::None => "InfixN",
                    };
                    for s in self.a.list(ops).collect::<Vec<_>>() {
                        let p = self.number(p as usize, span);
                        let dir = self.node(dir, &[], span);
                        let f = self.node("Fixity", &[p, dir], span);
                        let n = self.node("NoNamespaceSpecifier", &[], span);
                        let unknown = !self.local.contains_key(&s) && !self.q.cons.contains_key(&s);
                        let s = match self.q.types.get(&s) {
                            Some(v) if unknown => self.evar(*v, span),
                            _ => self.defined(s, span),
                        };
                        out.push(Part::One(self.node("InfixD", &[f, n, s], span)));
                    }
                }
                _ => {
                    let e = self.q_decl(d, span);
                    out.push(Part::One(e));
                }
            }
            self.q.types = old;
        }
        out
    }
    fn q_strategy(&mut self, s: u32, via: u32, span: Span) -> EId {
        let s = match s {
            s if s == Strategy::Stock as u32 => Some(self.node("StockStrategy", &[], span)),
            s if s == Strategy::Newtype as u32 => Some(self.node("NewtypeStrategy", &[], span)),
            s if s == Strategy::Anyclass as u32 => Some(self.node("AnyclassStrategy", &[], span)),
            s if s == Strategy::Via as u32 => {
                let t = self.q_type(TypeId(via));
                Some(self.node("ViaStrategy", &[t], span))
            }
            _ => None,
        };
        self.maybe(s, span)
    }
    fn q_field(&mut self, t: TypeId, name: Option<Sym>) -> EId {
        let span = self.a.type_span(t);
        let strict = matches!(self.a[t], Type::Bang(_));
        let u = self.node("NoSourceUnpackedness", &[], span);
        let s = self.node(if strict { "SourceStrict" } else { "NoSourceStrictness" }, &[], span);
        let b = self.node("Bang", &[u, s], span);
        let t = self.q_type(t);
        match name {
            Some(n) => {
                let n = self.defined(n, span);
                self.product(&[n, b, t], span)
            }
            None => self.product(&[b, t], span),
        }
    }
    fn q_con(&mut self, c: ConId) -> EId {
        let span = self.a.con_span(c);
        let c = self.a[c];
        let old = self.q.types.clone();
        let name = self.val_name(Name::unqual(c.name), false, span);
        let gadt = c.result != NONE;
        let forall = self.q_binders(c.forall, Some("SpecifiedSpec"), span);
        let args: Vec<TypeId> = self.a.list(c.args).collect();
        if gadt {
            // Its variables have nothing to do with those of the head.
            if c.forall.is_empty() {
                self.q.types.retain(|s, _| self.names.str(*s).starts_with(|c: char| !c.is_lowercase() && c != '_'));
            }
            let all: Vec<TypeId> = args.iter().copied().chain([TypeId(c.result)]).chain(self.a.list(c.ctx)).collect();
            self.implicit(&all, span);
        }
        let ctx = self.q_types(c.ctx, span);
        let labels: Vec<Sym> = self.a.list(c.labels).collect();
        let fields: Vec<EId> = args.iter().enumerate().map(|(i, t)| self.q_field(*t, labels.get(i).copied())).collect();
        let r = if c.infix && !gadt && fields.len() == 2 {
            self.node("InfixC", &[fields[0], name, fields[1]], span)
        } else {
            let fields = self.items(fields, span);
            if gadt {
                let names = self.items(vec![name], span);
                let t = self.q_type(TypeId(c.result));
                self.node(if labels.is_empty() { "GadtC" } else { "RecGadtC" }, &[names, fields, t], span)
            } else {
                self.node(if labels.is_empty() { "NormalC" } else { "RecC" }, &[name, fields], span)
            }
        };
        self.q.types = old;
        if c.forall.is_empty() && c.ctx.is_empty() {
            return r;
        }
        self.node("ForallC", &[forall, ctx, r], span)
    }
    fn q_data(&mut self, d: DataDecl, inst: bool, span: Span) -> EId {
        let mut args = Vec::new();
        if inst {
            let vars: Vec<TypeId> = self.a.list(d.vars).collect();
            self.implicit(&vars, span);
            args.push(self.q_types(d.ctx, span));
            args.push(self.maybe(None, span));
            let n = self.type_name(Name::unqual(d.name), false, span);
            let f = self.node("ConT", &[n], span);
            let vars = vars.into_iter().map(|t| self.q_type(t)).collect();
            args.push(self.apply_types(f, vars, span));
        } else {
            let n = self.type_name(Name::unqual(d.name), false, span);
            let vars = self.q_binders(d.vars, Some("BndrReq"), span);
            args.extend([self.q_types(d.ctx, span), n, vars]);
        }
        let kind = (d.kind.0 != NONE).then(|| self.q_type(d.kind));
        args.push(self.maybe(kind, span));
        let cons: Vec<ConId> = self.a.list(d.cons).collect();
        let cons: Vec<EId> = cons.into_iter().map(|c| self.q_con(c)).collect();
        args.push(match cons[..] {
            [c] if d.newtype => c,
            _ => self.items(cons, span),
        });
        let deriv: Vec<u32> = self.a.raw(d.deriv).to_vec();
        let mut clauses = Vec::new();
        for g in deriv.chunks(3).collect::<Vec<_>>().chunk_by(|a, b| a[0] == b[0] && a[2] == b[2]) {
            let s = self.q_strategy(g[0][0], g[0][2], span);
            let ts = g.iter().map(|c| self.q_type(TypeId(c[1]))).collect();
            let ts = self.items(ts, span);
            clauses.push(self.node("DerivClause", &[s, ts], span));
        }
        args.push(self.items(clauses, span));
        let con = match (d.newtype, inst) {
            (true, true) => "NewtypeInstD",
            (true, false) => "NewtypeD",
            (false, true) => "DataInstD",
            (false, false) => "DataD",
        };
        self.node(con, &args, span)
    }
    fn split_context(&self, t: TypeId) -> (List<TypeId>, TypeId) {
        match self.a[t] {
            Type::Forall(_, t) => self.split_context(t),
            Type::Qual(c, t) => (c, t),
            _ => (List::empty(), t),
        }
    }
    fn q_equation(&mut self, l: TypeId, r: TypeId, span: Span) -> EId {
        let old = self.q.types.clone();
        // In a class the variables are those of the class.
        self.implicit(&[l], span);
        let none = self.maybe(None, span);
        let (l, r) = (self.q_type(l), self.q_type(r));
        self.q.types = old;
        self.node("TySynEqn", &[none, l, r], span)
    }
    fn q_decl(&mut self, d: DeclId, span: Span) -> EId {
        let node = |s: &mut Self, c, args: &[EId]| s.node(c, args, span);
        match self.a[d] {
            Decl::PatBind(p, r) => {
                let p = self.q_pat(p);
                let (b, w) = self.q_rhs(r);
                node(self, "ValD", &[p, b, w])
            }
            Decl::Data(i) => self.q_data(pick(&self.a.data, &self.a.quoted.data, i), false, span),
            Decl::DataInst(i) => self.q_data(pick(&self.a.data, &self.a.quoted.data, i), true, span),
            Decl::TypeSyn(s, vs, t) => {
                let n = self.type_name(Name::unqual(s), false, span);
                let vs = self.q_binders(vs, Some("BndrReq"), span);
                let t = self.q_type(t);
                node(self, "TySynD", &[n, vs, t])
            }
            Decl::Class(i) => {
                let c = pick(&self.a.class, &self.a.quoted.class, i);
                let n = self.type_name(Name::unqual(c.name), false, span);
                let vs = self.q_binders(c.vars, Some("BndrReq"), span);
                let ctx = self.q_types(c.ctx, span);
                let mut deps = Vec::new();
                let mut raw = self.a.raw(c.deps);
                while let [n, m, rest @ ..] = raw {
                    let (from, rest) = rest.split_at(*n as usize);
                    let (to, rest) = rest.split_at(*m as usize);
                    raw = rest;
                    let l = [from, to].map(|l| {
                        let l = l.iter().filter_map(|s| self.q.types.get(&Sym(*s)).copied()).collect::<Vec<_>>();
                        let l = l.into_iter().map(|v| self.evar(v, span)).collect();
                        self.items(l, span)
                    });
                    deps.push(node(self, "FunDep", &l));
                }
                let deps = self.items(deps, span);
                let ds: Vec<DeclId> = self.a.list(c.decls).collect();
                let old = self.q.class.take();
                let ds = self.q_group(&ds);
                self.q.class = old;
                let ds = self.joined(ds, span);
                node(self, "ClassD", &[ctx, n, vs, deps, ds])
            }
            Decl::Instance(i) => {
                let inst = pick(&self.a.inst, &self.a.quoted.inst, i);
                self.implicit(&[inst.head], span);
                let (ctx, head) = self.split_context(inst.head);
                let class = match self.a[head] {
                    Type::App(f, _) => self.a[f],
                    t => t,
                };
                let class = match class {
                    Type::Con(n) if !self.q.types.contains_key(&n.n) => match self.find_ty(n).first() {
                        Some(Ty::Class(c)) => Some(*c),
                        _ => None,
                    },
                    _ => None,
                };
                let ctx = self.q_types(ctx, span);
                let head = self.q_type(head);
                let ds: Vec<DeclId> = self.a.list(inst.decls).collect();
                let old = std::mem::replace(&mut self.q.class, class);
                let ds = self.q_group(&ds);
                self.q.class = old;
                let ds = self.joined(ds, span);
                let none = self.maybe(None, span);
                node(self, "InstanceD", &[none, ctx, head, ds])
            }
            Decl::Deriving(s, t, via) => {
                self.implicit(&[t], span);
                let s = self.q_strategy(s as u32, via, span);
                let (ctx, head) = self.split_context(t);
                let ctx = self.q_types(ctx, span);
                let head = self.q_type(head);
                node(self, "StandaloneDerivD", &[s, ctx, head])
            }
            Decl::Default(l) => {
                let l = self.q_types(l, span);
                node(self, "DefaultD", &[l])
            }
            Decl::Foreign(s, entity, t) => {
                // GHC writes `static` in front of a name.
                let entity = match self.a.lits.get(entity as usize) {
                    Some(Lit::Str(s)) => "static ".chars().map(|c| c as u32).chain(s.iter().copied()).collect(),
                    _ => Vec::new(),
                };
                let entity = Lit::Str(entity.into());
                let args = [node(self, "CCall", &[]), node(self, "Safe", &[]), self.literal(entity, span)];
                let args = [args[0], args[1], args[2], self.defined(s, span), self.q_sig(t)];
                let f = node(self, "ImportF", &args);
                node(self, "ForeignD", &[f])
            }
            Decl::Family(i) => {
                let f = pick(&self.a.family, &self.a.quoted.family, i);
                let n = self.type_name(Name::unqual(f.name), false, span);
                let old = self.q.types.clone();
                let vs = self.binders(f.vars, Some("BndrReq"), true, span);
                self.q.types = old;
                if f.data {
                    let none = self.maybe(None, span);
                    return node(self, "DataFamilyD", &[n, vs, none]);
                }
                let args = [n, vs, node(self, "NoSig", &[]), self.maybe(None, span)];
                let head = node(self, "TypeFamilyHead", &args);
                if !f.closed {
                    return node(self, "OpenTypeFamilyD", &[head]);
                }
                let eqs: Vec<DeclId> = self.a.list(f.eqs).collect();
                let eqs = eqs.into_iter().map(|d| {
                    let Decl::TyInst(l, r) = self.a[d] else { unreachable!() };
                    self.q_equation(l, r, self.a.decl_span(d))
                });
                let eqs = eqs.collect();
                let eqs = self.items(eqs, span);
                node(self, "ClosedTypeFamilyD", &[head, eqs])
            }
            Decl::TyInst(l, r) => {
                let e = self.q_equation(l, r, span);
                node(self, "TySynInstD", &[e])
            }
            Decl::PatSyn(i) => {
                let p = pick(&self.a.patsyn, &self.a.quoted.patsyn, i);
                let n = self.val_name(Name::unqual(p.name), false, span);
                let mark = self.undo.len();
                let args: Vec<Sym> = self.a.list(p.args).collect();
                if !p.record {
                    args.iter().for_each(|s| self.bind_name(*s, span));
                }
                let vs: Vec<EId> = args.iter().map(|s| self.evar(self.local[s], span)).collect();
                let vs = if p.infix && vs.len() == 2 {
                    node(self, "InfixPatSyn", &vs)
                } else {
                    let vs = self.items(vs, span);
                    node(self, if p.record { "RecordPatSyn" } else { "PrefixPatSyn" }, &[vs])
                };
                let pat = self.q_pat(p.pat);
                self.restore(mark);
                let dir = match p.dir {
                    PatDir::Both => node(self, "ImplBidir", &[]),
                    PatDir::Match => node(self, "Unidir", &[]),
                    PatDir::Explicit => {
                        self.err(span, "a pattern synonym with `where' in a quote is not supported yet");
                        node(self, "Unidir", &[])
                    }
                };
                node(self, "PatSynD", &[n, vs, dir, pat])
            }
            _ => {
                self.err(span, "this declaration is not supported in a quote yet");
                self.e(HExpr::Var(VarId::NONE), span)
            }
        }
    }
}
