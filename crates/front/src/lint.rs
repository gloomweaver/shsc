//! `shsc lint`: likely mistakes and code that can be simpler.
//!
//! Works on renamed modules, so names mean what they mean to the compiler: a
//! `length` of your own is not taken for the one from the library. A rule that
//! cannot be sure says nothing.
use crate::hir::*;
use crate::load::Source;
use crate::rename::{Filter, Imp, Output, Ref, Ty, Val};
use std::collections::{HashMap, HashSet};
use syntax::ast::*;
use syntax::intern::{Interner, Sym};
use syntax::lexer::{lex, Lit, Reserved, Tok, Token};
use syntax::span::{Diag, Span};

pub struct Finding {
    pub rule: &'static str,
    pub diag: Diag,
    /// Replacements that keep what the program does.
    pub fix: Vec<(Span, String)>,
}

/// Matching gives up after this many steps.
const STEPS: u32 = 20_000;

struct Lint<'a> {
    s: &'a Source,
    a: &'a Ast,
    o: &'a Output,
    h: &'a Hir,
    mods: &'a [Source],
    m: usize,
    names: &'a Interner,
    toks: Vec<Token>,
    quals: Vec<(Sym, Sym)>,
    /// What this module's text refers to.
    refs: Vec<(Span, Ref)>,
    at: HashMap<Span2, Val>,
    /// Spans of equations and signatures.
    defs: HashSet<Span2>,
    out: Vec<Finding>,
}

type Span2 = (u32, u32);
fn key(s: Span) -> Span2 {
    (s.lo, s.hi)
}
fn inside(a: Span, b: Span) -> bool {
    b.lo <= a.lo && a.hi <= b.hi
}

/// Findings for module `m`, which must be free of errors; `o` comes from
/// `rename_indexed`.
pub fn lint(mods: &[Source], o: &Output, m: usize, names: &mut Interner) -> Vec<Finding> {
    let s = &mods[m];
    if s.missing || s.repl.is_some() || o.index.own.get(m).is_none() {
        return Vec::new();
    }
    let reserved = Reserved::new(names);
    let lexed = lex(&s.src, names, &reserved);
    let refs: Vec<(Span, Ref)> = o.index.refs.iter().filter(|r| r.0 .0 as usize == m).map(|r| (r.1, r.2)).collect();
    let mut l = Lint {
        s, a: &s.ast, o, h: &o.hir, mods, m, names,
        toks: lexed.toks,
        quals: lexed.quals,
        at: refs.iter().filter_map(|(s, r)| if let Ref::Val(v) = r { Some((key(*s), *v)) } else { None }).collect(),
        refs,
        defs: HashSet::new(),
        out: Vec::new(),
    };
    for (d, sp) in l.a.decl.nodes.iter().zip(&l.a.decl.spans) {
        if matches!(d, Decl::Clause(..) | Decl::Sig(..)) {
            l.defs.insert(key(*sp));
        }
    }
    // What is left out by the preprocessor may use anything, and so may splices.
    if !l.a.unrun && !l.a.exts.iter().any(|e| l.names.str(*e) == "CPP") {
        l.imports();
        l.top_level();
        l.locals();
    }
    l.shadowing();
    if !l.a.loose {
        l.patterns();
    }
    l.simpler();
    l.effects();
    let mut out = l.out;
    out.sort_by_key(|f| (f.diag.span.lo, f.rule));
    out
}

/// `src` with the fixes in it. Where two overlap, the first one counts.
pub fn apply(src: &str, found: &[Finding]) -> (String, usize) {
    let (mut out, mut at, mut n) = (String::new(), 0, 0);
    let mut all: Vec<&Finding> = found.iter().filter(|f| !f.fix.is_empty()).collect();
    all.sort_by_key(|f| f.fix[0].0.lo);
    for f in all {
        if f.fix[0].0.lo < at {
            continue;
        }
        for (s, t) in &f.fix {
            out += &src[at as usize..s.lo as usize];
            out += t;
            at = s.hi;
        }
        n += 1;
    }
    out += &src[at as usize..];
    (out, n)
}

/// A pattern as far as matching goes.
#[derive(Clone, PartialEq, Debug)]
enum P {
    Any,
    Con(DConId, Vec<P>),
    /// A number or character.
    Lit(String),
    /// A view pattern: nobody knows when it matches.
    Unknown,
}

impl Lint<'_> {
    fn find(&mut self, rule: &'static str, span: Span, msg: String) {
        self.out.push(Finding { rule, diag: Diag::new(span, msg), fix: Vec::new() });
    }
    fn text(&self, s: Span) -> &str {
        &self.s.src[s.lo as usize..s.hi as usize]
    }
    fn str(&self, s: Sym) -> &str {
        self.names.str(s)
    }
    /// The first `len` bytes of a definition: its name, unless it is infix.
    fn name_span(&self, sp: Span, name: Sym) -> Span {
        let from = self.toks.partition_point(|t| t.span.lo < sp.lo);
        let t = self.toks[from..].iter().take_while(|t| t.span.hi <= sp.hi);
        t.into_iter().find(|t| matches!(t.kind, Tok::VarId | Tok::VarSym | Tok::ConId) && t.val == name.0).map_or(sp, |t| t.span)
    }

    // ----- imports -----

    /// Constructors and fields of a type, or methods of a class.
    fn children(&self, t: Ty) -> Vec<Ref> {
        let vals: Vec<Val> = match t {
            Ty::Con(t) => {
                let cons = &self.h.tycon(t).cons;
                cons.iter().flat_map(|c| std::iter::once(Val::Con(*c)).chain(self.h.con(*c).fields.iter().map(|f| Val::Var(*f)))).collect()
            }
            Ty::Class(c) => self.h.class(c).methods.iter().map(|m| Val::Var(*m)).collect(),
        };
        vals.into_iter().map(Ref::Val).collect()
    }
    fn ref_name(&self, r: Ref) -> Sym {
        match r {
            Ref::Val(Val::Var(v)) => self.h.var(v).name,
            Ref::Val(Val::Con(c)) => self.h.con(c).name,
            Ref::Ty(Ty::Con(t)) => self.h.tycon(t).name,
            Ref::Ty(Ty::Class(c)) => self.h.class(c).name,
            Ref::Mod(m) => self.mods[m].name,
        }
    }
    /// The name brings `r` into scope through import `i`.
    fn gives(&self, i: &Imp, n: Sym, r: Ref) -> bool {
        let ex = &self.o.scopes[i.dep].exports;
        let from = if let Filter::Only(o) = &i.filter { o } else { ex };
        match r {
            Ref::Val(v) => from.has(n, v) && !matches!(&i.filter, Filter::Hiding(h, _) if h.contains(&n)),
            Ref::Ty(t) => from.types.get(&n) == Some(&t) && !matches!(&i.filter, Filter::Hiding(_, h) if h.contains(&n)),
            Ref::Mod(_) => false,
        }
    }

    /// The qualifier that `r` has in `span`; `None` when it is not spelled out.
    fn qualifier(&self, span: Span, n: Sym) -> Option<Sym> {
        let from = self.toks.partition_point(|t| t.span.lo < span.lo);
        for t in self.toks[from..].iter().take_while(|t| t.span.hi <= span.hi) {
            match t.kind {
                Tok::VarId | Tok::ConId | Tok::VarSym | Tok::ConSym if t.val == n.0 => return Some(Sym(0)),
                Tok::QVarId | Tok::QConId | Tok::QVarSym | Tok::QConSym if self.quals[t.val as usize].1 == n => {
                    return Some(self.quals[t.val as usize].0)
                }
                _ => {}
            }
        }
        None
    }

    fn imports(&mut self) {
        let imps = &self.o.scopes[self.m].imports;
        let imports = &self.a.imports;
        let mut used: Vec<HashSet<Ref2>> = vec![HashSet::new(); imports.len()];
        let mut uses: Vec<(Option<Sym>, Ref)> = Vec::new();
        for (sp, r) in &self.refs {
            if imports.iter().any(|i| inside(*sp, i.span)) || matches!(r, Ref::Mod(_)) {
                continue;
            }
            let q = if self.defs.contains(&key(*sp)) { None } else { self.qualifier(*sp, self.ref_name(*r)) };
            uses.push((q, *r));
        }
        // `C {..}` uses the fields without naming them.
        if self.wildcards() {
            for c in uses.clone() {
                if let Ref::Val(Val::Con(c)) = c.1 {
                    uses.extend(self.h.con(c).fields.iter().map(|f| (None, Ref::Val(Val::Var(*f)))));
                }
            }
        }
        let mut whole = vec![false; imports.len()];
        let prelude = imps.iter().find(|i| !i.qualified && self.str(self.mods[i.dep].name) == "Prelude");
        for (k, i) in imps.iter().enumerate().take(imports.len()) {
            for (q, r) in &uses {
                let fits = match q {
                    None => true,
                    Some(q) if *q == Sym(0) => !i.qualified,
                    Some(q) => i.qual == *q,
                };
                // What the Prelude has anyway is no reason to import a whole module.
                let known = *q == Some(Sym(0)) && matches!(i.filter, Filter::All) && prelude.is_some_and(|p| self.gives(p, self.ref_name(*r), *r));
                if fits && !known && self.gives(i, self.ref_name(*r), *r) {
                    used[k].insert(id(*r));
                }
            }
            for e in self.a.exports.iter().flatten().filter(|e| e.module && e.name.n == i.qual && !i.qualified) {
                let _ = e;
                whole[k] = true;
            }
        }
        for (k, i) in imports.iter().enumerate() {
            let empty = !i.hiding && i.items.as_ref().is_some_and(|l| l.is_empty());
            let name = self.str(i.module).to_string();
            let dep = &self.mods[self.s.deps[k]];
            // Splices that did not run may define what is used from it.
            if whole[k] || empty || name == "Prelude" || dep.missing || dep.ast.loose {
                continue;
            }
            if used[k].is_empty() {
                let mut fix = Vec::new();
                let msg = if self.only_instances(k) {
                    // Keeps the instances, which may be what it is for.
                    let end = self.toks[self.toks.partition_point(|t| t.span.lo < i.span.lo)..].iter();
                    let module = end.take_while(|t| t.span.hi <= i.span.hi).find(|t| matches!(t.kind, Tok::ConId | Tok::QConId));
                    if let Some(t) = module {
                        fix.push((i.span, format!("import {} ()", self.text(t.span))));
                    }
                    format!("no name from `{name}' is used; if it is for the instances, write `import {name} ()'")
                } else {
                    fix.push((self.line_of(i.span), String::new()));
                    format!("the import of `{name}' is not used")
                };
                self.find("unused-import", i.span, msg);
                self.out.last_mut().unwrap().fix = fix;
                continue;
            }
            let Some(items) = i.items.as_ref().filter(|_| !i.hiding) else { continue };
            let ex = &self.o.scopes[self.s.deps[k]].exports;
            let unused: Vec<usize> = (0..items.len())
                .filter(|x| {
                    let n = items[*x].name.n;
                    let mut all: Vec<Ref> = Vec::new();
                    if let Some(v @ Val::Var(_)) = ex.vals.get(&n) {
                        all.push(Ref::Val(*v));
                    }
                    if let Some(t) = ex.types.get(&n) {
                        all.push(Ref::Ty(*t));
                        all.extend(self.children(*t));
                    }
                    !all.is_empty() && !all.iter().any(|r| used[k].contains(&id(*r)))
                })
                .collect();
            for x in &unused {
                let it = &items[*x];
                self.find("unused-import", it.span, format!("`{}' is imported from `{name}' but not used", self.str(it.name.n)));
                // Along with the comma after it, or before the last one.
                let fix = if x + 1 < items.len() {
                    Span::new(it.span.lo, items[x + 1].span.lo)
                } else if *x > 0 && !unused.contains(&(x - 1)) {
                    Span::new(items[x - 1].span.hi, it.span.hi)
                } else {
                    continue;
                };
                if !self.text(fix).contains("--") && !self.text(fix).contains("{-") {
                    self.out.last_mut().unwrap().fix = vec![(fix, String::new())];
                }
            }
        }
    }

    /// Import `k` brings instances that no other import here does.
    fn only_instances(&self, k: usize) -> bool {
        let reach = |from: &[usize]| {
            let (mut seen, mut todo) = (HashSet::new(), from.to_vec());
            while let Some(m) = todo.pop() {
                if seen.insert(m) {
                    todo.extend(&self.mods[m].deps);
                }
            }
            seen
        };
        let rest: Vec<usize> = self.s.deps.iter().enumerate().filter(|(i, _)| *i != k).map(|x| *x.1).collect();
        let others = reach(&rest);
        let extra: HashSet<usize> = reach(&[self.s.deps[k]]).difference(&others).copied().collect();
        // An instance next to its class or type is there whenever those are.
        let far = |m: ModId| !extra.contains(&(m.0 as usize));
        self.h.insts.iter().any(|i| {
            !far(i.module) && far(self.h.class(i.class).module) && i.args.iter().all(|t| self.heads(*t).iter().all(|m| far(*m)))
        })
    }
    /// Modules of the type constructors in a type.
    fn heads(&self, t: TId) -> Vec<ModId> {
        match self.h.tys[t.0 as usize] {
            HTy::Con(c) => vec![self.h.tycon(c).module],
            HTy::App(f, l) => self.h.list(l).chain([f]).flat_map(|t| self.heads(t)).collect(),
            HTy::Fun(a, b) => [self.heads(a), self.heads(b)].concat(),
            _ => vec![],
        }
    }

    /// The lines of `s`, with a comment at the end, if there is nothing else on them.
    fn line_of(&self, s: Span) -> Span {
        let src = &self.s.src;
        let lo = src[..s.lo as usize].rfind('\n').map_or(0, |i| i + 1);
        let hi = src[s.hi as usize..].find('\n').map_or(src.len(), |i| s.hi as usize + i + 1);
        let after = src[s.hi as usize..hi].trim();
        let clean = src[lo..s.lo as usize].trim().is_empty() && (after.is_empty() || after.starts_with("--"));
        if clean { Span::new(lo as u32, hi as u32) } else { s }
    }

    /// Some record in the module is written with `..`.
    fn wildcards(&self) -> bool {
        self.a.pat.nodes.iter().any(|p| matches!(p, Pat::Rec(_, _, true)))
            || self.a.field.nodes.iter().any(|f| f.name.n == Sym(0))
    }

    // ----- definitions -----

    fn top_level(&mut self) {
        let header = self.toks[0].kind == Tok::Module;
        if header && self.a.exports.is_none() || self.a.exports.iter().flatten().any(|e| e.module && e.name.n == self.s.name) {
            return;
        }
        let first = self.a.decls.first().map_or(u32::MAX, |d| self.a.decl_span(*d).lo);
        // Every use belongs to the definitions of the declaration that it is in.
        let mut owners: Vec<(Span, Vec<Ref>)> = Vec::new();
        let tops = &self.o.scopes[self.m].tops;
        let val = |s: Sym| tops.vals.get(&s).map(|v| Ref::Val(*v));
        let ty = |s: Sym| tops.types.get(&s).map(|t| Ref::Ty(*t));
        for d in &self.a.decls {
            let own: Vec<Ref> = match self.a[*d] {
                Decl::Clause(s, ..) => val(s).into_iter().collect(),
                Decl::Sig(l, _) => self.a.list(l).filter_map(val).collect(),
                Decl::Foreign(s, ..) => val(s).into_iter().collect(),
                Decl::TypeSyn(s, ..) => ty(s).into_iter().collect(),
                Decl::Data(i) => ty(self.a.data[i as usize].name).into_iter().collect(),
                Decl::Class(i) => ty(self.a.class[i as usize].name).into_iter().collect(),
                _ => vec![],
            };
            owners.push((self.a.decl_span(*d), own));
        }
        let mut edges: HashMap<Ref2, Vec<Ref>> = HashMap::new();
        let mut todo: Vec<Ref> = Vec::new();
        for (sp, r) in &self.refs {
            if self.defs.contains(&key(*sp)) && matches!(r, Ref::Val(Val::Var(v)) if self.h.var(*v).kind != VarKind::Local) && !self.is_method(*r) {
                continue;
            }
            let at = owners.partition_point(|o| o.0.lo <= sp.lo);
            let own = if sp.lo < first || at == 0 { &[][..] } else { &owners[at - 1].1 };
            if own.is_empty() {
                todo.push(*r);
            }
            for o in own {
                edges.entry(id(*o)).or_default().push(*r);
            }
        }
        if !header {
            todo.extend(self.names_main().and_then(val));
        }
        // Record wildcards use fields, and exports of a type their type.
        let mut live: HashSet<Ref2> = HashSet::new();
        while let Some(r) = todo.pop() {
            if !live.insert(id(r)) {
                continue;
            }
            todo.extend(edges.get(&id(r)).into_iter().flatten());
            match r {
                Ref::Val(Val::Con(c)) => {
                    todo.push(Ref::Ty(Ty::Con(self.h.con(c).tycon)));
                    todo.extend(self.h.con(c).fields.iter().map(|f| Ref::Val(Val::Var(*f))));
                }
                Ref::Val(Val::Var(v)) => match self.h.var(v).kind {
                    VarKind::Selector(t) => todo.push(Ref::Ty(Ty::Con(t))),
                    VarKind::Method(c, _) => todo.push(Ref::Ty(Ty::Class(c))),
                    _ => {}
                },
                _ => {}
            }
        }
        let mut told = HashSet::new();
        for (d, (sp, own)) in self.a.decls.clone().iter().zip(&owners) {
            if matches!(self.a[*d], Decl::Sig(..)) {
                continue;
            }
            for r in own {
                let n = self.ref_name(*r);
                if live.contains(&id(*r)) || !told.insert(id(*r)) || self.str(n).starts_with('_') {
                    continue;
                }
                let what = match self.a[*d] {
                    Decl::Data(_) | Decl::TypeSyn(..) => "the type ",
                    Decl::Class(_) => "the class ",
                    _ => "",
                };
                let msg = format!("{what}`{}' is neither used nor exported", self.str(n));
                self.find("unused-definition", self.name_span(*sp, n), msg);
            }
        }
    }
    fn is_method(&self, r: Ref) -> bool {
        matches!(r, Ref::Val(Val::Var(v)) if matches!(self.h.var(v).kind, VarKind::Method(..)))
    }
    fn names_main(&self) -> Option<Sym> {
        self.o.scopes[self.m].tops.vals.keys().copied().find(|s| self.str(*s) == "main")
    }

    fn locals(&mut self) {
        let own = self.o.index.own[self.m].clone();
        // Equations of each local function or variable.
        let mut spans: HashMap<u32, Span> = HashMap::new();
        for (sp, r) in &self.refs {
            if let Ref::Val(Val::Var(v)) = r {
                if self.h.var(*v).kind == VarKind::Local && self.defs.contains(&key(*sp)) {
                    spans.entry(v.0).and_modify(|s| *s = s.to(*sp)).or_insert(*sp);
                }
            }
        }
        let mut used: HashSet<u32> = HashSet::new();
        for i in own.exprs {
            if let HExpr::Var(v) = self.h.exprs[i as usize] {
                let sp = self.h.espans[i as usize];
                if spans.get(&v.0).is_some_and(|s| !inside(sp, *s)) {
                    used.insert(v.0);
                }
            }
        }
        for (v, sp) in spans {
            let n = self.h.var(VarId(v)).name;
            if !used.contains(&v) && !self.str(n).starts_with('_') {
                let msg = format!("`{}' is defined but not used", self.str(n));
                self.find("unused-definition", self.name_span(sp, n), msg);
            }
        }
    }

    fn shadowing(&mut self) {
        let mut told = HashSet::new();
        for (new, old) in &self.o.index.shadows {
            let (v, w) = (self.h.var(*new), self.h.var(*old));
            let name = self.str(v.name).to_string();
            // Record puns and wildcards name variables after fields on purpose.
            if v.module.0 as usize != self.m || name.starts_with('_') || matches!(w.kind, VarKind::Selector(_)) {
                continue;
            }
            let (line, _) = syntax::span::line_col(&self.s.src, self.name_span(w.span, w.name).lo);
            let at = self.name_span(v.span, v.name);
            if told.insert(key(at)) {
                self.find("shadowing", at, format!("`{name}' hides the `{name}' of line {line}"));
            }
        }
    }

    // ----- patterns -----

    fn pat(&self, p: PId) -> P {
        match self.h.pats[p.0 as usize] {
            HPat::Wild | HPat::Var(_) | HPat::Lazy(_) => P::Any,
            HPat::As(_, p) | HPat::Bang(p) | HPat::Sig(p, _) => self.pat(p),
            HPat::Con(c, l) => P::Con(c, self.h.list(l).map(|p| self.pat(p)).collect()),
            HPat::Lit(l, neg) => match &self.h.lits[l as usize] {
                Lit::Str(s) => {
                    let k = &self.h.known;
                    let chars = s.iter().rev().map(|c| P::Lit(format!("{:?}", Lit::Char(*c))));
                    chars.fold(P::Con(k.nil, vec![]), |rest, c| P::Con(k.cons, vec![c, rest]))
                }
                l => P::Lit(format!("{neg}{l:?}")),
            },
            HPat::View(..) => P::Unknown,
        }
    }
    /// The right-hand side always applies once the patterns match.
    fn certain(&self, r: RId, left: &mut u32) -> bool {
        let r = self.h.rhss[r.0 as usize];
        let mut sure = false;
        for (g, _) in self.h.guards(r) {
            sure |= self.h.list(g).all(|s| match self.h.stmts[s.0 as usize] {
                HStmt::Guard(e) => match self.h.exprs[e.0 as usize] {
                    HExpr::Var(v) => v == self.h.known.otherwise,
                    HExpr::Con(c) => c == self.h.known.true_,
                    _ => false,
                },
                HStmt::Let(_) => true,
                HStmt::Bind(p, _) => {
                    let p = self.pat(p);
                    !unknown(&p) && self.missing(&[vec![p]], 1, left).is_none()
                }
            });
        }
        sure
    }

    fn patterns(&mut self) {
        // Only what stands in the source; `do`, updates and others make cases too.
        let mut real: HashSet<Span2> = HashSet::new();
        for (e, sp) in self.a.expr.nodes.iter().zip(&self.a.expr.spans) {
            if matches!(e, Expr::Case(..) | Expr::LamCase(..)) {
                real.insert(key(*sp));
            }
        }
        let alts: HashSet<Span2> = self.a.alt.spans.iter().map(|s| key(*s)).collect();
        let own = self.o.index.own[self.m].clone();
        for i in own.exprs {
            if let HExpr::Case(_, ms) = self.h.exprs[i as usize] {
                let sp = self.h.espans[i as usize];
                if real.contains(&key(sp)) && self.h.list(ms).all(|m| alts.contains(&key(self.h.mspans[m.0 as usize]))) {
                    let end = self.text(sp).find('\n').map_or(sp.hi, |n| sp.lo + n as u32);
                    self.equations(ms, Span::new(sp.lo, end), "this case");
                }
            }
        }
        for b in &self.h.binds {
            let BindKind::Fun(v, ms) = b.kind else { continue };
            if b.module.0 as usize != self.m || ms.len == 0 {
                continue;
            }
            let first = self.h.mspans[self.h.nth(ms, 0).0 as usize];
            if self.h.list(ms).all(|m| self.defs.contains(&key(self.h.mspans[m.0 as usize]))) {
                let n = self.h.var(v).name;
                // Methods in instances have made-up names.
                let name = self.toks.get(self.toks.partition_point(|t| t.span.lo < first.lo)).map_or(first, |t| t.span);
                let at = self.name_span(first, n);
                let at = if at == first { name } else { at };
                let what = format!("`{}'", self.text(at));
                self.equations(ms, at, &what);
            }
        }
    }

    fn equations(&mut self, ms: List<MatchId>, at: Span, what: &str) {
        let mut left = STEPS;
        let mut rows: Vec<Vec<P>> = Vec::new();
        let mut width = 0;
        for m in self.h.list(ms) {
            let sp = self.h.mspans[m.0 as usize];
            let m = self.h.matches[m.0 as usize];
            let row: Vec<P> = self.h.list(m.pats).map(|p| self.pat(p)).collect();
            width = row.len();
            let vague = row.iter().any(unknown);
            if !vague && !rows.is_empty() && !self.useful(&rows, &row, &mut left) && left > 0 {
                let end = self.text(sp).find('\n').map_or(sp.hi, |n| sp.lo + n as u32);
                self.find("unreachable", Span::new(sp.lo, end), "never reached: the patterns above match everything that this one does".into());
            }
            if !vague && self.certain(m.rhs, &mut left) {
                rows.push(row);
            }
        }
        if width == 0 {
            return;
        }
        if let Some(w) = self.missing(&rows, width, &mut left).filter(|_| left > 0) {
            let one = w.len() == 1;
            let w: Vec<String> = w.iter().map(|p| self.show(p, !one)).collect();
            self.find("missing-pattern", at, format!("{what} has no match for: {}", w.join(" ")));
        }
    }

    /// Something that no row matches.
    fn missing(&self, rows: &[Vec<P>], width: usize, left: &mut u32) -> Option<Vec<P>> {
        if width == 0 {
            return rows.is_empty().then(Vec::new);
        }
        if *left == 0 {
            return None;
        }
        *left -= 1;
        let heads: Vec<&P> = rows.iter().map(|r| &r[0]).filter(|p| **p != P::Any).collect();
        let rest = || -> Vec<Vec<P>> { rows.iter().filter(|r| r[0] == P::Any).map(|r| r[1..].to_vec()).collect() };
        let Some(first) = heads.first() else {
            let mut w = self.missing(&rest(), width - 1, left)?;
            w.insert(0, P::Any);
            return Some(w);
        };
        let P::Con(c, _) = first else {
            let mut w = self.missing(&rest(), width - 1, left)?;
            w.insert(0, P::Any);
            return Some(w);
        };
        let cons = &self.h.tycon(self.h.con(*c).tycon).cons;
        for c in cons {
            let n = self.arity(*c);
            if !heads.iter().any(|h| matches!(h, P::Con(d, _) if d == c)) {
                // The type may rule it out, which is not known here.
                if self.h.con(*c).result.is_some() || !self.h.con(*c).ctx.is_empty() {
                    continue;
                }
                if let Some(mut w) = self.missing(&rest(), width - 1, left) {
                    w.insert(0, P::Con(*c, vec![P::Any; n]));
                    return Some(w);
                }
            } else if let Some(mut w) = self.missing(&spread(rows, *c, n), n + width - 1, left) {
                let tail = w.split_off(n);
                return Some([vec![P::Con(*c, w)], tail].concat());
            }
        }
        None
    }
    fn arity(&self, c: DConId) -> usize {
        self.h.con(c).args.len().max(self.h.con(c).strict.len())
    }
    /// Whether `row` matches something that `rows` do not.
    fn useful(&self, rows: &[Vec<P>], row: &[P], left: &mut u32) -> bool {
        if *left == 0 || rows.is_empty() {
            return true;
        }
        let Some(first) = row.first() else { return false };
        *left -= 1;
        match first {
            P::Con(c, args) => {
                let row = [args, &row[1..]].concat();
                self.useful(&spread(rows, *c, args.len()), &row, left)
            }
            P::Lit(_) => {
                let rows: Vec<_> = rows.iter().filter(|r| r[0] == P::Any || r[0] == *first).map(|r| r[1..].to_vec()).collect();
                self.useful(&rows, &row[1..], left)
            }
            _ => {
                let mut heads: Vec<DConId> = Vec::new();
                for r in rows {
                    if let P::Con(c, _) = r[0] {
                        if !heads.contains(&c) {
                            heads.push(c);
                        }
                    }
                }
                let all = heads.first().is_some_and(|c| self.h.tycon(self.h.con(*c).tycon).cons.len() == heads.len());
                if all {
                    return heads.into_iter().any(|c| {
                        let n = self.arity(c);
                        let row = [vec![P::Any; n], row[1..].to_vec()].concat();
                        self.useful(&spread(rows, c, n), &row, left)
                    });
                }
                let rows: Vec<_> = rows.iter().filter(|r| r[0] == P::Any).map(|r| r[1..].to_vec()).collect();
                self.useful(&rows, &row[1..], left)
            }
        }
    }

    fn show(&self, p: &P, nested: bool) -> String {
        let P::Con(c, args) = p else { return "_".into() };
        let name = self.str(self.h.con(*c).name);
        if name.starts_with("(,") {
            return format!("({})", args.iter().map(|a| self.show(a, false)).collect::<Vec<_>>().join(", "));
        }
        let args: Vec<String> = args.iter().map(|a| self.show(a, true)).collect();
        let s = match &args[..] {
            [] => return name.into(),
            [a, b] if name.starts_with(':') => format!("{a} {name} {b}"),
            _ if name.starts_with(':') => format!("({name}) {}", args.join(" ")),
            _ => format!("{name} {}", args.join(" ")),
        };
        if nested { format!("({s})") } else { s }
    }

    // ----- simpler code -----

    /// `e` is the name `want` from the bundled library.
    fn is(&self, e: ExprId, want: &[&str]) -> bool {
        let v = match (self.a[e], self.at.get(&key(self.a.expr_span(e)))) {
            (Expr::Var(_), Some(Val::Var(v))) => (self.h.var(*v).name, self.h.var(*v).module),
            (Expr::Con(_), Some(Val::Con(c))) => (self.h.con(*c).name, self.h.con(*c).module),
            _ => return false,
        };
        want.contains(&self.str(v.0)) && self.mods[v.1 .0 as usize].unit == crate::load::LIB
    }
    fn bare(&self, mut e: ExprId) -> ExprId {
        while let Expr::Paren(i) = self.a[e] {
            e = i;
        }
        e
    }
    fn truth(&self, e: ExprId) -> Option<bool> {
        let e = self.bare(e);
        if self.is(e, &["True"]) { Some(true) } else { self.is(e, &["False"]).then_some(false) }
    }
    /// The argument in `f x` and `f $ x`.
    fn call(&self, e: ExprId, f: &[&str]) -> Option<ExprId> {
        match self.a[self.bare(e)] {
            Expr::App(g, l) if l.len == 1 && self.is(g, f) => self.a.list(l).next(),
            Expr::Ops(l) if l.len == 3 => {
                let l: Vec<ExprId> = self.a.list(l).collect();
                (self.is(l[0], f) && self.is(l[1], &["$"])).then_some(l[2])
            }
            _ => None,
        }
    }

    fn simpler(&mut self) {
        for i in 0..self.a.expr.nodes.len() {
            let sp = self.a.expr.spans[i];
            match self.a.expr.nodes[i] {
                Expr::Paren(e) => {
                    let inner = self.a.expr_span(e);
                    if matches!(self.a[e], Expr::Paren(_)) && self.text(inner).starts_with('(') && inner.lo > sp.lo && inner.hi < sp.hi {
                        self.find("simplify", sp, "two pairs of parentheses where one is enough".into());
                        let gaps = [Span::new(sp.lo, inner.lo), Span::new(inner.hi, sp.hi)];
                        if gaps.iter().all(|g| self.text(*g).trim().len() == 1) && !self.text(sp).contains('\n') {
                            self.out.last_mut().unwrap().fix = gaps.map(|g| (g, String::new())).to_vec();
                        }
                    }
                }
                Expr::If(c, t, f) => {
                    let msg = match (self.truth(t), self.truth(f)) {
                        (Some(true), Some(false)) => "`if c then True else False' is just `c'",
                        (Some(false), Some(true)) => "`if c then False else True' is just `not c'",
                        (Some(_), Some(_)) => "both branches are the same",
                        _ => continue,
                    };
                    self.find("simplify", sp, msg.into());
                    if self.truth(t) == Some(true) && self.truth(f) == Some(false) && !self.text(sp).contains('\n') {
                        // Everything to the right belongs to `else`, so only what
                        // comes before decides about parentheses.
                        let before = self.toks.partition_point(|t| t.span.lo < sp.lo).checked_sub(1).map(|i| self.toks[i].kind);
                        let free = matches!(before, Some(Tok::Equals | Tok::RArrow | Tok::LParen | Tok::LBracket | Tok::Comma));
                        let c = self.text(self.a.expr_span(c)).to_string();
                        self.out.last_mut().unwrap().fix = vec![(sp, if free { c } else { format!("({c})") })];
                    }
                }
                Expr::Ops(l) => {
                    let l: Vec<ExprId> = self.a.list(l).collect();
                    for k in 1..l.len().saturating_sub(1) {
                        if self.is(l[k], &["==", "/="]) && (self.truth(l[k - 1]).is_some() || self.truth(l[k + 1]).is_some()) {
                            let sp = self.a.expr_span(l[k - 1]).to(self.a.expr_span(l[k + 1]));
                            self.find("simplify", sp, "comparing with True or False: use the condition itself, or `not'".into());
                        }
                    }
                    if l.len() == 3 {
                        let zero = |e: ExprId| self.text(self.a.expr_span(e)) == "0" && matches!(self.a[e], Expr::Lit(_));
                        let len = |e: ExprId| self.call(e, &["length"]).is_some();
                        let eq = self.is(l[1], &["=="]);
                        let some = self.is(l[1], &["/="]) || self.is(l[1], &[">"]) && zero(l[2]) || self.is(l[1], &["<"]) && zero(l[0]);
                        if (len(l[0]) && zero(l[2]) || zero(l[0]) && len(l[2])) && (eq || some) {
                            let to = if eq { "null" } else { "not (null ...)" };
                            self.find("simplify", sp, format!("`length' goes through the whole list to compare with 0; use `{to}'"));
                        }
                        if self.call(ExprId(i as u32), &["concat"]).is_some_and(|x| self.maps(x)) {
                            self.find("simplify", sp, "`concat' of a `map' is `concatMap'".into());
                        }
                    }
                }
                Expr::App(..) => {
                    if self.call(ExprId(i as u32), &["concat"]).is_some_and(|x| self.maps(x)) {
                        self.find("simplify", sp, "`concat' of a `map' is `concatMap'".into());
                    }
                }
                Expr::Do(l) => {
                    let l: Vec<StmtId> = self.a.list(l).collect();
                    let [.., b, r] = l[..] else { continue };
                    let (Stmt::Bind(p, _), Stmt::Expr(r)) = (self.a[b], self.a[r]) else { continue };
                    let (Pat::Var(x), Some(y)) = (self.a[p], self.call(r, &["return", "pure"])) else { continue };
                    if matches!(self.a[self.bare(y)], Expr::Var(n) if n == Name::unqual(x)) {
                        let sp = self.a.stmt_span(b);
                        let n = self.str(x).to_string();
                        self.find("simplify", sp, format!("`{n} <- a' and then `{}' is just `a'", self.text(self.a.expr_span(r))));
                    }
                }
                _ => {}
            }
        }
    }

    // ----- pureC -----

    /// `pureC` around a call that returns `()`: it can only be there for its
    /// effect, which then happens when somebody looks at the `()`, if ever.
    fn effects(&mut self) {
        for i in 0..self.a.expr.nodes.len() {
            let args: Vec<ExprId> = match self.a.expr.nodes[i] {
                Expr::App(f, l) if self.is(self.bare(f), &["pureC"]) => self.a.list(l).take(1).collect(),
                Expr::Ops(l) => {
                    let l: Vec<ExprId> = self.a.list(l).collect();
                    let on = |w: &[ExprId]| self.is(self.bare(w[0]), &["pureC"]) && self.is(w[1], &["$", ".", "$!", "<$>"]);
                    l.windows(3).filter(|w| on(w)).map(|w| w[2]).collect()
                }
                _ => continue,
            };
            for e in args {
                let Some((sp, v)) = self.does(e) else { continue };
                if self.returns_unit(v) {
                    let n = self.text(sp).to_string();
                    let m = format!("`{n}' returns `()', so it is called for its effect, and `pureC' may drop, repeat or delay that; run it in IO");
                    self.find("pure-effect", self.a.expr_span(ExprId(i as u32)), m);
                }
            }
        }
    }
    /// The function whose result `e` is, as far as it is plain to see.
    fn does(&self, e: ExprId) -> Option<(Span, VarId)> {
        match self.a[e] {
            Expr::Paren(e) | Expr::App(e, _) => self.does(e),
            Expr::Ops(l) => self.does(self.a.list(l).next()?),
            Expr::Do(l) => match self.a[self.a.list(l).last()?] {
                Stmt::Expr(e) => self.does(e),
                _ => None,
            },
            Expr::Var(_) => match self.at.get(&key(self.a.expr_span(e)))? {
                Val::Var(v) => Some((self.a.expr_span(e), *v)),
                _ => None,
            },
            _ => None,
        }
    }
    fn returns_unit(&self, v: VarId) -> bool {
        let v = self.h.var(v);
        if !matches!(v.kind, VarKind::Top | VarKind::Foreign(_)) {
            return false;
        }
        let a = &self.mods[v.module.0 as usize].ast;
        let sig = a.decls.iter().find_map(|d| match a[*d] {
            Decl::Sig(l, t) if a.list(l).any(|n| n == v.name) => Some(t),
            Decl::Foreign(n, _, t) if n == v.name => Some(t),
            _ => None,
        });
        let Some(mut t) = sig else { return false };
        loop {
            t = match a[t] {
                Type::Fun(_, r) | Type::Forall(_, r) | Type::Qual(_, r) => r,
                Type::App(f, l) => {
                    let unit = a.list(l).next().is_some_and(|x| matches!(a[x], Type::Tuple(l) if l.len == 0) || matches!(a[x], Type::TupleCon(0)));
                    return unit && matches!(a[f], Type::Con(n) if self.str(n.n) == "IO");
                }
                _ => return false,
            }
        }
    }

    fn maps(&self, e: ExprId) -> bool {
        matches!(self.a[self.bare(e)], Expr::App(m, l) if l.len == 2 && self.is(m, &["map"]))
    }
}

/// The rows that match constructor `c`, with its arguments as columns.
fn spread(rows: &[Vec<P>], c: DConId, n: usize) -> Vec<Vec<P>> {
    rows.iter()
        .filter_map(|r| match &r[0] {
            P::Any => Some([vec![P::Any; n], r[1..].to_vec()].concat()),
            P::Con(d, args) if *d == c => Some([args, &r[1..]].concat()),
            _ => None,
        })
        .collect()
}
fn unknown(p: &P) -> bool {
    match p {
        P::Unknown => true,
        P::Con(_, l) => l.iter().any(unknown),
        _ => false,
    }
}

/// `Ref` as something to put in a set.
type Ref2 = (u8, u32);
fn id(r: Ref) -> Ref2 {
    match r {
        Ref::Val(Val::Var(v)) => (0, v.0),
        Ref::Val(Val::Con(c)) => (1, c.0),
        Ref::Ty(Ty::Con(t)) => (2, t.0),
        Ref::Ty(Ty::Class(c)) => (3, c.0),
        Ref::Mod(m) => (4, m as u32),
    }
}
