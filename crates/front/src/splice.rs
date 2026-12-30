//! Template Haskell splices. They are run before the module that has them is renamed:
//! the program text that they give takes their place, and the module is parsed again.
//!
//! All splices of a module make up one small program, which imports what the module
//! imports. `Shsc.TH.Run` has the other half: it runs them in order, sends the text of
//! each result, and asks what splices want to know about the module. For the answers,
//! the part of the module above the splice is renamed, and checked if types of
//! functions are asked for.
use crate::hir::{ModId, VarId};
use crate::load::{Context, Loader, Source, Unit, LIB};
use crate::phases::report;
use crate::rename::{Names, Output, Renamer, Scope};
use crate::typecheck::{Checked, Typed};
use crate::{reify, rename, typecheck};
use std::io::{BufRead, BufReader, Write};
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::Arc;
use syntax::ast::*;
use syntax::intern::{FxMap, FxSet, Interner, Sym};
use syntax::lexer::Lit;
use syntax::span::{Diag, Span};

pub const RUN: &str = "Shsc.TH.Run";
/// The qualifier for its names in the program that is made here.
pub const QUAL: &str = "R'";

/// A checked program with `main`.
pub struct Program<'a> {
    pub units: &'a [Unit],
    pub mods: &'a [Source],
    pub hir: crate::hir::Hir,
    pub typed: Typed,
    pub names: &'a mut Interner,
    pub main: VarId,
    /// Where its parts may be kept.
    pub place: Option<crate::saved::Place>,
}
/// Makes an executable. The compiler proper sets this; without it there are no splices.
/// It first says what the program is made of, and if the answer is that the executable
/// is there already, that is all.
pub type Build = fn(Program, &Path, &mut dyn FnMut(&[u8]) -> bool) -> Result<(), String>;
pub static BUILD: std::sync::OnceLock<Build> = std::sync::OnceLock::new();

/// The modules that have been renamed and checked while others are still being loaded.
#[derive(Default)]
pub struct Progress {
    pub out: Output,
    pub checked: Option<Checked>,
}

/// What a module with splices defines itself, for the names in their quotes: the
/// program that runs the splices does not have these.
#[derive(Default)]
pub struct Own {
    pub vals: FxMap<Sym, Kind>,
    pub types: FxSet<Sym>,
    pub fixity: FxMap<Sym, (Assoc, u32)>,
    /// Variables of the declarations that have splices inside.
    pub local: Vec<(Span, FxSet<Sym>)>,
}
#[derive(Clone, Copy)]
pub enum Kind {
    Var,
    Con,
    /// Of this constructor.
    Field(Sym),
}
impl Own {
    pub fn is_local(&self, n: Sym, at: Span) -> bool {
        self.local.iter().any(|(s, l)| s.lo <= at.lo && at.hi <= s.hi && l.contains(&n))
    }
}

#[derive(Clone, Copy, PartialEq, Debug)]
enum Place {
    Decls,
    Pat,
    Type,
    Exp,
    Typed,
}

struct Splice {
    span: Span,
    place: Place,
    expr: ExprId,
    /// The part of the module above it that it can ask about.
    above: u32,
}

/// The splices that are not in a quote, in order. Those with others inside have to wait:
/// then it is only the innermost ones.
fn find(a: &Ast) -> Vec<Splice> {
    levels(a).0
}
/// Whether there are splices with others inside.
pub fn nested(a: &Ast) -> bool {
    levels(a).1
}
fn levels(a: &Ast) -> (Vec<Splice>, bool) {
    // Parsing leaves nodes behind when an expression turns out to be a pattern, so more
    // than one can have the same place.
    let mut all: Vec<(Span, u8, Option<(Place, ExprId)>)> = Vec::new();
    for d in &a.decls {
        if let Decl::Splice(e) = a[*d] {
            all.push((a.decl_span(*d), 0, Some((Place::Decls, e))));
        }
    }
    for (p, s) in a.pat.nodes.iter().zip(&a.pat.spans) {
        if let Pat::Splice(e) = p {
            all.push((*s, 1, Some((Place::Pat, *e))));
        }
    }
    for (t, s) in a.ty.nodes.iter().zip(&a.ty.spans) {
        if let Type::Splice(e) = t {
            all.push((*s, 1, Some((Place::Type, *e))));
        }
    }
    for (i, (e, s)) in a.expr.nodes.iter().zip(&a.expr.spans).enumerate() {
        match e {
            Expr::Quote(..) => all.push((*s, 3, None)),
            Expr::Splice(e, typed) => all.push((*s, 2, Some((if *typed { Place::Typed } else { Place::Exp }, *e)))),
            Expr::Quasi(..) => all.push((*s, 2, Some((Place::Exp, ExprId(i as u32))))),
            _ => {}
        }
    }
    all.sort_by_key(|(s, p, _)| (s.lo, std::cmp::Reverse(s.hi), *p));
    let (mut out, mut end, mut above) = (Vec::<Splice>::new(), 0, 0);
    let (mut inner, mut quote) = (Vec::<Splice>::new(), 0);
    for (span, _, what) in all {
        if span.lo < end {
            if span.lo < quote || out.last().is_none_or(|s| s.span.hi != end || s.span.lo == span.lo) {
                continue;
            }
            let Some((place, expr)) = what else {
                quote = span.hi;
                continue;
            };
            if let Some(i) = inner.last().filter(|i| span.lo < i.span.hi) {
                if i.span.lo == span.lo {
                    continue;
                }
                inner.pop();
            }
            inner.push(Splice { span, place, expr, above: out.last().unwrap().above });
            continue;
        }
        end = span.hi;
        if let Some((place, expr)) = what {
            if place == Place::Decls {
                out.push(Splice { span, place, expr, above: span.lo });
                above = span.hi;
            } else {
                out.push(Splice { span, place, expr, above });
            }
        }
    }
    if inner.is_empty() { (out, false) } else { (inner, true) }
}

pub fn used(a: &Ast) -> bool {
    a.decls.iter().any(|d| matches!(a[*d], Decl::Splice(_)))
        || a.pat.nodes.iter().any(|p| matches!(p, Pat::Splice(_)))
        || a.ty.nodes.iter().any(|t| matches!(t, Type::Splice(_)))
        || a.expr.nodes.iter().any(|e| matches!(e, Expr::Splice(..) | Expr::Quasi(..)))
}

/// Whether they may bind names or give instances, and not only stand for an expression or a type.
pub fn loose(a: &Ast) -> bool {
    a.decls.iter().any(|d| matches!(a[*d], Decl::Splice(_))) || a.pat.nodes.iter().any(|p| matches!(p, Pat::Splice(_)))
}

fn own(a: &Ast, splices: &[Splice]) -> Own {
    let mut o = Own::default();
    fn pat(a: &Ast, p: PatId, o: &mut Own) {
        let s = a.pat_span(p);
        for (q, t) in a.pat.nodes.iter().zip(&a.pat.spans) {
            if s.lo <= t.lo && t.hi <= s.hi {
                if let Pat::Var(v) | Pat::As(v, _) = q {
                    o.vals.insert(*v, Kind::Var);
                }
            }
        }
    }
    fn data(a: &Ast, d: DataDecl, o: &mut Own) {
        for c in a.list(d.cons) {
            let c = a[c];
            o.vals.insert(c.name, Kind::Con);
            for l in a.list(c.labels) {
                o.vals.entry(l).or_insert(Kind::Field(c.name));
            }
        }
    }
    fn decl(a: &Ast, d: DeclId, o: &mut Own) {
        match a[d] {
            Decl::Sig(l, _) => a.list(l).for_each(|s| _ = o.vals.entry(s).or_insert(Kind::Var)),
            Decl::Clause(s, ..) | Decl::Foreign(s, ..) => drop(o.vals.entry(s).or_insert(Kind::Var)),
            Decl::PatBind(p, _) => pat(a, p, o),
            Decl::Fixity(d, n, l) => a.list(l).for_each(|s| _ = o.fixity.insert(s, (d, n))),
            Decl::Data(i) => {
                let d = pick(&a.data, &a.quoted.data, i);
                o.types.insert(d.name);
                data(a, d, o);
            }
            Decl::DataInst(i) => data(a, pick(&a.data, &a.quoted.data, i), o),
            Decl::TypeSyn(s, ..) => drop(o.types.insert(s)),
            Decl::Family(i) => drop(o.types.insert(pick(&a.family, &a.quoted.family, i).name)),
            Decl::Class(i) => {
                let c = pick(&a.class, &a.quoted.class, i);
                o.types.insert(c.name);
                for d in a.list(c.decls) {
                    if !matches!(a[d], Decl::Clause(..)) {
                        decl(a, d, o);
                    }
                }
            }
            Decl::PatSyn(i) => {
                let p = pick(&a.patsyn, &a.quoted.patsyn, i);
                o.vals.insert(p.name, Kind::Con);
                if p.record {
                    a.list(p.args).for_each(|s| _ = o.vals.insert(s, Kind::Var));
                }
            }
            _ => {}
        }
    }
    for d in &a.decls {
        decl(a, *d, &mut o);
        let span = a.decl_span(*d);
        let inside = |s: &Splice| s.place != Place::Decls && span.lo <= s.span.lo && s.span.hi <= span.hi;
        if splices.iter().any(inside) {
            o.local.push((span, FxSet::default()));
        }
    }
    let Own { local, .. } = &mut o;
    let mut put = |at: Span, v: Sym| {
        let i = local.partition_point(|l| l.0.lo <= at.lo);
        if let Some((s, l)) = i.checked_sub(1).map(|i| &mut local[i]) {
            if at.hi <= s.hi {
                l.insert(v);
            }
        }
    };
    for (p, s) in a.pat.nodes.iter().zip(&a.pat.spans) {
        if let Pat::Var(v) | Pat::As(v, _) = p {
            put(*s, *v);
        }
    }
    for (t, s) in a.ty.nodes.iter().zip(&a.ty.spans) {
        if let Type::Var(v) = t {
            put(*s, *v);
        }
    }
    for (i, (d, s)) in a.decl.nodes.iter().zip(&a.decl.spans).enumerate() {
        if let (Decl::Clause(v, ..), false) = (d, a.decls.contains(&DeclId(i as u32))) {
            put(*s, *v);
        }
    }
    o
}

/// Makes the module into the program that runs its splices. Everything else of it stays
/// as nodes that nothing refers to, so that errors have the right places.
fn program(a: &mut Ast, splices: &[Splice], names: &mut Interner) {
    let q = names.intern(QUAL);
    let mut name = |s: &str| Name { q, n: names.intern(s) };
    fn push(a: &mut Ast, e: Expr, s: Span) -> ExprId {
        a.expr.nodes.push(e);
        a.expr.spans.push(s);
        ExprId(a.expr.nodes.len() as u32 - 1)
    }
    fn app(a: &mut Ast, f: Name, args: &[ExprId], s: Span) -> ExprId {
        let f = push(a, Expr::Var(f), s);
        let l = list(a, args);
        push(a, Expr::App(f, l), s)
    }
    fn list(a: &mut Ast, l: &[ExprId]) -> List<ExprId> {
        let at = a.extra.len() as u32;
        a.extra.extend(l.iter().map(|e| e.0));
        List::new(at, l.len() as u32)
    }
    let mut all = Vec::new();
    for s in splices {
        let sp = s.span;
        let e = if let Expr::Quasi(n, l) = a[s.expr] {
            let k = match s.place {
                Place::Decls => "QDecs",
                Place::Pat => "QPat",
                Place::Type => "QType",
                _ => "QExp",
            };
            let args = [Expr::Con(name(k)), Expr::Var(n), Expr::Lit(l)].map(|e| push(a, e, sp));
            app(a, name("quasi"), &args, sp)
        } else {
            let f = match s.place {
                Place::Decls => "decsS",
                Place::Pat => "patS",
                Place::Type => "typeS",
                Place::Exp => "expS",
                Place::Typed => "typedS",
            };
            app(a, name(f), &[s.expr], sp)
        };
        all.push(e);
    }
    let sp = splices[0].span;
    let l = list(a, &all);
    let l = push(a, Expr::List(l), sp);
    a.lits.push(Lit::Int(0));
    let from = push(a, Expr::Lit(LitId(a.lits.len() as u32 - 1)), sp);
    let body = app(a, name("run"), &[from, l], sp);
    let at = a.extra.len() as u32;
    a.extra.extend([0, 0, body.0]);
    a.rhs.nodes.push(Rhs { guards: List::new(at, 3), wheres: List::empty() });
    a.rhs.spans.push(sp);
    a.decl.nodes.push(Decl::Clause(names.intern("main"), List::empty(), RhsId(a.rhs.nodes.len() as u32 - 1)));
    a.decl.spans.push(sp);
    a.decls = vec![DeclId(a.decl.nodes.len() as u32 - 1)];
    a.exports = None;
    (a.data, a.class, a.inst, a.family, a.patsyn) = Default::default();
}

/// Results so far, and names that they define with the plain names that others use.
#[derive(Default)]
struct Results {
    texts: Vec<String>,
    /// Those of types have the flag.
    plain: Vec<(String, String, bool)>,
    last: String,
}

/// The column of a place, as the lexer counts.
fn column(src: &str, at: usize) -> usize {
    let start = src[..at].rfind('\n').map_or(0, |i| i + 1);
    src[start..at].chars().fold(1, |c, x| if x == '\t' { (c - 1) / 8 * 8 + 9 } else { c + 1 })
}

/// Whether the text has this word, as one of its own.
fn mentions(src: &str, word: &str) -> bool {
    src.match_indices(word).any(|(i, _)| !src[..i].ends_with(is_word) && !src[i + word.len()..].starts_with(is_word))
}
fn is_word(c: char) -> bool {
    c == '_' || c == '\'' || c.is_alphanumeric()
}

impl Results {
    /// The module up to `end`. Line numbers stay the same, and so do the columns behind
    /// a splice.
    fn text(&self, src: &str, splices: &[Splice], end: usize) -> String {
        let (mut o, mut at) = (String::new(), 0);
        for (s, t) in splices.iter().zip(&self.texts).filter(|s| s.0.span.hi as usize <= end) {
            let (lo, hi) = (s.span.lo as usize, s.span.hi as usize);
            o.push_str(&src[at..lo]);
            o.push_str("{-#SPLICE#-}");
            o.push_str(&self.renamed(t));
            let lines = "\n".repeat(src[lo..hi].matches('\n').count());
            o.push_str(&format!("{{-#SPLICED {}{lines}#-}}", column(src, hi)));
            at = hi;
        }
        o.push_str(&src[at..end]);
        o
    }
    /// With the plain names in place of `x'u5`.
    fn renamed(&self, t: &str) -> String {
        if self.plain.is_empty() || !t.contains("'u") {
            return t.into();
        }
        let map: FxMap<&str, &str> = self.plain.iter().map(|(a, b, _)| (&a[..], &b[..])).collect();
        let mut o = String::with_capacity(t.len());
        let mut rest = t;
        while let Some(c) = rest.chars().next() {
            let n = if c == '"' {
                // Up to the end of the string.
                let mut esc = false;
                let end = rest[1..].find(|c| {
                    let end = c == '"' && !esc;
                    esc = c == '\\' && !esc;
                    end
                });
                end.map_or(rest.len(), |i| i + 2)
            } else if c.is_alphabetic() || c == '_' {
                let n = rest.find(|c| !is_word(c)).unwrap_or(rest.len());
                if let Some(p) = map.get(&rest[..n]) {
                    if p.starts_with(is_word) {
                        o.push_str(p);
                    } else if o.ends_with('`') {
                        o.pop();
                        o.push_str(p);
                        rest = &rest[n + 1..];
                        continue;
                    } else {
                        o.push_str(&format!("({p})"));
                    }
                    rest = &rest[n..];
                    continue;
                }
                n
            } else {
                c.len_utf8()
            };
            o.push_str(&rest[..n]);
            rest = &rest[n..];
        }
        o
    }
}

/// The part of the module above a splice.
struct Above {
    end: u32,
    source: Option<Source>,
    out: Output,
    checked: Option<Checked>,
}

/// Any text as one word, and back.
pub fn enc(s: &str) -> String {
    if s.is_empty() {
        return "%".into();
    }
    let one = |c: char| if c.is_ascii_alphanumeric() || "_.'".contains(c) { c.to_string() } else { format!("%{:x};", c as u32) };
    s.chars().map(one).collect()
}
pub fn dec(s: &str) -> String {
    if s == "%" {
        return String::new();
    }
    let mut parts = s.split('%');
    let mut o = parts.next().unwrap_or("").to_string();
    for p in parts {
        let (h, r) = p.split_once(';').unwrap_or((p, ""));
        o.extend(u32::from_str_radix(h, 16).ok().and_then(char::from_u32));
        o.push_str(r);
    }
    o
}

/// The package of a module in names: `main` for the program.
pub fn package(unit: u32) -> String {
    match unit {
        0 => "main".into(),
        LIB => "base".into(),
        n => format!("package{n}"),
    }
}
/// The package and module that a qualifier in the text of a splice means, see
/// `qualifier` in `Shsc.TH.Print`.
pub fn parts(q: &str) -> Option<(String, String)> {
    let q = q.strip_prefix("Th'")?;
    let mut text = String::new();
    let mut parts = q.split('\'');
    text.push_str(parts.next()?);
    while let (Some(h), r) = (parts.next(), parts.next()) {
        text.extend(u32::from_str_radix(h, 16).ok().and_then(char::from_u32));
        text.push_str(r.unwrap_or(""));
    }
    text.split_once(':').map(|(p, m)| (p.into(), m.into()))
}
/// What a name with such a qualifier means. Code written for GHC may name packages and
/// modules that are not there, such as `ghc-prim` and `GHC.Types`; then the library's
/// names are meant.
pub fn placed<T>(scopes: &[Scope], mods: &[Source], names: &Interner, (p, m): (String, String), get: &dyn Fn(&Names) -> Option<T>) -> Option<T> {
    let scope = |i: usize| scopes.get(i).and_then(|s| get(&s.tops).or_else(|| get(&s.exports)));
    let there = |x: &Source, u: &dyn Fn(u32) -> bool, m: &str| names.str(x.name) == m && !x.boot && u(x.unit);
    let find = |u: &dyn Fn(u32) -> bool, m: &str| mods[..scopes.len()].iter().rposition(|x| there(x, u, m));
    if let Some(i) = find(&|u| package(u) == p, &m) {
        return scope(i);
    }
    let short = m.strip_prefix("GHC.Internal.").unwrap_or(&m);
    let long = format!("GHC.{short}");
    let i = find(&|u| u == LIB, short).or_else(|| find(&|u| u == LIB, &long)).or_else(|| find(&|_| true, &m));
    let all = || (0..scopes.len()).filter(|i| mods[*i].unit == LIB).find_map(|i| get(&scopes[i].tops));
    i.and_then(scope).or_else(all)
}

/// What a run of splices depends on besides what is in the key of their program.
#[derive(Default)]
struct Seen {
    /// The files that were read or not there, if that is all.
    read: Option<Vec<PathBuf>>,
    /// Those that the splices told about.
    watch: Vec<PathBuf>,
}

struct Folder(PathBuf);
impl Drop for Folder {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

pub struct Module<'a> {
    pub file: &'a str,
    pub src: &'a str,
    pub name: Sym,
    pub deps: &'a [usize],
    pub also: &'a [usize],
    pub implicit_prelude: bool,
    pub repl: &'a Option<Context>,
}

impl Loader<'_> {
    fn source(&self, m: &Module, src: String, ast: Ast, derived: Option<Ast>, own: Option<Arc<Own>>) -> Source {
        Source {
            name: m.name,
            file: m.file.into(),
            src,
            ast,
            derived,
            deps: m.deps.to_vec(),
            also: m.also.to_vec(),
            implicit_prelude: m.implicit_prelude,
            unit: self.unit,
            // The program has helpers of its own.
            repl: m.repl.clone().map(|r| Context { recursive: true, ..r }),
            c: None,
            remote: None,
            boot: false,
            of_boot: None,
            missing: false,
            own,
        }
    }

    /// The text of a module with the results of its splices in their places.
    pub fn expand(&mut self, m: &Module, mut ast: Ast) -> Result<String, String> {
        let splices = find(&ast);
        let on = |l: &mut Self, e: &str| ast.exts.iter().any(|x| l.names.str(*x) == e);
        let at = |s: Span, e: String| Diag::new(s, e).show(m.file, m.src);
        if !on(self, "TemplateHaskell") {
            if let Some(s) = splices.iter().find(|s| !matches!(ast[s.expr], Expr::Quasi(..))) {
                let what = if s.place == Place::Decls { "an expression in place of a declaration" } else { "a splice" };
                return Err(at(s.span, format!("{what} needs {{-# LANGUAGE TemplateHaskell #-}}")));
            }
        }
        if splices.is_empty() {
            return Ok(m.src.into());
        }
        let Some(build) = BUILD.get() else { return Err(at(splices[0].span, "splices cannot be run here".into())) };
        let own = Arc::new(own(&ast, &splices));
        let exts: Vec<String> = ast.exts.iter().map(|e| self.names.str(*e).to_string()).collect();
        program(&mut ast, &splices, self.names);
        let s = self.source(m, m.src.into(), ast, None, Some(own.clone()));
        self.mods.push(s);
        let key = self.program_key();
        let s = self.mods.pop().unwrap();
        // All that they can ask for is in the key as well.
        let place = self.kept.as_ref().map(|k| k.0.clone());
        let kept = key.as_ref().zip(place.as_ref());
        if let Some((text, watch)) = kept.and_then(|(k, p)| p.spliced(k)) {
            watch.iter().for_each(|p| self.watched(p));
            self.show(m, &text);
            return Ok(text);
        }
        self.advance()?;
        self.mods.push(s);
        let r = self.build(*build, &key);
        self.mods.pop();
        let (folder, types) = r?;
        let start = std::time::SystemTime::now();
        let mut seen = Seen::default();
        let text = self.run(m, &splices, &own, &exts, &folder, &types, &mut seen)?;
        if let (Some((k, p)), Some(read)) = (kept, seen.read) {
            p.keep_spliced(k, &text, &seen.watch, &read, start);
        }
        self.show(m, &text);
        Ok(text)
    }

    fn watched(&mut self, p: &Path) {
        if let Some(w) = &mut self.watch {
            w(p, std::fs::read(p).ok().as_deref());
        }
    }
    /// For looking at what splices give.
    fn show(&self, m: &Module, text: &str) {
        if let Some(d) = std::env::var_os("SHSC_SPLICES") {
            let _ = std::fs::write(Path::new(&d).join(format!("{}.hs", self.names.str(m.name))), text);
        }
    }

    /// Renames and checks all modules so far.
    fn advance(&mut self) -> Result<(), String> {
        let n = self.mods.len();
        let Progress { out, checked } = std::mem::take(&mut self.progress);
        if out.hir.modules.len() == n && checked.is_some() {
            self.progress = Progress { out, checked };
            return Ok(());
        }
        let out = rename::resume(out, &self.mods, self.names, n, false, None);
        report(&out.hir, &out.errors)?;
        let c = typecheck::resume(checked, &out.hir, self.names, None, n);
        report(&out.hir, &c.errors)?;
        self.progress = Progress { out, checked: Some(c) };
        Ok(())
    }

    /// A hash of everything that the program for the splices of the last module is made
    /// from, or nothing where not all of it is known.
    fn program_key(&self) -> Option<String> {
        let (place, reads) = self.kept.as_ref()?;
        // C libraries that are built here may be other ones next time.
        if self.units.iter().any(|u| !u.c_watch.is_empty() || !u.c_code.is_empty()) {
            return None;
        }
        let n = self.mods.len();
        let (mut used, mut todo) = (vec![false; n], vec![n - 1]);
        while let Some(i) = todo.pop() {
            if !std::mem::replace(&mut used[i], true) {
                let m = &self.mods[i];
                todo.extend(m.deps.iter().chain(&m.also).copied());
                todo.extend((0..n).filter(|&j| self.mods[j].of_boot == Some(i) || m.of_boot == Some(j)));
            }
        }
        let mut key = format!("{}\n{:?}\n", place.key, self.units);
        for m in (0..n).filter(|i| used[*i]).map(|i| &self.mods[i]) {
            let fixed = self.is_fixed(m.unit);
            // Headers may change without a trace here.
            if m.c.is_some() || m.remote.is_some() || m.repl.is_some() || m.missing || !fixed && mentions(&m.src, "capi") {
                return None;
            }
            key.push_str(&format!("{} {:?} {:?} {}\n", m.unit, self.names.str(m.name), m.file, m.boot));
            if !fixed {
                key.push_str(&format!("{} {}\n", m.src.len(), m.src));
            }
        }
        // Modules of fixed packages stay as they are, but the library may be changed.
        let mut lib: Vec<_> = reads.borrow().iter().filter(|r| r.0.starts_with(&self.lib)).cloned().collect();
        lib.sort();
        lib.dedup();
        key.push_str(&format!("{lib:?}\n{:?}", crate::load::archives(&self.units, &self.mods).ok()?));
        Some((place.hash)(key.as_bytes()))
    }

    /// The program, and the types of typed splices that say all, with their places.
    fn build(&mut self, build: Build, key: &Option<String>) -> Result<(Folder, FxMap<u32, String>), String> {
        let n = self.mods.len();
        let dir = cimport::private_folder("splice").map_err(|e| format!("a folder for temporary files: {e}"))?;
        let folder = Folder(dir);
        let exe = folder.0.join("splices");
        let place = self.kept.as_ref().map(|k| k.0.clone());
        if let (Some(k), Some(p)) = (key, &place) {
            if let Some(types) = p.program(k, &exe) {
                return Ok((folder, types));
            }
        }
        let out = rename::resume(self.progress.out.clone(), &self.mods, self.names, n, false, None);
        report(&out.hir, &out.errors)?;
        let typed = self.names.intern("typedS");
        let runs = self.mods.iter().position(|m| self.names.str(m.name) == RUN).and_then(|i| match out.scopes.get(i)?.tops.vals.get(&typed)? {
            crate::rename::Val::Var(v) => Some(*v),
            _ => None,
        });
        let c = typecheck::resume_splices(self.progress.checked.clone(), &out.hir, self.names, out.main, n, runs);
        report(&out.hir, &c.errors)?;
        let asked = reify::Asked::new(&out, Some(&c.t), self.names, &self.mods);
        let types = c.fixed.iter().filter_map(|(at, t)| Some((*at, asked.source(&c.t, *t)?))).collect();
        let main = out.main.expect("the program for splices has `main'");
        let (units, archives) = (&self.units, crate::load::archives(&self.units, &self.mods).ok());
        let p = Program { units: &self.units, mods: &self.mods, hir: out.hir, typed: c.t, names: self.names, main, place: place.clone() };
        // Most changes to a module make no difference to what its splices use.
        let mut code = None;
        let kept = key.as_ref().and(place.as_ref());
        build(p, &exe, &mut |parts| {
            let Some(p) = kept else { return false };
            let k = (p.hash)(&[p.key.as_bytes(), format!("\n{units:?}\n{archives:?}\n").as_bytes(), parts].concat());
            let there = p.code(&k, &exe);
            code = Some((k, there));
            there
        })?;
        if let (Some(k), Some(p), Some((code, there))) = (key, &place, code) {
            p.keep_program(k, &types, &code, (!there).then_some(&exe));
        }
        Ok((folder, types))
    }

    fn run(&mut self, m: &Module, splices: &[Splice], own: &Own, exts: &[String], folder: &Folder, types: &FxMap<u32, String>, seen: &mut Seen) -> Result<String, String> {
        let fail = |i: usize, e: String| Diag::new(splices[i.min(splices.len() - 1)].span, e).show(m.file, m.src);
        let mut c = Command::new(folder.0.join("splices"));
        c.stdin(Stdio::piped()).stdout(Stdio::piped());
        // As with cabal, files are looked up from the folder of the package.
        let dir = self.units.get(self.unit as usize).map(|u| u.parts.dir.clone()).filter(|d| d.is_dir());
        if let Some(d) = &dir {
            c.current_dir(d);
        }
        let mut told = false;
        let mut child = c.spawn().map_err(|e| fail(0, format!("cannot run splices: {e}")))?;
        let (mut to, from) = (child.stdin.take().unwrap(), BufReader::new(child.stdout.take().unwrap()));
        let mut r = Results::default();
        let (mut errors, mut ended, mut temps) = (Vec::new(), false, 0);
        let mut above: Option<Above> = None;
        for line in from.lines() {
            let line = line.map_err(|e| fail(r.texts.len(), format!("the splice sent no text: {e}")))?;
            let (what, rest) = line.split_once(' ').unwrap_or((&line, ""));
            let words: Vec<&str> = rest.split(' ').collect();
            let now = r.texts.len();
            let index = |i: usize| words.get(i).and_then(|w| w.parse::<usize>().ok()).unwrap_or(now);
            let answer = match what {
                "end" => {
                    ended = true;
                    break;
                }
                "done" => {
                    let t = rest.split_once(' ').map_or("", |x| x.1);
                    let typ = splices.get(now).filter(|s| s.place == Place::Typed).and_then(|s| types.get(&s.span.lo));
                    r.texts.push(typ.map_or(t.into(), |typ| format!("({t} :: {typ})")));
                    continue;
                }
                "failed" => break,
                "error" => {
                    errors.push(fail(index(0), dec(words.get(1).unwrap_or(&"%"))));
                    continue;
                }
                "used" => {
                    let at = |w: &&str| dir.as_deref().unwrap_or(Path::new("")).join(dec(w));
                    let read: Vec<PathBuf> = words.iter().filter(|w| !w.is_empty()).map(at).collect();
                    read.iter().for_each(|p| self.watched(p));
                    seen.read = Some(read);
                    continue;
                }
                "warning" => {
                    told = true;
                    let (l, c) = syntax::span::line_col(m.src, splices[index(0).min(splices.len() - 1)].span.lo);
                    eprintln!("{}:{l}:{c}: warning: {}", m.file, dec(words.get(1).unwrap_or(&"%")));
                    continue;
                }
                "names" => {
                    for p in words[1..].chunks(3).filter(|p| p.len() == 3) {
                        let (typ, plain, long) = (p[0] == "t", dec(p[1]), dec(p[2]));
                        let long = long.trim_matches(['(', ')']).to_string();
                        let s = self.names.intern(&plain);
                        let taken = if typ { own.types.contains(&s) } else { own.vals.contains_key(&s) };
                        if !taken && !r.plain.iter().any(|x| x.1 == plain && x.2 == typ && x.0 != long) {
                            r.plain.push((long, plain, typ));
                        }
                    }
                    continue;
                }
                "top" => {
                    r.last.push_str("; ");
                    r.last.push_str(rest);
                    continue;
                }
                "depend" => {
                    let p = PathBuf::from(dec(rest));
                    self.watched(&p);
                    seen.watch.push(p);
                    continue;
                }
                "temp" => {
                    temps += 1;
                    told = true;
                    // In a folder of their own, where nobody else can put a file of that name first.
                    static DIR: std::sync::OnceLock<Option<PathBuf>> = std::sync::OnceLock::new();
                    match DIR.get_or_init(|| cimport::private_folder("files").ok()) {
                        Some(d) => Ok(enc(&d.join(format!("{temps}{}", dec(rest))).display().to_string())),
                        None => Err("no folder for temporary files".to_string()),
                    }
                }
                "location" => {
                    let s = splices[now.min(splices.len() - 1)].span;
                    let ((a, b), (c, d)) = (syntax::span::line_col(m.src, s.lo), syntax::span::line_col(m.src, s.hi));
                    let l = [m.file, &package(self.unit), self.names.str(m.name)].map(enc).join(" ");
                    Ok(format!("{l} {a} {b} {c} {d}"))
                }
                "extensions" => {
                    let more = self.units.get(self.unit as usize).map_or(&[][..], |u| &u.exts);
                    let all: Vec<String> = exts.iter().chain(more).map(|e| enc(e)).collect();
                    Ok(format!("{} {}", all.len(), all.join(" ")))
                }
                _ => {
                    let end = splices.get(now).map_or(m.src.len() as u32, |s| s.above);
                    if above.as_ref().is_none_or(|a| a.end != end) {
                        above = Some(self.above(m, &r.text(m.src, splices, end as usize), end)?);
                    }
                    self.question(what, &words, above.as_mut().unwrap())
                }
            };
            let answer = match answer {
                Ok(a) => format!("ok {a}\n"),
                Err(e) => format!("no {}\n", enc(&e)),
            };
            if to.write_all(answer.as_bytes()).and_then(|()| to.flush()).is_err() {
                break;
            }
        }
        drop(to);
        if !ended || !errors.is_empty() {
            let _ = child.kill();
            let how = child.wait();
            if errors.is_empty() {
                let how = how.map_or(String::new(), |s| format!(" ({s})"));
                errors.push(fail(r.texts.len(), format!("the splice failed{how}")));
            }
            return Err(errors.join("\n"));
        }
        let _ = child.wait();
        let mut text = r.text(m.src, splices, m.src.len());
        if !r.last.is_empty() {
            text.truncate(text.trim_end().len());
            text.push_str("{-#SPLICE#-}");
            text.push_str(&r.renamed(&r.last));
            text.push_str("{-#SPLICED 1#-}\n");
        }
        if told {
            seen.read = None;
        }
        Ok(text)
    }

    fn above(&mut self, m: &Module, text: &str, end: u32) -> Result<Above, String> {
        let mut ast = self.parse(m.file, text)?;
        ast.exports = None;
        ast.name = m.name;
        let mut also = m.also.to_vec();
        let derived = self.derived(m.file, text, &ast, m.deps, &mut also)?;
        let source = self.source(&Module { also: &also, ..*m }, text.into(), ast, derived, None);
        self.mods.push(source);
        let out = rename::resume(self.progress.out.clone(), &self.mods, self.names, self.mods.len(), false, None);
        let source = self.mods.pop().unwrap();
        report(&out.hir, &out.errors)?;
        Ok(Above { end, source: Some(source), out, checked: None })
    }

    fn question(&mut self, what: &str, words: &[&str], a: &mut Above) -> Result<String, String> {
        self.mods.extend(a.source.take());
        let r = self.answer(what, words, a);
        a.source = self.mods.pop();
        r
    }
    fn answer(&mut self, what: &str, words: &[&str], a: &mut Above) -> Result<String, String> {
        // Types that are not written down have to be found out.
        if a.checked.is_none() && matches!(what, "reify" | "type") && reify::needs_types(&a.out, self.names, &self.mods, words) {
            let n = self.mods.len();
            let c = typecheck::resume(self.progress.checked.clone(), &a.out.hir, self.names, None, n);
            report(&a.out.hir, &c.errors)?;
            a.checked = Some(c);
        }
        let ty = match words.last().filter(|_| what == "instances") {
            Some(t) => Some(self.parse("<splice>", &format!("{{-#SPLICE#-}}type Q = Q {}", dec(t)))?),
            None => None,
        };
        reify::Asked::new(&a.out, a.checked.as_ref().or(self.progress.checked.as_ref()).map(|c| &c.t), self.names, &self.mods).answer(what, words, ty.as_ref())
    }
}

impl Renamer<'_> {
    /// Whether a name in a quote is one that only the place of the splice can tell.
    pub fn is_local_there(&self, n: Name, span: Span) -> bool {
        n.q == Sym(0) && self.mods[self.m].own.as_ref().is_some_and(|o| o.is_local(n.n, span))
    }
    /// Whether the module has splices, and this is the program that runs them.
    pub fn runs_splices(&self) -> bool {
        self.mods[self.m].own.is_some()
    }
    pub fn own_module(&self) -> ModId {
        ModId(self.m as u32)
    }
}

/// A new folder that only this user can use, for what is written while compiling.
pub fn private_folder(what: &str) -> Result<PathBuf, String> {
    cimport::private_folder(what).map_err(|e| format!("a folder for temporary files: {e}"))
}
