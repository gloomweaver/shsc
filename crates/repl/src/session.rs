//! What has been loaded and typed so far, and how new input is run.
//!
//! Every input becomes a small module of its own behind the library and the
//! user's modules. The front end goes on from what it knows of those. Only the parts that an input needs are compiled again,
//! except for constants: the evaluator keeps those, see `live`.
use crate::eval::{Evaluator, Outcome};
use crate::show::Show;
use front::hir::{ModId, VarId};
use front::load::{Context, Loader, Source, Unit};
use front::named::Named;
use front::rename::{self, Filter, Val, PROMPT_QUAL};
use front::splice::Progress;
use front::typecheck::{self, Typed};
use front::types::TyNode;
use std::path::{Path, PathBuf};
use std::rc::Rc;
use syntax::ast::{Ast, Decl, Expr, Pat, PatId, Stmt};
use syntax::intern::{FxMap, Interner, Sym};
use syntax::lexer::{self, Reserved, Tok};
use syntax::parser;
use syntax::span::{excerpt, line_col, Diag, HIDDEN_LINE};

pub const INPUT: &str = "<interactive>";

/// One entry of the scope at the prompt.
#[derive(Clone, PartialEq, Debug)]
pub enum Open {
    /// The text of an `import`.
    Import(String),
    /// `*M`: everything at the top level of a loaded module.
    Inside(String, bool),
}

/// The program as the front end sees it, with an empty module for the prompt
/// at its end.
pub struct Front {
    pub out: rename::Output,
    pub typed: Typed,
    pub at: usize,
}
type Errors = Vec<(ModId, Diag)>;

/// What the front end found out about the first modules, all without errors.
#[derive(Clone)]
struct Known {
    out: rename::Output,
    checked: typecheck::Checked,
}

/// A module made from an input.
struct Input {
    index: usize,
    /// Holds results of an action, which are gone if the evaluator dies.
    ran: bool,
}

/// Compiler flags and linker flags for C.
pub type CFlags = (Vec<String>, Vec<String>);
/// Finds the C libraries of the project here.
pub type FindC = fn() -> Res<CFlags>;

/// Finds the packages of the project here, or those that these imports name. The file is
/// the one that they are for, unless the prompt itself has some.
pub type FindPackages = fn(Option<&Path>, &[Named]) -> Res<Vec<Unit>>;

#[derive(Default)]
struct Fixed {
    set: front::phases::Set,
    packages: String,
    /// How many modules there are with them.
    end: usize,
    known: Option<Rc<Known>>,
}

pub struct Session {
    pub names: Interner,
    lib: PathBuf,
    pub dirs: Vec<PathBuf>,
    find_packages: FindPackages,
    /// The prompt and its packages. A package keeps its number while modules are loaded.
    pub units: Vec<Unit>,
    /// What the packages were found for.
    named: Option<Vec<Named>>,
    find_c: FindC,
    /// What it found, for the compiler and the linker.
    c: CFlags,
    c_error: Option<String>,
    pub mods: Vec<Source>,
    /// Modules after this one are candidates or probes.
    kept: usize,
    /// How many modules belong to the prompt itself.
    base: usize,
    /// For these, which are some of the first `kept`.
    known: Option<Rc<Known>>,
    /// The next input has splices, which need what is known so far.
    splices: bool,
    /// Modules of the library and packages that the targets need come next. Loading again
    /// keeps them if this is still the same.
    fixed: Fixed,
    pub open: Vec<Open>,
    /// The module that holds the imports of `open`.
    scope: Option<usize>,
    inputs: Vec<Input>,
    pub loaded: Vec<usize>,
    pub targets: Vec<String>,
    pub exts: Vec<String>,
    count: u32,
    /// Constants the evaluator holds, by module and name.
    live: FxMap<(Sym, Sym), u64>,
    ev: Option<Evaluator>,
    pub args: Vec<String>,
    pub prog: String,
    /// Results are printed in colour.
    pub colour: bool,
    front: Option<Front>,
}

pub type Res<T> = Result<T, String>;

fn private() -> Res<PathBuf> {
    front::splice::private_folder("shsci")
}

/// What an input is.
#[derive(Debug, Clone, PartialEq)]
enum Kind {
    /// Declarations, with a leading `let` blanked out.
    Decls(String),
    /// The variables of `pattern <- action`.
    Bind(Vec<String>),
    Expr,
}

/// What became of an input that was accepted.
pub enum Ran {
    /// The names it defined.
    Done(Vec<String>),
    /// An exception ended it; nothing was defined.
    Failed,
}

impl Session {
    pub fn new(lib: PathBuf, dirs: Vec<PathBuf>, find_c: FindC, find_packages: FindPackages) -> Res<Session> {
        let mut s = Session {
            names: Interner::new(),
            lib,
            dirs,
            find_packages,
            units: vec![Unit::default()],
            named: None,
            find_c,
            c: CFlags::default(),
            c_error: None,
            mods: Vec::new(),
            kept: 0,
            base: 0,
            known: None,
            splices: false,
            fixed: Fixed::default(),
            open: Vec::new(),
            scope: None,
            inputs: Vec::new(),
            loaded: Vec::new(),
            targets: Vec::new(),
            exts: Vec::new(),
            count: 0,
            live: FxMap::default(),
            ev: None,
            args: Vec::new(),
            prog: "<interactive>".into(),
            colour: false,
            front: None,
        };
        s.loading(|l| {
            for m in [front::load::BASE, "Shsc.Interactive", "Prelude"] {
                let m = l.names.intern(m);
                l.module(m, INPUT)?;
            }
            Ok(())
        })?;
        s.base = s.mods.len();
        s.fixed.end = s.base;
        s.kept = s.base;
        s.rescope()?;
        Ok(s)
    }

    /// Runs `f` with a loader that adds to our modules.
    fn loading<T>(&mut self, f: impl FnOnce(&mut Loader) -> Res<T>) -> Res<T> {
        self.front = None;
        let mut dirs = vec![PathBuf::new()];
        dirs.extend(self.dirs.iter().cloned());
        let mut units = self.units.clone();
        dirs.append(&mut units[0].dirs);
        units[0].dirs = dirs;
        let mods = std::mem::take(&mut self.mods);
        let mut l = Loader::with_units(&mut self.names, units, self.lib.clone()).with_modules(mods);
        l.for_c(&self.c.0, self.c_error.as_ref());
        if let Some(k) = self.known.as_ref().filter(|_| self.splices) {
            l.progress = Progress { out: k.out.clone(), checked: Some(k.checked.clone()) };
        }
        let r = f(&mut l);
        self.mods = std::mem::take(&mut l.mods);
        r
    }
    /// Gets the packages that the targets and the imports of the prompt need.
    fn give_packages(&mut self, targets: &[String]) {
        let mut named = Vec::new();
        let none = Default::default();
        let dirs = [&[PathBuf::new()], &self.dirs[..]].concat();
        for t in targets {
            let file = self.target(t);
            named.extend(file.iter().flat_map(|f| front::named::packages(f, &dirs, &none)));
        }
        let of_files = named.len();
        for o in &self.open {
            if let Open::Import(t) = o {
                named.extend(front::named::imports(t, false).into_iter().filter_map(|i| i.1).map(|package| Named { package, file: INPUT.into(), line: 1 }));
            }
        }
        if self.named.as_ref() == Some(&named) {
            return;
        }
        let file = targets.last().filter(|_| named.len() == of_files).map(|t| Path::new(t.trim_start_matches('*')));
        match (self.find_packages)(file, &named) {
            Ok(us) => {
                self.adopt(us);
                self.named = Some(named);
            }
            Err(e) => {
                self.units[0].wrong = Some(e.split_once(": error: ").map_or(e.as_str(), |x| x.1).to_string());
                self.named = None;
            }
        }
    }
    /// Starts the modules anew with those of the library and packages that the targets
    /// seem to need. If these are the ones that were there, they stay.
    fn give_fixed(&mut self, targets: &[String]) {
        let packages = format!("{:?}", self.units.iter().enumerate().skip(1).collect::<Vec<_>>());
        let files: Vec<PathBuf> = targets.iter().filter_map(|t| self.target(t)).collect();
        // The file of a target may be anywhere.
        self.mods.truncate(self.fixed.end);
        let set = self.loading(|l| Ok(files.iter().flat_map(|f| l.guess(f)).collect::<front::phases::Set>())).unwrap_or_default();
        if set != self.fixed.set || packages != self.fixed.packages {
            self.mods.truncate(self.base);
            self.fixed = Fixed { set, packages, end: self.base, known: None };
            let set = self.fixed.set.clone();
            if self.loading(|l| l.all(&set)).is_ok() {
                self.fixed.end = self.mods.len();
            } else {
                // What is wrong shows when the targets are loaded.
                self.mods.truncate(self.base);
                self.fixed.set.clear();
            }
        }
        self.kept = self.fixed.end;
        self.known = self.fixed.known.clone();
    }
    /// The file of something to load.
    fn target(&self, t: &str) -> Option<PathBuf> {
        let t = t.trim_start_matches('*');
        if t.ends_with(".hs") || t.ends_with(".lhs") {
            return Some(PathBuf::from(t));
        }
        let rel = t.replace('.', "/");
        let mut dirs = [PathBuf::new()].into_iter().chain(self.dirs.iter().cloned());
        dirs.find_map(|d| ["hs", "lhs"].map(|e| d.join(format!("{rel}.{e}"))).into_iter().find(|p| p.is_file()))
    }

    /// Takes new units, where those that were there keep their numbers.
    fn adopt(&mut self, new: Vec<Unit>) {
        fn put(k: u32, new: &[Unit], to: &mut Vec<Option<u32>>, all: &mut Vec<Unit>) -> u32 {
            if let Some(i) = to[k as usize] {
                return i;
            }
            let mut u = new[k as usize].clone();
            // Only to be sure that it ends.
            to[k as usize] = Some(0);
            u.deps = u.deps.iter().map(|d| put(*d, new, to, all)).collect();
            u.reexported.iter_mut().for_each(|r| r.1 = put(r.1, new, to, all));
            let i = all.iter().skip(1).position(|o| (&o.name, &o.dirs, &o.deps) == (&u.name, &u.dirs, &u.deps)).map_or(all.len(), |i| i + 1);
            if i == all.len() {
                all.push(u);
            }
            to[k as usize] = Some(i as u32);
            i as u32
        }
        let Some(first) = new.first() else { return };
        let mut to = vec![None; new.len()];
        let deps = first.deps.iter().map(|d| put(*d, &new, &mut to, &mut self.units)).collect();
        self.units[0] = Unit { deps, ..first.clone() };
    }
    /// Does a package here have this module?
    fn in_package(&self, module: &str) -> bool {
        self.units[0].deps.iter().any(|d| {
            let u = &self.units[*d as usize];
            u.exposed.iter().flatten().any(|m| m == module) || u.reexported.iter().any(|r| r.0 == module)
        })
    }
    /// Looks for C libraries again, as `shsc link` may have been used.
    fn find_libraries(&mut self) {
        let (c, e) = match (self.find_c)() {
            Ok(c) => (c, None),
            Err(e) => (CFlags::default(), Some(e)),
        };
        if c != self.c {
            // Functions that were missing may be there now.
            if let Some(ev) = &mut self.ev {
                ev.headers = usize::MAX;
            }
        }
        (self.c, self.c_error) = (c, e);
    }
    /// Gives the evaluator the C functions that the modules ask for.
    fn give_libraries(&mut self) -> Res<()> {
        let calls = |m: &&Source| m.c.is_some() || m.unit != front::load::LIB && m.ast.decls.iter().any(|d| matches!(m.ast[*d], syntax::ast::Decl::Foreign(..)));
        let headers = self.mods.iter().filter(calls).count();
        let ev = self.ev.as_mut().unwrap();
        if headers == 0 || ev.headers == headers {
            return Ok(());
        }
        let mut objects = Vec::new();
        for m in self.mods.iter().filter_map(|m| m.c.as_ref()) {
            objects.extend(m.object(false)?);
        }
        let mut libs = self.c.1.clone();
        front::load::remotes(&self.mods).iter().for_each(|r| libs.extend(r.libs.iter().cloned()));
        let archives = front::load::archives(&self.units, &self.mods)?;
        let given = &mut self.ev.as_mut().unwrap().given;
        libs.splice(0..0, archives.into_iter().filter(|a| !given.contains(a)).collect::<Vec<_>>());
        given.extend(libs.iter().filter(|l| l.ends_with(".a")).cloned());
        if !objects.is_empty() || !libs.is_empty() {
            let dir = private()?;
            let out = dir.join("c.so");
            let ev = self.ev.as_mut().unwrap();
            let r = back::link::shared(&out, &objects, &libs).and_then(|()| ev.library(&out));
            let _ = std::fs::remove_dir_all(&dir);
            r?;
        }
        self.ev.as_mut().unwrap().headers = headers;
        Ok(())
    }
    /// Loads the C functions behind `capi` imports.
    fn give_capi(&mut self, l: &[(ModId, String, String)]) -> Res<()> {
        let ev = self.ev.as_ref().unwrap();
        let new: Vec<_> = l.iter().filter(|c| !ev.given.contains(&c.2)).map(|(m, h, t)| (self.mods[m.0 as usize].unit, h.clone(), t.clone())).collect();
        if new.is_empty() {
            return Ok(());
        }
        let objects: Vec<PathBuf> = front::load::capi(&self.units, &new)?.into_iter().map(PathBuf::from).collect();
        let dir = private()?;
        let out = dir.join("capi.so");
        let ev = self.ev.as_mut().unwrap();
        let r = back::link::shared(&out, &objects, &[]).and_then(|()| ev.library(&out));
        let _ = std::fs::remove_dir_all(&dir);
        ev.given.extend(new.into_iter().map(|c| c.2));
        r
    }
    /// Forgets modules that were only tried.
    fn settle(&mut self) {
        if self.mods.len() > self.kept {
            self.mods.truncate(self.kept);
            self.front = None;
        }
    }

    fn context(&self, extra: Option<usize>) -> Context {
        let star = |o: &Open| match o {
            Open::Inside(m, _) => self.find_loaded(m),
            Open::Import(_) => None,
        };
        Context {
            recursive: true,
            generated: Vec::new(),
            session: self.inputs.iter().rev().map(|i| i.index).collect(),
            inside: self.open.iter().filter_map(star).chain(self.scope).chain(extra).collect(),
        }
    }
    pub fn find_loaded(&self, name: &str) -> Option<usize> {
        self.loaded.iter().copied().find(|i| self.names.str(self.mods[*i].name) == name)
    }

    fn pragma(&self, prelude: bool) -> String {
        let mut v: Vec<&str> = self.exts.iter().map(String::as_str).collect();
        if !prelude {
            v.push("NoImplicitPrelude");
        }
        if v.is_empty() { String::new() } else { format!("{{-# LANGUAGE {} #-}}", v.join(", ")) }
    }
    /// The hidden first line, up to and with `where`.
    fn head(&mut self, prelude: bool) -> String {
        self.count += 1;
        format!("{}{} module Ghci{} where ", HIDDEN_LINE as char, self.pragma(prelude), self.count)
    }

    /// Whether the scope leaves out the Prelude, as an explicit import or a
    /// `*` module does.
    pub fn plain_prelude(&self) -> bool {
        !self.open.iter().any(|o| match o {
            Open::Inside(..) => true,
            Open::Import(t) => import_name(t) == "Prelude",
        })
    }

    /// Makes the module with the imports anew after `open` has changed.
    pub fn rescope(&mut self) -> Res<()> {
        self.settle();
        if self.open.iter().any(|o| matches!(o, Open::Import(_))) {
            self.give_packages(&self.targets.clone());
        }
        if self.open.iter().any(|o| matches!(o, Open::Import(t) if import_name(t).starts_with('"'))) {
            self.find_libraries();
        }
        let mut text = self.head(self.plain_prelude());
        for o in &self.open {
            if let Open::Import(t) = o {
                text += "\n";
                text += t;
            }
        }
        text += "\n";
        let i = self.loading(|l| l.text(INPUT.into(), text, None, None)).map_err(no_location)?;
        // An import may name things that do not exist.
        self.advance();
        let done = self.known.as_ref().map(|k| k.out.clone()).unwrap_or_default();
        let r = rename::resume(done, &self.mods, &mut self.names, self.mods.len(), false, None);
        if !r.errors.is_empty() {
            let e = self.render(&r.errors, 0, usize::MAX);
            self.settle();
            return Err(e);
        }
        self.kept = self.mods.len();
        self.scope = Some(i);
        Ok(())
    }

    /// Changes the scope, or leaves it alone if that is an error.
    pub fn reopen(&mut self, open: Vec<Open>) -> Res<()> {
        let old = std::mem::replace(&mut self.open, open);
        let r = self.rescope();
        if r.is_err() {
            self.open = old;
        }
        r
    }

    /// Modules that the input names without importing them, as in
    /// `Data.Char.toUpper 'a'`.
    fn implicit(&mut self, text: &str) -> Res<Option<usize>> {
        let mut found: Vec<String> = Vec::new();
        for q in qualifiers(text) {
            let known = self.open.iter().any(|o| match o {
                Open::Import(t) => import_alias(t) == q,
                Open::Inside(m, _) => *m == q,
            });
            if known || found.contains(&q) {
                continue;
            }
            let file = format!("{}.hs", q.replace('.', "/"));
            let sym = self.names.intern(&q);
            let here = self.mods.iter().any(|m| m.name == sym);
            if here || self.in_package(&q) || self.dirs.iter().chain([&PathBuf::new(), &self.lib]).any(|d| d.join(&file).is_file()) {
                found.push(q);
            }
        }
        if found.is_empty() {
            return Ok(None);
        }
        let mut text = self.head(false);
        found.iter().for_each(|m| text += &format!("\nimport qualified {m}"));
        text += "\n";
        self.loading(|l| l.text(INPUT.into(), text, None, None)).map(Some)
    }

    // ----- front end -----

    /// Finds out all about the modules that stay.
    fn advance(&mut self) {
        let old = self.known.take().filter(|k| k.checked.modules <= self.kept);
        if old.as_ref().is_some_and(|k| k.checked.modules == self.kept) {
            self.known = old;
            return;
        }
        let (mods, names, to) = (&self.mods, &mut self.names, self.kept);
        let r = guarded(|| {
            let (out, checked) = match old.map(Rc::unwrap_or_clone) {
                Some(k) => (k.out, Some(k.checked)),
                None => Default::default(),
            };
            let out = rename::resume(out, mods, names, to, false, None);
            if !out.errors.is_empty() {
                return None;
            }
            let checked = typecheck::resume(checked, &out.hir, names, None, to);
            checked.errors.is_empty().then(|| Rc::new(Known { out, checked }))
        });
        self.known = r.ok().flatten();
        if self.kept == self.fixed.end {
            self.fixed.known = self.known.clone();
        }
    }

    /// Renames and checks all modules. Without a result, renaming failed.
    fn check(&mut self) -> (Option<Front>, Errors) {
        self.advance();
        let (done, checked) = self.known.as_ref().map(|k| (k.out.clone(), Some(k.checked.clone()))).unwrap_or_default();
        let (mods, names) = (&self.mods, &mut self.names);
        let r = guarded(|| {
            let mut out = rename::resume(done, mods, names, mods.len(), false, None);
            if !out.errors.is_empty() {
                return (None, std::mem::take(&mut out.errors));
            }
            let c = typecheck::resume(checked, &out.hir, names, None, mods.len());
            (Some(Front { out, typed: c.t, at: mods.len() - 1 }), c.errors)
        });
        r.unwrap_or_else(|e| (None, vec![(ModId(self.mods.len() as u32 - 1), Diag::new(Default::default(), e))]))
    }

    /// The input stands in lines `first` to `last`; what is outside of them
    /// was made for it.
    fn render(&self, errors: &[(ModId, Diag)], first: usize, last: usize) -> String {
        let mut v: Vec<((usize, usize), &str, &str, String)> = Vec::new();
        for (m, d) in errors {
            let m = &self.mods[m.0 as usize];
            let mut at = line_col(&m.src, d.span.lo);
            if m.file == INPUT && !(first..=last).contains(&at.0) {
                at = (first.max(1), 1);
                v.push((at, &d.msg, &m.file, String::new()));
                continue;
            }
            v.push((at, &d.msg, &m.file, excerpt(&m.src, at.0, at.1, d.width(&m.src))));
        }
        v.sort();
        // One mistake often shows in several places.
        let mut seen: Vec<&str> = Vec::new();
        v.retain(|e| !seen.contains(&e.1) && { seen.push(e.1); true });
        v.iter().map(|((l, c), m, f, x)| format!("{f}:{l}:{c}: error: {m}{x}")).collect::<Vec<_>>().join("\n")
    }

    /// The program so far, for commands that only look at it.
    pub fn view(&mut self) -> Res<&Front> {
        if self.front.is_none() {
            let f = self.probe("", "", "")?;
            self.front = Some(f);
        }
        Ok(self.front.as_ref().unwrap())
    }

    /// Checks `text` in the scope of the prompt, between generated parts.
    pub fn probe(&mut self, before: &str, text: &str, after: &str) -> Res<Front> {
        self.settle();
        let extra = self.implicit(text)?;
        let ctx = self.context(extra);
        let text = self.head(false) + "{" + before + "\n" + text + "\n" + after + "}";
        self.loading(|l| l.text(INPUT.into(), text, None, Some(ctx)))?;
        match self.check() {
            (Some(f), e) if e.is_empty() => Ok(f),
            (_, e) => Err(self.render(&e, 1, usize::MAX)),
        }
    }
    /// What `name` was defined as by the probe `f`.
    pub fn probed(&self, f: &Front, name: &str) -> Option<VarId> {
        self.top(f, f.at, name)
    }
    fn top(&self, f: &Front, module: usize, name: &str) -> Option<VarId> {
        let tops = &f.out.scopes[module].tops.vals;
        let found = tops.iter().find(|(n, _)| self.names.str(**n) == name);
        match found {
            Some((_, Val::Var(v))) => Some(*v),
            _ => None,
        }
    }

    // ----- running input -----

    fn classify(&mut self, text: &str, line: usize) -> Res<Kind> {
        let reserved = Reserved::new(&mut self.names);
        let pragma = self.pragma(true);
        let lines = text.lines().count().max(1);
        let explain = |e: &Diag, src: &str| {
            if line_col(src, e.span.lo).0 < line + lines {
                return e.show(INPUT, src);
            }
            let (l, c) = (line + lines - 1, text.lines().last().map_or(0, |l| l.chars().count()) + 1);
            let why = "parse error: the input ends too early (or brackets or indentation are wrong)";
            format!("{INPUT}:{l}:{c}: error: {why}") + &excerpt(src, l, c, 1)
        };
        let mut parse = |src: &str| -> Result<Ast, String> {
            let mut l = lexer::lex(src, &mut self.names, &reserved);
            if let Some(e) = l.errors.first() {
                return Err(explain(e, src));
            }
            parser::parse(&mut l, &mut self.names).map_err(|e| explain(&e, src))
        };
        let pad = "\n".repeat(line);
        let hidden = HIDDEN_LINE as char;
        let src = format!("{hidden}{pragma} module M where {{ x = do {{{pad}{text}\n;x }} }}");
        let stmt = match parse(&src) {
            Ok(a) => {
                let mut stmts = Vec::new();
                for d in &a.decls {
                    if let Decl::Clause(_, _, r) = a[*d] {
                        if let Some((_, e)) = a.guards(a[r]).next() {
                            if let Expr::Do(l) = a[e] {
                                stmts = a.list(l).collect();
                            }
                        }
                    }
                }
                match stmts[..] {
                    [s, _] if a.decls.len() == 1 => match a[s] {
                        Stmt::Expr(_) => return Ok(Kind::Expr),
                        Stmt::Bind(p, _) => {
                            let mut v = Vec::new();
                            self.pat_vars(&a, p, &mut v);
                            return Ok(Kind::Bind(v));
                        }
                        Stmt::Let(_) => {
                            let at = a.stmt_span(s).lo as usize;
                            let mut t = src[..at].rsplit('\n').next().unwrap().to_string();
                            let lines = src[..at].matches('\n').count() - line;
                            t = "\n".repeat(lines) + &t + "   " + &src[at + 3..src.len() - "\n;x } }".len()];
                            return Ok(Kind::Decls(t));
                        }
                    },
                    _ => Err(format!("{INPUT}:{line}:1: error: more than one statement; use `:{{' and `:}}' around a `do' block")),
                }
            }
            Err(e) => Err(e),
        };
        let toks = lexer::lex(text, &mut self.names, &reserved).toks;
        let looks = toks.first().is_some_and(|t| {
            matches!(t.kind, Tok::Class | Tok::Data | Tok::Default | Tok::Deriving | Tok::Foreign | Tok::Infix)
                || matches!(t.kind, Tok::Infixl | Tok::Infixr | Tok::Instance | Tok::Newtype | Tok::Type)
        });
        let mut parse = |src: &str| parser::parse(&mut lexer::lex(src, &mut self.names, &reserved), &mut self.names).map_err(|e| explain(&e, src));
        match (parse(&format!("{hidden}{pragma} module M where{pad}{text}\n")), stmt) {
            // An expression alone could be a splice of declarations, but here it is what to run.
            (Ok(a), Ok(k)) if a.decls.iter().any(|d| matches!(a[*d], Decl::Splice(_))) => Ok(k),
            (Ok(_), _) => Ok(Kind::Decls(text.to_string())),
            (Err(e), Err(_)) if looks || toks.iter().any(|t| t.kind == Tok::Equals) && toks[0].kind != Tok::Let => Err(e),
            (_, Err(e)) => Err(e),
            (Err(e), Ok(k)) => {
                let _: Kind = k;
                Err(e)
            }
        }
    }

    fn pat_vars(&self, a: &Ast, p: PatId, out: &mut Vec<String>) {
        let mut add = |n: Sym| out.push(self.names.str(n).to_string());
        match a[p] {
            Pat::Var(n) => add(n),
            Pat::As(n, q) => {
                add(n);
                self.pat_vars(a, q, out);
            }
            Pat::Sum(q, ..) => self.pat_vars(a, q, out),
            Pat::Con(_, l) | Pat::Ops(l) | Pat::Tuple(l) | Pat::Unboxed(l) | Pat::List(l) => {
                a.list(l).for_each(|q| self.pat_vars(a, q, out))
            }
            Pat::Rec(_, l, _) => {
                for f in a.list(l) {
                    let f = a[f];
                    if f.val == syntax::ast::NONE {
                        out.push(self.names.str(f.name.n).to_string());
                    } else {
                        self.pat_vars(a, PatId(f.val), out);
                    }
                }
            }
            Pat::Lazy(q) | Pat::Bang(q) | Pat::Sig(q, _) | Pat::View(_, q) | Pat::Paren(q) => self.pat_vars(a, q, out),
            Pat::TyArg(_) => {}
            Pat::Wild | Pat::Splice(_) | Pat::Lit(_) | Pat::NegLit(_) => {}
        }
    }

    /// The input with the code that its splices give in their place. They run once,
    /// although the input is tried in several ways.
    fn expand(&mut self, text: &str, line: usize, bind: bool, ctx: &Context) -> Res<String> {
        let pad = "\n".repeat(line);
        let (open, close) = if bind { ("do {", "\n; ghci'v }}") } else { ("(", "\n) }") };
        let before = self.head(false) + "{ ghci'v = " + open + &pad;
        self.advance();
        self.splices = true;
        let r = self.loading(|l| l.text(INPUT.into(), format!("{before}{text}{close}"), None, Some(ctx.clone())));
        self.splices = false;
        r?;
        let src = self.mods.pop().unwrap().src;
        Ok(src[before.len()..src.len() - close.len()].to_string())
    }

    /// Runs a statement or adds declarations. `line` is where the input
    /// starts, for messages.
    pub fn input(&mut self, text: &str, line: usize) -> Res<Ran> {
        self.settle();
        let kind = self.classify(text, line)?;
        let extra = self.implicit(text)?;
        let mut ctx = self.context(extra);
        ctx.recursive = matches!(kind, Kind::Decls(_));
        ctx.generated = ["ghci'r", "ghci'v", "ghci'main"].map(|n| self.names.intern(n)).to_vec();
        let reserved = Reserved::new(&mut self.names);
        let toks = lexer::lex(&format!("{}\n{text}", self.pragma(true)), &mut self.names, &reserved).toks;
        let spliced = toks.iter().any(|t| matches!(t.kind, Tok::Splice | Tok::Quasi));
        let expanded;
        let text = if spliced && !matches!(kind, Kind::Decls(_)) {
            expanded = self.expand(text, line, matches!(kind, Kind::Bind(_)), &ctx)?;
            &expanded
        } else {
            text
        };
        if spliced && matches!(kind, Kind::Decls(_)) {
            self.advance();
            self.splices = true;
        }
        let end = line + text.lines().count().max(1) - 1;
        let pad = "\n".repeat(line);
        let g = PROMPT_QUAL;
        let display = if self.colour { "displayColour" } else { "display" };
        let import = format!("{{ import qualified Shsc.Interactive as {g}; ");
        let bodies = match &kind {
            Kind::Decls(t) => vec![format!("{pad}{t}\n")],
            Kind::Bind(vars) => {
                let v = vars.join(", ");
                vec![format!(
                    "{import}ghci'r@({g}.Results ({v})) = {g}.run (do {{{pad}{text}\n;{g}.give ({v}) }}); \
                     ghci'main = {g}.after ghci'r ({g}.give ()) }}"
                )]
            }
            Kind::Expr => {
                let run = format!("{import}ghci'r@({g}.Results it@ghci'v) = {g}.run ({pad}{text}\n); ghci'main = {g}.after ghci'r");
                vec![
                    format!("{run} ({g}.{display} ghci'v) }}"),
                    format!("{run} ({g}.give ()) }}"),
                    format!("{import}it = ghci'v; ghci'v = ({pad}{text}\n); ghci'main = {g}.{display} ghci'v }}"),
                ]
            }
        };
        for b in &bodies {
            let text = self.head(false) + b;
            let ctx = ctx.clone();
            let r = self.loading(|l| l.text(INPUT.into(), text, None, Some(ctx)));
            if r.is_err() {
                self.splices = false;
            }
            r?;
        }
        self.splices = false;
        // What splices need may have been loaded before the input.
        let first = self.mods.len() - bodies.len();
        let (front, errors) = self.check();
        let of = |i: usize| -> Errors { errors.iter().filter(|(m, _)| m.0 as usize == i).cloned().collect() };
        let last = self.mods.len() - 1;
        let Some(mut front) = front else { return Err(self.render(&of(last), line, end)) };
        // A result of type `()` is not shown.
        let it = if bodies.len() == 3 { self.top(&front, first, "it") } else { None };
        let quiet = it.is_some_and(|v| {
            let t = &mut front.typed;
            let ty = typecheck::zonk(&mut t.tys, &mut t.metas, t.var_ty[v.0 as usize]);
            matches!(t.tys.node(ty), TyNode::Con(c, _) if c == front.out.hir.known.t_unit)
        });
        let fits = |i: &usize| of(*i).is_empty() && !(quiet && *i == first);
        let Some(chosen) = (first..=last).find(fits) else {
            let mut e = of(last);
            if e.is_empty() {
                e = errors.clone();
            }
            // Fine but for the part that shows the result?
            let src = &self.mods[last].src;
            if bodies.len() == 3 && e.iter().all(|(_, d)| !(line..=end).contains(&line_col(src, d.span.lo).0)) {
                if let Some(v) = self.top(&front, last, "it") {
                    let t = front.typed.var_ty[v.0 as usize];
                    let t = self.show_of(&mut front).argument(t);
                    // It was meant to be run, so say why that did not work.
                    let e = of(first + 1);
                    if t.starts_with("(IO ") && !e.is_empty() {
                        return Err(self.render(&e, line, end));
                    }
                    return Err(format!("{INPUT}:{line}:1: error: no instance for `Show {t}' to print the result with"));
                }
            }
            return Err(self.render(&e, line, end));
        };
        front.at = chosen;
        let made = self.defined(&front, chosen);
        let ran = !matches!(kind, Kind::Decls(_));
        if ran {
            let main = self.top(&front, chosen, "ghci'main").unwrap();
            if let Outcome::Failed = self.execute(front, main, Some(chosen))? {
                self.settle();
                return Ok(Ran::Failed);
            }
        }
        let m = self.mods.drain(first..).nth(chosen - first).unwrap();
        self.mods.push(m);
        self.front = None;
        self.kept = self.mods.len();
        self.inputs.push(Input { index: first, ran });
        Ok(Ran::Done(made))
    }

    /// Values that module `m` defines, in order.
    fn defined(&self, f: &Front, m: usize) -> Vec<String> {
        let vals = f.out.scopes[m].tops.vals.values();
        let mut v: Vec<VarId> = vals.filter_map(|v| if let Val::Var(v) = v { Some(*v) } else { None }).collect();
        v.sort_unstable();
        let name = |v: VarId| self.names.str(f.out.hir.var(v).name);
        v.into_iter().map(name).filter(|n| !n.starts_with("ghci'") && !n.contains(['$', '#'])).map(String::from).collect()
    }

    /// Compiles what `main` needs and runs it. `trial` is a module whose
    /// constants only stay if this ends well.
    fn execute(&mut self, mut f: Front, main: VarId, trial: Option<usize>) -> Res<Outcome> {
        let lib = f.out.hir.modules.iter().position(|m| self.names.str(m.name) == "Shsc.Interactive").unwrap();
        f.out.hir.known.main_wrapper = self.top(&f, lib, if self.colour { "startColour" } else { "start" }).unwrap();
        let at: FxMap<Sym, usize> = self.mods.iter().enumerate().map(|(i, m)| (m.name, i)).collect();
        let mut keep = mid::desugar::Session { from: self.base as u32, ..Default::default() };
        for ((m, n), a) in &self.live {
            if let Some(Val::Var(v)) = at.get(m).and_then(|i| f.out.scopes[*i].tops.vals.get(n)) {
                keep.made.insert(*v, *a);
            }
        }
        let names = &mut self.names;
        let (p, keep, capi) = guarded(|| {
            let (mut c, keep) = mid::desugar::desugar_part(&f.out.hir, f.typed, names, main, keep);
            let errors = mid::optimise(&mut c, false, cfg!(debug_assertions));
            if errors.is_empty() { Ok((back::stg::lower(&mut c), keep, std::mem::take(&mut c.capi))) } else { Err(errors.join("\n")) }
        })??;
        if self.ev.is_none() {
            let mut ev = Evaluator::start()?;
            let mut args = vec![self.prog.clone()];
            args.extend(self.args.iter().cloned());
            ev.set_args(&args)?;
            self.ev = Some(ev);
        }
        self.give_libraries()?;
        self.give_capi(&capi)?;
        let ev = self.ev.as_mut().unwrap();
        let r = ev.load(&p).and_then(|(main, kept)| Ok((ev.run(main)?, kept)));
        let (r, kept) = match r {
            Ok(x) => x,
            Err(e) => return Err(self.died(e)),
        };
        for (v, a) in keep.kept.iter().zip(kept) {
            let v = f.out.hir.var(*v);
            let ok = matches!(r, Outcome::Done) || Some(v.module.0 as usize) != trial;
            if let Some(a) = a.filter(|_| ok) {
                self.live.insert((self.mods[v.module.0 as usize].name, v.name), a);
            }
        }
        Ok(r)
    }

    /// Starts afresh after the evaluator is gone, with what does not depend on
    /// the results of actions.
    fn died(&mut self, why: String) -> String {
        self.ev = None;
        self.live.clear();
        self.settle();
        let mut gone: Vec<usize> = self.inputs.iter().filter(|i| i.ran).map(|i| i.index).collect();
        let lost = !gone.is_empty();
        while !gone.is_empty() {
            // Modules in the middle change.
            self.known = None;
            self.inputs.retain(|i| !gone.contains(&i.index));
            for c in self.mods.iter_mut().filter_map(|m| m.repl.as_mut()) {
                c.session.retain(|i| !gone.contains(i));
            }
            for i in gone {
                // An empty module takes the place, so that the others keep theirs.
                let name = self.names.str(self.mods[i].name);
                let text = format!("{{-# LANGUAGE NoImplicitPrelude #-}} module {name} where {{}}");
                if self.loading(|l| l.text(INPUT.into(), text, None, Some(Context::default()))).is_ok() {
                    self.mods.swap_remove(i);
                }
            }
            let (_, e) = self.check();
            gone = self.inputs.iter().map(|i| i.index).filter(|i| e.iter().any(|(m, _)| m.0 as usize == *i)).collect();
        }
        self.front = None;
        if lost { why + "; results of earlier statements are lost" } else { why }
    }

    /// Names defined at the prompt that nothing hides, oldest first.
    pub fn bindings(&mut self) -> Res<Vec<Val>> {
        let inputs: Vec<usize> = self.inputs.iter().map(|i| i.index).collect();
        self.view()?;
        let f = self.front.as_ref().unwrap();
        let mut out = Vec::new();
        for (k, i) in inputs.iter().enumerate() {
            for n in self.defined(f, *i) {
                if !inputs[k + 1..].iter().any(|j| self.top(f, *j, &n).is_some()) {
                    out.extend(self.top(f, *i, &n).map(Val::Var));
                }
            }
        }
        Ok(out)
    }
    /// For printing what the prompt sees.
    pub fn show(&mut self) -> Res<Show<'_>> {
        self.view()?;
        let lib = self.lib.display().to_string();
        Ok(Show { f: self.front.as_mut().unwrap(), names: &self.names, lib })
    }
    pub fn show_of<'a>(&'a self, f: &'a mut Front) -> Show<'a> {
        Show { f, names: &self.names, lib: self.lib.display().to_string() }
    }

    /// Every name in scope at the prompt, qualified ones included.
    pub fn visible(&mut self) -> Vec<String> {
        if self.view().is_err() {
            return Vec::new();
        }
        let f = self.front.as_ref().unwrap();
        let mut out = Vec::new();
        let mut add = |ns: &rename::Names, q: &str| {
            for n in ns.vals.keys().chain(ns.types.keys()) {
                let n = self.names.str(*n);
                if !n.starts_with("ghci'") && !n.contains(['$', '#']) && n.starts_with(|c: char| c.is_alphabetic() || c == '_') {
                    out.push(format!("{q}{n}"));
                }
            }
        };
        let ctx = self.mods[f.at].repl.as_ref().unwrap();
        ctx.session.iter().for_each(|i| add(&f.out.scopes[*i].tops, ""));
        for i in &ctx.inside {
            let sc = &f.out.scopes[*i];
            add(&sc.tops, "");
            for m in &sc.imports {
                let names = match &m.filter {
                    Filter::Only(n) => n,
                    _ => &f.out.scopes[m.dep].exports,
                };
                if !m.qualified {
                    add(names, "");
                }
                add(names, &format!("{}.", self.names.str(m.qual)));
            }
        }
        out
    }

    /// Starts the evaluator and gives it the code that all inputs share.
    pub fn warm_up(&mut self) -> Res<()> {
        let g = PROMPT_QUAL;
        self.settle();
        let text = self.head(false) + &format!("{{ import qualified Shsc.Interactive as {g}; ghci'main = {g}.give () }}");
        self.loading(|l| l.text(INPUT.into(), text, None, Some(Context::default())))?;
        if let (Some(f), _) = self.check() {
            let main = self.top(&f, f.at, "ghci'main").unwrap();
            self.execute(f, main, None)?;
        }
        self.settle();
        Ok(())
    }

    // ----- loading modules -----

    /// Loads `targets` afresh and gives the number of modules, unless some had
    /// errors. `say` gets progress, and errors with a `true`.
    pub fn load(&mut self, targets: Vec<String>, say: &mut dyn FnMut(bool, String)) -> Option<usize> {
        self.ev = None;
        self.live.clear();
        self.inputs.clear();
        self.loaded.clear();
        self.front = None;
        self.scope = None;
        self.find_libraries();
        self.units.truncate(1);
        self.named = None;
        self.give_packages(&targets);
        self.give_fixed(&targets);
        let mut bad = None;
        let mut tops = Vec::new();
        for t in &targets {
            let t = t.trim_start_matches('*');
            let is_file = t.ends_with(".hs") || t.ends_with(".lhs");
            let r = self.loading(|l| {
                if is_file {
                    return l.file(Path::new(t), None);
                }
                let m = l.names.intern(t);
                l.module(m, "<no location info>")
            });
            match r {
                Ok(i) => tops.push(i),
                Err(e) => {
                    bad = Some(e);
                    break;
                }
            }
        }
        let (_, errors) = self.check();
        // Modules up to the first one with an error are good.
        let good = errors.iter().map(|e| e.0 .0 as usize).min().unwrap_or(self.mods.len());
        let user: Vec<usize> = (self.base..self.mods.len()).filter(|i| self.mods[*i].unit == 0 && self.mods[*i].c.is_none() && !Path::new(&self.mods[*i].file).starts_with(&self.lib)).collect();
        let shown: Vec<usize> = user.iter().copied().filter(|i| *i <= good).collect();
        for (k, i) in shown.iter().enumerate() {
            let m = &self.mods[*i];
            say(false, format!("[{} of {}] Compiling {:<16} ( {}, interpreted )", k + 1, user.len(), self.names.str(m.name), m.file));
        }
        if let Some((m, _)) = errors.iter().find(|(m, _)| m.0 as usize == good) {
            let of: Errors = errors.iter().filter(|(n, _)| n == m).cloned().collect();
            say(true, self.render(&of, 0, 0) + "\n");
        }
        if let Some(e) = &bad {
            say(true, format!("{e}\n"));
        }
        self.mods.truncate(good);
        self.kept = self.mods.len();
        if good < self.fixed.end {
            self.fixed = Fixed { end: self.base, ..Fixed::default() };
        }
        self.loaded = user.into_iter().filter(|i| *i < good).collect();
        self.targets = targets;
        // The last target is what the prompt looks into.
        self.open.retain(|o| !matches!(o, Open::Inside(..)));
        let last = tops.last().copied().filter(|i| self.loaded.contains(i)).or(self.loaded.last().copied());
        if let Some(i) = last {
            self.open.push(Open::Inside(self.names.str(self.mods[i].name).into(), true));
        }
        if self.rescope().is_err() {
            // Imports of modules that are gone.
            let open = std::mem::take(&mut self.open);
            for o in open {
                self.open.push(o);
                if self.rescope().is_err() {
                    self.open.pop();
                }
            }
            let _ = self.rescope();
        }
        (bad.is_none() && errors.is_empty()).then_some(self.loaded.len())
    }

    pub fn set_args(&mut self) -> Res<()> {
        let mut args = vec![self.prog.clone()];
        args.extend(self.args.iter().cloned());
        match &mut self.ev {
            Some(ev) => ev.set_args(&args),
            None => Ok(()),
        }
    }
    pub fn chdir(&mut self, dir: &str) -> Res<()> {
        std::env::set_current_dir(dir).map_err(|e| format!("{dir}: {e}"))?;
        match &mut self.ev {
            Some(ev) => ev.chdir(dir),
            None => Ok(()),
        }
    }
}

/// Bugs in the compiler end the input, not the session.
fn guarded<T>(f: impl FnOnce() -> T) -> Res<T> {
    let r = std::panic::catch_unwind(std::panic::AssertUnwindSafe(f));
    r.map_err(|_| "shsc itself failed on this input, which is a bug in shsc".into())
}

fn no_location(e: String) -> String {
    match e.split_once(": error: ") {
        Some((at, m)) if at.starts_with(INPUT) && m.starts_with("could not find") => format!("<no location info>: error: {m}"),
        _ => e,
    }
}
/// The module that the text of an import names.
pub fn import_name(t: &str) -> &str {
    let mut t = t.trim_start().trim_start_matches("import").trim_start();
    while let Some(r) = ["qualified ", "safe "].iter().find_map(|w| t.strip_prefix(w)) {
        t = r.trim_start();
    }
    // The package.
    if let Some((_, r)) = t.strip_prefix('"').and_then(|r| r.split_once('"')) {
        t = r;
    }
    let mut w = t.split(|c: char| c.is_whitespace() || c == '(').filter(|w| !w.is_empty());
    let name = w.next().unwrap_or("");
    // A C header, with its quotes.
    w.next().filter(|h| name == "C" && h.starts_with('"')).unwrap_or(name)
}
fn import_alias(t: &str) -> &str {
    let w: Vec<&str> = t.split_whitespace().collect();
    match w.iter().position(|w| *w == "as") {
        Some(i) if i + 1 < w.len() && !w[..i].iter().any(|w| w.contains('(')) => w[i + 1],
        _ => import_name(t),
    }
}

/// Module names in front of a dot and a name, as far as text alone shows.
fn qualifiers(text: &str) -> Vec<String> {
    let c: Vec<char> = text.chars().collect();
    let word = |c: char| c.is_alphanumeric() || c == '_' || c == '\'';
    let mut out = Vec::new();
    let mut i = 0;
    while i < c.len() {
        if !word(c[i]) {
            i += 1;
            continue;
        }
        let start = i;
        let mut end = i;
        // `A.B.c`: the last part that starts with a capital may be a name.
        loop {
            let from = i;
            while i < c.len() && word(c[i]) {
                i += 1;
            }
            let more = i + 1 < c.len() && c[i] == '.' && !c[i + 1].is_whitespace();
            if !c[from].is_uppercase() || !more {
                break;
            }
            end = i;
            i += 1;
            if !word(c[i]) {
                break;
            }
        }
        if end > start {
            out.push(c[start..end].iter().collect());
        }
    }
    out
}
