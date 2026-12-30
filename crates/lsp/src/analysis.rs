//! Runs the front end over a file and everything it imports, errors or not.
//!
//! As in a build, the library and packages come first and then everything else. What
//! came of the first part is kept, and the rest is done again each time, which takes a
//! few milliseconds.
use crate::text::{narrow, words, Disk, Word};
use cimport::bodies::Code;
use cimport::{CModule, Item};
use front::hir::{ModId, VarId, VarKind};
use front::lint::{self, Finding};
use front::load::{Loader, Remote, Source, Unit};
use front::rename::{self, Ref, Ty, Val};
use front::typecheck;
use repl::Front;
use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::rc::Rc;
use std::sync::Arc;
use syntax::docs::Docs;
use syntax::intern::{Interner, Sym};
use syntax::lexer::{self, Reserved};
use front::named::Named;
use front::phases::Set;
use std::time::{Duration, Instant};
use syntax::span::{Diag, Span};

pub type FindUnits = fn(&Path, &[Named]) -> Result<Vec<Unit>, String>;

/// Names in this folder belong to no file: they stand for everything there is to import.
pub const OFFERS: &str = "/shsc-offers";

pub struct Engine {
    pub names: Interner,
    reserved: Reserved,
    pub lib: PathBuf,
    /// Extra source folders, from `-i`.
    pub dirs: Vec<PathBuf>,
    /// Reads a project with a `shsc.toml`.
    /// For a file outside of one, the packages that it names.
    pub units: FindUnits,
    projects: HashMap<PathBuf, Project>,
    /// Things to tell the user.
    pub notes: Vec<String>,
    /// Text of the open files.
    pub open: HashMap<PathBuf, String>,
    /// Keeps nothing, for tests that compare the two.
    pub forgets: bool,
    /// The last one was used last.
    firsts: Vec<First>,
    /// Modules of the library and packages that each file needed the last time, and the
    /// packages that there were.
    needs: HashMap<PathBuf, (String, Set)>,
    /// Comments of the files that somebody asked about, with the text they are from.
    docs: HashMap<String, (String, Rc<Docs>)>,
    /// C libraries that the imports of each file name, from the last time.
    remotes: HashMap<PathBuf, Vec<Arc<Remote>>>,
    /// Those that are not there yet: the file and the address.
    pub waiting: Vec<(PathBuf, String)>,
}

/// Modules of the library and packages with what was found out about them.
#[derive(Default)]
struct First {
    set: Set,
    /// The packages, as they were set up.
    units: String,
    mods: Vec<Source>,
    done: Known,
    /// It has errors, so everything has to be done together. This is when that was.
    bad: Option<Instant>,
}
/// Where the rest goes on from.
#[derive(Default)]
struct Known {
    out: rename::Output,
    checked: Option<typecheck::Checked>,
}
impl Known {
    fn rename(&self, mods: &[Source], names: &mut Interner, at: Option<(usize, u32)>) -> rename::Output {
        rename::resume(self.out.clone(), mods, names, mods.len(), true, at)
    }
}
/// How many of them to keep.
const FIRSTS: usize = 3;

/// A project with a `shsc.toml`, and when that and the lockfile were changed.
struct Project {
    stamp: Stamps,
    units: Vec<Unit>,
    /// Without a `shsc.toml`: what the imports of a file name.
    named: Vec<Named>,
}
type Stamps = Vec<Option<std::time::SystemTime>>;
impl Project {
    fn watch(&self) -> &[PathBuf] {
        self.units.first().map_or(&[], |u| &u.c_watch)
    }
}

pub struct Analysis {
    pub file: PathBuf,
    pub f: Front,
    /// The file's module.
    pub m: usize,
    /// The modules that were read for this, and where they start.
    pub tail: Vec<Source>,
    pub first: usize,
    pub words: Vec<Word>,
    /// Uses of names in the file, in order, each with the span of the name.
    pub refs: Vec<(Span, Ref)>,
    pub errors: Vec<(String, Diag)>,
    /// What `shsc lint` says, for a file without errors.
    pub lint: Vec<Finding>,
}

/// Where a name is defined.
#[derive(Clone, PartialEq, Debug)]
pub struct Def {
    pub file: String,
    pub span: Span,
}

impl Engine {
    pub fn new(lib: PathBuf, dirs: Vec<PathBuf>) -> Engine {
        let mut names = Interner::new();
        let reserved = Reserved::new(&mut names);
        Engine {
            names,
            reserved,
            lib,
            dirs,
            units: |_, _| Ok(Vec::new()),
            projects: HashMap::new(),
            notes: Vec::new(),
            open: HashMap::new(),
            forgets: false,
            firsts: Vec::new(),
            needs: HashMap::new(),
            docs: HashMap::new(),
            remotes: HashMap::new(),
            waiting: Vec::new(),
        }
    }

    /// Drops what is known of the library, which may have been lost in a crash.
    pub fn reset(&mut self) {
        self.firsts.clear();
        self.needs.clear();
    }

    /// The comments in a file with the text `src`.
    pub fn docs(&mut self, file: &str, src: &str) -> Rc<Docs> {
        if let Some((_, d)) = self.docs.get(file).filter(|d| d.0 == src) {
            return d.clone();
        }
        let d = Rc::new(Docs::read(src));
        self.docs.insert(file.into(), (src.into(), d.clone()));
        d
    }
    pub fn words(&mut self, src: &str) -> Vec<Word> {
        words(&lexer::lex(src, &mut self.names, &self.reserved), &self.names)
    }
    /// The declarations in a text, without looking at its imports.
    pub fn outline(&mut self, src: &str) -> Vec<crate::features::Symbol> {
        let mut l = lexer::lex(src, &mut self.names, &self.reserved);
        let ws = words(&l, &self.names);
        let (ast, _) = syntax::parser::parse_recover(&mut l, &mut self.names);
        crate::features::symbols(&ast, src, &ws, &self.names)
    }
    pub fn text(&self, p: &Path) -> Option<String> {
        // C files are not always UTF-8.
        let read = || std::fs::read(p).ok().map(|b| String::from_utf8(b).unwrap_or_else(|e| String::from_utf8_lossy(e.as_bytes()).into_owned()));
        self.open.get(p).cloned().or_else(read)
    }

    /// The units of the project around `file`, and the one it belongs to. A file
    /// of a package counts to the project that uses the package.
    pub fn project(&mut self, file: &Path) -> (Vec<Unit>, u32) {
        if file.starts_with(&self.lib) {
            return (vec![Unit::default()], front::load::LIB);
        }
        let dir = file.ancestors().skip(1).find(|d| is_project(d)).map(Path::to_path_buf);
        let Some(dir) = dir else {
            for p in self.projects.values() {
                let k = p.units.iter().skip(1).position(|u| u.dirs.iter().any(|d| file.starts_with(d)));
                if let Some(k) = k {
                    return (p.units.clone(), k as u32 + 1);
                }
            }
            return (self.single(file), 0);
        };
        let p = self.projects.get(&dir).filter(|p| p.stamp == stamps(&dir, p.watch()));
        let units = p.map(|p| p.units.clone()).unwrap_or_else(|| {
            let units = (self.units)(&dir, &[]).unwrap_or_else(|e| {
                self.notes.push(e);
                Vec::new()
            });
            let mut p = Project { stamp: Vec::new(), units: units.clone(), named: Vec::new() };
            p.stamp = stamps(&dir, p.watch());
            self.projects.insert(dir, p);
            units
        });
        (if units.is_empty() { vec![Unit::default()] } else { front::load::units_for(units, file) }, 0)
    }

    /// The program's unit, with the C libraries that the imports of `file` name.
    pub fn c_unit(&mut self, file: &Path) -> Unit {
        let mut u = self.project(file).0.swap_remove(0);
        for r in self.remotes.get(file).into_iter().flatten() {
            u.cflags.extend(r.cflags.iter().cloned());
            u.libs.extend(r.libs.iter().cloned());
            u.c_dirs.extend(r.dirs.iter().cloned());
            u.c_code.extend(r.code.iter().cloned());
        }
        u
    }
    /// Has one arrived that a file was waiting for? Says so once.
    pub fn arrived(&mut self) -> bool {
        let n = self.waiting.len();
        self.waiting.retain(|(f, a)| self.open.contains_key(f) && !there(a, f));
        self.waiting.len() < n
    }

    /// What a file sees that belongs to no project.
    fn single(&mut self, file: &Path) -> Vec<Unit> {
        let named = front::named::packages(file, &self.roots(file), &self.open);
        if named.is_empty() {
            self.projects.remove(file);
            return vec![Unit::default()];
        }
        let same = |a: &[Named]| a.iter().map(|n| &n.package).eq(named.iter().map(|n| &n.package));
        if let Some(p) = self.projects.get(file).filter(|p| same(&p.named) && p.stamp == stamps(file, p.watch())) {
            return p.units.clone();
        }
        let units = (self.units)(file, &named).ok().filter(|u| !u.is_empty()).unwrap_or_else(|| vec![Unit::default()]);
        let mut p = Project { stamp: Vec::new(), units: units.clone(), named };
        p.stamp = stamps(file, p.watch());
        self.projects.insert(file.to_path_buf(), p);
        units
    }

    /// Has the project of an open file changed on disk?
    pub fn moved(&self) -> bool {
        self.projects.iter().any(|(d, p)| p.stamp != stamps(d, p.watch()) && self.open.keys().any(|f| f.starts_with(d)))
    }
    /// Looks again for C libraries and packages that were missing.
    pub fn retry(&mut self) {
        self.projects.retain(|_, p| p.units.iter().all(|u| u.c_errors.is_empty() && u.wrong.is_none()));
    }

    /// Folders to look for the imports of `file` in.
    pub fn roots(&self, file: &Path) -> Vec<PathBuf> {
        let mut out = Vec::new();
        let dir = file.parent().unwrap_or(Path::new("")).to_path_buf();
        // `src/A/B.hs` with `module A.B` makes `src` a source folder.
        let text = self.text(file).unwrap_or_default();
        if let Some(name) = module_name(&text) {
            let mut root = file.with_extension("");
            if name.rsplit('.').all(|part| {
                let fits = root.file_name().is_some_and(|f| f == part);
                fits && root.pop()
            }) {
                out.push(root);
            }
        }
        out.push(dir.clone());
        out.extend(self.dirs.iter().cloned());
        // A project of shsc says itself where its modules are.
        for a in dir.ancestors().take_while(|a| !is_project(a)) {
            let cabal = std::fs::read_dir(a).ok().and_then(|d| {
                d.flatten().map(|e| e.path()).find(|p| p.extension().is_some_and(|e| e == "cabal") && p.is_file())
            });
            if let Some(c) = cabal {
                let text = std::fs::read_to_string(c).unwrap_or_default();
                out.extend(source_dirs(&text).into_iter().map(|d| a.join(d)));
                break;
            }
        }
        let mut seen = std::collections::HashSet::new();
        out.retain(|d| seen.insert(d.clone()));
        out
    }

    /// Takes out what is known of these modules, or finds it out.
    fn first(&mut self, set: &Set, units: &[Unit], packages: &str, typed: bool) -> First {
        let at = self.firsts.iter().position(|f| f.set == *set && f.units == packages);
        let mut f = match at.map(|i| self.firsts.remove(i)) {
            Some(f) if f.bad.is_none_or(|t| t.elapsed() < Duration::from_secs(10)) => f,
            _ => {
                let mut l = Loader::with_units(&mut self.names, units.to_vec(), self.lib.clone());
                l.make = false;
                // Packages are somebody else's code as well.
                l.splices = false;
                let r = l.all(set);
                let mods = std::mem::take(&mut l.mods);
                let mut f = First { set: set.clone(), units: packages.into(), ..First::default() };
                if r.is_ok() {
                    let out = rename::rename_indexed(&mods, &mut self.names, None);
                    (f.mods, f.done.out) = (mods, library_only(out));
                }
                if r.is_err() || !f.done.out.errors.is_empty() {
                    f.bad = Some(Instant::now());
                }
                f
            }
        };
        if typed && f.bad.is_none() && f.done.checked.is_none() {
            let c = typecheck::resume(None, &f.done.out.hir, &mut self.names, None, f.mods.len());
            if !c.errors.is_empty() {
                f.bad = Some(Instant::now());
            }
            f.done.checked = Some(c);
        }
        if f.bad.is_some() {
            (f.mods, f.done) = Default::default();
        }
        f
    }
    /// For names alone it does no harm if there are more modules, so one is used for all
    /// files, and grows.
    fn names_first(&mut self, set: &Set, units: &[Unit], packages: &str) -> First {
        let fits = |f: &First| f.bad.is_none() && f.units == packages && (f.done.checked.is_none() || set.is_subset(&f.set));
        let Some(i) = self.firsts.iter().rposition(fits) else { return self.first(set, units, packages, false) };
        let mut f = self.firsts.remove(i);
        if set.is_subset(&f.set) {
            return f;
        }
        let mut l = Loader::with_units(&mut self.names, units.to_vec(), self.lib.clone()).with_modules(std::mem::take(&mut f.mods));
        l.make = false;
        l.splices = false;
        let r = l.all(set);
        f.mods = std::mem::take(&mut l.mods);
        let out = rename::resume(std::mem::take(&mut f.done.out), &f.mods, &mut self.names, f.mods.len(), true, None);
        if r.is_err() || !out.errors.is_empty() {
            return self.first(set, units, packages, false);
        }
        f.set.extend(set.iter().cloned());
        f.done.out = library_only(out);
        f
    }
    fn keep(&mut self, f: First) {
        self.firsts.push(f);
        if self.firsts.len() > FIRSTS {
            self.firsts.remove(0);
        }
    }

    /// Loads `file` with its imports, then hands over to `then`.
    /// Types are wanted later if `typed`. Without an answer nothing is kept: that is for
    /// files that import everything.
    fn with<T>(
        &mut self,
        file: &Path,
        typed: Option<bool>,
        then: impl FnOnce(&[Source], usize, Vec<(String, Diag)>, &mut Interner, &Known) -> T,
    ) -> Result<(T, usize, Vec<Source>), String> {
        let (mut units, unit) = self.project(file);
        if unit == 0 {
            let mut dirs = self.roots(file);
            dirs.append(&mut units[0].dirs);
            let mut seen = std::collections::HashSet::new();
            dirs.retain(|d| seen.insert(d.clone()));
            units[0].dirs = dirs;
        }
        // What is known of the library is what was on disk.
        let own_lib = self.open.keys().any(|p| p.starts_with(&self.lib)) || file.starts_with(&self.lib);
        if own_lib {
            self.reset();
        }
        let fixed = |p: &Path| units.iter().any(|u| u.fixed && u.dirs.iter().any(|d| p.starts_with(d)));
        // Somebody may only look at a file of a package.
        let changed = |(p, t): (&PathBuf, &String)| fixed(p) && std::fs::read(p).ok().as_deref() != Some(t.as_bytes());
        let mut together = self.forgets || own_lib || fixed(file) || typed.is_none() || self.open.iter().any(changed);
        let key = file.to_path_buf();
        let packages = format!("{:?}", units.iter().enumerate().filter(|u| u.1.fixed).collect::<Vec<_>>());
        let mut tries = 0;
        loop {
            let mut f = First::default();
            if !together {
                let set = match self.needs.get(&key) {
                    Some((p, s)) if *p == packages => s.clone(),
                    _ => {
                        let mut l = Loader::with_units(&mut self.names, units.clone(), self.lib.clone());
                        l.overlay = std::mem::take(&mut self.open);
                        l.splices = false;
                        let s = l.guess(file);
                        self.open = std::mem::take(&mut l.overlay);
                        s
                    }
                };
                f = if typed == Some(true) { self.first(&set, &units, &packages, true) } else { self.names_first(&set, &units, &packages) };
                if f.bad.is_some() {
                    self.keep(std::mem::take(&mut f));
                    together = true;
                }
            }
            let first = f.mods.len();
            let mut l = Loader::with_units(&mut self.names, units.clone(), self.lib.clone()).with_modules(std::mem::take(&mut f.mods));
            l.recover = true;
            l.make = false;
            l.overlay = std::mem::take(&mut self.open);
            let base = l.names.intern(front::load::BASE);
            let name = file.display().to_string();
            let r = l.library(base).and_then(|_| match l.mods.iter().position(|m| m.file == name) {
                Some(i) => Ok(i),
                None => l.file_of(unit, file),
            });
            let new = |i: usize| i >= first && l.mods[i].c.is_none() && !l.mods[i].missing && l.is_fixed(l.mods[i].unit);
            let enough = typed == Some(false) && !(0..l.mods.len()).any(new);
            let exact = if together || enough || r.is_err() { None } else { front::phases::wrong(&l, first) };
            let (mut mods, errors) = (std::mem::take(&mut l.mods), std::mem::take(&mut l.errors));
            self.open = std::mem::take(&mut l.overlay);
            let m = match r {
                Ok(m) => m,
                Err(e) => {
                    if !together {
                        mods.truncate(first);
                        f.mods = mods;
                        self.keep(f);
                    }
                    return Err(e);
                }
            };
            // Imports have gone away or are new: do it again, so that exactly
            // the right instances are there.
            if let Some(set) = exact {
                mods.truncate(first);
                f.mods = mods;
                self.keep(f);
                self.needs.insert(key.clone(), (packages.clone(), set));
                tries += 1;
                together = tries > 1;
                continue;
            }
            self.remotes.insert(key.clone(), front::load::remotes(&mods));
            self.waiting.retain(|w| w.0 != key);
            for (i, _) in mods[m].ast.imports.iter().zip(&mods[m].deps).filter(|(i, d)| i.c && mods[**d].missing) {
                let a = self.names.str(i.module);
                if cimport::is_address(a) && !there(a, file) {
                    self.waiting.push((key.clone(), a.to_string()));
                }
            }
            let out = then(&mods, m, errors, &mut self.names, &f.done);
            let tail = mods.split_off(first);
            if !together {
                f.mods = mods;
                if typed == Some(true) {
                    self.needs.insert(key, (packages, f.set.clone()));
                }
                self.keep(f);
            }
            return Ok((out, first, tail));
        }
    }

    /// What `shsc lint` has to say about a file, with the text it is about.
    pub fn lint(&mut self, file: &Path) -> Result<(String, Vec<Finding>), Vec<String>> {
        let lines = self.text(file).map_or(0, |t| t.lines().count());
        let name = file.display().to_string();
        let r = self.with(file, Some(false), |mods, m, errors, names, known| {
            let out = known.rename(mods, names, None);
            let of = |f: &str| mods.iter().find(|x| x.file == f).map_or("", |x| &x.src);
            let mut bad: Vec<String> = errors.iter().map(|(f, d)| d.show(f, of(f))).collect();
            bad.extend(out.errors.iter().map(|(m, d)| d.show(&mods[m.0 as usize].file, &mods[m.0 as usize].src)));
            if !bad.is_empty() {
                return Err(bad);
            }
            // With an `#include` in it, places in the text are not places in the file.
            let found = if mods[m].src.lines().count() == lines { lint::lint(mods, &out, m, names) } else { Vec::new() };
            Ok((mods[m].src.clone(), found))
        });
        match r {
            Ok((r, ..)) => r,
            Err(e) => Err(vec![if e.contains(": error: ") { e } else { format!("{name}: error: {e}") }]),
        }
    }

    /// The names that `file` can see, without their types. The modules that are not
    /// from the library come with it, and the index of the first.
    pub fn names_of(&mut self, file: &Path) -> Option<(rename::Output, usize, usize, Vec<Source>)> {
        let r = self.with(file, None, |mods, m, _, names, known| (known.rename(mods, names, None), m));
        let ((out, m), first, tail) = r.ok()?;
        Some((out, m, first, tail))
    }

    /// `at` is an offset for which the local variables in scope are wanted.
    pub fn analyse(&mut self, file: &Path, at: Option<u32>) -> Result<Analysis, String> {
        let lines = self.text(file).map_or(0, |t| t.lines().count());
        let (units, unit) = self.project(file);
        let ((libs, built, bad), own) = (units.first().map(|u| (u.libs.clone(), u.c_dirs.clone(), !u.c_errors.is_empty())).unwrap_or_default(), unit != front::load::LIB);
        let lib = self.lib.clone();
        let of_lib = file.starts_with(&lib) || self.open.keys().any(|p| p.starts_with(&lib));
        let (r, first, tail) = self.with(file, if file.starts_with(OFFERS) { None } else { Some(true) }, |mods, m, mut errors, names, known| {
            let out = known.rename(mods, names, at.map(|o| (m, o)));
            let c = typecheck::resume(known.checked.clone(), &out.hir, names, out.main, mods.len());
            let (typed, wrong) = (c.t, c.errors);
            let later = out.errors.iter().chain(&wrong).map(|(m, d)| (mods[m.0 as usize].file.clone(), d.clone()));
            let texts: HashMap<&str, &str> = mods.iter().map(|m| (m.file.as_str(), m.src.as_str())).collect();
            let later: Vec<_> = later
                // Next to a syntax error they mostly say the same again.
                .filter(|(f, d)| {
                    let part = |o: u32| item_start(texts.get(f.as_str()).copied().unwrap_or(""), o);
                    !errors.iter().any(|(g, e)| f == g && part(e.span.lo) == part(d.span.lo))
                })
                .collect();
            errors.extend(later);
            // What is missing may have settled the type.
            let gaps: Vec<String> = errors
                .iter()
                .filter(|(_, d)| ["parse error", "could not find", "not in scope", "not been fetched yet", "does not link", "among the dependencies here"].iter().any(|m| d.msg.contains(m)))
                .map(|e| e.0.clone())
                .collect();
            let follows = ["ambiguous type variable", "internal error: no type for", "conflicting instances of the family"];
            errors.retain(|(f, d)| !follows.iter().any(|m| d.msg.starts_with(m)) || !gaps.contains(f));
            // What is left of a broken instance may fit types of the library.
            if !gaps.is_empty() && !of_lib {
                errors.retain(|(f, _)| gaps.contains(f) || !Path::new(f).starts_with(&lib));
            }
            if own && !bad {
                let of = &mods[m].file;
                let named = front::load::remotes(mods);
                let libs: Vec<String> = libs.iter().chain(named.iter().flat_map(|r| &r.libs)).cloned().collect();
                let built: Vec<PathBuf> = built.iter().chain(named.iter().flat_map(|r| &r.dirs)).cloned().collect();
                errors.extend(unlinked(mods, &out, m, &libs, &built, names).into_iter().map(|d| (of.clone(), d)));
            }
            let whole = lines == mods[m].src.lines().count();
            let found = if errors.is_empty() && whole { lint::lint(mods, &out, m, names) } else { Vec::new() };
            (Front { out, typed, at: m }, m, errors, found)
        })?;
        let (f, m, errors, lint) = r;
        let src = f.out.hir.modules[m].src.clone();
        let words = self.words(&src);
        let refs = refs_of(&f.out, &words, m);
        Ok(Analysis { file: file.into(), f, m, first, tail, words, refs, errors, lint })
    }

    /// The text of a file as the compiler sees it.
    pub fn seen(&mut self, file: &Path) -> Option<String> {
        let r = self.with(file, Some(false), |mods, m, _, _, _| mods[m].src.clone());
        Some(r.ok()?.0)
    }

    /// `d` as a place in the file on disk.
    pub fn on_disk(&self, out: &rename::Output, d: Def) -> Def {
        let Some(m) = out.hir.modules.iter().find(|m| m.file == d.file) else { return d };
        let Some(raw) = self.text(Path::new(&d.file)) else { return d };
        Def { span: Disk::new(&m.src, &raw).find(d.span), file: d.file }
    }

    /// Every name in the file, and where it is defined on disk.
    #[cfg(test)]
    pub fn places(&mut self, file: &Path) -> Vec<(String, Def)> {
        let ((out, m), ..) = self.with(file, Some(false), |mods, m, _, names, known| (known.rename(mods, names, None), m)).unwrap();
        let src = out.hir.modules[m].src.clone();
        let words = self.words(&src);
        let mut seen: HashMap<String, (String, Def)> = HashMap::new();
        for (_, r) in refs_of(&out, &words, m) {
            let key = format!("{r:?}");
            let Some(n) = name_of(&out, r).filter(|_| !seen.contains_key(&key)) else { continue };
            let Some(d) = self.def(&out, r) else { continue };
            seen.insert(key, (self.names.str(n).to_string(), self.on_disk(&out, d)));
        }
        seen.into_values().collect()
    }

    /// All uses in the file of what is defined at `def`, and the text they are in.
    pub fn uses(&mut self, file: &Path, def: &Def) -> (String, Vec<(Span, Ref)>) {
        let r = self.with(file, Some(false), |mods, m, _, names, known| (known.rename(mods, names, None), m));
        let Ok(((out, m), ..)) = r else { return Default::default() };
        let src = out.hir.modules[m].src.clone();
        let words = self.words(&src);
        let refs = refs_of(&out, &words, m);
        let mut same: HashMap<String, bool> = HashMap::new();
        let mut own = |r: Ref| *same.entry(format!("{r:?}")).or_insert_with(|| self.def(&out, r).as_ref() == Some(def));
        let found = refs.into_iter().filter(|(_, r)| own(*r)).collect();
        (src, found)
    }

    /// Where a C function that the project of `file` uses is written, if its library
    /// was built from source. `own` is the code of `import C "x.c"`.
    fn body_of(&mut self, file: &Path, name: &str, own: Option<Code>) -> Option<Def> {
        let unit = self.c_unit(file);
        let b = own.iter().chain(&unit.c_code).find_map(|c| c.find(name))?;
        let text = self.text(&b.file)?;
        let at: usize = text.split_inclusive('\n').take(b.line.max(1) as usize - 1).map(str::len).sum();
        let line = text.get(at..)?.lines().next().unwrap_or("");
        let word = |c: char| c.is_alphanumeric() || c == '_';
        let whole = |i: &usize| !line[..*i].ends_with(word) && !line[i + name.len()..].starts_with(word);
        // A macro may put the name together. Then it is all of the line.
        let (lo, len) = match line.match_indices(name).map(|m| m.0).find(whole) {
            Some(i) => (i, name.len()),
            None => (line.len() - line.trim_start().len(), line.trim().len()),
        };
        let lo = (at + lo) as u32;
        Some(Def { file: b.file.display().to_string(), span: Span::new(lo, lo + len as u32) })
    }
    /// The declaration in a header, or the header.
    fn declared(&self, c: &CModule, i: Option<&Item>) -> Option<Def> {
        let (file, line, col) = match i {
            Some(i) => (PathBuf::from(&i.file), i.line, i.col),
            None => (c.files.first()?.clone(), 1, 1),
        };
        let text = self.text(&file)?;
        let at: usize = text.split_inclusive('\n').take(line.max(1) as usize - 1).map(str::len).sum();
        let at = (at + col.max(1) as usize - 1).min(text.len());
        let word = |c: char| c.is_alphanumeric() || c == '_';
        let len = text.get(at..)?.find(|c| !word(c)).unwrap_or(0) * i.is_some() as usize;
        Some(Def { file: file.display().to_string(), span: Span::new(at as u32, (at + len) as u32) })
    }

    /// The C side of a name of `import C` or of a `foreign import`: with `body` where
    /// the function is written, if that is known, else where the header declares it.
    pub fn c_side(&mut self, file: &Path, out: &rename::Output, r: Ref, body: bool) -> Option<Def> {
        if let Some((c, i)) = header(out, r, &self.names) {
            return self.c_item(file, c, i, body);
        }
        let Ref::Val(Val::Var(v)) = r else { return None };
        let VarKind::Foreign(k) = out.hir.var(v).kind else { return None };
        let f = &out.hir.foreigns[k as usize];
        if f.prim {
            return None;
        }
        let name = f.entity.trim_start_matches('&');
        if ["wrapper", "*"].contains(&name) {
            return None;
        }
        let found = if body { self.body_of(file, name, None) } else { None };
        found.or_else(|| {
            let fits = |c: &CModule| c.items.iter().find(|i| i.symbol == name).cloned();
            let known = out.hir.modules.iter().filter_map(|m| m.c.as_deref()).find_map(|c| self.declared(c, Some(&fits(c)?)));
            known.or_else(|| {
                // As in `foreign import ccall "math.h sin"`.
                let var = out.hir.var(v);
                let src = &out.hir.modules[var.module.0 as usize].src;
                let decl = src.get(..var.span.hi as usize)?;
                let mut words = decl[decl.rfind("foreign")?..].split(|c: char| c == '"' || c.is_whitespace());
                let h = words.find(|w| w.ends_with(".h"))?;
                let flags = self.c_unit(file).cflags;
                let dirs: Vec<PathBuf> = file.parent().map(Path::to_path_buf).into_iter().collect();
                let c = cimport::module(h, &flags, &dirs).ok()?;
                self.declared(&c, Some(&fits(&c)?))
            })
        })
    }
    pub fn c_item(&mut self, file: &Path, c: &CModule, i: Option<&Item>, body: bool) -> Option<Def> {
        let name = i.map(|i| i.symbol.as_str()).filter(|s| body && !s.is_empty());
        let found = name.and_then(|n| self.body_of(file, n, c.code()));
        found.or_else(|| self.declared(c, i))
    }

    /// Where the Haskell side of a name of `import C` can be read.
    pub fn binding(&mut self, file: &Path, out: &rename::Output, r: Ref) -> Option<Def> {
        let (c, i) = header(out, r, &self.names)?;
        let project = file.ancestors().skip(1).find(|d| is_project(d));
        let (p, v) = c.write_view(project)?;
        let (lo, hi) = match i {
            Some(i) => v.find(&i.name, i.is_type)?,
            None => v.module(),
        };
        Some(Def { file: p.display().to_string(), span: Span::new(lo as u32, hi as u32) })
    }

    /// The definition of what a name refers to.
    /// Where something is defined, in the text that the compiler sees.
    pub fn def(&mut self, out: &rename::Output, r: Ref) -> Option<Def> {
        let h = &out.hir;
        if let Some((c, i)) = header(out, r, &self.names) {
            return self.declared(c, i);
        }
        let (module, span) = match r {
            Ref::Mod(m) => {
                let m = &h.modules[m];
                return (!m.file.is_empty()).then(|| Def { file: m.file.clone(), span: Span::default() });
            }
            Ref::Val(Val::Var(v)) => (h.var(v).module, h.var(v).span),
            Ref::Val(Val::Con(c)) => (h.con(c).module, h.con(c).span),
            Ref::Ty(Ty::Con(c)) => (h.tycon(c).module, h.tycon(c).span),
            Ref::Ty(Ty::Class(c)) => (h.class(c).module, h.class(c).span),
        };
        // Built-in syntax has no place.
        if span == Span::default() {
            return None;
        }
        let m = &h.modules[module.0 as usize];
        let name = name_of(out, r)?;
        // Only the definition's own text, which may lie in a long file.
        let text = m.src.get(span.lo as usize..span.hi as usize)?;
        // The pragma that allows `I#` is at the top of the file.
        let exts: &[String] = if self.names.str(name).ends_with('#') { &["MagicHash".into()] } else { &[] };
        let ws = words(&lexer::lex_with(text, &mut self.names, &self.reserved, exts), &self.names);
        let all = Span::new(0, text.len() as u32);
        let s = match narrow(&ws, all, name) {
            Some(s) => Span::new(s.lo + span.lo, s.hi + span.lo),
            // From a record wildcard.
            None => span,
        };
        Some(Def { file: m.file.clone(), span: s })
    }
}

/// Is the library of an address fetched and built?
fn there(address: &str, file: &Path) -> bool {
    front::load::REMOTE.get().is_some_and(|get| get(address, file).is_ok())
}

/// The second file is from when that was YAML. It is still read.
pub fn is_project(dir: &Path) -> bool {
    ["shsc.toml", "shsc.yaml"].iter().any(|f| dir.join(f).is_file())
}

fn stamps(dir: &Path, more: &[PathBuf]) -> Stamps {
    let files = ["shsc.toml", "shsc.yaml", "shsc.lock"].iter().map(|f| dir.join(f)).chain(more.iter().cloned());
    files.map(|f| std::fs::metadata(f).and_then(|m| m.modified()).ok()).collect()
}

/// The C header behind a name or module, and its declaration there.
pub fn header<'a>(out: &'a rename::Output, r: Ref, names: &Interner) -> Option<(&'a CModule, Option<&'a cimport::Item>)> {
    let h = &out.hir;
    let module = match r {
        Ref::Mod(m) => return Some((h.modules[m].c.as_deref()?, None)),
        Ref::Val(Val::Var(v)) => h.var(v).module,
        Ref::Val(Val::Con(c)) => h.con(c).module,
        Ref::Ty(Ty::Con(c)) => h.tycon(c).module,
        Ref::Ty(Ty::Class(c)) => h.class(c).module,
    };
    let c = h.modules[module.0 as usize].c.as_deref()?;
    let name = names.str(name_of(out, r)?);
    // The constructor of a struct is not in the header, but its type is.
    let i = c.item(name, matches!(r, Ref::Ty(_))).or_else(|| c.item(name, true).filter(|_| matches!(r, Ref::Val(Val::Con(_)))));
    Some((c, Some(i?)))
}

/// C functions that `m` uses and no linked library has, on the imports.
fn unlinked(mods: &[Source], out: &rename::Output, m: usize, libs: &[String], built: &[PathBuf], names: &Interner) -> Vec<Diag> {
    let mut found = Vec::new();
    for (k, (i, d)) in mods[m].ast.imports.iter().zip(&mods[m].deps).enumerate() {
        let Some(c) = mods[*d].c.as_ref().filter(|_| !mods[m].deps[..k].contains(d)) else { continue };
        // With a file of the project, the program is linked with what it says by then.
        if c.files.first().is_some_and(|f| built.iter().any(|d| f.starts_with(d))) {
            continue;
        }
        let used = out.index.refs.iter().filter(|r| r.0 .0 as usize == m && matches!(r.2, Ref::Val(Val::Var(_))));
        let used: std::collections::HashSet<Ref2> = used.map(|r| Ref2(r.2)).collect();
        let used = used.into_iter().filter_map(|r| header(out, r.0, names)).filter(|(h, _)| std::ptr::eq(*h, &**c));
        let mut used: Vec<&str> = used.filter_map(|(_, i)| Some(i?.symbol.as_str())).filter(|s| !s.is_empty()).collect();
        used.sort();
        if used.is_empty() {
            continue;
        }
        let lost = c.undefined(libs);
        if let Some(n) = used.iter().find(|n| lost.contains(**n)) {
            found.push(Diag::new(i.span, c.advice(n)));
        }
    }
    found
}
#[derive(PartialEq, Eq)]
struct Ref2(Ref);
impl std::hash::Hash for Ref2 {
    fn hash<H: std::hash::Hasher>(&self, h: &mut H) {
        if let Ref::Val(Val::Var(v)) = self.0 {
            v.0.hash(h);
        }
    }
}

/// Without what is only of use for a file that is open.
fn library_only(mut out: rename::Output) -> rename::Output {
    out.main = None;
    out.index.refs.clear();
    out.index.shadows.clear();
    out.index.own.iter_mut().for_each(|o| *o = Default::default());
    out
}

/// Start of the top-level declaration around `at`: the last line that begins in
/// the first column.
fn item_start(src: &str, at: u32) -> usize {
    let mut at = (at as usize).min(src.len());
    while !src.is_char_boundary(at) {
        at -= 1;
    }
    loop {
        let lo = src[..at].rfind('\n').map_or(0, |i| i + 1);
        let first = src[lo..].chars().next();
        if lo == 0 || first.is_some_and(|c| !c.is_whitespace()) {
            return lo;
        }
        at = lo - 1;
    }
}

/// The name in the `module` header, found without parsing.
pub fn module_name(src: &str) -> Option<String> {
    let mut depth = 0;
    let mut rest = src;
    loop {
        let c = rest.chars().next()?;
        if rest.starts_with("{-") {
            depth += 1;
            rest = &rest[2..];
        } else if depth > 0 && rest.starts_with("-}") {
            depth -= 1;
            rest = &rest[2..];
        } else if depth > 0 || c.is_whitespace() {
            rest = &rest[c.len_utf8()..];
        } else if rest.starts_with("--") {
            rest = &rest[rest.find('\n')?..];
        } else {
            let r = rest.strip_prefix("module")?.trim_start();
            let end = r.find(|c: char| !crate::text::is_word(c) && c != '.').unwrap_or(r.len());
            return (end > 0).then(|| r[..end].to_string());
        }
    }
}

fn source_dirs(cabal: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut lines = cabal.lines().peekable();
    while let Some(l) = lines.next() {
        let t = l.trim_start();
        let Some((k, v)) = t.split_once(':') else { continue };
        if !k.trim().eq_ignore_ascii_case("hs-source-dirs") {
            continue;
        }
        let indent = l.len() - t.len();
        let mut v = v.to_string();
        // The value may go on, or start, on deeper lines.
        while let Some(n) = lines.peek().filter(|n| !n.trim().is_empty() && n.len() - n.trim_start().len() > indent) {
            v += " ";
            v += n.trim();
            lines.next();
        }
        out.extend(v.split([' ', ',']).filter(|d| !d.is_empty()).map(String::from));
    }
    out
}

pub fn name_of(out: &rename::Output, r: Ref) -> Option<Sym> {
    let h = &out.hir;
    Some(match r {
        Ref::Val(Val::Var(v)) => h.var(v).name,
        Ref::Val(Val::Con(c)) => h.con(c).name,
        Ref::Ty(Ty::Con(c)) => h.tycon(c).name,
        Ref::Ty(Ty::Class(c)) => h.class(c).name,
        Ref::Mod(_) => return None,
    })
}

/// Uses and definitions in module `m`, each with exactly the name's span.
fn refs_of(out: &rename::Output, ws: &[Word], m: usize) -> Vec<(Span, Ref)> {
    use syntax::lexer::Tok;
    let h = &out.hir;
    let src = &h.modules[m].src;
    let id = ModId(m as u32);
    let mut v: Vec<(Span, Ref)> = Vec::new();
    for (_, s, r) in out.index.refs.iter().filter(|r| r.0 == id) {
        let at = match r {
            // `C "x.h"` with its quotes.
            Ref::Mod(k) if h.modules[*k].c.is_some() => {
                let text = &src[s.lo as usize..s.hi as usize];
                let end = text.match_indices('"').nth(1).map_or(0, |i| i.0 as u32 + 1);
                text.find('"').map(|i| Span::new(s.lo + i as u32, s.lo + end))
            }
            Ref::Mod(_) => {
                let i = ws.partition_point(|w| w.start < s.lo);
                let mut named = ws[i..].iter().filter(|w| matches!(w.kind, Tok::ConId | Tok::QConId));
                named.next().map(|w| Span::new(w.start, w.span.hi)).filter(|w| w.hi <= s.hi)
            }
            r => name_of(out, *r).and_then(|n| narrow(ws, *s, n)),
        };
        v.extend(at.map(|s| (s, *r)));
    }
    // Names at their definition.
    let own = &out.index.own[m].vars;
    for i in own.clone() {
        let x = h.var(VarId(i));
        // Variables that desugaring made up have the span of something else.
        let s = narrow(ws, x.span, x.name).filter(|s| {
            let plain = *s == x.span || src[s.hi as usize..].starts_with('@');
            x.kind != front::hir::VarKind::Local || plain
        });
        v.extend(s.map(|s| (s, Ref::Val(Val::Var(VarId(i))))));
    }
    let of = |s: Span, n: Sym, r: Ref| narrow(ws, s, n).map(|s| (s, r));
    for (i, c) in h.cons.iter().enumerate().filter(|(_, c)| c.module == id) {
        v.extend(of(c.span, c.name, Ref::Val(Val::Con(front::hir::DConId(i as u32)))));
    }
    for (i, c) in h.tycons.iter().enumerate().filter(|(_, c)| c.module == id) {
        v.extend(of(c.span, c.name, Ref::Ty(Ty::Con(front::hir::TyConId(i as u32)))));
    }
    for (i, c) in h.classes.iter().enumerate().filter(|(_, c)| c.module == id) {
        v.extend(of(c.span, c.name, Ref::Ty(Ty::Class(front::hir::ClassId(i as u32)))));
    }
    v.sort_by_key(|(s, _)| (s.lo, s.hi));
    v.dedup();
    v
}
