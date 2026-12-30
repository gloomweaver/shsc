//! Finds, reads and parses the modules a program needs, in dependency order.
use crate::{derive, quote, source, splice};
use std::collections::{BTreeSet, HashMap};
use cimport::CModule;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use syntax::ast::{Ast, Name};
use syntax::intern::{FxMap, Interner, Sym};
use syntax::lexer::{self, Reserved};
use syntax::parser;
use syntax::span::{Diag, Span};

pub struct Source {
    pub name: Sym,
    pub file: String,
    pub src: String,
    /// The module itself, then the instances generated for its `deriving`s.
    pub ast: Ast,
    pub derived: Option<Ast>,
    /// Indices of imported modules, one for each entry of `ast.imports`.
    pub deps: Vec<usize>,
    /// Modules that are needed without an import that says so.
    pub also: Vec<usize>,
    pub implicit_prelude: bool,
    /// The unit it belongs to.
    pub unit: u32,
    /// For text from the interactive prompt.
    pub repl: Option<Context>,
    /// For `import C`: the header behind it.
    pub c: Option<Arc<CModule>>,
    /// The library that the import named together with this header.
    pub remote: Option<Arc<Remote>>,
    /// An `.hs-boot` file: what other modules may know of a module before it.
    pub boot: bool,
    /// The module's `.hs-boot` file, if one came first.
    pub of_boot: Option<usize>,
    /// Stands for a module that was not found; anything may come from it.
    pub missing: bool,
    /// For the program that runs a module's splices: what that module defines.
    pub own: Option<Arc<splice::Own>>,
}

impl Source {
    /// Drops what nobody asks for once the module is renamed and checked. Its data
    /// types stay, for `deriving` in other modules.
    pub fn shed(&mut self) {
        let a = &mut self.ast;
        (a.expr, a.pat, a.stmt) = Default::default();
        (a.alt, a.rhs, a.field) = Default::default();
        self.derived = None;
        // `Hir::modules` has it as well.
        self.src = String::new();
    }
}

/// Without what only text of the prompt and C headers have; those are never saved.
impl syntax::save::Save for Source {
    fn put(&self, o: &mut syntax::save::Out) {
        let Source { name, file, src, ast, derived, deps, also, implicit_prelude, unit, repl, c, remote, boot, of_boot, missing, own: _ } = self;
        assert!(repl.is_none() && c.is_none() && remote.is_none() && !missing);
        name.put(o);
        file.put(o);
        src.put(o);
        ast.put(o);
        derived.put(o);
        deps.put(o);
        also.put(o);
        implicit_prelude.put(o);
        unit.put(o);
        boot.put(o);
        of_boot.put(o);
    }
    fn get(i: &mut syntax::save::In) -> Self {
        use syntax::save::Save;
        Source {
            name: Sym::get(i),
            file: Save::get(i),
            src: Save::get(i),
            ast: Save::get(i),
            derived: Save::get(i),
            deps: Save::get(i),
            also: Save::get(i),
            implicit_prelude: Save::get(i),
            unit: Save::get(i),
            boot: Save::get(i),
            of_boot: Save::get(i),
            repl: None,
            c: None,
            remote: None,
            missing: false,
            own: None,
        }
    }
}

/// What the interactive prompt sees besides its imports.
#[derive(Clone, Default, Debug)]
pub struct Context {
    /// Earlier inputs, the latest first; each hides what comes after it.
    pub session: Vec<usize>,
    /// Modules whose whole top-level scope is visible.
    pub inside: Vec<usize>,
    /// Whether the module can use its own names. If not, only `generated`
    /// ones, so that `x <- f x` means the earlier `x`.
    pub recursive: bool,
    pub generated: Vec<Sym>,
}

/// Whether a module is among the hidden ones: by its name after a `=`, or by
/// the name of a module that it is under.
pub fn hides(hidden: &[String], m: &str) -> bool {
    hidden.iter().any(|h| match h.strip_prefix('=') {
        Some(h) => m == h,
        None => m
            .strip_prefix(h.as_str())
            .is_some_and(|r| r.is_empty() || r.starts_with('.')),
    })
}

/// Modules that are looked up together: the program, or a library of a package.
/// Units may have modules of the same name.
#[derive(Clone, Default, Debug)]
pub struct Unit {
    pub name: String,
    /// Its files never change, as for a package in the store.
    pub fixed: bool,
    pub dirs: Vec<PathBuf>,
    /// What other units may import. Nothing is hidden with `None`.
    pub exposed: Option<Vec<String>>,
    /// Modules passed on: the name here, the unit, and the name there.
    pub reexported: Vec<(String, u32, String)>,
    pub deps: Vec<u32>,
    pub exts: Vec<String>,
    /// For the preprocessor.
    pub macros: Vec<Macro>,
    pub includes: Vec<PathBuf>,
    /// Modules that exist only as text.
    pub generated: Vec<(String, String)>,
    /// Modules of the bundled library that packages replace, see `hides`.
    pub hidden: Vec<String>,
    /// For clang, when it reads headers. Those of the first unit count for all.
    pub cflags: Vec<String>,
    /// For the linker, to say what is missing.
    pub libs: Vec<String>,
    /// C libraries that are not there.
    pub c_errors: Vec<String>,
    /// Folders with C that is built from source. A function that is declared there
    /// may just not have been built yet.
    pub c_dirs: Vec<PathBuf>,
    /// Files that change when a C library is built again.
    pub c_watch: Vec<PathBuf>,
    /// The sources of C libraries.
    pub c_code: Vec<cimport::bodies::Code>,
    /// Programs of the project that are compiled apart from its other modules.
    pub apart: Vec<Apart>,
    /// Names for `import "NAME@VERSION" M`, each with its version: that of the package,
    /// and the address of its repository.
    pub known_as: Vec<(String, String)>,
    /// Why the packages that imports name are not there, for editors.
    pub wrong: Option<String>,
    /// Its C sources, and what `.hsc` files are compiled with.
    pub parts: cimport::parts::Parts,
}

/// A program with source folders or extensions of its own.
#[derive(Clone, Default, Debug)]
pub struct Apart {
    pub main: PathBuf,
    pub dirs: Vec<PathBuf>,
    pub exts: Vec<String>,
}

/// The units as `file` sees them. If it belongs to a program with folders or extensions
/// of its own, that program comes first, and the project is a package that it uses.
pub fn units_for(mut units: Vec<Unit>, file: &Path) -> Vec<Unit> {
    let Some(first) = units.first().filter(|u| !u.apart.is_empty()) else { return units };
    let real = |p: &Path| p.canonicalize().unwrap_or(p.into());
    let file = real(file);
    let near = |ds: &[PathBuf]| ds.iter().map(|d| real(d)).filter(|d| file.starts_with(d)).map(|d| d.components().count()).max();
    let mine = first.apart.iter().find(|a| real(&a.main) == file);
    let Some(a) = mine.or_else(|| first.apart.iter().find(|a| near(&a.dirs) > near(&first.dirs))) else { return units };
    let mut program = Unit { dirs: a.dirs.clone(), exts: a.exts.clone(), exposed: None, apart: Vec::new(), ..first.clone() };
    program.deps.push(units.len() as u32);
    let project = std::mem::replace(&mut units[0], program);
    units.push(project);
    units
}

/// A C library that an import names itself, as in
/// `import C "github.com/raysan5/raylib@6.2/raylib.h"`.
#[derive(Clone, Default, Debug)]
pub struct Remote {
    /// `github.com/raysan5/raylib`, the version as it was asked for, and the commit.
    pub name: String,
    pub at: String,
    pub commit: String,
    pub cflags: Vec<String>,
    pub libs: Vec<String>,
    /// Everything that belongs to it is in here.
    pub home: PathBuf,
    /// Folders with C that may not be built yet, as for a unit.
    pub dirs: Vec<PathBuf>,
    /// Its own files, for headers that it does not install.
    pub source: Option<PathBuf>,
    pub code: Vec<cimport::bodies::Code>,
    /// The first import of it.
    pub place: String,
}
impl Remote {
    /// Some of the headers that it installs.
    fn headers(&self) -> Vec<String> {
        let list = |d: &Path| std::fs::read_dir(d).into_iter().flatten().flatten().map(|e| e.path()).collect::<Vec<_>>();
        let dirs: Vec<PathBuf> = self.cflags.iter().filter_map(|f| f.strip_prefix("-I")).map(PathBuf::from).filter(|d| d.starts_with(&self.home)).chain(self.source.clone()).collect();
        let mut out: Vec<String> = Vec::new();
        for deep in [false, true] {
            for d in &dirs {
                let mut all = list(d);
                if deep {
                    all = all.iter().filter(|p| p.is_dir()).flat_map(|p| list(p)).collect();
                }
                let names = all.iter().filter(|p| p.extension().is_some_and(|e| e == "h")).filter_map(|p| p.strip_prefix(d).ok());
                out.extend(names.map(|n| n.display().to_string()));
            }
            if !out.is_empty() {
                break;
            }
        }
        out.sort_by_key(|h| (h.len(), h.clone()));
        out.dedup();
        out.truncate(6);
        out
    }
}

/// Every library that these modules name, once.
pub fn remotes(mods: &[Source]) -> Vec<Arc<Remote>> {
    let mut out: Vec<Arc<Remote>> = Vec::new();
    for r in mods.iter().filter_map(|m| m.remote.as_ref()) {
        if !out.iter().any(|o| o.name == r.name) {
            out.push(r.clone());
        }
    }
    out
}

/// Says for an address and the file that imports it which header is meant, and where
/// the library is unless the project links it.
pub type FindRemote = fn(&str, &Path) -> Result<(String, Option<Remote>), String>;
/// The program sets this, as this crate does not fetch anything.
pub static REMOTE: std::sync::OnceLock<FindRemote> = std::sync::OnceLock::new();

/// Files that a module can be in. For all but the first two others write the Haskell.
const SOURCES: [&str; 6] = [".hs", ".lhs", ".hsc", ".x", ".y", ".ly"];
/// The Haskell file for one that alex or happy reads; without the flag nothing is run.
pub type Generate = fn(&Path, bool) -> Result<PathBuf, String>;
/// The program sets this as well.
pub static GENERATE: std::sync::OnceLock<Generate> = std::sync::OnceLock::new();

/// Name, parameters if it takes any, and what replaces it.
pub type Macro = (String, Option<Vec<String>>, String);

/// The bundled library, which every unit sees.
pub const LIB: u32 = u32::MAX;

/// Told about every file that is read, or looked for and missing.
pub type Watch = Box<dyn FnMut(&Path, Option<&[u8]>)>;

pub struct Loader<'a> {
    pub names: &'a mut Interner,
    reserved: Reserved,
    /// The first one is the program.
    pub units: Vec<Unit>,
    pub lib: PathBuf,
    /// The unit of the module being loaded.
    pub unit: u32,
    /// Splices need modules that are ready before all are loaded.
    pub progress: splice::Progress,
    pub watch: Option<Watch>,
    pub mods: Vec<Source>,
    state: FxMap<(u32, Sym), Option<usize>>,
    /// Loaded `.hs-boot` files, and how many modules are being loaded.
    boots: FxMap<(u32, Sym), usize>,
    open: u32,
    base: Sym,
    prelude: Sym,
    main: Sym,
    /// For editors: keep going after errors, and note them here by file.
    pub recover: bool,
    /// Whether splices run. Without it they are left as they are, as with `recover`, so
    /// that looking at code never runs code of whoever wrote it.
    pub splices: bool,
    /// May `.hsc` files be compiled, or only found if they were before?
    pub make: bool,
    pub errors: Vec<(String, Diag)>,
    /// Text to use in place of what is on disk.
    pub overlay: HashMap<PathBuf, String>,
    /// Libraries that imports have named so far.
    remotes: Vec<Arc<Remote>>,
    /// Where programs for splices are kept, and the files that were read so far with
    /// their hashes.
    pub kept: Option<(crate::saved::Place, std::rc::Rc<std::cell::RefCell<crate::saved::Reads>>)>,
}

pub const BASE: &str = "Shsc.Base";

fn package_name(s: &str) -> bool {
    !s.is_empty() && s.split('-').all(|p| p.chars().all(|c| c.is_ascii_alphanumeric()) && p.chars().any(|c| c.is_ascii_alphabetic()))
}

/// As an argument in a shell.
pub fn quoted(s: &str) -> String {
    let plain = |c: char| c.is_ascii_alphanumeric() || "@/._-+:".contains(c);
    if s.chars().all(plain) { s.into() } else { format!("'{}'", s.replace('\'', "'\\''")) }
}

fn parts(units: &[Unit], unit: u32) -> cimport::parts::Parts {
    let mut p = units.get(unit as usize).map(|u| u.parts.clone()).unwrap_or_default();
    // The standard that the program's own C is written in says nothing about packages.
    let own = |f: &&String| unit == 0 || !f.starts_with("-std=");
    p.flags.extend(units.first().into_iter().flat_map(|u| u.cflags.iter().filter(own).cloned()));
    p
}

/// Compiles what `capi` imports need, given as unit, header and text: the object files.
pub fn capi(units: &[Unit], wanted: &[(u32, String, String)]) -> Result<Vec<String>, String> {
    let mut by: Vec<u32> = wanted.iter().map(|w| w.0).collect();
    by.sort();
    by.dedup();
    let one = |u: u32| {
        let of = || wanted.iter().filter(move |w| w.0 == u);
        let mut headers: Vec<&str> = Vec::new();
        of().map(|w| &w.1[..]).filter(|h| !h.is_empty()).for_each(|h| if !headers.contains(&h) { headers.push(h) });
        let text: String = of().map(|w| format!("{}\n", w.2)).collect();
        parts(units, u).capi(&headers, &text).map(|p| p.display().to_string())
    };
    by.into_iter().map(one).collect()
}

/// The C sources of all units from which something was loaded, as flags for the
/// linker: what needs others comes first.
pub fn archives(units: &[Unit], mods: &[Source]) -> Result<Vec<String>, String> {
    let used: Vec<bool> = (0..units.len() as u32).map(|i| mods.iter().any(|m| m.unit == i)).collect();
    fn visit(units: &[Unit], i: usize, seen: &mut Vec<bool>, order: &mut Vec<usize>) {
        if !std::mem::replace(&mut seen[i], true) {
            units[i].deps.iter().for_each(|d| visit(units, *d as usize, seen, order));
            order.push(i);
        }
    }
    let (mut seen, mut order) = (vec![false; units.len()], Vec::new());
    (0..units.len()).for_each(|i| visit(units, i, &mut seen, &mut order));
    // A package without modules is there for its C.
    let mut used = used;
    for i in order.iter().rev().filter(|i| used[**i]).copied().collect::<Vec<_>>() {
        units[i].deps.iter().filter(|d| units[**d as usize].exposed.as_ref().is_some_and(|e| e.is_empty())).for_each(|d| used[*d as usize] = true);
    }
    let (mut out, mut cxx) = (Vec::new(), false);
    for i in order.into_iter().rev().filter(|i| used[*i]) {
        let parts = parts(units, i as u32);
        if let Some((lib, c)) = parts.archive()? {
            out.push(lib.display().to_string());
            cxx |= c;
        }
        if cfg!(target_os = "macos") {
            // Only names: a package does not give flags.
            let name = |f: &&String| !f.is_empty() && f.chars().all(|c| c.is_ascii_alphanumeric() || "_-+.".contains(c)) && !f.starts_with(['-', '+', '.']);
            out.extend(parts.frameworks.iter().filter(name).flat_map(|f| ["-framework".to_string(), f.clone()]));
        }
    }
    if cxx {
        out.push(if cfg!(target_os = "macos") { "-lc++" } else { "-lstdc++" }.into());
    }
    Ok(out)
}

/// The module of an import that begins this line, unless it is a C header, and the
/// package that it names.
fn imported_name(line: &str) -> Option<(Option<&str>, &str)> {
    let line = line.strip_prefix("> ").unwrap_or(line);
    let mut words = line.strip_prefix("import")?.strip_prefix([' ', '\t'])?.split([' ', '\t', '(', ';']).filter(|w| !w.is_empty());
    let mut package = None;
    let w = words.find(|w| match w.strip_prefix('"') {
        Some(p) => {
            package = p.strip_suffix('"');
            false
        }
        None => !matches!(*w, "safe" | "qualified") && !w.starts_with(['{', '#']),
    })?;
    let end = w.find(|c: char| !(c.is_alphanumeric() || "._'".contains(c))).unwrap_or(w.len());
    w.starts_with(char::is_uppercase).then_some((package, &w[..end])).filter(|w| w.1 != "C")
}

impl<'a> Loader<'a> {
    /// For a program without packages. The last directory is the bundled library.
    pub fn new(names: &'a mut Interner, mut dirs: Vec<PathBuf>) -> Loader<'a> {
        let lib = dirs.pop().unwrap_or_default();
        Loader::with_units(names, vec![Unit { dirs, ..Unit::default() }], lib)
    }

    pub fn with_units(names: &'a mut Interner, units: Vec<Unit>, lib: PathBuf) -> Loader<'a> {
        let reserved = Reserved::new(names);
        let (base, prelude, main) =
            (names.intern(BASE), names.intern("Prelude"), names.intern("Main"));
        Loader {
            names,
            reserved,
            units,
            lib,
            unit: 0,
            watch: None,
            kept: None,
            mods: Vec::new(),
            state: FxMap::default(),
            boots: FxMap::default(),
            open: 0,
            base,
            prelude,
            main,
            recover: false,
            splices: true,
            make: true,
            errors: Vec::new(),
            overlay: HashMap::new(),
            remotes: Vec::new(),
            progress: Default::default(),
        }
    }

    /// Goes on from modules that were loaded before.
    pub fn resume(names: &'a mut Interner, dirs: Vec<PathBuf>, mods: Vec<Source>) -> Loader<'a> {
        Loader::new(names, dirs).with_modules(mods)
    }
    /// Flags for reading C headers, or why there are none.
    pub fn for_c(&mut self, cflags: &[String], error: Option<&String>) {
        self.units[0].cflags = cflags.to_vec();
        self.units[0].c_errors = error.into_iter().cloned().collect();
    }
    pub fn with_modules(mut self, mods: Vec<Source>) -> Loader<'a> {
        self.state = mods.iter().enumerate().map(|(i, m)| ((m.unit, m.name), Some(i))).collect();
        self.mods = mods;
        self
    }

    /// A module of the bundled library, whatever the packages have.
    pub fn library(&mut self, name: Sym) -> Result<usize, String> {
        self.within(LIB, |l| l.module(name, ""))
    }
    /// A file that belongs to a unit other than the program.
    pub fn file_of(&mut self, unit: u32, path: &Path) -> Result<usize, String> {
        self.within(unit, |l| l.file(path, None))
    }

    /// Loads `file` and everything it imports. `Shsc.Base` always comes first.
    pub fn program(&mut self, file: &Path) -> Result<(), String> {
        self.module(self.base, "<command line>")?;
        self.file(file, None)?;
        Ok(())
    }

    pub fn module(&mut self, name: Sym, from: &str) -> Result<usize, String> {
        let rel = self.names.str(name).replace('.', "/");
        if self.unit != LIB {
            if let Some(r) = self.known(self.unit, name, from) {
                return r;
            }
            for i in 0..self.units[self.unit as usize].dirs.len() {
                let d = self.units[self.unit as usize].dirs[i].clone();
                if let Some(p) = self.find(&d, &rel) {
                    return self.file(&p, Some(name));
                }
            }
            if let Some(r) = self.imported(name, from)? {
                return Ok(r);
            }
            let text = self.names.str(name);
            let u = &self.units[self.unit as usize];
            if hides(&u.hidden, text) {
                return Err(self.missing(name, from));
            }
        }
        if let Some(r) = self.known(LIB, name, from) {
            return r;
        }
        match self.find(&self.lib.clone(), &rel) {
            Some(p) => self.within(LIB, |l| l.file(&p, Some(name))),
            None => match self.internal(&rel) {
                Some((public, _)) => {
                    let me = self.names.str(name);
                    let text = format!("{{-# LANGUAGE NoImplicitPrelude #-}}\nmodule {me} (module {public}) where\nimport {public}\n");
                    let file = format!("{me} (as {public})");
                    self.within(LIB, |l| l.text(file, text, Some(name), None))
                }
                None => Err(self.missing(name, from)),
            },
        }
    }

    /// The modules of ghc-internal, which the ones of base have their contents from, are the
    /// other way round here: `GHC.Internal.X' is `X' or `GHC.X'.
    fn internal(&self, rel: &str) -> Option<(String, PathBuf)> {
        let x = rel.strip_prefix("GHC/Internal/")?;
        [x.to_string(), format!("GHC/{x}")].into_iter().find_map(|r| {
            let p = self.lib.join(format!("{r}.hs"));
            p.is_file().then(|| (r.replace('/', "."), p))
        })
    }

    fn within<T>(&mut self, unit: u32, f: impl FnOnce(&mut Self) -> T) -> T {
        let old = std::mem::replace(&mut self.unit, unit);
        let r = f(self);
        self.unit = old;
        r
    }

    /// The module if it was loaded, or is being loaded.
    fn known(&self, unit: u32, name: Sym, from: &str) -> Option<Result<usize, String>> {
        Some(self.state.get(&(unit, name))?.ok_or_else(|| {
            format!("{from}: error: module imports form a cycle through `{}'", self.names.str(name))
        }))
    }

    fn find(&mut self, dir: &Path, rel: &str) -> Option<PathBuf> {
        self.find_with(dir, rel, &SOURCES)
    }

    fn find_with(&mut self, dir: &Path, rel: &str, exts: &[&str]) -> Option<PathBuf> {
        for ext in exts {
            let p = dir.join(format!("{rel}{ext}"));
            if self.overlay.contains_key(&p) || p.is_file() {
                return Some(p);
            }
            if let Some(w) = &mut self.watch {
                w(&p, None);
            }
        }
        None
    }

    /// What `import {-# SOURCE #-}` means: the module if there is one already,
    /// otherwise its `.hs-boot` file.
    fn boot(&mut self, name: Sym, from: &str) -> Result<usize, String> {
        if let Some(Some(i)) = self.state.get(&(self.unit, name)) {
            return Ok(*i);
        }
        if let Some(i) = self.boots.get(&(self.unit, name)) {
            return Ok(*i);
        }
        let rel = self.names.str(name).replace('.', "/");
        for i in 0..self.units.get(self.unit as usize).map_or(0, |u| u.dirs.len()) {
            let d = self.units[self.unit as usize].dirs[i].clone();
            if let Some(p) = self.find_with(&d, &rel, &[".hs-boot", ".lhs-boot"]) {
                return self.file(&p, Some(name));
            }
        }
        self.module(name, from)
    }

    /// Looks in the packages that the current unit depends on.
    fn imported(&mut self, name: Sym, from: &str) -> Result<Option<usize>, String> {
        self.among(&self.units[self.unit as usize].deps.clone(), name, from)
    }

    /// The module of `import "package" M` or `import "package@version" M`. Fetching is done
    /// before anything is loaded.
    fn packaged(&mut self, package: Sym, name: Sym, from: &str) -> Result<usize, String> {
        let text = self.names.str(package).to_string();
        let (who, at) = text.split_once('@').map_or((text.as_str(), None), |(a, b)| (a, Some(b)));
        let who = who.trim_start_matches("https://").trim_end_matches('/');
        let is = |u: &Unit| u.known_as.iter().find(|k| k.0 == who).map(|k| k.1.clone());
        let Some(here) = self.units.get(self.unit as usize) else { return self.module(name, from) };
        if who == "this" || who == here.name || is(here).is_some() {
            return self.module(name, from);
        }
        let deps: Vec<u32> = here.deps.iter().copied().filter(|d| is(&self.units[*d as usize]).is_some()).collect();
        let (project, here_wrong) = (!here.name.is_empty(), here.wrong.clone());
        let command = if who.starts_with("github.com/") || package_name(who) { Some(format!("shsc {} {}", if project { "install" } else { "fetch" }, quoted(&text))) } else { None };
        if let Some(have) = deps.first().and_then(|d| is(&self.units[*d as usize])) {
            // A range was looked at when the versions were chosen.
            if let Some(at) = at.filter(|a| *a != have && !(a.contains(['<', '>', '=', '|', '&', '*', '^']))) {
                return Err(format!("{from}: error: this import asks for {who} {at}, but {have} is what is used here{}", if project { "; shsc.toml decides, so change one of them" } else { "" }));
            }
            return self.among(&deps, name, from)?.ok_or_else(|| format!("{from}: error: the package `{who}' has no module `{}'", self.names.str(name)));
        }
        // What comes with shsc is not split into packages.
        if at.is_none() || command.is_some() && who == "base" {
            let rel = self.names.str(name).replace('.', "/");
            if self.known(LIB, name, from).is_some() || self.find(&self.lib.clone(), &rel).is_some() {
                // Also when a module here has the same name.
                return self.within(LIB, |l| l.module(name, from));
            }
        }
        if let Some(e) = &here_wrong {
            return Err(format!("{from}: error: {e}"));
        }
        Err(match command {
            None => format!("{from}: error: `{who}' is not the name of a package"),
            Some(c) if project => format!("{from}: error: the package `{who}' is not among the dependencies here; `{c}' adds it"),
            Some(c) => format!("{from}: error: the package `{who}' has not been fetched yet; `{c}' does that"),
        })
    }

    fn among(&mut self, deps: &[u32], name: Sym, from: &str) -> Result<Option<usize>, String> {
        let text = self.names.str(name).to_string();
        let u = &self.units[self.unit as usize];
        if let Some((_, t)) = u.generated.iter().find(|g| g.0 == text) {
            let t = t.clone();
            return self.text(format!("{} (generated)", text), t, Some(name), None).map(Some);
        }
        match &self.providers(deps, &text)[..] {
            [] => Ok(None),
            [(d, n)] => {
                let (d, n) = (*d, self.names.intern(n));
                self.within(d, |l| l.module(n, from)).map(Some)
            }
            many => {
                let who: Vec<&str> = many.iter().map(|f| self.units[f.0 as usize].name.as_str()).collect();
                Err(format!("{from}: error: module `{text}' is in several packages: {}; `import \"PACKAGE\" {text}' says which", who.join(", ")))
            }
        }
    }
    /// Which of these units a module comes from, and its name there.
    fn providers(&self, deps: &[u32], text: &str) -> Vec<(u32, String)> {
        let mut found: Vec<(u32, String)> = Vec::new();
        for d in deps {
            let (mut d, mut n, mut passed) = (*d, text.to_string(), false);
            // Follow reexports, with a limit in case they form a circle.
            for _ in 0..self.units.len() {
                let Some(r) = self.units[d as usize].reexported.iter().find(|r| r.0 == n) else { break };
                (d, n, passed) = (r.1, r.2.clone(), true);
            }
            let there = passed || self.units[d as usize].exposed.as_ref().is_none_or(|e| e.contains(&n));
            if there && !found.contains(&(d, n.clone())) {
                found.push((d, n));
            }
        }
        found
    }

    /// Whether the files of a module's unit never change.
    pub fn is_fixed(&self, unit: u32) -> bool {
        self.units.get(unit as usize).is_none_or(|u| u.fixed)
    }

    /// The library modules and modules of fixed packages that the program in `file`
    /// seems to import. This only looks for lines that start with `import`, so the
    /// caller has to compare it with what the program turns out to need.
    pub fn guess(&mut self, file: &Path) -> BTreeSet<(u32, String)> {
        let mut out: BTreeSet<(u32, String)> = BTreeSet::new();
        let mut seen: std::collections::HashSet<PathBuf> = Default::default();
        let mut todo: Vec<(u32, PathBuf)> = vec![(0, file.to_path_buf())];
        while let Some((unit, path)) = todo.pop() {
            if !seen.insert(path.clone()) {
                continue;
            }
            let text = match self.overlay.get(&path) {
                Some(t) => t.clone(),
                None => match std::fs::read(&path).map(String::from_utf8) {
                    Ok(Ok(t)) => t,
                    _ => continue,
                },
            };
            let mut names: Vec<(Option<&str>, &str)> = text.lines().filter_map(imported_name).collect();
            if !text.contains("NoImplicitPrelude") {
                names.extend([(None, "Prelude"), (None, "Data.Kind")]);
            }
            if text.contains("TemplateHaskell") || text.contains("QuasiQuotes") {
                names.extend([(None, quote::MODULE), (None, splice::RUN)]);
            }
            if text.contains("OverloadedLists") {
                names.push((None, "GHC.IsList"));
            }
            for (package, n) in names {
                match self.whose(unit, package, n) {
                    Some((u, _, Some(p))) if !self.is_fixed(u) => todo.push((u, p)),
                    Some((u, n, Some(_))) => {
                        out.insert((u, n));
                    }
                    _ => {}
                }
            }
        }
        out
    }
    /// Where `module` would find a module.
    fn whose(&self, unit: u32, package: Option<&str>, name: &str) -> Option<(u32, String, Option<PathBuf>)> {
        let rel = name.replace('.', "/");
        let there = |d: &Path| {
            SOURCES.iter().map(|e| d.join(format!("{rel}{e}"))).find(|p| self.overlay.contains_key(p) || p.is_file())
        };
        if unit != LIB {
            let u = &self.units[unit as usize];
            if let Some(p) = package {
                let who = p.split_once('@').map_or(p, |x| x.0).trim_start_matches("https://").trim_end_matches('/');
                let is = |d: u32| self.units[d as usize].known_as.iter().any(|k| k.0 == who);
                let deps: Vec<u32> = u.deps.iter().copied().filter(|d| is(*d)).collect();
                if let ([(d, n)], false) = (&self.providers(&deps, name)[..], who == "this" || who == u.name || is(unit)) {
                    return self.whose(*d, None, n);
                }
            }
            if let Some(p) = u.dirs.iter().find_map(|d| there(d)) {
                return Some((unit, name.into(), Some(p)));
            }
            if u.generated.iter().any(|g| g.0 == name) {
                return Some((unit, name.into(), None));
            }
            match &self.providers(&u.deps, name)[..] {
                [] => {}
                [(d, n)] if *d != unit => return self.whose(*d, None, n),
                _ => return None,
            }
        }
        let p = there(&self.lib).or_else(|| Some(self.internal(&rel)?.1))?;
        Some((LIB, name.into(), Some(p)))
    }
    /// Loads modules by the names that they have in their units, after `Shsc.Base`.
    pub fn all(&mut self, which: &BTreeSet<(u32, String)>) -> Result<(), String> {
        self.library(self.base)?;
        for (u, n) in which {
            let n = self.names.intern(n);
            self.within(*u, |l| l.module(n, "<command line>"))?;
        }
        Ok(())
    }

    fn missing(&self, name: Sym, from: &str) -> String {
        let text = self.names.str(name);
        let mut e = format!("{from}: error: could not find module `{text}'");
        let here = self.units.get(self.unit as usize);
        let mut dirs: Vec<&PathBuf> = here.into_iter().flat_map(|u| &u.dirs).collect();
        let has = |u: &&Unit| u.exposed.as_ref().is_some_and(|e| e.iter().any(|m| m == text));
        if let Some((i, u)) = self.units.iter().enumerate().skip(1).find(|(_, u)| has(u)) {
            if here.is_some_and(|h| h.deps.contains(&(i as u32))) {
                e.push_str(&format!(" of the package `{}'", u.name));
                dirs = u.dirs.iter().collect();
            } else {
                e.push_str(&format!("; it is in the package `{}', which is not among the dependencies here", u.name));
            }
        }
        let rel = text.replace('.', "/");
        for d in dirs {
            for (ext, tool) in [("chs", "c2hs")] {
                if d.join(format!("{rel}.{ext}")).is_file() {
                    e.push_str(&format!("; there is a {rel}.{ext}, but shsc does not run {tool}"));
                }
            }
        }
        e
    }

    /// The C side of a unit. The C libraries of the program are there for all.
    fn parts(&self, unit: u32) -> cimport::parts::Parts {
        parts(&self.units, unit)
    }
    /// See `archives`.
    pub fn c_archives(&self) -> Result<Vec<String>, String> {
        archives(&self.units, &self.mods)
    }

    pub fn file(&mut self, path: &Path, want: Option<Sym>) -> Result<usize, String> {
        let (mut file, mut read) = (path.display().to_string(), path.to_path_buf());
        if path.extension().is_some_and(|e| e == "x" || e == "y" || e == "ly") {
            if let Some(w) = &mut self.watch {
                w(path, std::fs::read(path).ok().as_deref());
            }
            let f = GENERATE.get().ok_or_else(|| format!("{file}: error: this file has to be turned into Haskell first"))?;
            read = f(path, self.make)?;
            file = read.display().to_string();
        }
        if path.extension().is_some_and(|e| e == "hsc") {
            if let Some(w) = &mut self.watch {
                w(path, std::fs::read(path).ok().as_deref());
            }
            read = self.parts(self.unit).haskell(path, self.make)?;
            // Errors name the file with the numbers in it.
            file = read.display().to_string();
        }
        let mut src = match self.overlay.get(path) {
            Some(s) => s.clone(),
            None => {
                let bytes = std::fs::read(&read).map_err(|e| format!("{file}: error: {e}"))?;
                if let Some(w) = &mut self.watch {
                    w(&read, Some(&bytes));
                }
                String::from_utf8(bytes).map_err(|_| format!("{file}: error: the file is not UTF-8"))?
            }
        };
        if path.extension().is_some_and(|e| e == "lhs" || e == "lhs-boot") {
            src = source::unlit(&src);
        }
        let unit = self.units.get(self.unit as usize);
        if source::wants_cpp(&src) || unit.is_some_and(|u| u.exts.iter().any(|e| e == "CPP")) {
            if self.make {
                if let Some(u) = unit {
                    u.parts.configure()?;
                }
            }
            let dir = path.parent().unwrap_or(Path::new("")).to_path_buf();
            let mut cpp = source::Cpp::new(dir);
            if let Some(u) = unit {
                cpp.include(&u.includes);
                cpp.include(&cimport::parts::own_headers().into_iter().collect::<Vec<_>>());
                cpp.define(&u.macros);
            }
            cpp.include(&source::system_headers());
            let r = cpp.run(&src);
            if let Some(w) = &mut self.watch {
                for (p, b) in &cpp.read {
                    w(p, b.as_deref());
                }
            }
            match r {
                Ok(s) => src = s,
                Err((l, e)) if self.recover => {
                    let lo = src.split_inclusive('\n').take(l - 1).map(str::len).sum::<usize>() as u32;
                    self.errors.push((file.clone(), Diag::new(Span::new(lo, lo), e)));
                }
                Err((l, e)) => return Err(format!("{file}:{l}:1: error: {e}")),
            }
        }
        self.text(file, src, want, None)
    }

    /// Adds a module from its text.
    pub fn text(&mut self, file: String, src: String, want: Option<Sym>, repl: Option<Context>) -> Result<usize, String> {
        self.add(file, src, want, repl, None)
    }

    /// The module for a C header that is imported by `file` at `from`.
    fn header(&mut self, name: Sym, file: &str, from: &str, remotes: &[Arc<Remote>]) -> Result<usize, String> {
        let mut header = self.names.str(name).to_string();
        let mut own = None;
        if cimport::is_address(&header) {
            let (h, r) = self.remote(&header, file, from)?;
            own = r.map(|r| (r, header));
            header = h;
        }
        if let Some((r, address)) = own {
            return self.remote_header(r, &header, &address, from, remotes);
        }
        // As in C, a header next to the source comes first.
        let near = Path::new(file).parent().map(Path::to_path_buf);
        let unit = self.units.get(self.unit as usize);
        let dirs = near.into_iter().chain(unit.into_iter().flat_map(|u| u.dirs.iter().chain(&u.includes).cloned()));
        let dir = dirs.map(|d| if d.as_os_str().is_empty() { ".".into() } else { d }).find(|d| d.join(&header).is_file());
        let key = match &dir {
            Some(d) => d.join(&header).display().to_string(),
            None => header.clone(),
        };
        let key = self.names.intern(&key);
        if let Some(r) = self.known(LIB, key, from) {
            return r;
        }
        let first = self.units.first();
        // Next to an import that names its library, that library's headers are there too.
        let cflags: Vec<String> = remotes.iter().flat_map(|r| &r.cflags).chain(first.into_iter().flat_map(|u| &u.cflags)).cloned().collect();
        let c = cimport::module(&header, &cflags, dir.as_slice()).map_err(|e| match e {
            cimport::Error::Other(e) => format!("{from}: error: {e}"),
            cimport::Error::Missing => {
                let stem = cimport::stem(&header);
                let mut e = format!("{from}: error: could not find the C header `{header}'");
                match first.map_or(&[][..], |u| &u.c_errors) {
                    [] => e.push_str(&format!("; if it belongs to a library, add that with `shsc link LIBRARY', such as `shsc link {stem}'")),
                    l => l.iter().for_each(|l| e.push_str(&format!("; {l}"))),
                }
                e
            }
        })?;
        self.header_module(&header, key, c, None)
    }
    fn header_module(&mut self, header: &str, key: Sym, c: Arc<CModule>, remote: Option<Arc<Remote>>) -> Result<usize, String> {
        if let Some(w) = &mut self.watch {
            for f in &c.files {
                w(f, std::fs::read(f).ok().as_deref());
            }
        }
        let text = c.text.clone();
        let i = self.within(LIB, |l| l.add(format!("{header} (generated)"), text, Some(key), None, Some(c)))?;
        self.mods[i].remote = remote;
        Ok(i)
    }

    /// The header that an address means, and its library if the project has none.
    fn remote(&mut self, address: &str, file: &str, from: &str) -> Result<(String, Option<Arc<Remote>>), String> {
        if self.unit != 0 {
            return Err(format!("{from}: error: a package cannot name where a C library is; only the program can. Import the header alone here"));
        }
        let find = REMOTE.get().ok_or_else(|| format!("{from}: error: C libraries cannot be fetched here"))?;
        let (header, r) = find(address, Path::new(file)).map_err(|e| format!("{from}: error: {e}"))?;
        let Some(mut r) = r else { return Ok((header, None)) };
        let all = self.remotes.iter().chain(self.mods.iter().filter_map(|m| m.remote.as_ref()));
        for o in all.filter(|o| o.name == r.name && o.commit != r.commit) {
            return Err(format!("{from}: error: this asks for {} at {}, but {} asks for {}; a program can only have one of them", r.name, r.at, o.place, o.at));
        }
        r.place = from.into();
        let r = Arc::new(r);
        self.remotes.push(r.clone());
        Ok((header, Some(r)))
    }
    /// A header out of a library that the import names.
    fn remote_header(&mut self, r: Arc<Remote>, header: &str, address: &str, from: &str, others: &[Arc<Remote>]) -> Result<usize, String> {
        let key = self.names.intern(address);
        if let Some(k) = self.known(LIB, key, from) {
            return k;
        }
        let others = others.iter().filter(|o| o.name != r.name);
        let cflags: Vec<String> = [&r].into_iter().chain(others).flat_map(|r| &r.cflags).cloned().collect();
        let mine = |c: &Arc<CModule>| c.files.first().is_some_and(|f| f.starts_with(&r.home));
        // What it installs comes first. The system may have a header of the same name.
        let mut c = cimport::module(header, &cflags, &[]);
        if !c.as_ref().is_ok_and(mine) && !matches!(c, Err(cimport::Error::Other(_))) {
            c = match r.source.as_ref().filter(|s| s.join(header).is_file()) {
                Some(s) => cimport::module(header, &cflags, std::slice::from_ref(s)),
                None => Err(cimport::Error::Missing),
            };
        }
        let c = c.map_err(|e| match e {
            cimport::Error::Other(e) => format!("{from}: error: {e}"),
            cimport::Error::Missing => {
                let l = r.headers();
                let has = if l.is_empty() { String::new() } else { format!("; it has {}", l.join(", ")) };
                format!("{from}: error: {} at {} has no header `{header}'{has}", r.name, r.at)
            }
        })?;
        self.header_module(header, key, c, Some(r))
    }

    /// A data type by name in these modules or in what they import.
    fn data_type(&self, ast: &Ast, deps: &[usize], n: Name, head: syntax::ast::TypeId) -> Option<(&Ast, syntax::ast::DataDecl)> {
        self.declared(ast, deps, n, |b, d| match b[d] {
            syntax::ast::Decl::Data(i) if b.data[i as usize].name == n.n => Some(b.data[i as usize]),
            syntax::ast::Decl::DataInst(i) if b.data[i as usize].name == n.n && derive::same_args(ast, self.names, head, b, &b.data[i as usize]) => {
                Some(b.data[i as usize])
            }
            _ => None,
        })
    }
    /// The type synonym that a name in module `at` means. `ast` is the one that is being
    /// loaded and imports `deps`.
    fn synonym<'b>(&'b self, ast: &'b Ast, deps: &'b [usize], at: &'b Ast, n: Name) -> Option<(&'b Ast, syntax::ast::List<syntax::ast::TypeId>, syntax::ast::TypeId)> {
        // Another type of the name ends the search.
        let find = |b: &Ast, d: syntax::ast::DeclId| match b[d] {
            syntax::ast::Decl::TypeSyn(s, vars, to) if s == n.n => Some(Some((vars, to))),
            syntax::ast::Decl::Data(i) if b.data[i as usize].name == n.n => Some(None),
            _ => None,
        };
        if let Some(own) = (n.q == Sym(0)).then(|| at.decls.iter().find_map(|d| find(at, *d))).flatten() {
            return own.map(|(vars, to)| (at, vars, to));
        }
        let deps = if std::ptr::eq(at, ast) { deps } else { &self.mods.iter().find(|m| std::ptr::eq(&m.ast, at))?.deps };
        let (b, s) = self.declared(at, deps, n, find)?;
        s.map(|(vars, to)| (b, vars, to))
    }
    /// The first declaration that `pick` takes in the modules that a name can be from.
    fn declared<T>(&self, ast: &Ast, deps: &[usize], Name { q, n }: Name, pick: impl Fn(&Ast, syntax::ast::DeclId) -> Option<T>) -> Option<(&Ast, T)> {
        // Imports that bring the name into scope, then the implicit Prelude.
        let has = |i: &syntax::ast::Import| {
            (if q == Sym(0) { !i.qualified } else { i.alias.unwrap_or(i.module) == q })
                && i.items.as_ref().is_none_or(|l| l.iter().any(|x| x.name.n == n) != i.hiding)
        };
        let mut todo: std::collections::VecDeque<usize> =
            deps.iter().enumerate().filter(|(k, _)| ast.imports.get(*k).is_none_or(has)).map(|x| *x.1).collect();
        let mut seen = vec![false; self.mods.len()];
        while let Some(m) = todo.pop_front() {
            if std::mem::replace(&mut seen[m], true) {
                continue;
            }
            let m = &self.mods[m];
            if let Some(d) = m.ast.decls.iter().find_map(|d| pick(&m.ast, *d)) {
                return Some((&m.ast, d));
            }
            todo.extend(&m.deps);
        }
        None
    }

    /// The instances that `deriving` asks for, as a module's second part.
    pub fn derived(&mut self, file: &str, src: &str, ast: &Ast, deps: &[usize], also: &mut Vec<usize>) -> Result<Option<Ast>, String> {
        Ok(match derive::instances(ast, self.names, |n, t| self.data_type(ast, deps, n, t), &|at, n| self.synonym(ast, deps, at, n)) {
            Err(e) if self.recover => {
                self.errors.push((file.to_string(), *e));
                None
            }
            Err(e) => return Err(e.show(file, src)),
            Ok((text, _)) if text.is_empty() => None,
            Ok((text, from)) => {
                let mut exts = vec!["MagicHash".to_string()];
                for (part, ext) in [("[|", "TemplateHaskellQuotes"), ("(# ", "UnboxedTuples")] {
                    if text.contains(part) {
                        exts.push(ext.into());
                    }
                }
                let mut lexed = lexer::lex_with(&text, self.names, &self.reserved, &exts);
                match parser::parse(&mut lexed, self.names) {
                    Err(_) if self.recover => None,
                    Err(e) => return Err(format!("internal error in derived code: {}", e.render(file, &text))),
                    Ok(mut a) => {
                        // Errors point at the deriving clause.
                        if quote::used(&a) {
                            let m = self.names.intern(quote::MODULE);
                            let i = self.library(m)?;
                            also.push(i);
                        }
                        a.relocate(|s| from[from.partition_point(|f| f.0 <= s.lo).max(1) - 1].1);
                        Some(a)
                    }
                }
            }
        })
    }
    /// Text of the unit's module, without `recover`.
    pub fn parse(&mut self, file: &str, src: &str) -> Result<Ast, String> {
        let exts = self.units.get(self.unit as usize).map_or(&[][..], |u| &u.exts);
        let mut lexed = lexer::lex_with(src, self.names, &self.reserved, exts);
        if let Some(e) = lexed.errors.first() {
            return Err(e.show(file, src));
        }
        parser::parse(&mut lexed, self.names).map_err(|e| e.show(file, src))
    }

    fn add(&mut self, file: String, mut src: String, want: Option<Sym>, repl: Option<Context>, c: Option<Arc<CModule>>) -> Result<usize, String> {
        let exts = self.units.get(self.unit as usize).map_or(&[][..], |u| &u.exts);
        let mut lexed = lexer::lex_with(&src, self.names, &self.reserved, exts);
        let mut ast = if self.recover {
            let (ast, errors) = parser::parse_recover(&mut lexed, self.names);
            self.errors.extend(lexed.errors.drain(..).chain(errors).map(|e| (file.clone(), e)));
            ast
        } else {
            if let Some(e) = lexed.errors.first() {
                return Err(e.show(&file, &src));
            }
            parser::parse(&mut lexed, self.names).map_err(|e| e.show(&file, &src))?
        };
        if ast.name == Sym(0) {
            ast.name = self.main;
        }
        if let (true, Some(w)) = (c.is_some(), want) {
            ast.name = w;
        }
        let name = ast.name;
        if want.is_some_and(|w| w != name) {
            let m = format!("file defines module `{}'", self.names.str(name));
            if !self.recover {
                return Err(format!("{file}:1:1: error: {m}"));
            }
            self.errors.push((file.clone(), Diag::new(Span::default(), m)));
        }
        let boot = file.ends_with("-boot");
        if !boot {
            self.state.insert((self.unit, name), None);
        }
        if boot {
            // The instances of the module itself count, wherever they are.
            ast.decls.retain(|d| !matches!(ast.decl.nodes[d.0 as usize], syntax::ast::Decl::Instance(_) | syntax::ast::Decl::Deriving(..)));
            ast.inst.clear();
        }
        self.open += 1;
        // The last word counts.
        let no_prelude = ast.exts.iter().fold(false, |no, e| match self.names.str(*e) {
            "NoImplicitPrelude" | "RebindableSyntax" => true,
            "ImplicitPrelude" => false,
            _ => no,
        });
        let implicit_prelude = !no_prelude && !ast.imports.iter().any(|i| i.module == self.prelude);
        let mut also = Vec::new();
        let mut deps = Vec::with_capacity(ast.imports.len() + 1);
        // The libraries that this file names, for all of its headers. Errors come below.
        let addresses: Vec<String> = ast.imports.iter().filter(|i| i.c).map(|i| self.names.str(i.module).to_string()).filter(|h| cimport::is_address(h)).collect();
        let mut remotes: Vec<Arc<Remote>> = Vec::new();
        if self.unit == 0 {
            for a in addresses {
                let r = REMOTE.get().and_then(|f| f(&a, Path::new(&file)).ok()?.1);
                remotes.extend(r.filter(|r| !remotes.iter().any(|o| o.name == r.name)).map(Arc::new));
            }
        }
        for (k, i) in ast.imports.iter().enumerate() {
            let (l, c) = syntax::span::line_col(&src, i.span.lo);
            let from = format!("{file}:{l}:{c}");
            let r = match i.package {
                _ if i.c => self.header(i.module, &file, &from, &remotes),
                _ if is_source(&src, i.span) => self.boot(i.module, &from),
                Some(p) => self.packaged(p, i.module, &from),
                None => self.module(i.module, &from),
            };
            deps.push(match r {
                Err(e) if self.recover => {
                    let m = e.split_once(": error: ").map_or(e.as_str(), |x| x.1);
                    self.errors.push((file.clone(), Diag::new(i.span, m)));
                    self.stand_in(i.module)
                }
                r => r?,
            });
            // The header may be there without its library.
            if self.recover && i.c && self.unit == 0 && !ast.imports[..k].iter().any(|i| i.c) {
                for e in self.units[0].c_errors.iter().filter(|_| !self.mods[deps[k]].missing) {
                    self.errors.push((file.clone(), Diag::new(i.span, e.clone())));
                }
            }
        }
        if ast.exts.iter().any(|e| self.names.str(*e) == "OverloadedLists") {
            // What list syntax means then.
            let m = self.names.intern("GHC.IsList");
            if m != name {
                let i = self.module(m, &file)?;
                also.push(i);
            }
        }
        if implicit_prelude {
            // Kinds are only told apart when `Type` is there.
            let m = self.names.intern("Data.Kind");
            if m != name {
                also.push(self.library(m)?);
            }
        }
        if quote::used(&ast) {
            let m = self.names.intern(quote::MODULE);
            let i = self.library(m)?;
            also.push(i);
        }
        if implicit_prelude {
            deps.push(self.module(self.prelude, &file)?);
        }
        if ast.exts.iter().any(|e| self.names.str(*e) == "Arrows") {
            let m = self.names.intern("Control.Arrow");
            also.push(self.library(m)?);
        }
        // The program text that splices give takes their place.
        if !self.recover && self.splices && !boot && splice::used(&ast) {
            let m = self.names.intern(splice::RUN);
            also.push(self.library(m)?);
            // A splice may run what is only known by an `.hs-boot` file so far.
            self.try_booted();
            loop {
                let again = splice::nested(&ast);
                let m = splice::Module { file: &file, src: &src, name, deps: &deps, also: &also, implicit_prelude, repl: &repl };
                src = self.expand(&m, ast)?;
                ast = self.parse(&file, &src)?;
                ast.name = name;
                if !again {
                    break;
                }
            }
        }
        // An editor does not run them, as that would run code of whoever wrote the file.
        ast.unrun = (self.recover || !self.splices) && splice::used(&ast);
        ast.loose = ast.unrun && splice::loose(&ast);
        let derived = self.derived(&file, &src, &ast, &deps, &mut also)?;
        if self.open == 1 && !boot && !self.recover {
            // The module that all of this is for stays the last one.
            self.try_booted();
        }
        let i = self.mods.len();
        self.mods.push(Source { name, file, src, ast, derived, deps, also, implicit_prelude, repl, c, remote: None, missing: false, unit: self.unit, boot, of_boot: None, own: None });
        self.open -= 1;
        if boot {
            self.boots.insert((self.unit, name), i);
        } else {
            self.mods[i].of_boot = self.boots.get(&(self.unit, name)).copied();
            self.state.insert((self.unit, name), Some(i));
        }
        if self.open == 0 {
            self.booted()?;
        }
        Ok(i)
    }

    /// `booted`, unless one of them needs the module that is being loaded.
    fn try_booted(&mut self) {
        let before = (self.mods.len(), self.state.clone(), self.boots.clone(), self.open);
        if self.booted().is_err() {
            self.mods.truncate(before.0);
            (self.state, self.boots, self.open) = (before.1, before.2, before.3);
        }
    }
    /// Loads modules that were only imported by their `.hs-boot` files. They may
    /// import others in the same way.
    fn booted(&mut self) -> Result<(), String> {
        let mut tried = Vec::new();
        loop {
            let left = self.boots.iter().filter(|b| !self.state.contains_key(b.0) && !tried.contains(b.1)).map(|(k, i)| (*i, k.0, k.1)).min();
            let Some((b, u, n)) = left else { return Ok(()) };
            tried.push(b);
            let from = self.mods[b].file.clone();
            self.within(u, |l| l.module(n, &from))?;
        }
    }

    /// An empty module in place of one that cannot be loaded.
    fn stand_in(&mut self, name: Sym) -> usize {
        self.mods.push(Source {
            name,
            file: String::new(),
            src: String::new(),
            ast: Ast::default(),
            derived: None,
            deps: Vec::new(),
            also: Vec::new(),
            implicit_prelude: false,
            repl: None,
            unit: self.unit,
            missing: true,
            boot: false,
            of_boot: None,
            c: None,
            remote: None,
            own: None,
        });
        self.mods.len() - 1
    }
}

/// Whether an import has `{-# SOURCE #-}`.
fn is_source(src: &str, at: Span) -> bool {
    let text = src.get(at.lo as usize..at.hi as usize).unwrap_or("");
    text.split_once("{-#").is_some_and(|(_, r)| r.trim_start().get(..6).is_some_and(|w| w.eq_ignore_ascii_case("SOURCE")))
}
