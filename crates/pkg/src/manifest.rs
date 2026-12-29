//! `shsc.yaml`, which people write.
//!
//! ```yaml
//! name: hello
//! version: 0.1.0
//! source: src
//! extensions: [LambdaCase]
//!
//! bins:
//!   - name: server
//!     main: app/Server.hs
//!
//! dependencies:
//!   split: ^>=0.2.5
//!   github.com/user/repo: v1.2
//!
//! flags:
//!   split: {fast: true}
//!
//! c-libs:
//!   sqlite3: ">=3.40"
//!   mine: {cflags: -I/opt/mine/include, libs: -L/opt/mine/lib -lmine}
//!   vec: {sources: [cbits/vec.c]}
//!   github.com/raysan5/raylib: "5.5"
//!   github.com/lua/lua: {ref: v5.4.7, make: a, library: [liblua.a]}
//!
//! profiles:
//!   release:
//!     optimize: true
//! ```
use crate::cabal::{self, Newer};
use crate::clib::{self, CLib, Origin};
use crate::date::Moment;
use crate::github::Repo;
use crate::solve::Flags;
use crate::store::{io, write_file};
use crate::version::{Range, Version};
use crate::yaml::{self, at, Node};
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

pub const FILE: &str = "shsc.yaml";

#[derive(Clone, Debug, PartialEq)]
pub enum Require {
    Hackage { name: String, libs: Vec<String>, range: Range },
    Github { repo: Repo, at: String },
    /// A folder on this machine, usually of the same repository.
    Path { name: String, path: String },
}

/// A program: its name, and the file with `main`.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Bin {
    pub name: String,
    pub main: PathBuf,
    /// Folders with modules that only this program sees.
    pub sources: Vec<String>,
    /// For the modules of the program itself, in place of the project's.
    pub extensions: Option<Vec<String>>,
}

impl Bin {
    /// Whether its modules are compiled apart from those of the project.
    pub fn apart(&self) -> bool {
        self.extensions.is_some() || !self.sources.is_empty()
    }
}

#[derive(Clone, Debug, Default)]
pub struct Manifest {
    pub dir: PathBuf,
    pub text: String,
    pub name: String,
    pub version: String,
    pub sources: Vec<String>,
    pub extensions: Vec<String>,
    /// `-DNAME=VALUE`, for modules with CPP.
    pub cpp_options: Vec<String>,
    pub include_dirs: Vec<String>,
    /// What `getDataDir` gives, if not the project's folder.
    pub data_dir: String,
    pub bins: Vec<Bin>,
    pub requires: Vec<Require>,
    pub flags: BTreeMap<String, Flags>,
    /// C libraries, for `import C`.
    pub links: Vec<CLib>,
    /// Whether to optimize, in the profiles `dev` and `release`.
    pub optimize: [Option<bool>; 2],
    /// Packages taken as given like those of the compiler. Only tools set this.
    pub assume: Vec<(String, Version)>,
    /// Versions to try first, from the lockfile of another tool.
    pub prefer: Vec<(String, Version)>,
    /// How long to search for versions. Only tools set this.
    pub tries: Option<u32>,
    pub newer: Newer,
    /// Versions on Hackage published later than this do not count.
    pub state: Option<Moment>,
}

impl Require {
    /// Do two entries ask for the same package?
    pub fn same(&self, o: &Require) -> bool {
        match (self, o) {
            (Require::Github { repo: a, .. }, Require::Github { repo: b, .. }) => a == b,
            (Require::Github { .. }, _) | (_, Require::Github { .. }) => false,
            (Require::Hackage { name: a, .. } | Require::Path { name: a, .. }, Require::Hackage { name: b, .. } | Require::Path { name: b, .. }) => a == b,
        }
    }
    /// The name, or the address of the repository.
    pub fn key(&self) -> String {
        match self {
            Require::Github { repo, .. } => repo.url(),
            Require::Hackage { name, .. } | Require::Path { name, .. } => name.clone(),
        }
    }
    /// Key and value under `dependencies`.
    pub fn entry(&self) -> (String, String) {
        use yaml::quote;
        let quote = |s: &str| quote(if s == Range::Any.to_string() { "*" } else { s });
        match self {
            Require::Hackage { name, libs, range } if *libs == [""] => (name.clone(), quote(&range.to_string())),
            Require::Hackage { name, libs, range } => (format!("{name}:{{{}}}", libs.join(",")), quote(&range.to_string())),
            Require::Github { repo, at } => (repo.url(), quote(at)),
            Require::Path { name, path } => (name.clone(), format!("{{path: {}}}", if path.contains([',', '}', ']']) { format!("\"{}\"", path.replace('\\', "\\\\").replace('"', "\\\"")) } else { quote(path) })),
        }
    }
    fn read(k: &Node, v: &Node) -> Result<Require, String> {
        let key = k.word()?;
        if key.starts_with("github.com/") {
            let (repo, None) = Repo::parse(key).or_else(|e| at(k.line, e))? else {
                return at(k.line, "write the tag, branch or commit behind the colon");
            };
            return match v.word() {
                Ok(r) if !r.is_empty() && !r.contains(char::is_whitespace) => Ok(Require::Github { repo, at: r.into() }),
                _ => at(v.line, format!("write one tag, branch or commit for {key}")),
            };
        }
        if v.map().is_ok_and(|m| !m.is_empty()) {
            v.only(&["path"])?;
            let p = v.get("path").unwrap();
            return match p.word()? {
                w if w.is_empty() => at(p.line, "write the folder of the package"),
                w => Ok(Require::Path { name: named(k, package_name, "a package")?, path: w.into() }),
            };
        }
        let range = match v.word()? {
            r if Version::parse(r).is_some() => return at(v.line, format!("write `^>={r}' for versions like {r}, or `=={r}' for exactly this one")),
            r => r,
        };
        match &cabal::deps(&format!("{key} {range}")).or_else(|e| at(v.line, e))?[..] {
            [d] if package_name(&d.name) => Ok(Require::Hackage { name: d.name.clone(), libs: d.libs.clone(), range: d.range.clone() }),
            _ => at(k.line, format!("cannot understand the dependency `{key}: {range}'")),
        }
    }
}

impl Manifest {
    /// Looks in `dir` and the directories above it.
    pub fn find(dir: &Path) -> Result<Option<Manifest>, String> {
        let dir = std::fs::canonicalize(dir).map_err(|e| io(dir, e))?;
        for d in dir.ancestors() {
            if d.join(FILE).is_file() {
                return Manifest::read(d).map(Some);
            }
            let old = d.join(crate::old::FILE);
            if old.is_file() {
                let text = std::fs::read_to_string(&old).map_err(|e| io(&old, e))?;
                let text = crate::old::manifest(&text).map_err(|e| format!("{}:{e}", old.display()))?;
                let m = Manifest::parse(d, text).map_err(|e| format!("{}, as {FILE}:{e}", old.display()))?;
                m.save()?;
                eprintln!("note: wrote {} from {}, which is not used any more; you can delete that", d.join(FILE).display(), crate::old::FILE);
                return Ok(Some(m));
            }
        }
        Ok(None)
    }

    pub fn read(dir: &Path) -> Result<Manifest, String> {
        let p = dir.join(FILE);
        let text = std::fs::read_to_string(&p).map_err(|e| io(&p, e))?;
        Manifest::parse(dir, text).map_err(|e| format!("{}:{e}", p.display()))
    }

    pub fn parse(dir: &Path, text: String) -> Result<Manifest, String> {
        let mut m = Manifest { dir: dir.to_path_buf(), version: "0".into(), ..Manifest::default() };
        let root = yaml::parse(&text)?;
        for (k, v) in root.only(&["name", "version", "source", "extensions", "cpp-options", "include-dirs", "data-dir", "bins", "dependencies", "allow-newer", "index-state", "flags", "c-libs", "profiles"])? {
            match k.word()? {
                "name" => m.name = named(v, package_name, "a package")?,
                "version" => match v.word()? {
                    w if Version::parse(w).is_some() => m.version = w.into(),
                    w => return at(v.line, format!("`{w}' is not a version, which is numbers with dots")),
                },
                "source" => {
                    for w in v.words()? {
                        m.sources.push(inside(v, w)?);
                    }
                }
                "extensions" => m.extensions = strings(v)?,
                "cpp-options" => {
                    for w in v.words()? {
                        if !w.strip_prefix("-D").is_some_and(|d| d.starts_with(|c: char| c.is_ascii_alphabetic() || c == '_')) {
                            return at(v.line, format!("write -DNAME or -DNAME=VALUE, not `{w}'"));
                        }
                        m.cpp_options.push(w.into());
                    }
                }
                "include-dirs" => {
                    for w in v.words()? {
                        m.include_dirs.push(inside(v, w)?);
                    }
                }
                "data-dir" => m.data_dir = inside(v, v.word()?)?,
                "bins" => {
                    for b in v.list()? {
                        b.only(&["name", "main", "source", "extensions"])?;
                        let need = |k: &str| b.get(k).map_or_else(|| at(b.line, format!("this program has no `{k}'")), Ok);
                        let (name, main) = (need("name")?, need("main")?);
                        let mut bin = Bin { name: named(name, program_name, "a program")?, main: dir.join(inside(main, main.word()?)?), ..Bin::default() };
                        if let Some(v) = b.get("source") {
                            bin.sources = v.words()?.into_iter().map(|w| inside(v, w)).collect::<Result<_, _>>()?;
                        }
                        bin.extensions = b.get("extensions").map(strings).transpose()?;
                        if m.bins.iter().any(|x| x.name == bin.name) {
                            return at(name.line, format!("there are two programs `{}'", bin.name));
                        }
                        m.bins.push(bin);
                    }
                }
                "dependencies" => {
                    for (k, v) in v.map()? {
                        let r = Require::read(k, v)?;
                        if m.requires.iter().any(|x| x.same(&r)) {
                            return at(k.line, format!("`{}' is there twice", k.word()?));
                        }
                        m.requires.push(r);
                    }
                }
                "allow-newer" => match v.word() {
                    Ok("true") => m.newer = Newer(vec!["*".into()]),
                    Ok("false") => {}
                    _ => {
                        for w in v.words()? {
                            let ok = |n: &str| n == "*" || package_name(n);
                            if !w.split_once(':').map_or(ok(w), |(a, b)| ok(a) && ok(b)) {
                                return at(v.line, format!("write the name of a package, or `package:dependency', not `{w}'"));
                            }
                            m.newer.0.push(w.into());
                        }
                    }
                },
                "index-state" => match v.word().ok().and_then(Moment::parse) {
                    None => return at(v.line, "write a date such as 2018-05-01, or a time such as 2018-05-01T12:00:00Z"),
                    m2 => m.state = m2,
                },
                "flags" => {
                    for (p, fs) in v.map()? {
                        let mut to = Flags::new();
                        for (f, on) in fs.map()? {
                            to.insert(f.word()?.to_ascii_lowercase(), on.yes()?);
                        }
                        m.flags.insert(named(p, package_name, "a package")?, to);
                    }
                }
                "c-libs" => {
                    for (k, v) in v.map()? {
                        let l = library(k, v)?;
                        if m.links.iter().any(|x| x.name == l.name) {
                            return at(k.line, format!("`{}' is there twice", l.name));
                        }
                        m.links.push(l);
                    }
                }
                _ => {
                    for (p, set) in v.only(&["dev", "release"])? {
                        for (_, on) in set.only(&["optimize"])? {
                            m.optimize[(p.word()? == "release") as usize] = Some(on.yes()?);
                        }
                    }
                }
            }
        }
        if m.name.is_empty() {
            return at(1, "the project has no `name'");
        }
        m.text = text;
        Ok(m)
    }

    /// Whether to go through C and clang in this profile.
    pub fn optimize(&self, release: bool) -> bool {
        self.optimize[release as usize].unwrap_or(release)
    }

    /// Adds a dependency, or changes the one there is, and leaves the rest of the
    /// file as it was. With `None` it goes away. Says whether there was one.
    pub fn set(&mut self, old: &Require, new: Option<Require>) -> Result<bool, String> {
        let i = self.requires.iter().position(|r| r.same(old));
        let mut want = self.requires.clone();
        let text = match (i, new) {
            (None, None) => return Ok(false),
            (Some(i), None) => {
                want.remove(i);
                yaml::change(&self.text, "dependencies", i, None)?
            }
            (Some(i), Some(n)) => {
                let text = yaml::change(&self.text, "dependencies", i, Some(&n.entry().1))?;
                want[i] = n;
                text
            }
            (None, Some(n)) => {
                let (k, v) = n.entry();
                want.push(n);
                yaml::add(&self.text, "dependencies", &format!("{}: {v}", yaml::quote(&k)), false)?
            }
        };
        let m = Manifest::parse(&self.dir, text).ok().filter(|m| m.requires.iter().map(Require::entry).eq(want.iter().map(Require::entry)));
        let m = m.ok_or_else(|| format!("cannot change the dependencies in {FILE} the way they are written there; please do it by hand"))?;
        *self = Manifest { assume: std::mem::take(&mut self.assume), prefer: std::mem::take(&mut self.prefer), tries: self.tries, ..m };
        Ok(i.is_some())
    }

    /// The same for a C library.
    pub fn set_link(&mut self, name: &str, new: Option<CLib>) -> Result<bool, String> {
        let i = self.links.iter().position(|l| l.name == name);
        let mut want = self.links.clone();
        let mut text = self.text.clone();
        match (i, new) {
            (None, None) => return Ok(false),
            (Some(i), Some(l)) if library_entry(&l).0 == library_entry(&want[i]).0 => {
                text = yaml::change(&text, "c-libs", i, Some(&library_entry(&l).1))?;
                want[i] = l;
            }
            (i, new) => {
                if let Some(i) = i {
                    want.remove(i);
                    text = yaml::change(&text, "c-libs", i, None)?;
                }
                if let Some(l) = new {
                    let (k, v) = library_entry(&l);
                    text = yaml::add(&text, "c-libs", &format!("{}: {v}", yaml::quote(&k)), false)?;
                    want.push(l);
                }
            }
        }
        let m = Manifest::parse(&self.dir, text).ok().filter(|m| m.links == want);
        let m = m.ok_or_else(|| format!("cannot change the c-libs in {FILE} the way they are written there; please do it by hand"))?;
        *self = Manifest { assume: std::mem::take(&mut self.assume), prefer: std::mem::take(&mut self.prefer), tries: self.tries, ..m };
        Ok(i.is_some())
    }

    pub fn save(&self) -> Result<(), String> {
        write_file(&self.dir.join(FILE), self.text.as_bytes())
    }

    /// The programs: those listed, or the one in the usual place.
    pub fn bins(&self) -> Result<Vec<Bin>, String> {
        if !self.bins.is_empty() {
            return Ok(self.bins.clone());
        }
        match ["Main.hs", "app/Main.hs", "src/Main.hs"].iter().map(|m| self.dir.join(m)).find(|m| m.is_file()) {
            Some(main) => Ok(vec![Bin { name: self.name.clone(), main, ..Bin::default() }]),
            None => Err(format!("{}: there is no Main.hs, app/Main.hs or src/Main.hs; list the project's programs as `bins' in {FILE}", self.dir.display())),
        }
    }
    /// The program with this name, or the only one.
    pub fn bin(&self, name: Option<&str>) -> Result<Bin, String> {
        let l = self.bins()?;
        let names = || l.iter().map(|b| b.name.as_str()).collect::<Vec<_>>().join(", ");
        match name {
            Some(n) => l.iter().find(|b| b.name == n).cloned().ok_or_else(|| format!("there is no program `{n}' here; there are: {}", names())),
            None if l.len() == 1 => Ok(l[0].clone()),
            None => Err(format!("this project has several programs, choose one with --bin NAME: {}", names())),
        }
    }

    pub fn source_dirs(&self) -> Vec<PathBuf> {
        let mut v: Vec<PathBuf> = self.sources.iter().map(|s| self.dir.join(s)).collect();
        if self.sources.is_empty() {
            v.extend(["src", "."].iter().map(|s| self.dir.join(s)).filter(|d| d.is_dir()));
        }
        v
    }

    /// What can be imported from its source folders.
    pub fn modules(&self) -> Result<Vec<String>, String> {
        let mut mods = Vec::new();
        for d in &self.source_dirs() {
            modules(d, "", &mut mods)?;
        }
        mods.retain(|m| m != "Main");
        mods.sort();
        mods.dedup();
        Ok(mods)
    }

    /// The same package as a `.cabal` file, for projects that depend on it.
    pub fn as_cabal(&self) -> Result<String, String> {
        let dirs = self.source_dirs();
        let mods = self.modules()?;
        let deps: Vec<String> = self
            .requires
            .iter()
            .filter_map(|r| match r {
                Require::Hackage { name, range, .. } => Some(format!("{name} {range}")),
                Require::Path { name, .. } => Some(name.clone()),
                Require::Github { .. } => None,
            })
            .collect();
        // Only names: flags are for the project itself to choose, and what to build.
        let links: Vec<String> = self.links.iter().filter(|l| !matches!(l.origin, Origin::Path(_))).map(CLib::address).collect();
        let c: Vec<&str> = self.links.iter().filter(|l| matches!(l.origin, Origin::Path(_))).map(|l| l.name.as_str()).collect();
        let dirs: Vec<String> = dirs.iter().map(|d| d.strip_prefix(&self.dir).unwrap().display().to_string()).map(|d| if d.is_empty() { ".".into() } else { d }).collect();
        Ok(format!(
            "name: {}\nversion: {}\nlibrary\n  build-depends: {}\n  hs-source-dirs: {}\n  default-extensions: {}\n  cpp-options: {}\n  include-dirs: {}\n  extra-libraries: {}\n  c-sources: {}\n  exposed-modules: {}\n",
            self.name, self.version, deps.join(", "), dirs.join(", "), self.extensions.join(", "), self.cpp_options.join(" "), self.include_dirs.join(", "), links.join(", "), c.join(", "), mods.join(", ")
        ))
    }
}

/// `NAME: RANGE`, `github.com/USER/REPO: REF`, or a map with more to say.
fn library(k: &Node, v: &Node) -> Result<CLib, String> {
    let mut l = CLib { name: k.word()?.into(), ..CLib::default() };
    let range = |v: &Node| clib::range(v.word()?).or_else(|e| at(v.line, e));
    let github = l.name.starts_with("github.com/");
    let mut r = None;
    if v.map().is_err() {
        match github {
            true => r = Some(v),
            false => l.range = range(v)?,
        }
    }
    let mut path = None;
    let mut build = None;
    for (k, v) in v.map().unwrap_or_default() {
        let words = || clib::words(v.word()?).or_else(|e| at(v.line, e));
        match k.word()? {
            "version" if !github => l.range = range(v)?,
            "ref" if github => r = Some(v),
            "path" if !github => match v.word()? {
                w if w.is_empty() || w.starts_with('-') => return at(v.line, "write the folder of the library"),
                w => path = Some(w.to_string()),
            },
            "build" => {
                l.build = v.word()?.into();
                build = Some((k, true));
            }
            "configure" => {
                l.configure = words()?;
                build = Some((k, true));
            }
            "make" => {
                l.make = words()?;
                build = Some((k, true));
            }
            w @ ("commands" | "library" | "include") => {
                let to = match w {
                    "commands" => &mut l.commands,
                    "library" => &mut l.library,
                    _ => &mut l.include,
                };
                *to = v.words()?.into_iter().map(str::to_string).collect();
                build = Some((k, true));
            }
            "sources" => {
                l.sources = v.words()?.into_iter().map(str::to_string).collect();
                build = Some((k, l.sources.is_empty()));
            }
            w @ ("cmake" | "meson") => {
                let to = if w == "cmake" { &mut l.cmake } else { &mut l.meson };
                for (k, v) in v.map()? {
                    to.push((k.word()?.into(), v.word()?.into()));
                }
                build = Some((k, true));
            }
            "cflags" => l.cflags = words()?,
            "libs" => l.libs = words()?,
            w => return at(k.line, format!("unknown key `{w}'; there are {}, sources, build, cmake, meson, configure, make, commands, library, include, cflags, libs", if github { "ref" } else { "version, path" })),
        }
    }
    if github {
        let (repo, None) = Repo::parse(&l.name).or_else(|e| at(k.line, e))? else {
            return at(k.line, "write the tag, branch or commit behind the colon");
        };
        let r = match r.map(Node::word) {
            Some(Ok(w)) if !w.is_empty() && !w.contains(char::is_whitespace) => w.to_string(),
            _ => return at(v.line, format!("write one tag, branch or commit for {}", l.name)),
        };
        l.name = repo_name(&repo);
        l.origin = Origin::Github { repo, at: r };
    } else if let Some(p) = path.or_else(|| build.filter(|b| !b.1).map(|_| String::new())) {
        l.origin = Origin::Path(p);
    } else if let Some((k, _)) = build {
        return at(k.line, format!("say with `path' where the source of {} is", l.name));
    }
    l.check().or_else(|e| at(k.line, e))?;
    Ok(l)
}
/// What a library from a repository is called.
pub fn repo_name(r: &Repo) -> String {
    r.dir.rsplit('/').next().filter(|d| !d.is_empty()).or(r.path.split('/').nth(1)).unwrap_or("").into()
}
/// Key and value under `c-libs`.
pub fn library_entry(l: &CLib) -> (String, String) {
    // In a flow map a comma would end a value, so most have quotes.
    let text = |s: &str| format!("\"{}\"", s.replace('\\', "\\\\").replace('"', "\\\""));
    let mut s = Vec::new();
    let (key, short) = match &l.origin {
        Origin::Github { repo, at } => {
            s.push(format!("ref: {}", text(at)));
            (repo.url(), yaml::quote(at))
        }
        Origin::Path(p) => {
            if !p.is_empty() {
                s.push(format!("path: {}", text(p)));
            }
            (l.name.clone(), String::new())
        }
        Origin::System => {
            if !l.range.is_empty() {
                s.push(format!("version: {}", yaml::quote(&l.range)));
            }
            (l.name.clone(), yaml::quote(if l.range.is_empty() { "*" } else { &l.range }))
        }
    };
    if !short.is_empty() && l.plain() {
        return (key, short);
    }
    let list = |s: &mut Vec<String>, k: &str, l: &[String]| {
        if !l.is_empty() {
            s.push(format!("{k}: [{}]", l.iter().map(|w| if w.contains([',', ' ']) { text(w) } else { yaml::quote(w) }).collect::<Vec<_>>().join(", ")));
        }
    };
    list(&mut s, "sources", &l.sources);
    if !l.build.is_empty() {
        s.push(format!("build: {}", l.build));
    }
    for (k, l) in [("cmake", &l.cmake), ("meson", &l.meson)] {
        if !l.is_empty() {
            s.push(format!("{k}: {{{}}}", l.iter().map(|(k, v)| format!("{}: {}", yaml::quote(k), text(v))).collect::<Vec<_>>().join(", ")));
        }
    }
    list(&mut s, "commands", &l.commands);
    list(&mut s, "library", &l.library);
    list(&mut s, "include", &l.include);
    for (k, f) in [("configure", &l.configure), ("make", &l.make), ("cflags", &l.cflags), ("libs", &l.libs)] {
        if !f.is_empty() {
            s.push(format!("{k}: {}", text(&clib::join(f))));
        }
    }
    (key, format!("{{{}}}", s.join(", ")))
}

fn named(n: &Node, ok: fn(&str) -> bool, what: &str) -> Result<String, String> {
    match n.word()? {
        w if ok(w) => Ok(w.into()),
        w => at(n.line, format!("`{w}' cannot be the name of {what}")),
    }
}
fn strings(n: &Node) -> Result<Vec<String>, String> {
    Ok(n.words()?.into_iter().map(str::to_string).collect())
}
fn inside(n: &Node, p: &str) -> Result<String, String> {
    match Path::new(p).components().all(|c| matches!(c, std::path::Component::Normal(_) | std::path::Component::CurDir)) {
        true => Ok(p.to_string()),
        false => at(n.line, format!("`{p}' is not a path inside the project")),
    }
}
fn program_name(s: &str) -> bool {
    s.starts_with(|c: char| c.is_ascii_alphanumeric()) && s.chars().all(|c| c.is_ascii_alphanumeric() || "-_.".contains(c))
}

pub(crate) fn modules(dir: &Path, prefix: &str, out: &mut Vec<String>) -> Result<(), String> {
    for e in std::fs::read_dir(dir).map_err(|e| io(dir, e))? {
        let p = e.map_err(|e| io(dir, e))?.path();
        let (Some(stem), ext) = (p.file_stem().and_then(|s| s.to_str()), p.extension()) else { continue };
        if !stem.starts_with(|c: char| c.is_uppercase()) {
            continue;
        }
        if p.is_dir() {
            modules(&p, &format!("{prefix}{stem}."), out)?;
        } else if ext.is_some_and(|e| e == "hs" || e == "lhs") {
            out.push(format!("{prefix}{stem}"));
        }
    }
    Ok(())
}

pub fn package_name(s: &str) -> bool {
    !s.is_empty()
        && s.chars().all(|c| c.is_ascii_alphanumeric() || c == '-')
        && s.split('-').all(|p| p.chars().any(|c| c.is_ascii_alphabetic()))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn manifest() {
        let src = "# my project\nname: demo\nversion: 1.10\nsource: src\ndependencies:\n  split: ^>=0.2 # why\n  github.com/a/b/c: v1\nflags:\n  split: {x: true, y: false}\nprofiles:\n  dev: {optimize: true}\n";
        let mut m = Manifest::parse(Path::new("/p"), src.into()).unwrap();
        assert_eq!((m.version.as_str(), m.requires.len(), m.flags["split"]["x"], m.flags["split"]["y"]), ("1.10", 2, true, false));
        assert_eq!((m.optimize(false), m.optimize(true)), (true, true));
        let new = |k: &str, v: &str| {
            let n = yaml::parse(&format!("{k}: {}", yaml::quote(v))).unwrap();
            let (k, v) = &n.map().unwrap()[0];
            Require::read(k, v).unwrap()
        };
        assert_eq!(m.set(&new("split", "*"), Some(new("split", "==0.2.3"))), Ok(true));
        assert_eq!(m.set(&new("mtl", "*"), Some(new("mtl", ">=2.3 && <3"))), Ok(false));
        assert_eq!(m.set(&new("github.com/a/b/c", "x"), None), Ok(true));
        let any = Require::Hackage { name: "open".into(), libs: vec![String::new()], range: Range::Any };
        assert_eq!((m.set(&any, Some(any.clone())), m.set(&any, None)), (Ok(false), Ok(true)));
        assert_eq!(m.text, src.replace("^>=0.2", "==0.2.3").replace("  github.com/a/b/c: v1\n", "  mtl: \">=2.3 && <3\"\n"));
        for (bad, why) in [
            ("name: a\nbins:\n  - name: x\n    main: ../x.hs", "4: `../x.hs' is not a path"),
            ("name: a\nbins:\n  - name: x", "3: this program has no `main'"),
            ("name: a\nbins:\n  - {name: x, main: a.hs}\n  - {name: x, main: b.hs}", "4: there are two programs"),
            ("name: a\nfoo: b", "2: unknown key `foo'; there are name, version"),
            ("name: a\nversion: one", "2: `one' is not a version"),
            ("version: 1", "1: the project has no `name'"),
            ("name: 1-2", "1: `1-2' cannot be"),
            ("name: a\ndependencies:\n  x: >=", "3: "),
            ("name: a\ndependencies:\n  x: 1.2", "3: write `^>=1.2'"),
            ("name: a\ndependencies: [x]", "2: `name: value' is expected"),
            ("name: a\ndependencies:\n  github.com/a/b:\n", "3: write one tag"),
            ("name: a\nprofiles:\n  release:\n    optimize: 3", "4: write `true' or `false', not `3'"),
            ("name: a\nprofiles:\n  test: {}", "3: unknown key `test'; there are dev, release"),
        ] {
            let e = Manifest::parse(Path::new("/p"), bad.into()).unwrap_err();
            assert!(e.starts_with(why), "{bad}: {e}");
        }
    }

    #[test]
    fn libraries() {
        let src = "name: a\nc-libs:\n  sqlite3: \">=3.40\" # the database\n  mine:\n    libs: -L/l -lmine\n";
        let mut m = Manifest::parse(Path::new("/p"), src.into()).unwrap();
        assert_eq!((m.links[0].range.as_str(), &m.links[1].libs[..]), (">=3.40", &["-L/l".to_string(), "-lmine".into()][..]));
        let odd = CLib { name: "odd".into(), cflags: vec!["-I/a b, \"c\"".into(), "-DX={1}".into()], libs: vec!["-lodd".into()], ..CLib::default() };
        let any = CLib { name: "any".into(), ..CLib::default() };
        assert_eq!((m.set_link("odd", Some(odd.clone())), m.set_link("any", Some(any.clone()))), (Ok(false), Ok(false)));
        assert_eq!(m.links[2..], [odd, any]);
        assert!(m.text.ends_with("  any: \"*\"\n"), "{}", m.text);
        let new = CLib { name: "sqlite3".into(), range: "<4".into(), ..CLib::default() };
        assert_eq!(m.set_link("sqlite3", Some(new)), Ok(true));
        for n in ["mine", "odd", "any"] {
            assert_eq!((m.set_link(n, None), m.set_link(n, None)), (Ok(true), Ok(false)));
        }
        assert_eq!(Manifest::parse(Path::new("/p"), m.text.clone()).unwrap().links[0].range, "<4");
        assert!(m.text.ends_with(" # the database\n"), "{}", m.text);
        for (bad, why) in [
            ("{a: '*', a: '*'}", "2: "),
            ("{-x: '*'}", "2: `-x' cannot be the name"),
            ("{x: 3.4}", "2: write `>=3.4'"),
            ("{x: {cflags: -fplugin=e.so}}", "2: the flag `-fplugin=e.so' is not accepted"),
            ("{x: {libs: '-Wl,-plugin,e.so'}}", "2: the flag"),
            ("{x: {flags: y}}", "2: unknown key `flags'"),
            ("{x: {cmake: {A: 1}}}", "2: say with `path'"),
            ("{x: {sources: [-o.c]}}", "2: `-o.c' is not a C file"),
            ("{x: {sources: [a.c], version: '>1'}}", "2: `version' is for"),
            ("{x: {path: a, cmake: {'A B': 1}}}", "2: `A B' is not the name"),
            ("{github.com/a/b: }", "2: write one tag"),
            ("{github.com/a: v1}", "2: `github.com/a' is not"),
            ("{github.com/a/b: v1, b: '*'}", "2: `b' is there twice"),
            ("[x]", "2: `name: value' is expected"),
        ] {
            let e = Manifest::parse(Path::new("/p"), format!("name: a\nc-libs: {bad}")).unwrap_err();
            assert!(e.starts_with(why), "{bad}: {e}");
        }
    }

    #[test]
    fn libraries_from_source() {
        let mut m = Manifest::parse(Path::new("/p"), "name: a\n".into()).unwrap();
        let repo = Repo::parse("github.com/raysan5/raylib").unwrap().0;
        let git = |at: &str| CLib { name: "raylib".into(), origin: Origin::Github { repo: repo.clone(), at: at.into() }, ..CLib::default() };
        let vec = CLib { name: "vec".into(), origin: Origin::Path(String::new()), sources: vec!["cbits/vec.c".into(), "a b.c".into()], ..CLib::default() };
        let dir = CLib { name: "dir".into(), origin: Origin::Path("../x, y".into()), cmake: vec![("A".into(), "ON".into()), ("B".into(), "\"q\", 1".into())], ..CLib::default() };
        let words = |s: &str| clib::words(s).unwrap();
        let odd = CLib { name: "odd".into(), origin: Origin::Path("odd".into()), commands: vec!["sh b.sh && cp a, b".into(), "x".into()], library: vec!["o/libodd.a".into()], include: vec!["o".into()], ..CLib::default() };
        let auto = CLib { name: "auto".into(), origin: Origin::Path("auto".into()), build: "autotools".into(), configure: words("--disable-x 'A=b c'"), make: words("-C lib"), ..CLib::default() };
        for l in [&CLib { name: "raylib".into(), ..CLib::default() }, &git("5.0"), &git("5.5"), &vec, &dir, &odd, &auto] {
            m.set_link(&l.name, Some(l.clone())).unwrap();
        }
        assert_eq!(m.links, [git("5.5"), vec, dir, odd, auto]);
        assert!(m.text.contains("\nc-libs:\n  github.com/raysan5/raylib: \"5.5\"\n  vec: {sources: [cbits/vec.c, \"a b.c\"]}\n"), "{}", m.text);
        assert_eq!((m.set_link("odd", None), m.set_link("auto", None)), (Ok(true), Ok(true)));
        for (bad, why) in [("build: ninja", "no build system that shsc knows"), ("build: make, cmake: {A: b}", "built with make, so `cmake' has no use"), ("sources: [a.c], commands: [x]", "keep one"), ("library: [../a.a]", "not a path inside"), ("library: [a.o]", "not the file of a library")] {
            let e = Manifest::parse(Path::new("/p"), format!("name: a\nc-libs:\n  x: {{path: x, {bad}}}\n")).unwrap_err();
            assert!(e.contains(why), "{bad}: {e}");
        }
        assert_eq!((m.set_link("vec", None), m.set_link("raylib", None), m.set_link("dir", None)), (Ok(true), Ok(true), Ok(true)));
        assert!(m.links.is_empty());
    }

    #[test]
    fn programs() {
        let m = Manifest::parse(Path::new("/p"), "name: a\nbins:\n- name: x\n  main: X.hs\n- name: y\n  main: Y.hs\n".into()).unwrap();
        assert_eq!(m.bin(Some("y")).unwrap().main, Path::new("/p/Y.hs"));
        assert!(m.bin(None).unwrap_err().ends_with("--bin NAME: x, y"));
        assert!(m.bin(Some("z")).unwrap_err().ends_with("there are: x, y"));
    }
}
