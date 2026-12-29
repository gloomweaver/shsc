//! A project: `shsc.mod`, which people write, and `shsc.lock`, which shsc writes.
//!
//! ```text
//! name hello
//! version 0.1.0
//! main app/Main.hs
//! source src
//! extensions LambdaCase CPP
//!
//! require split ^>=0.2.5
//! require github.com/user/repo v1.2
//! flag split +fast
//! ```
use crate::cabal::{self, Cabal, Component, Dep};
use crate::github::Repo;
use crate::index::Index;
use crate::solve::{self, Flags, Offer, Pick, Want, ROOT};
use crate::store::{io, write_file, Entry, Home};
use crate::version::{Range, Version};
use crate::{fetch, github};
use std::cell::{OnceCell, RefCell};
use std::collections::{BTreeMap, HashMap};
use std::path::{Path, PathBuf};
use std::rc::Rc;

pub const FILE: &str = "shsc.mod";
pub const LOCK: &str = "shsc.lock";

/// Packages that come with the compiler, with the versions GHC 9.10.3 has.
/// Hackage's copies of those marked `true` cannot replace them. The others are used
/// when a package needs another version than the one here.
const BUILTIN: [(&str, &str, bool); 13] = [
    ("base", "4.20.2.0", true),
    ("ghc-prim", "0.12.0", true),
    ("ghc-bignum", "1.3", true),
    ("ghc-internal", "9.1003.0", true),
    ("integer-gmp", "1.1", true),
    ("template-haskell", "2.22.0.0", true),
    ("ghc-boot-th", "9.10.3", true),
    ("ghc", "9.10.3", true),
    ("rts", "1.0.2", true),
    ("system-cxx-std-lib", "1.0", true),
    ("array", "0.5.8.0", false),
    ("containers", "0.7", false),
    ("pretty", "1.1.3.6", false),
];

/// Modules of the bundled library that belong to a package of their own. When a
/// project uses that package, its modules count and these are hidden.
const OWNED: [(&str, &[&str]); 5] = [
    ("array", &["Data.Array"]),
    ("containers", &["Data.Map", "Data.IntMap", "Data.Set", "Data.IntSet", "Data.Tree", "Data.Sequence", "Data.Graph", "Data.Containers"]),
    ("pretty", &["Text.PrettyPrint"]),
    ("transformers", &["Control.Monad.Trans", "Control.Applicative.Lift", "Control.Applicative.Backwards", "Data.Functor.Constant", "Data.Functor.Reverse"]),
    ("mtl", &["Control.Monad.State", "Control.Monad.Reader", "Control.Monad.Writer", "Control.Monad.RWS", "Control.Monad.Except", "Control.Monad.Cont", "Control.Monad.Accum", "Control.Monad.Select"]),
];

pub fn builtin(name: &str) -> Option<Version> {
    BUILTIN.iter().find(|b| b.0 == name).map(|b| Version::parse(b.1).unwrap())
}

#[derive(Clone, Debug, PartialEq)]
pub enum Require {
    Hackage { name: String, libs: Vec<String>, range: Range },
    Github { repo: Repo, at: String },
}

#[derive(Clone, Debug, Default)]
pub struct Manifest {
    pub dir: PathBuf,
    text: String,
    pub name: String,
    pub version: String,
    pub main: Option<String>,
    pub sources: Vec<String>,
    pub extensions: Vec<String>,
    pub requires: Vec<Require>,
    pub flags: HashMap<String, Flags>,
    /// Packages taken as given like those of the compiler. Only tools set this.
    pub assume: Vec<(String, Version)>,
}

impl Require {
    /// Do two lines ask for the same package?
    fn same(&self, o: &Require) -> bool {
        match (self, o) {
            (Require::Hackage { name: a, .. }, Require::Hackage { name: b, .. }) => a == b,
            (Require::Github { repo: a, .. }, Require::Github { repo: b, .. }) => a == b,
            _ => false,
        }
    }
    fn line(&self) -> String {
        match self {
            Require::Hackage { name, libs, range } => {
                let libs = if *libs == [""] { String::new() } else { format!(":{{{}}}", libs.join(",")) };
                format!("require {name}{libs} {range}")
            }
            Require::Github { repo, at } => format!("require {} {at}", repo.url()),
        }
    }
}

impl Manifest {
    /// Looks in `dir` and the directories above it.
    pub fn find(dir: &Path) -> Result<Option<Manifest>, String> {
        let dir = std::fs::canonicalize(dir).map_err(|e| io(dir, e))?;
        match dir.ancestors().find(|d| d.join(FILE).is_file()) {
            Some(d) => Manifest::read(d).map(Some),
            None => Ok(None),
        }
    }

    pub fn read(dir: &Path) -> Result<Manifest, String> {
        let p = dir.join(FILE);
        let text = std::fs::read_to_string(&p).map_err(|e| io(&p, e))?;
        Manifest::parse(dir, text).map_err(|e| format!("{}:{e}", p.display()))
    }

    pub fn parse(dir: &Path, text: String) -> Result<Manifest, String> {
        let mut m = Manifest { dir: dir.to_path_buf(), version: "0".into(), ..Manifest::default() };
        for (n, l) in text.lines().enumerate() {
            let bad = |e: String| format!("{}: {e}", n + 1);
            let l = strip_comment(l).trim();
            let (key, rest) = l.split_once(char::is_whitespace).unwrap_or((l, ""));
            let rest = rest.trim();
            let words = || rest.split_whitespace().map(str::to_string);
            let path = |p: &str| match Path::new(p).components().all(|c| matches!(c, std::path::Component::Normal(_) | std::path::Component::CurDir)) {
                true => Ok(p.to_string()),
                false => Err(bad(format!("`{p}' is not a path inside the project"))),
            };
            if !key.is_empty() && rest.is_empty() {
                return Err(bad(format!("`{key}' needs a value")));
            }
            match key {
                "" => {}
                "name" if package_name(rest) => m.name = rest.into(),
                "name" => return Err(bad(format!("`{rest}' cannot be the name of a package"))),
                "version" if Version::parse(rest).is_some() => m.version = rest.into(),
                "version" => return Err(bad(format!("bad version `{rest}'"))),
                "main" => m.main = Some(path(rest)?),
                "source" => m.sources.push(path(rest)?),
                "extensions" => m.extensions.extend(words()),
                "require" => m.requires.push(requirement(rest).map_err(bad)?),
                "flag" => {
                    let mut w = words();
                    let f = m.flags.entry(w.next().unwrap()).or_default();
                    for w in w {
                        let on = w.starts_with('+');
                        if !on && !w.starts_with('-') {
                            return Err(bad(format!("write `+{w}' or `-{w}'")));
                        }
                        f.insert(w[1..].to_ascii_lowercase(), on);
                    }
                }
                k => return Err(bad(format!("unknown word `{k}'"))),
            }
        }
        if m.name.is_empty() {
            return Err("1: the project has no `name'".into());
        }
        m.text = text;
        Ok(m)
    }

    /// Adds a requirement, or changes the one there is, and leaves the rest of the
    /// file as it was. With `None` it goes away.
    pub fn set(&mut self, old: &Require, new: Option<Require>) -> bool {
        let is = |l: &str| {
            strip_comment(l).trim().strip_prefix("require").filter(|r| r.starts_with(char::is_whitespace)).is_some_and(|r| requirement(r.trim()).is_ok_and(|r| r.same(old)))
        };
        let line = new.as_ref().map(Require::line);
        let mut out: Vec<String> = Vec::new();
        let mut found = false;
        for l in self.text.lines() {
            if !is(l) {
                out.push(l.to_string());
            } else if !std::mem::replace(&mut found, true) {
                out.extend(line.clone());
            }
        }
        if !found {
            if let Some(l) = line {
                if !out.last().is_some_and(|l| l.is_empty() || l.starts_with("require")) {
                    out.push(String::new());
                }
                out.push(l);
            }
        }
        self.requires.retain(|r| !r.same(old));
        self.requires.extend(new);
        self.text = out.join("\n") + "\n";
        found
    }

    pub fn save(&self) -> Result<(), String> {
        write_file(&self.dir.join(FILE), self.text.as_bytes())
    }

    /// Changes when the lockfile has to be made again.
    fn key(&self) -> String {
        let mut t: Vec<String> = self.requires.iter().map(Require::line).collect();
        for (p, f) in &self.flags {
            t.extend(f.iter().map(|(k, v)| format!("flag {p} {k} {v}")));
        }
        t.sort();
        t.extend(BUILTIN.iter().map(|b| format!("{} {}", b.0, b.1)));
        t.push(format!("{} {}", std::env::consts::OS, std::env::consts::ARCH));
        fetch::sha256(t.join("\n").as_bytes())
    }

    pub fn main_file(&self) -> Result<PathBuf, String> {
        if let Some(m) = &self.main {
            return Ok(self.dir.join(m));
        }
        for m in ["Main.hs", "app/Main.hs", "src/Main.hs"] {
            if self.dir.join(m).is_file() {
                return Ok(self.dir.join(m));
            }
        }
        Err(format!("{}: there is no Main.hs, app/Main.hs or src/Main.hs; name another with `main FILE' in {FILE}", self.dir.display()))
    }

    fn source_dirs(&self) -> Vec<PathBuf> {
        let mut v: Vec<PathBuf> = self.sources.iter().map(|s| self.dir.join(s)).collect();
        if self.sources.is_empty() {
            v.extend(["src", "."].iter().map(|s| self.dir.join(s)).filter(|d| d.is_dir()));
        }
        v
    }

    /// The same package as a `.cabal` file, for projects that depend on it.
    fn as_cabal(&self) -> Result<String, String> {
        let dirs = self.source_dirs();
        let mut mods = Vec::new();
        for d in &dirs {
            modules(d, "", &mut mods)?;
        }
        mods.retain(|m| m != "Main");
        mods.sort();
        mods.dedup();
        let deps: Vec<String> = self
            .requires
            .iter()
            .filter_map(|r| match r {
                Require::Hackage { name, range, .. } => Some(format!("{name} {range}")),
                Require::Github { .. } => None,
            })
            .collect();
        let dirs: Vec<String> = dirs.iter().map(|d| d.strip_prefix(&self.dir).unwrap().display().to_string()).map(|d| if d.is_empty() { ".".into() } else { d }).collect();
        Ok(format!(
            "name: {}\nversion: {}\nlibrary\n  build-depends: {}\n  hs-source-dirs: {}\n  default-extensions: {}\n  exposed-modules: {}\n",
            self.name, self.version, deps.join(", "), dirs.join(", "), self.extensions.join(", "), mods.join(", ")
        ))
    }
}

fn strip_comment(l: &str) -> &str {
    if l.trim_start().starts_with("--") { "" } else { l.split(" --").next().unwrap() }
}

fn modules(dir: &Path, prefix: &str, out: &mut Vec<String>) -> Result<(), String> {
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

/// What follows `require`.
fn requirement(s: &str) -> Result<Require, String> {
    if s.starts_with("github.com/") {
        let mut w = s.split_whitespace();
        let (repo, None) = Repo::parse(w.next().unwrap())? else {
            return Err("write the tag, branch or commit behind the repository".into());
        };
        return match (w.next(), w.next()) {
            (Some(at), None) => Ok(Require::Github { repo, at: at.into() }),
            _ => Err(format!("write one tag, branch or commit behind {}", repo.url())),
        };
    }
    match &cabal::deps(s)?[..] {
        [d] if package_name(&d.name) => Ok(Require::Hackage { name: d.name.clone(), libs: d.libs.clone(), range: d.range.clone() }),
        _ => Err(format!("cannot understand the requirement `{s}'")),
    }
}

// ----- the lockfile -----

#[derive(Clone, Debug, PartialEq)]
pub enum From {
    Hackage { archive: String, cabal: String, revision: u32 },
    Github { repo: Repo, at: String, commit: String },
}

#[derive(Clone, Debug, PartialEq)]
pub struct Locked {
    pub name: String,
    pub version: Version,
    pub from: From,
    pub tree: String,
    pub flags: Flags,
}

#[derive(Clone, Debug, Default)]
pub struct Lock {
    key: String,
    pub packages: Vec<Locked>,
}

impl Lock {
    pub fn read(dir: &Path) -> Result<Option<Lock>, String> {
        let p = dir.join(LOCK);
        match std::fs::read_to_string(&p) {
            Ok(t) => Lock::parse(&t).map(Some).map_err(|e| format!("{}:{e}; delete the file to make it again", p.display())),
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(None),
            Err(e) => Err(io(&p, e)),
        }
    }

    pub fn parse(text: &str) -> Result<Lock, String> {
        let mut l = Lock::default();
        for (n, line) in text.lines().enumerate() {
            let w: Vec<&str> = line.split_whitespace().collect();
            let bad = |e: &str| format!("{}: {e}", n + 1);
            match w[..] {
                [] => {}
                ["--", ..] => {}
                ["shsc-lock", "1"] => {}
                ["shsc-lock", v] => return Err(bad(&format!("written by another version of shsc (format {v})"))),
                ["for", k] => l.key = k.into(),
                [kind @ ("hackage" | "github"), name, version, ref rest @ ..] => {
                    let get = |k: &str| rest.iter().find_map(|r| r.strip_prefix(k)?.strip_prefix('=')).ok_or_else(|| bad(&format!("`{k}' is missing")));
                    let hash = |k: &str| get(k).and_then(|h| match h.len() == 64 && h.bytes().all(|c| c.is_ascii_hexdigit()) {
                        true => Ok(h.to_string()),
                        false => Err(bad(&format!("`{k}' is not a hash"))),
                    });
                    let from = if kind == "hackage" {
                        From::Hackage { archive: hash("archive")?, cabal: hash("cabal")?, revision: get("revision")?.parse().map_err(|_| bad("bad revision"))? }
                    } else {
                        let (repo, _) = Repo::parse(get("repo")?).map_err(|e| bad(&e))?;
                        let commit = get("commit")?.to_string();
                        if !github::is_commit(&commit) {
                            return Err(bad("`commit' is not a commit"));
                        }
                        From::Github { repo, at: get("at")?.into(), commit }
                    };
                    if !package_name(name) {
                        return Err(bad("bad package name"));
                    }
                    let flags = get("flags").unwrap_or("").split(',').filter(|f| f.len() > 1).map(|f| (f[1..].to_string(), f.starts_with('+'))).collect();
                    let version = Version::parse(version).ok_or_else(|| bad("bad version"))?;
                    l.packages.push(Locked { name: name.into(), version, from, tree: hash("tree")?, flags });
                }
                _ => return Err(bad("cannot understand this line")),
            }
        }
        Ok(l)
    }

    /// Marks the lockfile as made for the project as it is now.
    pub fn set_key(&mut self, m: &Manifest) {
        self.key = m.key();
    }

    pub fn save(&self, dir: &Path) -> Result<(), String> {
        write_file(&dir.join(LOCK), self.text().as_bytes())
    }

    pub fn text(&self) -> String {
        let mut s = format!("-- Written by shsc. Keep it with the project, but change {FILE} instead.\nshsc-lock 1\nfor {}\n", self.key);
        for p in &self.packages {
            let from = match &p.from {
                From::Hackage { archive, cabal, revision } => format!("archive={archive} cabal={cabal} revision={revision}"),
                From::Github { repo, at, commit } => format!("repo={} at={at} commit={commit}", repo.url()),
            };
            let kind = if matches!(p.from, From::Hackage { .. }) { "hackage" } else { "github" };
            let flags: Vec<String> = p.flags.iter().map(|(k, v)| format!("{}{k}", if *v { '+' } else { '-' })).collect();
            let flags = if flags.is_empty() { String::new() } else { format!(" flags={}", flags.join(",")) };
            s.push_str(&format!("{kind} {} {} {from} tree={}{flags}\n", p.name, p.version, p.tree));
        }
        s
    }
}

// ----- choosing versions -----

/// A package whose place is given, so that only one version of it exists.
struct Fixed {
    offers: Rc<Vec<Offer>>,
    from: Option<(From, String)>,
}

pub struct Packages<'a> {
    home: &'a Home,
    /// Of `BUILTIN`, those the project itself wants from Hackage.
    asked: Vec<String>,
    index: OnceCell<Index>,
    fixed: HashMap<String, Fixed>,
    cache: RefCell<HashMap<String, Option<Rc<Vec<Offer>>>>>,
}

impl Packages<'_> {
    fn index(&self) -> Result<&Index, String> {
        if self.index.get().is_none() {
            let _ = self.index.set(Index::open(self.home)?);
        }
        Ok(self.index.get().unwrap())
    }
}

impl solve::Source for Packages<'_> {
    fn offers(&self, name: &str) -> Result<Option<Rc<Vec<Offer>>>, String> {
        if let Some(f) = self.fixed.get(name) {
            return Ok(Some(f.offers.clone()));
        }
        if let Some(o) = self.cache.borrow().get(name) {
            return Ok(o.clone());
        }
        let own = builtin(name).filter(|_| !self.asked.iter().any(|a| a == name));
        let o = self.index()?.package(name)?.map(|p| {
            let mut rs: Vec<_> = p.releases.into_iter().filter(|r| r.archive.is_some()).collect();
            // What the maintainers advise against is the last resort.
            rs.sort_by_key(|r| !p.preferred.has(&r.version));
            let mut os: Vec<Offer> = rs.iter().map(|r| Offer { version: r.version.clone(), cabal: r.parse().map(Rc::new) }).collect();
            if let Some(v) = own {
                os.retain(|o| o.version != v);
                os.insert(0, bare(name, v));
            }
            Rc::new(os)
        });
        self.cache.borrow_mut().insert(name.into(), o.clone());
        Ok(o)
    }
}

/// A package of the compiler: it needs nothing.
fn bare(name: &str, v: Version) -> Offer {
    let c = Cabal::parse(&format!("name: {name}\nversion: {v}\nlibrary\n"));
    Offer { version: v, cabal: c.map(Rc::new) }
}

fn one_offer(version: Version, c: Cabal) -> Rc<Vec<Offer>> {
    Rc::new(vec![Offer { version, cabal: Ok(Rc::new(c)) }])
}

/// The description of a package in an unpacked repository.
fn describe(repo: &Repo, root: &Path) -> Result<(Cabal, Option<Manifest>), String> {
    let dir = root.join(&repo.dir);
    if dir.join(FILE).is_file() {
        let m = Manifest::read(&dir)?;
        return Ok((Cabal::parse(&m.as_cabal()?)?, Some(m)));
    }
    let here = cabal_files(&dir);
    match &here[..] {
        [f] => {
            let t = std::fs::read(f).map_err(|e| io(f, e))?;
            Ok((Cabal::parse(&String::from_utf8_lossy(&t)).map_err(|e| format!("{}: {e}", f.display()))?, None))
        }
        [] => {
            let mut dirs = Vec::new();
            for e in std::fs::read_dir(&dir).into_iter().flatten().flatten() {
                if !cabal_files(&e.path()).is_empty() || e.path().join(FILE).is_file() {
                    dirs.push(format!("{}/{}", repo.url(), e.file_name().to_string_lossy()));
                }
            }
            dirs.sort();
            let hint = if !dirs.is_empty() {
                format!("; it holds these packages:\n  {}", dirs.join("\n  "))
            } else if dir.join("package.yaml").is_file() {
                "; it only has a package.yaml, which hpack turns into one".into()
            } else {
                String::new()
            };
            Err(format!("{} has no .cabal or {FILE} file{hint}", repo.url()))
        }
        _ => Err(format!("{} has several .cabal files", repo.url())),
    }
}

fn cabal_files(d: &Path) -> Vec<PathBuf> {
    let it = std::fs::read_dir(d).into_iter().flatten().flatten().map(|e| e.path());
    it.filter(|p| p.extension().is_some_and(|e| e == "cabal") && p.is_file()).collect()
}

/// What may change in the lockfile.
#[derive(Clone, Copy, PartialEq)]
pub enum Update<'a> {
    /// Only what has to.
    Keep,
    /// These packages, by name.
    Only(&'a [String]),
    All,
}

/// Chooses versions for everything and fetches it.
pub fn resolve(home: &Home, m: &Manifest, old: Option<&Lock>, up: Update) -> Result<Lock, String> {
    match resolve_once(home, m, old, up) {
        // The answer may be in packages published since the index was fetched.
        Err(e) if e.contains("fit together") && !fetch::offline() && age(home) > 3600 => {
            Index::update(home)?;
            resolve_once(home, m, old, up)
        }
        r => r,
    }
}

fn age(home: &Home) -> u64 {
    let m = std::fs::metadata(home.dir.join("index/hackage.pack")).and_then(|m| m.modified());
    m.ok().and_then(|t| t.elapsed().ok()).map_or(u64::MAX, |t| t.as_secs())
}

/// Chooses versions, and fetches only repositories and the index.
pub fn choose<'a>(home: &'a Home, m: &Manifest, old: Option<&Lock>, up: Update) -> Result<(BTreeMap<String, Pick>, Packages<'a>), String> {
    let keep = |name: &str| match up {
        Update::Keep => true,
        Update::Only(l) => !l.iter().any(|n| n == name),
        Update::All => false,
    };
    let locked: Vec<&Locked> = old.iter().flat_map(|l| &l.packages).filter(|p| keep(&p.name)).collect();
    let mut src = Packages { home, asked: Vec::new(), index: OnceCell::new(), fixed: HashMap::new(), cache: RefCell::default() };
    let mut wants = Vec::new();
    let any = |name: &str| Want { name: name.into(), libs: vec![String::new()], range: Range::Any };
    // Repositories name other repositories; what the project itself says wins.
    let mut queue: Vec<(Require, bool)> = m.requires.iter().map(|r| (r.clone(), true)).collect();
    let mut seen: Vec<(Repo, String)> = Vec::new();
    let mut i = 0;
    while let Some((r, root)) = queue.get(i).cloned() {
        i += 1;
        match r {
            Require::Hackage { name, libs, range } if root => wants.push(Want { name, libs, range }),
            Require::Hackage { .. } => {}
            Require::Github { repo, at } => {
                if let Some(s) = seen.iter().find(|s| s.0 == repo) {
                    if s.1 != at && !m.requires.iter().any(|r| matches!(r, Require::Github { repo: x, .. } if *x == repo)) {
                        return Err(format!("{} is needed at {} and at {at}; choose one in {FILE}", repo.url(), s.1));
                    }
                    continue;
                }
                seen.push((repo.clone(), at.clone()));
                let known = locked.iter().find_map(|l| match &l.from {
                    From::Github { repo: r, at: a, commit } if *r == repo && *a == at => Some(commit.clone()),
                    _ => None,
                });
                let commit = match known {
                    Some(c) => c,
                    None => repo.commit(Some(&at))?.0,
                };
                let e = repo.fetch(home, &commit)?;
                let (c, inner) = describe(&repo, &e.dir)?;
                let (name, version) = (c.name.clone(), c.version.clone().unwrap_or(Version(vec![0])));
                if src.fixed.contains_key(&name) {
                    return Err(format!("two repositories hold a package `{name}'"));
                }
                if root {
                    wants.push(any(&name));
                }
                let mut c = c;
                for r in inner.iter().flat_map(|m| &m.requires) {
                    queue.push((r.clone(), false));
                }
                // Its own requirements on repositories become ordinary dependencies.
                let more: Vec<&Repo> = inner.iter().flat_map(|m| &m.requires).filter_map(|r| if let Require::Github { repo, .. } = r { Some(repo) } else { None }).collect();
                for r in more {
                    let at = queue.iter().find_map(|q| match &q.0 { Require::Github { repo, at } if repo == r => Some(at.clone()), _ => None });
                    let commit = r.commit(at.as_deref())?.0;
                    let (d, _) = describe(r, &r.fetch(home, &commit)?.dir)?;
                    c.add_dep(&d.name);
                }
                let from = From::Github { repo, at, commit };
                src.fixed.insert(name, Fixed { offers: one_offer(version, c), from: Some((from, e.tree)) });
            }
        }
    }
    src.asked = wants.iter().map(|w| w.name.clone()).filter(|n| builtin(n).is_some()).collect();
    for (name, v, _) in BUILTIN.iter().filter(|b| b.2) {
        let offers = Rc::new(vec![bare(name, Version::parse(v).unwrap())]);
        src.fixed.insert(name.to_string(), Fixed { offers, from: None });
    }
    for (name, v) in &m.assume {
        src.fixed.insert(name.clone(), Fixed { offers: Rc::new(vec![bare(name, v.clone())]), from: None });
    }
    let prefer = locked.iter().map(|l| (l.name.clone(), l.version.clone())).collect();
    let picks = solve::solve(&src, &wants, prefer, m.flags.clone())?;
    Ok((picks, src))
}

fn resolve_once(home: &Home, m: &Manifest, old: Option<&Lock>, up: Update) -> Result<Lock, String> {
    let (picks, src) = choose(home, m, old, up)?;
    let mut lock = Lock { key: m.key(), packages: Vec::new() };
    let mut jobs = Vec::new();
    for (name, p) in &picks {
        let Pick { version, flags, .. } = p;
        let mut l = Locked { name: name.clone(), version: version.clone(), from: From::Hackage { archive: String::new(), cabal: String::new(), revision: 0 }, tree: String::new(), flags: flags.clone() };
        match src.fixed.get(name) {
            Some(Fixed { from: None, .. }) => continue,
            None if !src.asked.contains(name) && builtin(name).as_ref() == Some(version) => continue,
            Some(Fixed { from: Some((f, tree)), .. }) => (l.from, l.tree) = (f.clone(), tree.clone()),
            None => {
                let rs = src.index()?.package(name)?.unwrap().releases;
                let r = rs.into_iter().find(|r| r.version == *version).unwrap();
                let cabal = fetch::sha256(&r.cabal);
                home.cabal(&cabal, || Ok(r.cabal))?;
                l.from = From::Hackage { archive: r.archive.unwrap(), cabal, revision: r.revision };
                jobs.push(lock.packages.len());
            }
        }
        lock.packages.push(l);
    }
    let got = parallel(&jobs, |i| entry(home, &lock.packages[*i]).map(|e| e.tree))?;
    for (i, tree) in jobs.into_iter().zip(got) {
        lock.packages[i].tree = tree;
    }
    Ok(lock)
}

/// Runs `f` for a few items at a time.
fn parallel<T: Sync, R: Send>(items: &[T], f: impl Fn(&T) -> Result<R, String> + Sync) -> Result<Vec<R>, String> {
    let next = std::sync::atomic::AtomicUsize::new(0);
    let out = std::sync::Mutex::new(Vec::new());
    std::thread::scope(|s| {
        for _ in 0..items.len().min(8) {
            s.spawn(|| loop {
                let i = next.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                let Some(x) = items.get(i) else { break };
                let r = f(x);
                out.lock().unwrap().push((i, r));
            });
        }
    });
    let mut v = out.into_inner().unwrap();
    v.sort_by_key(|x| x.0);
    v.into_iter().map(|x| x.1).collect()
}

/// The files of a locked package, fetched if this machine does not have them.
pub fn entry(home: &Home, l: &Locked) -> Result<Entry, String> {
    let e = match &l.from {
        From::Hackage { archive, .. } => {
            let label = format!("{}-{}", l.name, l.version);
            match home.by_archive(archive) {
                Some(e) => e,
                None => {
                    eprintln!("Fetching {label}");
                    let url = format!("{}/package/{label}/{label}.tar.gz", fetch::HACKAGE);
                    home.add(&label, archive, &url, Some(archive))?
                }
            }
        }
        From::Github { repo, commit, .. } => repo.fetch(home, commit)?,
    };
    if !l.tree.is_empty() && e.tree != l.tree {
        return Err(format!("the files of {} have the hash {}, but {LOCK} says {}", l.name, e.tree, l.tree));
    }
    Ok(e)
}

/// The lockfile for the project as it is now, made or updated if need be.
pub fn lock(home: &Home, m: &Manifest) -> Result<Lock, String> {
    let old = Lock::read(&m.dir)?;
    if let Some(l) = old.as_ref().filter(|l| l.key == m.key()) {
        return Ok(l.clone());
    }
    if m.requires.is_empty() && old.is_none() {
        return Ok(Lock { key: m.key(), packages: Vec::new() });
    }
    let l = resolve(home, m, old.as_ref(), Update::Keep)?;
    l.save(&m.dir)?;
    Ok(l)
}

/// The lockfile, if it fits the project and every package is on this machine.
/// Fetches and writes nothing.
pub fn ready(home: &Home, m: &Manifest) -> Result<Lock, String> {
    let l = Lock::read(&m.dir)?.unwrap_or_else(|| Lock { key: String::new(), packages: Vec::new() });
    let have = |l: &Locked| match &l.from {
        From::Hackage { archive, .. } => home.by_archive(archive).is_some(),
        From::Github { repo, commit, .. } => repo.fetched(home, commit).is_some(),
    };
    if m.requires.is_empty() || l.key == m.key() && l.packages.iter().all(have) {
        return Ok(l);
    }
    Err(format!("the packages in {} have not been fetched; run `shsc get'", m.dir.join(FILE).display()))
}

// ----- what to compile -----

/// Modules that are compiled together: the project, or one library of a package.
#[derive(Clone, Debug, Default)]
pub struct Unit {
    pub name: String,
    pub dirs: Vec<PathBuf>,
    /// `None` hides nothing.
    pub exposed: Option<Vec<String>>,
    pub reexported: Vec<(String, u32, String)>,
    pub deps: Vec<u32>,
    pub extensions: Vec<String>,
    pub macros: Vec<(String, Option<Vec<String>>, String)>,
    pub includes: Vec<PathBuf>,
    pub generated: Vec<(String, String)>,
    pub hidden: Vec<String>,
    /// What shsc cannot do for it: C code, and tools that write modules.
    pub warnings: Vec<String>,
}

/// The project is unit 0.
pub fn units(home: &Home, m: &Manifest, lock: &Lock) -> Result<Vec<Unit>, String> {
    let entries = parallel(&lock.packages, |l| entry(home, l))?;
    let mut cabals: Vec<Cabal> = Vec::new();
    for (l, e) in lock.packages.iter().zip(&entries) {
        let c = match &l.from {
            From::Hackage { cabal, revision, .. } => {
                let url = format!("{}/package/{}-{}/revision/{revision}.cabal", fetch::HACKAGE, l.name, l.version);
                Cabal::parse(&home.cabal(cabal, || fetch::get(&url, "text/plain", 16 << 20))?)
            }
            From::Github { repo, .. } => describe(repo, &e.dir).map(|c| c.0),
        };
        cabals.push(c.map_err(|e| format!("{}: {e}", l.name))?);
    }
    let versions: BTreeMap<&str, Version> = BUILTIN
        .iter()
        .map(|b| (b.0, Version::parse(b.1).unwrap()))
        .chain(lock.packages.iter().map(|l| (l.name.as_str(), l.version.clone())))
        .collect();
    let hidden: Vec<String> = OWNED.iter().filter(|o| lock.packages.iter().any(|l| l.name == o.0)).flat_map(|o| o.1.iter().map(|s| s.to_string())).collect();
    // Which package each requirement on a repository turned into.
    let mut roots = Vec::new();
    for r in &m.requires {
        roots.push(match r {
            Require::Hackage { name, libs, range } => Dep { name: name.clone(), libs: libs.clone(), range: range.clone() },
            Require::Github { repo, .. } => {
                let is = |l: &&Locked| matches!(&l.from, From::Github { repo: r, .. } if r == repo);
                let l = lock.packages.iter().find(is).ok_or_else(|| format!("{LOCK} has no {}; delete it to make it again", repo.url()))?;
                Dep { name: l.name.clone(), libs: vec![String::new()], range: Range::Any }
            }
        });
    }
    let mut b = Builder { lock, entries: &entries, cabals: &cabals, versions, hidden, units: Vec::new(), ids: HashMap::new() };
    let macros = b.macros(&m.name, &Version::parse(&m.version).unwrap(), &roots, &[]);
    b.units.push(Unit {
        name: m.name.clone(),
        dirs: m.source_dirs(),
        extensions: m.extensions.clone(),
        macros,
        includes: vec![m.dir.clone()],
        hidden: b.hidden.clone(),
        ..Unit::default()
    });
    let mut deps = Vec::new();
    for d in &roots {
        deps.extend(b.dep(None, d)?);
    }
    b.units[0].deps = deps;
    Ok(b.units)
}

struct Builder<'a> {
    lock: &'a Lock,
    entries: &'a [Entry],
    cabals: &'a [Cabal],
    versions: BTreeMap<&'a str, Version>,
    hidden: Vec<String>,
    units: Vec<Unit>,
    ids: HashMap<(usize, String), u32>,
}

impl Builder<'_> {
    /// The units that a dependency means. Packages of the compiler have none.
    fn dep(&mut self, of: Option<usize>, d: &Dep) -> Result<Vec<u32>, String> {
        let (p, libs) = match of.and_then(|p| Some((p, solve::internal(&self.cabals[p], d)?))) {
            Some(x) => x,
            None => match self.lock.packages.iter().position(|l| l.name == d.name) {
                Some(p) => (p, d.libs.clone()),
                None if builtin(&d.name).is_some() => return Ok(vec![]),
                None => return Err(format!("{LOCK} has no package `{}'; delete it to make it again", d.name)),
            },
        };
        libs.iter().map(|l| self.unit(p, l)).collect()
    }

    fn unit(&mut self, p: usize, lib: &str) -> Result<u32, String> {
        let (l, c, dir) = (&self.lock.packages[p], &self.cabals[p], &self.entries[p].dir);
        let key = (p, if lib == l.name { String::new() } else { lib.to_string() });
        if let Some(i) = self.ids.get(&key) {
            return Ok(*i);
        }
        let i = self.units.len() as u32;
        self.ids.insert(key, i);
        let dir = match &l.from {
            From::Github { repo, .. } => dir.join(&repo.dir),
            _ => dir.clone(),
        };
        let bad = |e: String| format!("{}-{}: {e}", l.name, l.version);
        let mut flags: Flags = c.flags.iter().map(|f| (f.name.clone(), f.default)).collect();
        flags.extend(l.flags.clone());
        let lb = c.lib(lib).ok_or_else(|| bad(format!("it has no library `{lib}'")))?;
        let k: Component = lb.component(&cabal::Env { flags: &flags }).map_err(bad)?;
        let within = |ps: &[String]| -> Result<Vec<PathBuf>, String> {
            let ok = |p: &String| Path::new(p).components().all(|c| matches!(c, std::path::Component::Normal(_) | std::path::Component::CurDir));
            match ps.iter().find(|p| !ok(p)) {
                Some(p) => Err(bad(format!("`{p}' is outside of the package"))),
                None => Ok(ps.iter().map(|p| dir.join(p)).collect()),
            }
        };
        let mut warnings = Vec::new();
        if !k.c_sources.is_empty() {
            warnings.push(format!("has C code ({})", k.c_sources.join(", ")));
        }
        if !k.tools.is_empty() {
            warnings.push(format!("needs tools that shsc does not run ({})", k.tools.join(", ")));
        }
        if !k.signatures.is_empty() {
            warnings.push("uses Backpack signatures".into());
        }
        if !matches!(c.build_type.as_str(), "Simple" | "") {
            warnings.push(format!("has a {} build; shsc never runs it", c.build_type));
        }
        let id = l.name.replace('-', "_");
        let ver: Vec<String> = l.version.0.iter().map(u64::to_string).collect();
        let paths = format!(
            "module Paths_{id} (version, getDataDir, getDataFileName) where\nimport Data.Version (Version(..))\n\
             version :: Version\nversion = Version [{}] []\n\
             getDataDir :: IO FilePath\ngetDataDir = return {:?}\n\
             getDataFileName :: FilePath -> IO FilePath\ngetDataFileName n = return ({:?} ++ \"/\" ++ n)\n",
            ver.join(", "), dir.display().to_string(), dir.display().to_string()
        );
        let info = format!(
            "module PackageInfo_{id} where\nimport Data.Version (Version(..))\n\
             name :: String\nname = {:?}\nversion :: Version\nversion = Version [{}] []\nsynopsis :: String\nsynopsis = {:?}\n",
            l.name, ver.join(", "), c.synopsis.chars().filter(char::is_ascii).collect::<String>()
        );
        let label = if lib.is_empty() || lib == l.name { format!("{}-{}", l.name, l.version) } else { format!("{}-{}:{lib}", l.name, l.version) };
        let u = Unit {
            name: label,
            dirs: within(&k.source_dirs)?,
            exposed: Some(k.exposed.clone()),
            extensions: k.extensions.clone(),
            macros: self.macros(&l.name, &l.version, &k.deps, &k.cpp_options),
            includes: within(&k.include_dirs)?.into_iter().chain([dir.clone()]).collect(),
            generated: vec![(format!("Paths_{id}"), paths), (format!("PackageInfo_{id}"), info)],
            hidden: self.hidden.clone(),
            warnings,
            ..Unit::default()
        };
        self.units.push(u);
        let mut deps = Vec::new();
        for d in &k.deps {
            for u in self.dep(Some(p), d)? {
                if !deps.contains(&u) {
                    deps.push(u);
                }
            }
        }
        let mut passed = Vec::new();
        for (to, from) in &k.reexported {
            let has = |d: &&u32| {
                let u = &self.units[**d as usize];
                u.exposed.as_ref().is_some_and(|e| e.contains(from)) || u.reexported.iter().any(|r| r.0 == *from)
            };
            // Without one it comes from the compiler's own library, which all see.
            if let Some(d) = deps.iter().find(has) {
                passed.push((to.clone(), *d, from.clone()));
            }
        }
        let u = &mut self.units[i as usize];
        (u.deps, u.reexported) = (deps, passed);
        Ok(i)
    }

    fn macros(&self, name: &str, v: &Version, deps: &[Dep], options: &[String]) -> Vec<(String, Option<Vec<String>>, String)> {
        let quoted = |s: String| (None, format!("\"{s}\""));
        let mut out = Vec::new();
        let mut add = |n: String, (ps, b): (Option<Vec<String>>, String)| out.push((n, ps, b));
        let at_least = |v: &[u64]| {
            let n = |i: usize| v.get(i).copied().unwrap_or(0);
            let ps = ["a1", "a2", "a3"].map(String::from).to_vec();
            let (a, b, c) = (n(0), n(1), n(2));
            (Some(ps), format!("((a1)<{a}||((a1)=={a}&&(a2)<{b})||((a1)=={a}&&(a2)=={b}&&(a3)<={c}))"))
        };
        let mut names: Vec<&str> = deps.iter().map(|d| d.name.as_str()).filter(|n| *n != name).collect();
        names.push("base");
        names.sort();
        names.dedup();
        for n in names {
            if let Some(v) = self.versions.get(n) {
                let id = n.replace('-', "_");
                add(format!("MIN_VERSION_{id}"), at_least(&v.0));
                add(format!("VERSION_{id}"), quoted(v.to_string()));
            }
        }
        let ghc = cabal::ghc_version();
        let (Some(mut ps), body) = at_least(&ghc.0) else { unreachable!() };
        ps.push("a4".into());
        add("MIN_VERSION_GLASGOW_HASKELL".into(), (Some(ps), body));
        add("__GLASGOW_HASKELL_PATCHLEVEL1__".into(), (None, ghc.0[2].to_string()));
        add("CURRENT_PACKAGE_VERSION".into(), quoted(v.to_string()));
        add("CURRENT_PACKAGE_KEY".into(), quoted(format!("{name}-{v}")));
        for o in options {
            if let Some(d) = o.strip_prefix("-D") {
                let (n, b) = d.split_once('=').unwrap_or((d, "1"));
                add(n.into(), (None, b.into()));
            }
        }
        out
    }
}

/// Reads what someone gives `shsc get`: a name, an address of Hackage or GitHub, and
/// a version, range, tag, branch or commit behind `@`.
pub fn target(s: &str) -> Result<(Require, Option<String>), String> {
    let t = s.trim_start_matches("https://").trim_start_matches("http://");
    let (t, mut at) = match t.split_once('@') {
        Some((t, v)) if !v.is_empty() => (t, Some(v.to_string())),
        Some(_) => return Err(format!("`{s}': there is nothing behind the `@'")),
        None => (t, None),
    };
    if t.starts_with("github.com/") || t.starts_with("www.github.com/") {
        let (repo, r) = Repo::parse(t)?;
        return Ok((Require::Github { repo, at: String::new() }, at.or(r)));
    }
    let mut n = t.split(['#', '?']).next().unwrap().trim_end_matches('/');
    if let Some(p) = n.strip_prefix("hackage.haskell.org/package/") {
        n = p.split('/').next().unwrap();
    } else if n.contains('/') {
        return Err(format!("`{s}' is neither a Hackage package nor a GitHub repository"));
    }
    // `split-0.2.5`: names cannot end in a number, so this is a version.
    if let Some((a, b)) = n.rsplit_once('-') {
        if Version::parse(b).is_some() {
            at = at.or(Some(b.to_string()));
            n = a;
        }
    }
    if !package_name(n) {
        return Err(format!("`{n}' is not the name of a package"));
    }
    Ok((Require::Hackage { name: n.into(), libs: vec![String::new()], range: Range::Any }, at))
}

pub fn who_needs<'a>(home: &Home, m: &Manifest, lock: &'a Lock, name: &str) -> Result<Vec<String>, String> {
    let us = units(home, m, lock)?;
    let is = |u: &Unit| u.name.rsplit_once('-').is_some_and(|x| x.0 == name);
    let on = |u: &&Unit| u.deps.iter().any(|d| is(&us[*d as usize]));
    Ok(us.iter().filter(on).map(|u| if u.name == m.name { ROOT.to_string() } else { u.name.clone() }).collect())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn manifest() {
        let src = "-- my project\nname demo\nversion 0.2\nsource src\nrequire split ^>=0.2 -- why\nrequire github.com/a/b/c v1\nflag split +x -y\n";
        let mut m = Manifest::parse(Path::new("/p"), src.into()).unwrap();
        assert_eq!((m.requires.len(), m.flags["split"]["x"], m.flags["split"]["y"]), (2, true, false));
        let new = |s| requirement(s).unwrap();
        assert!(m.set(&new("split"), Some(new("split ==0.2.3"))));
        assert!(!m.set(&new("mtl"), Some(new("mtl ^>=2.3"))));
        assert!(m.set(&new("github.com/a/b/c x"), None));
        assert_eq!(m.text, "-- my project\nname demo\nversion 0.2\nsource src\nrequire split ==0.2.3\nflag split +x -y\n\nrequire mtl ^>=2.3\n");
        for bad in ["name a\nmain ../x.hs", "name a\nfoo b", "version 1", "name 1-2", "name a\nrequire x >=", "name a\nrequire github.com/a/b"] {
            assert!(Manifest::parse(Path::new("/p"), bad.into()).is_err(), "{bad}");
        }
    }

    #[test]
    fn lockfile() {
        let (h, c) = ("a".repeat(64), "b".repeat(40));
        let l = Lock {
            key: "k".into(),
            packages: vec![
                Locked { name: "split".into(), version: Version(vec![0, 2]), from: From::Hackage { archive: h.clone(), cabal: h.clone(), revision: 3 }, tree: h.clone(), flags: [("x".into(), true), ("y".into(), false)].into() },
                Locked { name: "b".into(), version: Version(vec![1]), from: From::Github { repo: Repo { path: "a/b".into(), dir: "d".into() }, at: "v1".into(), commit: c }, tree: h, flags: Flags::new() },
            ],
        };
        assert_eq!(Lock::parse(&l.text()).unwrap().packages, l.packages);
        assert!(Lock::parse("hackage split 0.2 archive=../../x cabal=x revision=0 tree=x").is_err());
    }

    #[test]
    fn targets() {
        let t = |s: &str| target(s).map(|(r, a)| (match r { Require::Hackage { name, .. } => name, Require::Github { repo, .. } => repo.url() }, a.unwrap_or_default()));
        let is = |s: &str, a: &str, b: &str| assert_eq!(t(s), Ok((a.into(), b.into())), "{s}");
        is("split", "split", "");
        is("split-0.2.5", "split", "0.2.5");
        is("split@>=0.2 && <1", "split", ">=0.2 && <1");
        is("https://hackage.haskell.org/package/unordered-containers-0.2.20/docs/Data.html", "unordered-containers", "0.2.20");
        is("https://github.com/a/b@v2", "github.com/a/b", "v2");
        is("https://github.com/a/b/tree/main/c", "github.com/a/b/c", "main");
        for s in ["gitlab.com/a/b", "a b", "split@", ""] {
            assert!(t(s).is_err(), "{s}");
        }
    }
}
