//! A project: `shsc.toml`, which people write, and `shsc.lock`, which shsc writes.
//! Here the versions of its packages are chosen, and what to compile is put together.
use crate::cabal::{self, Cabal, Component, Dep, Newer};
use crate::date::Moment;
use crate::github::Repo;
use crate::index::{Index, Release};
use crate::solve::{self, Flags, Offer, Pick, Want, ROOT};
use crate::store::{io, Entry, Home};
use crate::version::{Range, Version};
use crate::{fetch, hpack};
use std::cell::{OnceCell, RefCell};
use std::collections::{BTreeMap, HashMap};
use std::path::{Path, PathBuf};
use std::rc::Rc;

pub use crate::lock::{From, Lock, Locked, LockedC, Pin, LOCK};
use crate::clib::{CLib, How, Origin};
pub use crate::manifest::{library_entry, repo_name, is_project, package_name, Bin, Manifest, Require, FILE, SHSC};

/// Packages that come with the compiler, with the versions GHC 9.10.3 has.
/// Hackage's copies of those marked `true` cannot replace them. The others are used
/// when a package needs another version than the one here.
const BUILTIN: [(&str, &str, bool); 11] = [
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
    ("pretty", "1.1.3.6", false),
];

/// The versions of other libraries that GHC 9.10.3 has. They count whatever
/// `index-state` says, as they do for Cabal: older ones do not compile with this `base`.
const WITH_GHC: [&str; 25] = [
    "Cabal-3.12.1.0", "Cabal-syntax-3.12.1.0", "array-0.5.8.0", "binary-0.8.9.3", "bytestring-0.12.2.0", "containers-0.7", "deepseq-1.5.0.0",
    "directory-1.3.8.5", "exceptions-0.10.9", "filepath-1.5.4.0", "haskeline-0.8.2.1", "hpc-0.7.0.2", "mtl-2.3.1", "os-string-2.0.7", "parsec-3.1.18.0",
    "process-1.6.26.1", "semaphore-compat-1.0.0", "stm-2.5.3.1", "terminfo-0.4.1.7", "text-2.1.3", "time-1.12.2", "transformers-0.6.1.1", "unix-2.8.7.0",
    "xhtml-3000.2.2.1", "pretty-1.1.3.6",
];
/// The libraries of which only the version of this GHC, or a newer one, is sure to compile.
pub fn from_ghc() -> impl Iterator<Item = &'static str> {
    WITH_GHC.iter().filter_map(|p| p.rsplit_once('-')).map(|p| p.0).filter(|n| !OLDER.contains(n))
}
/// What of `allow-newer` counts for a package. The libraries of this GHC fit together, and
/// choose by the version of one what they need of another, as `file-io` does. For them only entries count
/// that name them, as in `directory:filepath`.
fn relaxed(name: &str, v: &Version, newer: &Newer) -> Newer {
    let ours = name == "file-io" || WITH_GHC.iter().filter_map(|p| p.rsplit_once('-')).any(|p| p.0 == name && Version::parse(p.1).is_some_and(|w| *v >= w));
    Newer(newer.0.iter().filter(|n| !ours || n.contains(':') && !n.starts_with('*')).cloned().collect())
}
fn with_ghc(name: &str, v: &Version) -> bool {
    WITH_GHC.iter().filter_map(|p| p.rsplit_once('-')).any(|p| p.0 == name && p.1 == v.to_string())
}
/// Those of which older versions still compile, and newer ones lack much that old code uses.
const OLDER: [&str; 2] = ["mtl", "transformers"];

/// Modules of the bundled library that belong to a package of their own. When a
/// project uses that package, its modules count and these are hidden.
const OWNED: [(&str, &[&str]); 5] = [
    ("array", &["Data.Array.Base", "Data.Array.IArray", "Data.Array.IO", "Data.Array.MArray", "Data.Array.ST", "Data.Array.Storable", "Data.Array.Unboxed", "Data.Array.Unsafe", "=Data.Array"]),
    ("containers", &["Data.Map", "Data.IntMap", "Data.Set", "Data.IntSet", "Data.Tree", "Data.Sequence", "Data.Graph", "Data.Containers"]),
    ("pretty", &["Text.PrettyPrint"]),
    ("transformers", &["Control.Monad.Trans", "Control.Applicative.Lift", "Control.Applicative.Backwards", "Data.Functor.Constant", "Data.Functor.Reverse"]),
    ("mtl", &["Control.Monad.State", "Control.Monad.Reader", "Control.Monad.Writer", "Control.Monad.RWS", "Control.Monad.Except", "Control.Monad.Cont", "Control.Monad.Accum", "Control.Monad.Select"]),
];

pub fn builtin(name: &str) -> Option<Version> {
    BUILTIN.iter().find(|b| b.0 == name).map(|b| Version::parse(b.1).unwrap())
}
/// Whether no copy from Hackage can replace it.
pub fn fixed(name: &str) -> bool {
    BUILTIN.iter().any(|b| b.0 == name && b.2)
}

// ----- choosing versions -----

/// A package whose place is given, so that only one version of it exists.
struct Fixed {
    offers: Rc<Vec<Offer>>,
    from: Option<From>,
}

pub struct Packages<'a> {
    home: &'a Home,
    /// What the project itself wants.
    roots: Vec<String>,
    /// Of `BUILTIN`, those the project itself wants from Hackage.
    asked: Vec<String>,
    index: OnceCell<Index>,
    fixed: HashMap<String, Fixed>,
    newer: Newer,
    state: Option<Moment>,
    cache: RefCell<HashMap<String, Option<Rc<Vec<Offer>>>>>,
}

impl Packages<'_> {
    /// Was it published after what the project calls its time?
    fn late(&self, r: &Release) -> bool {
        self.state.as_ref().is_some_and(|s| r.time.is_none_or(|t| t > s.until))
    }
    fn index(&self) -> Result<&Index, String> {
        if self.index.get().is_none() {
            let mut i = Index::open(self.home)?;
            if self.state.is_some() && !i.dated() {
                if fetch::offline() {
                    return Err("the package index on this machine is from an older shsc and has no dates, which `index-state' needs; `shsc pkg update' fetches it again".into());
                }
                Index::update(self.home)?;
                i = Index::open(self.home)?;
            }
            let _ = self.index.set(i);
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
            let mut rs: Vec<_> = p.releases.into_iter().filter(|r| r.archive.is_some() && (!self.late(r) || with_ghc(name, &r.version))).collect();
            if OLDER.contains(&name) {
                rs.sort_by_key(|r| self.late(r));
            }
            // What the maintainers advise against is the last resort.
            rs.sort_by_key(|r| !p.preferred.has(&r.version));
            let mut os: Vec<Offer> = rs.iter().map(|r| Offer { version: r.version.clone(), cabal: r.parse().map(|c| Rc::new(Cabal { newer: relaxed(name, &r.version, &self.newer), ..c })) }).collect();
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
    describe_in(&root.join(&repo.dir), &repo.url())
}
/// The same for a folder of this machine, and where a project says that it is.
fn describe_path(name: &str, path: &str, base: &Path) -> Result<(Cabal, Option<Manifest>), String> {
    let r = describe_in(&base.join(path), path)?;
    if r.0.name != name {
        return Err(format!("the package in {path} is called {}, not {name}", r.0.name));
    }
    Ok(r)
}
/// The name of the package in a repository, which has to be fetched for that.
pub fn name_of(home: &Home, repo: &Repo, at: &str) -> Result<String, String> {
    let commit = repo.commit(Some(at))?.0;
    Ok(describe(repo, &repo.fetch(home, &commit)?.dir)?.0.name)
}
/// The name of the package in a folder.
pub fn name_in(dir: &Path, label: &str) -> Result<String, String> {
    Ok(describe_in(dir, label)?.0.name)
}
/// `label` is what to call the folder, and what the ones in it are shown with.
fn describe_in(dir: &Path, label: &str) -> Result<(Cabal, Option<Manifest>), String> {
    if is_project(dir) {
        let m = Manifest::read(dir)?;
        return Ok((Cabal::parse(&m.as_cabal()?)?, Some(m)));
    }
    let here = cabal_files(dir);
    if here.is_empty() && dir.join(hpack::FILE).is_file() {
        return Ok((hpack::read(dir)?.0, None));
    }
    match &here[..] {
        [f] => {
            let t = std::fs::read(f).map_err(|e| io(f, e))?;
            Ok((Cabal::parse(&String::from_utf8_lossy(&t)).map_err(|e| format!("{}: {e}", f.display()))?, None))
        }
        [] => {
            let mut dirs = Vec::new();
            for e in std::fs::read_dir(dir).into_iter().flatten().flatten() {
                if !cabal_files(&e.path()).is_empty() || is_project(&e.path()) {
                    dirs.push(format!("{label}/{}", e.file_name().to_string_lossy()));
                }
            }
            dirs.sort();
            let hint = if !dirs.is_empty() {
                format!("; it holds these packages:\n  {}", dirs.join("\n  "))
            } else {
                String::new()
            };
            Err(format!("{label} has no .cabal or {FILE} file{hint}"))
        }
        _ => Err(format!("{label} has several .cabal files")),
    }
}

pub(crate) fn cabal_files(d: &Path) -> Vec<PathBuf> {
    let it = std::fs::read_dir(d).into_iter().flatten().flatten().map(|e| e.path());
    it.filter(|p| p.extension().is_some_and(|e| e == "cabal") && p.is_file()).collect()
}

/// Joins paths and takes out `.` and `..`, without asking the disk.
pub fn join(a: &str, b: &str) -> String {
    let mut out: Vec<&str> = Vec::new();
    let root = b.starts_with('/') || a.starts_with('/');
    for p in if b.starts_with('/') { "" } else { a }.split('/').chain(b.split('/')).filter(|p| !p.is_empty() && *p != ".") {
        match p {
            ".." if out.last().is_some_and(|l| *l != "..") => drop(out.pop()),
            p => out.push(p),
        }
    }
    match (root, out.is_empty()) {
        (true, _) => format!("/{}", out.join("/")),
        (_, true) => ".".into(),
        _ => out.join("/"),
    }
}

/// What a package asks for, as if the project did: a folder is named from another place
/// there, and one in a repository is that repository.
fn from_here(r: &Require, of: &From) -> Result<Require, String> {
    let Require::Path { name, path } = r else { return Ok(r.clone()) };
    Ok(match of {
        From::Path(p) => Require::Path { name: name.clone(), path: join(p, path) },
        From::Github { repo, at, .. } => {
            let dir = join(&repo.dir, path);
            if dir.starts_with("..") || dir.starts_with('/') {
                return Err(format!("{} needs {name} in {path}, which is outside of the repository", repo.url()));
            }
            let dir = if dir == "." { String::new() } else { dir };
            Require::Github { repo: Repo { path: repo.path.clone(), dir }, at: at.clone() }
        }
        From::Hackage { .. } => return Err(format!("a package from Hackage needs {name} in the folder {path}")),
    })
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
    let c_libs = c_libs(home, m, old.filter(|_| up != Update::All))?;
    let lock = match resolve_once(home, m, old, up) {
        // The answer may be in packages published since the index was fetched.
        // Not if only older ones count.
        Err(e) if e.contains("fit together") && !fetch::offline() && age(home) > 3600 && !m.state.as_ref().is_some_and(|s| passed(home, s)) => {
            Index::update(home)?;
            resolve_once(home, m, old, up)
        }
        r => r,
    }?;
    Ok(Lock { c_libs, ..lock })
}

/// The C libraries for the lockfile. Those in the old one stay as they are, even if
/// this machine has another version.
fn c_libs(home: &Home, m: &Manifest, old: Option<&Lock>) -> Result<Vec<LockedC>, String> {
    m.links.iter().filter(|l| !matches!(l.origin, Origin::Path(_))).map(|l| old.and_then(|o| o.c_lib(l)).cloned().map_or_else(|| lock_c(home, &m.dir, l), Ok)).collect()
}
/// Looks at one for the lockfile: which version is here, or which commit is meant.
pub fn lock_c(home: &Home, dir: &Path, l: &CLib) -> Result<LockedC, String> {
    let Origin::Github { repo, at } = &l.origin else { return Ok(LockedC::new(l, &l.find(dir)?)) };
    let commit = repo.commit(Some(at))?.0;
    let (modules, notes) = repo.modules(home, &commit)?;
    notes.iter().for_each(|n| eprintln!("note: {n}"));
    let tree = repo.fetch_with(home, &commit, &modules)?.tree;
    let pin = Pin { repo: repo.clone(), at: at.clone(), commit, tree, modules };
    Ok(LockedC { name: l.name.clone(), version: None, how: How::Built, pin: Some(pin) })
}

/// Was the index fetched after this time?
fn passed(home: &Home, s: &Moment) -> bool {
    let now = std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).map_or(0, |d| d.as_secs());
    s.until < now.saturating_sub(age(home))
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
    let mut src = Packages { home, roots: Vec::new(), asked: Vec::new(), index: OnceCell::new(), fixed: HashMap::new(), newer: m.newer.clone(), state: m.state.clone(), cache: RefCell::default() };
    let mut wants = Vec::new();
    let any = |name: &str| Want { name: name.into(), libs: vec![String::new()], range: Range::Any };
    // Repositories name other repositories; what the project itself says wins.
    let mut queue: Vec<(Require, bool)> = m.requires.iter().map(|r| (r.clone(), true)).collect();
    let mut seen: Vec<(Repo, String)> = Vec::new();
    // Queues what a package wants itself. Its requirements on repositories become
    // ordinary dependencies; for folders the names are known.
    let with_repos = |mut c: Cabal, inner: Option<&Manifest>, of: &From, queue: &mut Vec<(Require, bool)>| -> Result<Cabal, String> {
        for r in inner.iter().flat_map(|m| &m.requires) {
            queue.push((from_here(r, of)?, false));
            let Require::Github { repo: r, .. } = r else { continue };
            let at = queue.iter().find_map(|q| match &q.0 { Require::Github { repo, at } if repo == r => Some(at.clone()), _ => None });
            let commit = r.commit(at.as_deref())?.0;
            let (d, _) = describe(r, &r.fetch(home, &commit)?.dir)?;
            c.add_dep(&d.name);
        }
        c.newer = m.newer.clone();
        Ok(c)
    };
    let mut i = 0;
    while let Some((r, root)) = queue.get(i).cloned() {
        i += 1;
        match r {
            Require::Hackage { name, libs, range } if root => {
                let range = m.newer.range(&m.name, &name, &range);
                wants.push(Want { name, libs, range })
            }
            Require::Hackage { .. } => {}
            Require::Path { name, path } => {
                if let Some(f) = src.fixed.get(&name) {
                    // What the project itself says wins.
                    if f.from != Some(From::Path(path.clone())) && !m.requires.iter().any(|r| matches!(r, Require::Path { name: n, .. } if *n == name)) {
                        return Err(format!("two places hold a package `{name}'"));
                    }
                    continue;
                }
                let (c, inner) = describe_path(&name, &path, &m.dir)?;
                if root {
                    wants.push(any(&name));
                }
                let from = From::Path(path);
                let c = with_repos(c, inner.as_ref(), &from, &mut queue)?;
                let version = c.version.clone().unwrap_or(Version(vec![0]));
                src.fixed.insert(name, Fixed { offers: one_offer(version, c), from: Some(from) });
            }
            Require::Github { repo, at } => {
                if let Some(s) = seen.iter().find(|s| s.0 == repo) {
                    if s.1 != at && !m.requires.iter().any(|r| matches!(r, Require::Github { repo: x, .. } if *x == repo)) {
                        return Err(format!("{} is needed at {} and at {at}; choose one in {FILE}", repo.url(), s.1));
                    }
                    continue;
                }
                seen.push((repo.clone(), at.clone()));
                let known = locked.iter().find_map(|l| match &l.from {
                    From::Github { repo: r, at: a, commit, .. } if *r == repo && *a == at => Some(commit.clone()),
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
                let from = From::Github { repo, at, commit, tree: e.tree };
                let c = with_repos(c, inner.as_ref(), &from, &mut queue)?;
                src.fixed.insert(name, Fixed { offers: one_offer(version, c), from: Some(from) });
            }
        }
    }
    src.roots = wants.iter().map(|w| w.name.clone()).collect();
    src.asked = wants.iter().map(|w| w.name.clone()).filter(|n| builtin(n).is_some()).collect();
    for (name, v, _) in BUILTIN.iter().filter(|b| b.2) {
        let offers = Rc::new(vec![bare(name, Version::parse(v).unwrap())]);
        src.fixed.insert(name.to_string(), Fixed { offers, from: None });
    }
    for (name, v) in &m.assume {
        src.fixed.insert(name.clone(), Fixed { offers: Rc::new(vec![bare(name, v.clone())]), from: None });
    }
    let prefer = m.prefer.iter().cloned().chain(locked.iter().map(|l| (l.name.clone(), l.version.clone()))).collect();
    let picks = solve::solve(&src, &wants, prefer, m.flags.clone().into_iter().collect(), m.tries).map_err(|e| match &m.state {
        Some(s) => format!("{e}\n  only versions up to {s} and those of GHC 9.10.3 count, because of `index-state' in {FILE}"),
        None => e,
    })?;
    Ok((picks, src))
}

fn resolve_once(home: &Home, m: &Manifest, old: Option<&Lock>, up: Update) -> Result<Lock, String> {
    let (picks, src) = choose(home, m, old, up)?;
    let mut lock = Lock { flags: m.flags.clone(), state: m.state.clone(), ..Lock::default() };
    for (name, p) in &picks {
        let from = match src.fixed.get(name) {
            Some(Fixed { from: None, .. }) => continue,
            None if !src.asked.contains(name) && builtin(name).as_ref() == Some(&p.version) => continue,
            Some(Fixed { from: Some(f), .. }) => f.clone(),
            None => {
                let rs = src.index()?.package(name)?.unwrap().releases;
                let r = rs.into_iter().find(|r| r.version == p.version).unwrap();
                let cabal = fetch::sha256(&r.cabal);
                home.cabal(&cabal, || Ok(r.cabal))?;
                From::Hackage { archive: r.archive.unwrap(), cabal, revision: r.revision }
            }
        };
        let deps = p.libs.values().flat_map(|c| &c.deps).map(|d| d.name.clone()).collect();
        lock.packages.push(Locked { name: name.clone(), version: p.version.clone(), from, flags: p.flags.clone(), deps });
    }
    let names: Vec<String> = lock.packages.iter().map(|l| l.name.clone()).collect();
    for l in &mut lock.packages {
        l.deps.retain(|d| *d != l.name && names.contains(d));
        l.deps.sort();
        l.deps.dedup();
    }
    lock.roots = names.into_iter().filter(|n| src.roots.contains(n)).collect();
    parallel(&lock.packages, |l| entry(home, &m.dir, l))?;
    Ok(lock)
}

/// Runs `f` for a few items at a time.
pub(crate) fn parallel<T: Sync, R: Send>(items: &[T], f: impl Fn(&T) -> Result<R, String> + Sync) -> Result<Vec<R>, String> {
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
pub fn entry(home: &Home, dir: &Path, l: &Locked) -> Result<Entry, String> {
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
        From::Path(p) => Entry { dir: dir.join(p), tree: String::new() },
    };
    if let From::Github { tree, .. } = &l.from {
        if e.tree != *tree {
            return Err(format!("the files of {} have the hash {}, but {LOCK} says {tree}", l.name, e.tree));
        }
    }
    Ok(e)
}

/// What a project is made of, by its lockfile or, where that does not fit, by a new
/// one. This is what `install`, `build` and `run` start with.
pub struct Settled {
    pub lock: Lock,
    pub units: Vec<Unit>,
    /// The lockfile there was, and why it did not do, if there is a new one.
    pub was: Option<(Option<Lock>, String)>,
}

/// Uses the locked versions if the project accepts them. Otherwise chooses new ones
/// where it has to, keeps the others, and writes the lockfile, or fails if `locked`.
pub fn settle(home: &Home, m: &Manifest, locked: bool) -> Result<Settled, String> {
    let old = Lock::read(&m.dir)?;
    if old.is_none() && m.requires.is_empty() && m.links.iter().all(|l| matches!(l.origin, Origin::Path(_))) {
        let lock = Lock::default();
        return Ok(Settled { units: units(home, m, &lock)?, lock, was: None });
    }
    let fits = old.as_ref().map_or(Err(format!("there is no {LOCK}")), |l| l.fits(m));
    let why = match (&old, &fits) {
        (Some(l), Ok(())) => match units(home, m, l) {
            Ok(units) => {
                let Err(why) = l.fits_c(m) else { return Ok(Settled { lock: l.clone(), units, was: None }) };
                if locked {
                    return Err(would_change(&why));
                }
                let lock = Lock { c_libs: c_libs(home, m, Some(l))?, ..l.clone() };
                lock.save(&m.dir)?;
                return Ok(Settled { lock, units, was: Some((old, why)) });
            }
            // Another system or compiler can need more packages.
            Err(e) if e.contains(MISSING) => e,
            Err(e) => return Err(e),
        },
        (_, r) => r.clone().unwrap_err(),
    };
    if locked {
        return Err(would_change(&why));
    }
    let mut lock = resolve(home, m, old.as_ref(), Update::Keep)?;
    if let (Some(l), Ok(())) = (&old, &fits) {
        // The others are for the system it was made on.
        let more = l.packages.iter().filter(|p| !lock.packages.iter().any(|q| q.name == p.name)).cloned().collect::<Vec<_>>();
        lock.packages.extend(more);
        lock.packages.sort_by(|a, b| a.name.cmp(&b.name));
    }
    let units = units(home, m, &lock)?;
    lock.save(&m.dir)?;
    Ok(Settled { lock, units, was: Some((old, why)) })
}
fn would_change(why: &str) -> String {
    format!("{LOCK} would have to change, which --locked forbids: {why}")
}
const MISSING: &str = "has no package";

/// The lockfile, if it fits the project and every package is on this machine.
/// Fetches and writes nothing.
pub fn ready(home: &Home, m: &Manifest) -> Result<Lock, String> {
    let l = Lock::read(&m.dir)?.unwrap_or_default();
    let have = |l: &Locked| match &l.from {
        From::Hackage { archive, .. } => home.by_archive(archive).is_some(),
        From::Github { repo, commit, .. } => repo.fetched(home, commit).is_some(),
        From::Path(p) => m.dir.join(p).is_dir(),
    };
    if m.requires.is_empty() || l.fits(m).is_ok() && l.packages.iter().all(have) {
        return Ok(l);
    }
    Err(format!("the packages in {} have not been fetched; run `shsc install'", m.dir.join(FILE).display()))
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
    /// C libraries that it says it needs.
    pub c_libs: Vec<String>,
    pub generated: Vec<(String, String)>,
    pub hidden: Vec<String>,
    /// Of the project: programs that are compiled apart from its modules.
    pub apart: Vec<Apart>,
    /// Names for `import "NAME@VERSION" M`: the package, and its repository.
    pub known_as: Vec<(String, String)>,
    /// What shsc cannot do for it: C code, and tools that write modules.
    pub warnings: Vec<String>,
    pub parts: cimport::parts::Parts,
}

/// A program with source folders or extensions of its own.
#[derive(Clone, Debug, Default)]
pub struct Apart {
    pub main: PathBuf,
    pub dirs: Vec<PathBuf>,
    pub extensions: Vec<String>,
}

/// Macros as flags for clang.
fn defines(macros: &[(String, Option<Vec<String>>, String)]) -> Vec<String> {
    let one = |(n, ps, b): &(String, Option<Vec<String>>, String)| match ps {
        Some(ps) => format!("-D{n}({})={b}", ps.join(",")),
        None => format!("-D{n}={b}"),
    };
    macros.iter().map(one).collect()
}

/// The headers that the package's `configure` would write, and their templates.
fn templates(dir: &Path) -> Vec<(PathBuf, PathBuf)> {
    let Some(text) = ["configure.ac", "configure.in"].iter().find_map(|f| std::fs::read_to_string(dir.join(f)).ok()) else { return vec![] };
    let mut out = Vec::new();
    for l in text.lines().map(str::trim) {
        let Some(l) = ["AC_CONFIG_HEADERS(", "AC_CONFIG_HEADER("].iter().find_map(|p| l.strip_prefix(p)) else { continue };
        for w in l.split(|c: char| c.is_whitespace() || "[](),".contains(c)).filter(|w| w.ends_with(".h")) {
            let t = dir.join(format!("{w}.in"));
            if t.is_file() && t.starts_with(dir) && !w.contains("..") && !dir.join(w).is_file() {
                out.push((t, cimport::parts::place(dir).join(Path::new(w).file_name().unwrap())));
            }
        }
    }
    out
}

/// The extensions of all modules in a package. The default is GHC2021, and what older
/// languages lack does no harm, but Haskell98, which is meant when nothing is said, has
/// a layout rule of its own, and both older ones let polymorphic arguments fit in more places.
fn language(k: &Component) -> Vec<String> {
    let more: &[&str] = match k.language.as_str() {
        "GHC2024" => &["GHC2024"],
        "" | "Haskell98" => &["Haskell98", "NondecreasingIndentation", "DeepSubsumption"],
        "Haskell2010" => &["Haskell2010", "DeepSubsumption"],
        _ => &[],
    };
    more.iter().map(|e| e.to_string()).chain(k.extensions.iter().cloned()).collect()
}

/// The modules that Cabal would write. As with Cabal, the variable `NAME_datadir` of the
/// environment says where the data files are when a program was moved.
fn generated(name: &str, version: &Version, synopsis: &str, dir: &Path) -> Vec<(String, String)> {
    let id = name.replace('-', "_");
    let ver = version.0.iter().map(u64::to_string).collect::<Vec<_>>().join(", ");
    let dir = dir.components().collect::<PathBuf>().display().to_string();
    let paths = format!(
        "module Paths_{id} (version, getDataDir, getDataFileName) where\nimport Prelude\nimport Data.Maybe (fromMaybe)\nimport Data.Version (Version(..))\nimport System.Environment (lookupEnv)\n\
         version :: Version\nversion = Version [{ver}] []\n\
         getDataDir :: IO FilePath\ngetDataDir = fmap (fromMaybe {dir:?}) (lookupEnv \"{id}_datadir\")\n\
         getDataFileName :: FilePath -> IO FilePath\ngetDataFileName n = fmap (++ \"/\" ++ n) getDataDir\n"
    );
    let info = format!(
        "module PackageInfo_{id} where\nimport Prelude\nimport Data.Version (Version(..))\n\
         name :: String\nname = {name:?}\nversion :: Version\nversion = Version [{ver}] []\nsynopsis :: String\nsynopsis = {:?}\n",
        synopsis.chars().filter(char::is_ascii).collect::<String>()
    );
    vec![(format!("Paths_{id}"), paths), (format!("PackageInfo_{id}"), info)]
}

/// The project is unit 0.
pub fn units(home: &Home, m: &Manifest, lock: &Lock) -> Result<Vec<Unit>, String> {
    let entries = parallel(&lock.packages, |l| entry(home, &m.dir, l))?;
    let mut cabals: Vec<Cabal> = Vec::new();
    for (l, e) in lock.packages.iter().zip(&entries) {
        let c = match &l.from {
            From::Hackage { cabal, revision, .. } => {
                let url = format!("{}/package/{}-{}/revision/{revision}.cabal", fetch::HACKAGE, l.name, l.version);
                Cabal::parse(&home.cabal(cabal, || fetch::get(&url, "text/plain", 16 << 20))?).map(|c| (c, None))
            }
            From::Github { repo, .. } => describe(repo, &e.dir),
            From::Path(p) => describe_path(&l.name, p, &m.dir),
        };
        let (mut c, inner): (Cabal, _) = c.map_err(|e| format!("{}: {e}", l.name))?;
        for r in inner.iter().flat_map(|m| &m.requires) {
            if let Require::Github { repo, .. } = r {
                let is = |l: &&Locked| matches!(&l.from, From::Github { repo: r, .. } if r == repo);
                let l = lock.packages.iter().find(is).ok_or_else(|| format!("{LOCK} {MISSING} for {}", repo.url()))?;
                c.add_dep(&l.name);
            }
        }
        c.newer = relaxed(&l.name, &l.version, &m.newer);
        cabals.push(c);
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
            Require::Path { name, .. } => Dep { name: name.clone(), libs: vec![String::new()], range: Range::Any },
        });
    }
    let mut b = Builder { lock, entries: &entries, cabals: &cabals, versions, hidden, units: Vec::new(), ids: HashMap::new() };
    let version = Version::parse(&m.version).unwrap();
    let macros = b.macros(&m.name, &version, &roots, &m.cpp_options);
    let bins: Vec<&Bin> = m.bins.iter().filter(|b| b.apart()).collect();
    let apart = |b: &&Bin| Apart {
        main: b.main.clone(),
        dirs: b.main.parent().map(Path::to_path_buf).into_iter().chain(b.sources.iter().map(|s| m.dir.join(s))).collect(),
        extensions: b.extensions.clone().unwrap_or_else(|| m.extensions.clone()),
    };
    let includes: Vec<PathBuf> = m.include_dirs.iter().map(|d| m.dir.join(d)).chain([m.dir.clone()]).collect();
    b.units.push(Unit {
        parts: cimport::parts::Parts { name: m.name.clone(), version: m.version.clone(), flags: defines(&macros), includes: includes.clone(), dir: m.dir.clone(), ..Default::default() },
        name: m.name.clone(),
        dirs: m.source_dirs(),
        extensions: m.extensions.clone(),
        macros,
        includes,
        generated: generated(&m.name, &version, "", &m.dir.join(&m.data_dir)),
        // Only programs of their own look at the project from outside.
        exposed: if bins.is_empty() { None } else { Some(m.modules()?) },
        apart: bins.iter().map(apart).collect(),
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
                Some(p) => {
                    // Files of folders change without anyone asking for a new version.
                    let (l, near) = (&self.lock.packages[p], of.is_some_and(|p| matches!(self.lock.packages[p].from, From::Path(_))));
                    let now = self.cabals[p].version.as_ref();
                    if near && !d.range.has(&l.version) || matches!(l.from, From::Path(_)) && now.is_some_and(|v| *v != l.version) {
                        return Err(format!("{LOCK} {MISSING} `{}' that fits any more", d.name));
                    }
                    (p, d.libs.clone())
                }
                None if builtin(&d.name).is_some() => return Ok(vec![]),
                None => return Err(format!("{LOCK} {MISSING} `{}'", d.name)),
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
        let mut k: Component = lb.component(&cabal::Env { flags: &flags }).map_err(bad)?;
        k.deps.iter_mut().for_each(|d| d.range = c.newer.range(&l.name, &d.name, &d.range));
        let within = |ps: &[String]| -> Result<Vec<PathBuf>, String> {
            let ok = |p: &String| Path::new(p).components().all(|c| matches!(c, std::path::Component::Normal(_) | std::path::Component::CurDir));
            match ps.iter().find(|p| !ok(p)) {
                Some(p) => Err(bad(format!("`{p}' is outside of the package"))),
                None => Ok(ps.iter().map(|p| dir.join(p)).collect()),
            }
        };
        let mut warnings = Vec::new();
        k.tools.retain(|t| t != "hsc2hs");
        if !k.tools.is_empty() {
            warnings.push(format!("needs tools that shsc does not run ({})", k.tools.join(", ")));
        }
        if !k.signatures.is_empty() {
            warnings.push("uses Backpack signatures".into());
        }
        if !matches!(c.build_type.as_str(), "Simple" | "Configure" | "") {
            warnings.push(format!("has a {} build; shsc never runs it", c.build_type));
        }
        let mut known_as = vec![(l.name.clone(), l.version.to_string())];
        if let From::Github { repo, at, .. } = &l.from {
            known_as.push((repo.url(), at.clone()));
        }
        let label = if lib.is_empty() || lib == l.name { format!("{}-{}", l.name, l.version) } else { format!("{}-{}:{lib}", l.name, l.version) };
        let macros = self.macros(&l.name, &l.version, &k.deps, &k.cpp_options);
        // Its `configure' finds out which library has these functions.
        if l.name == "terminfo" {
            k.c_libs.push(if cfg!(target_os = "macos") { "ncurses" } else { "tinfo" }.into());
        }
        let mut includes: Vec<PathBuf> = within(&k.include_dirs)?.into_iter().chain([dir.clone()]).collect();
        let templates = templates(&dir);
        if !templates.is_empty() {
            includes.insert(0, cimport::parts::place(&dir));
        }
        // Only those that say how to read the code, see `docs/c.md', "What is trusted".
        let mut flags: Vec<String> = defines(&macros);
        flags.extend(k.cc_options.iter().filter(|f| ["-D", "-U", "-std=", "-m", "-f"].iter().any(|p| f.starts_with(p)) && crate::clib::accepted(std::slice::from_ref(f), false)).cloned());
        let parts = cimport::parts::Parts {
            name: l.name.clone(),
            version: l.version.to_string(),
            flags,
            includes: includes.clone(),
            sources: within(&k.c_sources)?,
            dir: dir.clone(),
            templates,
            frameworks: k.frameworks.clone(),
        };
        let u = Unit {
            parts,
            name: label,
            dirs: within(&k.source_dirs)?,
            exposed: Some(k.exposed.clone()),
            extensions: language(&k),
            macros,
            includes,
            generated: generated(&l.name, &l.version, &c.synopsis, &within(std::slice::from_ref(&c.data_dir))?[0]),
            hidden: self.hidden.clone(),
            c_libs: k.c_libs.clone(),
            known_as,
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
            } else if k.exposed.contains(from) && to != from {
                // Its own module under another name.
                passed.push((to.clone(), i, from.clone()));
            }
        }
        // `HsUnixConfig.h' and the like: headers of what this depends on.
        let near: Vec<_> = deps.iter().map(|d| &self.units[*d as usize]).collect();
        let headers: Vec<PathBuf> = near.iter().flat_map(|d| d.includes[..d.includes.len().saturating_sub(1)].to_vec()).collect();
        let templates: Vec<_> = near.iter().flat_map(|d| d.parts.templates.clone()).collect();
        let u = &mut self.units[i as usize];
        for h in headers {
            if !u.includes.contains(&h) {
                u.includes.push(h.clone());
                u.parts.includes.push(h);
            }
        }
        u.parts.templates.extend(templates);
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

/// Reads what someone gives `shsc install`: a name, an address of Hackage or GitHub, and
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

pub fn who_needs(m: &Manifest, us: &[Unit], name: &str) -> Vec<String> {
    let is = |u: &Unit| u.name.rsplit_once('-').is_some_and(|x| x.0 == name);
    let on = |u: &&Unit| u.deps.iter().any(|d| is(&us[*d as usize]));
    us.iter().filter(on).map(|u| if u.name == m.name { ROOT.to_string() } else { u.name.clone() }).collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn targets() {
        let t = |s: &str| target(s).map(|(r, a)| (match r { Require::Hackage { name, .. } | Require::Path { name, .. } => name, Require::Github { repo, .. } => repo.url() }, a.unwrap_or_default()));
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

    #[test]
    fn paths() {
        for (a, b, c) in [("../core", "../util", "../util"), (".", "x/./y/", "x/y"), ("a/b", "../..", "."), ("a", "../../b", "../b"), ("a", "/x/../y", "/y"), ("", "c", "c")] {
            assert_eq!(join(a, b), c);
        }
        let of = From::Github { repo: Repo { path: "a/b".into(), dir: "core".into() }, at: "v1".into(), commit: String::new(), tree: String::new() };
        let r = |p: &str| from_here(&Require::Path { name: "x".into(), path: p.into() }, &of);
        assert_eq!(r("../util").unwrap().entry(), ("github.com/a/b/util".into(), "\"v1\"".into()));
        assert!(r("../../x").is_err());
    }
}
