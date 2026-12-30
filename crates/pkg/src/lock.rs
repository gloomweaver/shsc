//! `shsc.lock`, which shsc writes: one entry for each package, by name, with what it
//! was made from and what it needs. In the shape of Cargo's lockfile.
use crate::clib::{valid_name, CLib, Found, How, Origin};
use crate::date::Moment;
use crate::github::{inner_path, is_commit, repo_path, Module, Repo};
use crate::manifest::{package_name, Manifest, Require, FILE};
use crate::project::{builtin, fixed};
use crate::solve::Flags;
use crate::store::{io, write_file};
use crate::version::Version;
use crate::node::{at, Node};
use crate::toml::{self, key, quote};
use crate::{old, yaml};
use std::collections::BTreeMap;
use std::path::Path;

pub const LOCK: &str = "shsc.lock";

#[derive(Clone, Debug, PartialEq)]
pub enum From {
    /// Hashes of the archive and of the `.cabal` file.
    Hackage { archive: String, cabal: String, revision: u32 },
    /// The hash is of all files.
    Github { repo: Repo, at: String, commit: String, tree: String },
    /// A folder, from the project's. Its files change, so there is no hash.
    Path(String),
}

#[derive(Clone, Debug, PartialEq)]
pub struct Locked {
    pub name: String,
    pub version: Version,
    pub from: From,
    pub flags: Flags,
    /// Names of the locked packages that it uses.
    pub deps: Vec<String>,
}

/// The files of a repository, as exactly as those of a package.
#[derive(Clone, Debug, PartialEq)]
pub struct Pin {
    pub repo: Repo,
    pub at: String,
    pub commit: String,
    /// Of all files, with those of submodules.
    pub tree: String,
    pub modules: Vec<Module>,
}

/// A C library as it was when it was linked. shsc cannot install one of the system, so
/// this only says what the project was made with; the ranges in the project's file
/// decide. One that is built from a repository is pinned. One in the project itself is
/// not listed.
#[derive(Clone, Debug, PartialEq)]
pub struct LockedC {
    pub name: String,
    pub version: Option<String>,
    pub how: How,
    pub pin: Option<Pin>,
}

impl LockedC {
    pub fn new(l: &CLib, f: &Found) -> LockedC {
        LockedC { name: l.name.clone(), version: f.version.clone(), how: f.how, pin: None }
    }
    pub fn version(&self) -> &str {
        if let Some(p) = &self.pin {
            return &p.at;
        }
        self.version.as_deref().unwrap_or(UNKNOWN)
    }
    /// Is it this one, whatever its version?
    fn is(&self, l: &CLib) -> bool {
        let same = match (&l.origin, &self.pin) {
            (Origin::Github { repo, at }, Some(p)) => *repo == p.repo && *at == p.at,
            (Origin::System, None) => true,
            _ => false,
        };
        same && self.name == l.name
    }
    /// What to say when this machine has another version.
    pub fn differs(&self, f: &Found) -> Option<String> {
        let old = self.version.as_ref()?;
        let now = match &f.version {
            Some(v) if v == old => return None,
            Some(v) => format!("this machine has {v}"),
            None => "its version cannot be found out here".into(),
        };
        Some(format!("{LOCK} has the C library {} {old}, but {now}; `shsc link {}' writes down what is here", self.name, self.name))
    }
}
const UNKNOWN: &str = "unknown";

#[derive(Clone, Debug, Default, PartialEq)]
pub struct Lock {
    /// The packages that the project itself asks for, and the flags it sets.
    pub roots: Vec<String>,
    pub flags: BTreeMap<String, Flags>,
    pub packages: Vec<Locked>,
    pub c_libs: Vec<LockedC>,
    /// The `index-state` of the project.
    pub state: Option<Moment>,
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
        if old::is_lock(text) {
            return old::lock(text);
        }
        let root = if old::is_yaml_lock(text) { yaml::parse(text)? } else { toml::parse(text)? };
        let version = need(&root, "version")?;
        if version.text()? != "1" {
            return at(version.line, format!("written by another version of shsc (format {})", version.text()?));
        }
        let mut l = Lock::default();
        for (k, v) in root.only(&["version", "index-state", "dependencies", "flags", "packages", "c-libs"])? {
            match k.word()? {
                "dependencies" => l.roots = names(v)?,
                "index-state" => l.state = Some(Moment::parse(v.text()?).map_or_else(|| at(v.line, "bad time"), Ok)?),
                "flags" => {
                    for (p, fs) in v.map()? {
                        l.flags.insert(p.word()?.into(), flags(fs)?);
                    }
                }
                "packages" => l.packages = v.list()?.iter().map(package).collect::<Result<_, _>>()?,
                "c-libs" => l.c_libs = v.list()?.iter().map(c_lib).collect::<Result<_, _>>()?,
                _ => {}
            }
        }
        Ok(l)
    }

    pub fn save(&self, dir: &Path) -> Result<(), String> {
        write_file(&dir.join(LOCK), self.text().as_bytes())
    }

    pub fn text(&self) -> String {
        let mut s = format!("# Generated by shsc. Do not edit it; change {FILE} instead, and keep both with the project.\nversion = 1\n");
        let list = |s: &mut String, l: &[String]| {
            if !l.is_empty() {
                s.push_str("dependencies = [\n");
                l.iter().for_each(|d| s.push_str(&format!("  {},\n", quote(d))));
                s.push_str("]\n");
            }
        };
        if let Some(m) = &self.state {
            s.push_str(&format!("index-state = {}\n", toml::date(&m.to_string())));
        }
        list(&mut s, &self.roots);
        if !self.flags.is_empty() {
            s.push_str("\n[flags]\n");
            self.flags.iter().for_each(|(p, f)| s.push_str(&format!("{} = {}\n", key(p), flag_text(f))));
        }
        let set = |s: &mut String, k: &str, v: &str| s.push_str(&format!("{k} = {}\n", quote(v)));
        let mut l: Vec<&Locked> = self.packages.iter().collect();
        l.sort_by_key(|p| &p.name);
        for p in l {
            s.push_str("\n[[packages]]\n");
            set(&mut s, "name", &p.name);
            set(&mut s, "version", &p.version.to_string());
            match &p.from {
                From::Hackage { archive, cabal, revision } => {
                    set(&mut s, "source", "hackage");
                    set(&mut s, "checksum", archive);
                    s.push_str(&format!("revision = {revision}\n"));
                    set(&mut s, "cabal-checksum", cabal);
                }
                From::Github { repo, at, commit, tree } => pinned(&mut s, repo, at, commit, tree),
                From::Path(p) => {
                    set(&mut s, "source", "path");
                    set(&mut s, "path", p);
                }
            }
            if !p.flags.is_empty() {
                s.push_str(&format!("flags = {}\n", flag_text(&p.flags)));
            }
            list(&mut s, &p.deps);
        }
        let mut l: Vec<&LockedC> = self.c_libs.iter().collect();
        l.sort_by_key(|l| &l.name);
        for l in l {
            s.push_str("\n[[c-libs]]\n");
            set(&mut s, "name", &l.name);
            match &l.pin {
                Some(p) => {
                    pinned(&mut s, &p.repo, &p.at, &p.commit, &p.tree);
                    if !p.modules.is_empty() {
                        s.push_str("[c-libs.submodules]\n");
                    }
                    p.modules.iter().for_each(|m| set(&mut s, &key(&m.path), &format!("github.com/{}@{}", m.repo, m.commit)));
                }
                None => {
                    set(&mut s, "version", l.version());
                    set(&mut s, "source", l.how.word());
                }
            }
        }
        s
    }

    /// The entry for a C library, whatever its version.
    pub fn c_lib(&self, l: &CLib) -> Option<&LockedC> {
        self.c_libs.iter().find(|x| x.is(l))
    }
    /// Whether these are the project's C libraries.
    pub fn fits_c(&self, m: &Manifest) -> Result<(), String> {
        let here = || m.links.iter().filter(|l| !matches!(l.origin, Origin::Path(_)));
        if let Some(l) = here().find(|l| self.c_lib(l).is_none()) {
            return Err(format!("the C library {} is new in {FILE}", l.address()));
        }
        match self.c_libs.iter().find(|x| !here().any(|l| x.is(l))) {
            Some(l) => Err(format!("the C library {} is not in {FILE} any more", l.name)),
            None => Ok(()),
        }
    }

    /// Whether these are versions that the project accepts, or why not. Packages of
    /// packages are not looked at.
    pub fn fits(&self, m: &Manifest) -> Result<(), String> {
        let mut roots = Vec::new();
        for r in &m.requires {
            let found = match r {
                Require::Hackage { name, range, .. } => match (self.packages.iter().find(|l| l.name == *name), m.newer.range(&m.name, name, range)) {
                    (Some(l), range) if range.has(&l.version) => l,
                    (Some(l), range) => return Err(format!("{FILE} asks for {name} {range}, but the lockfile has {}", l.version)),
                    (None, range) if fixed(name) && builtin(name).is_some_and(|v| range.has(&v)) => continue,
                    (None, _) => return Err(format!("{name} is new in {FILE}")),
                },
                Require::Path { name, path } => {
                    let is = |l: &&Locked| l.name == *name && l.from == From::Path(path.clone());
                    self.packages.iter().find(is).ok_or_else(|| format!("{name} in {path} is new in {FILE}"))?
                }
                Require::Github { repo, at } => {
                    let is = |l: &&Locked| matches!(&l.from, From::Github { repo: r, at: a, .. } if r == repo && a == at);
                    self.packages.iter().find(is).ok_or_else(|| format!("{} {at} is new in {FILE}", repo.url()))?
                }
            };
            roots.push(&found.name);
        }
        if let Some(r) = self.roots.iter().find(|r| !roots.contains(r)) {
            return Err(format!("{r} is not in {FILE} any more"));
        }
        if roots.iter().any(|r| !self.roots.contains(r)) {
            return Err("it is in an older format, or packages were added".into());
        }
        if self.flags != m.flags {
            return Err(format!("the flags in {FILE} have changed"));
        }
        if self.state != m.state {
            return Err(format!("`index-state' in {FILE} has changed"));
        }
        Ok(())
    }
}

fn need<'a>(n: &'a Node, key: &str) -> Result<&'a Node, String> {
    n.get(key).map_or_else(|| at(n.line, format!("`{key}' is missing")), Ok)
}
fn names(n: &Node) -> Result<Vec<String>, String> {
    n.list()?.iter().map(|x| match x.word()? {
        w if package_name(w) => Ok(w.to_string()),
        _ => at(x.line, "bad package name"),
    }).collect()
}
fn flags(n: &Node) -> Result<Flags, String> {
    n.map()?.iter().map(|(f, on)| Ok((f.word()?.to_string(), on.yes()?))).collect()
}
fn pinned(s: &mut String, repo: &Repo, at: &str, commit: &str, tree: &str) {
    for (k, v) in [("source", repo.url().as_str()), ("ref", at), ("commit", commit), ("checksum", tree)] {
        s.push_str(&format!("{k} = {}\n", quote(v)));
    }
}
fn flag_text(f: &Flags) -> String {
    let l: Vec<String> = f.iter().map(|(k, v)| format!("{} = {v}", key(k))).collect();
    format!("{{{}}}", l.join(", "))
}

fn c_lib(n: &Node) -> Result<LockedC, String> {
    n.only(&["name", "version", "source", "ref", "commit", "checksum", "submodules"])?;
    let (name, source) = (need(n, "name")?, need(n, "source")?);
    if !valid_name(name.word()?) {
        return at(name.line, "bad name of a C library");
    }
    let name = name.word()?.to_string();
    if source.word()?.starts_with("github.com/") {
        return Ok(LockedC { name, version: None, how: How::Built, pin: Some(pin(n, source)?) });
    }
    let version = need(n, "version")?.word()?;
    let how = How::ALL.into_iter().find(|h| source.word() == Ok(h.word())).map_or_else(|| at(source.line, "bad source of a C library"), Ok)?;
    Ok(LockedC { name, version: Some(version.to_string()).filter(|v| v != UNKNOWN), how, pin: None })
}

fn hash(n: &Node, k: &str) -> Result<String, String> {
    let h = need(n, k)?;
    match h.word()? {
        w if w.len() == 64 && w.bytes().all(|c| c.is_ascii_hexdigit()) => Ok(w.to_string()),
        _ => at(h.line, format!("`{k}' is not a hash")),
    }
}
fn pin(n: &Node, source: &Node) -> Result<Pin, String> {
    let (repo, _) = Repo::parse(source.word()?).or_else(|e| at(source.line, e))?;
    let commit = need(n, "commit")?;
    if !is_commit(commit.word()?) {
        return at(commit.line, "`commit' is not a commit");
    }
    let mut modules = Vec::new();
    for (k, v) in n.get("submodules").map_or(Ok(&[][..]), Node::map)? {
        let from = v.word()?.strip_prefix("github.com/").and_then(|v| v.split_once('@')).filter(|(r, c)| repo_path(r) && is_commit(c));
        match (from, k.word()?) {
            (Some((r, c)), p) if inner_path(p) => modules.push(Module { path: p.into(), repo: r.into(), commit: c.into() }),
            _ => return at(k.line, "bad submodule"),
        }
    }
    Ok(Pin { repo, at: need(n, "ref")?.word()?.into(), commit: commit.word()?.into(), tree: hash(n, "checksum")?, modules })
}

fn package(n: &Node) -> Result<Locked, String> {
    n.only(&["name", "version", "source", "checksum", "revision", "cabal-checksum", "ref", "commit", "path", "flags", "dependencies"])?;
    // These become parts of file names and addresses.
    let name = need(n, "name")?;
    if !package_name(name.word()?) {
        return at(name.line, "bad package name");
    }
    let version = need(n, "version")?;
    let source = need(n, "source")?;
    let from = if source.word()? == "hackage" {
        let r = need(n, "revision")?;
        From::Hackage { archive: hash(n, "checksum")?, cabal: hash(n, "cabal-checksum")?, revision: r.text()?.parse().or_else(|_| at(r.line, "bad revision"))? }
    } else if source.word()? == "path" {
        From::Path(need(n, "path")?.word()?.into())
    } else {
        let p = pin(n, source)?;
        From::Github { repo: p.repo, at: p.at, commit: p.commit, tree: p.tree }
    };
    Ok(Locked {
        name: name.word()?.into(),
        version: Version::parse(version.word()?).map_or_else(|| at(version.line, "bad version"), Ok)?,
        from,
        flags: n.get("flags").map_or(Ok(Flags::new()), flags)?,
        deps: n.get("dependencies").map_or(Ok(vec![]), names)?,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn example() -> Lock {
        let (h, c) = ("a".repeat(64), "1".repeat(40));
        Lock {
            state: Moment::parse("2018-05-01"),
            roots: vec!["b".into(), "split".into()],
            flags: [("split".to_string(), [("x".to_string(), true)].into())].into(),
            packages: vec![
                Locked { name: "b".into(), version: Version(vec![1, 10]), from: From::Github { repo: Repo { path: "a/b".into(), dir: "d".into() }, at: "v1".into(), commit: c, tree: "1".repeat(64) }, flags: Flags::new(), deps: vec!["split".into()] },
                Locked { name: "split".into(), version: Version(vec![0, 2]), from: From::Hackage { archive: h.clone(), cabal: h, revision: 3 }, flags: [("x".into(), true), ("y".into(), false)].into(), deps: vec![] },
            ],
            c_libs: vec![
                LockedC { name: "raylib".into(), version: None, how: How::Linker, pin: None },
                LockedC { name: "sqlite3".into(), version: Some("3.40".into()), how: How::PkgConfig, pin: None },
                LockedC { name: "x".into(), version: None, how: How::Built, pin: Some(Pin { repo: Repo { path: "a/x".into(), dir: String::new() }, at: "5.5".into(), commit: "2".repeat(40), tree: "3".repeat(64), modules: vec![Module { path: "deps/y".into(), repo: "b/y".into(), commit: "4".repeat(40) }] }) },
            ],
        }
    }

    #[test]
    fn reads_what_it_writes() {
        let l = example();
        let t = l.text();
        assert_eq!(Lock::parse(&t).unwrap(), l, "{t}");
        assert_eq!(Lock::parse(&Lock::default().text()).unwrap(), Lock::default());
        for (from, to, why) in [
            (&*"a".repeat(64), "../../x", "`checksum' is not a hash"),
            ("name = \"split\"", "name = \"../x\"", "bad package name"),
            ("version = 1\n", "version = 2\n", "2: written by another version"),
            ("ref = \"v1\"\n", "", "`ref' is missing"),
            ("\"linker\"", "\"magic\"", "bad source"),
            ("deps/y", "deps/../../y", "bad submodule"),
        ] {
            let e = Lock::parse(&t.replacen(from, to, 1)).unwrap_err();
            assert!(e.contains(why), "{e}");
        }
    }

    #[test]
    fn notices_changes() {
        let ok = "name = \"a\"\nindex-state = 2018-05-01\n[dependencies]\nsplit = \"^>=0.2\"\n\"github.com/a/b/d\" = \"v1\"\nbase = \">=4\"\n[flags]\nsplit = {x = true}\n";
        let fits = |s: String| example().fits(&Manifest::parse(Path::new("/p"), s).unwrap());
        assert_eq!(fits(ok.into()), Ok(()));
        // Another range that the locked version is in changes nothing.
        assert_eq!(fits(ok.replace("^>=0.2", "==0.2.*")), Ok(()));
        for (from, to, why) in [
            ("^>=0.2", "^>=0.3", "asks for split ^>=0.3, but the lockfile has 0.2"),
            ("\"v1\"", "\"v2\"", "github.com/a/b/d v2 is new"),
            ("split = \"^>=0.2\"\n", "", "split is not in"),
            ("x = true", "x = false", "flags"),
            ("\">=4\"", "\">=5\"", "base is new"),
            ("base =", "mtl =", "mtl is new"),
            ("05-01", "05-02", "`index-state' in shsc.toml has changed"),
            ("index-state = 2018-05-01\n", "", "`index-state' in shsc.toml has changed"),
        ] {
            let e = fits(ok.replacen(from, to, 1)).unwrap_err();
            assert!(e.contains(why), "{e}");
        }
    }
}
