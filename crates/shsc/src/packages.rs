//! The commands for packages, and what they change about compiling: with a
//! `shsc.yaml` around, a program sees the packages that it lists.
use front::load;
use pkg::project::{self, Lock, Manifest, Require, Settled, Update};
use pkg::store::{self, Home};
use pkg::version::{Range, Version};
use pkg::{fetch, index::Index};
use std::cell::RefCell;
use std::path::{Path, PathBuf};
use std::rc::Rc;

pub const USAGE: &str = "
projects (shsc.yaml says what a project is and needs, shsc.lock the exact versions):
       shsc init [NAME]                 start a project here
       shsc install                     fetch the packages in shsc.lock; without one, or if it
                                        does not fit shsc.yaml, choose versions and write it
       shsc install --locked            only what is in shsc.lock, or fail
       shsc install --update            ignore shsc.lock and take the newest that shsc.yaml allows
       shsc install PACKAGE[@VERSION]...   add or change packages from Hackage or GitHub
       shsc install PACKAGE@none        remove one
       shsc build [--bin NAME] [--release] [--locked] [-o OUT]
       shsc run [--bin NAME] [--release] [--locked] [ARGS]
       shsc pkg list | why PACKAGE | modules PACKAGE | verify | update | clean";

type Res<T> = Result<T, String>;

pub fn command(args: &[&str]) -> Option<Res<()>> {
    Some(match args {
        ["init"] => init(None),
        ["init", name] => init(Some(name)),
        ["install", rest @ ..] => install(rest),
        ["get", ..] => Err("`shsc get' is now `shsc install', with the same packages behind it".into()),
        ["pkg", "list"] => list(),
        ["pkg", "why", name] => why(name),
        ["pkg", "modules", name] => modules(name),
        ["pkg", "verify"] => verify(),
        ["pkg", "update"] => Home::find().and_then(|h| Index::update(&h)),
        ["pkg", "clean"] => clean(),
        _ => return None,
    })
}

fn here() -> Res<PathBuf> {
    std::env::current_dir().map_err(|e| e.to_string())
}

fn manifest() -> Res<Manifest> {
    Manifest::find(&here()?)?.ok_or_else(|| format!("there is no {} here or above; `shsc init' makes one", project::FILE))
}

fn init(name: Option<&str>) -> Res<()> {
    let dir = here()?;
    let file = dir.join(project::FILE);
    if file.exists() {
        return Err(format!("{} exists already", file.display()));
    }
    let base = dir.file_name().map(|n| n.to_string_lossy().into_owned()).unwrap_or_default();
    let name = match name {
        Some(n) if !project::package_name(n) => return Err(format!("`{n}' cannot be the name of a package")),
        Some(n) => n.to_string(),
        // Words of only digits are not allowed, so they join the word before.
        None => {
            let t: String = base.chars().map(|c| if c.is_ascii_alphanumeric() { c } else { '-' }).collect();
            let mut out = String::new();
            for w in t.split('-').filter(|w| !w.is_empty()) {
                if w.bytes().any(|c| c.is_ascii_alphabetic()) && !out.is_empty() {
                    out.push('-');
                }
                out.push_str(w);
            }
            if project::package_name(&out) { out } else { "main".into() }
        }
    };
    store::write_file(&file, format!("name: {name}\nversion: 0.1.0\n").as_bytes())?;
    eprintln!("Made {}", file.display());
    Ok(())
}

/// The packages of a project, fetched. Says when the lockfile had to change.
fn settle(home: &Home, m: &Manifest, locked: bool) -> Res<Settled> {
    let s = project::settle(home, m, locked)?;
    if let Some((old, why)) = &s.was {
        let how = if old.is_some() { "changed" } else { "wrote" };
        eprintln!("note: {how} {}, because {why}", project::LOCK);
        changes(old.as_ref(), &s.lock).iter().for_each(|c| eprintln!("{c}"));
    }
    Ok(s)
}

fn changes(old: Option<&Lock>, new: &Lock) -> Vec<String> {
    let label = |l: &project::Locked| match &l.from {
        project::From::Github { commit, .. } => format!("{} ({})", l.version, &commit[..12]),
        _ => l.version.to_string(),
    };
    let was = old.map_or(&[][..], |l| &l.packages);
    let mut out = Vec::new();
    for l in &new.packages {
        match was.iter().find(|w| w.name == l.name).map(label) {
            None => out.push(format!("+ {} {}", l.name, label(l))),
            Some(w) if w != label(l) => out.push(format!("~ {} {w} -> {}", l.name, label(l))),
            _ => {}
        }
    }
    let gone = was.iter().filter(|w| !new.packages.iter().any(|l| l.name == w.name));
    out.extend(gone.map(|w| format!("- {} {}", w.name, w.version)));
    out
}

fn install(args: &[&str]) -> Res<()> {
    let (options, names): (Vec<&str>, Vec<&str>) = args.iter().partition(|a| a.starts_with('-'));
    if let Some(a) = options.iter().find(|a| !["--locked", "--update", "-u"].contains(a)) {
        return Err(format!("unknown option `{a}'"));
    }
    let locked = options.contains(&"--locked");
    let up = options.iter().any(|a| *a != "--locked");
    if locked && up {
        return Err("--locked keeps shsc.lock as it is and --update makes it again; choose one".into());
    }
    if locked && !names.is_empty() {
        return Err("--locked keeps shsc.lock as it is, so no packages can be added or changed with it".into());
    }
    let home = Home::find()?;
    if !up && names.is_empty() {
        let s = settle(&home, &manifest()?, locked)?;
        return done(&s.lock, &s.units);
    }
    let targets = names.iter().map(|n| project::target(n)).collect::<Res<Vec<_>>>()?;
    let mut m = match Manifest::find(&here()?)? {
        Some(m) => m,
        None if names.is_empty() => return manifest().map(|_| ()),
        None => {
            init(None)?;
            manifest()?
        }
    };
    let old = Lock::read(&m.dir)?;
    // Without a range of their own, new packages get one when their version is known.
    let mut open = Vec::new();
    let mut only = Vec::new();
    for (r, at) in targets {
        let gone = at.as_deref() == Some("none");
        match &r {
            _ if gone => {
                if !m.set(&r, None)? {
                    return Err(format!("{} does not ask for it", project::FILE));
                }
            }
            Require::Github { repo, .. } => {
                let (_, at) = repo.commit(at.as_deref().filter(|a| *a != "latest"))?;
                m.set(&r, Some(Require::Github { repo: repo.clone(), at }))?;
                // Asking again for a branch means its newest commit.
                let same = |l: &&project::Locked| matches!(&l.from, project::From::Github { repo: x, .. } if x == repo);
                only.extend(old.iter().flat_map(|l| &l.packages).find(same).map(|l| l.name.clone()));
            }
            Require::Hackage { name, libs, .. } => {
                if let (Some(v), None) = (project::builtin(name), &at) {
                    eprintln!("{name} {v} comes with shsc; there is nothing to fetch");
                    continue;
                }
                only.push(name.clone());
                let range = match at.as_deref() {
                    None | Some("latest") => {
                        open.push(name.clone());
                        Range::Any
                    }
                    Some(v) => match Version::parse(v) {
                        Some(v) => Range::Eq(v),
                        None => Range::parse(v)?,
                    },
                };
                m.set(&r, Some(Require::Hackage { name: name.clone(), libs: libs.clone(), range }))?;
            }
        }
    }
    let how = if up { Update::All } else { Update::Only(&only) };
    let lock = project::resolve(&home, &m, old.as_ref(), how)?;
    for name in &open {
        let v = &lock.packages.iter().find(|l| l.name == *name).unwrap().version;
        let range = Range::Major(v.clone());
        let r = Require::Hackage { name: name.clone(), libs: vec![String::new()], range };
        m.set(&r.clone(), Some(r))?;
    }
    changes(old.as_ref(), &lock).iter().for_each(|c| println!("{c}"));
    m.save()?;
    lock.save(&m.dir)?;
    done(&lock, &project::units(&home, &m, &lock)?)
}

fn done(lock: &Lock, units: &[project::Unit]) -> Res<()> {
    for u in units {
        u.warnings.iter().for_each(|w| eprintln!("note: {} {w}, so it may not compile", u.name));
    }
    match lock.packages.len() {
        0 => println!("Nothing to install: {} asks for no packages", project::FILE),
        1 => println!("1 package installed"),
        n => println!("{n} packages installed"),
    }
    Ok(())
}

fn list() -> Res<()> {
    let m = manifest()?;
    let home = Home::find()?;
    let lock = settle(&home, &m, false)?.lock;
    for l in &lock.packages {
        println!("{} {}  {}", l.name, l.version, project::entry(&home, l)?.dir.display());
    }
    Ok(())
}

fn why(name: &str) -> Res<()> {
    let m = manifest()?;
    let home = Home::find()?;
    let who = project::who_needs(&m, &settle(&home, &m, false)?.units, name);
    if who.is_empty() {
        return Err(format!("nothing here needs {name}"));
    }
    who.iter().for_each(|w| println!("{w}"));
    Ok(())
}

/// What a program can import from a package.
fn modules(name: &str) -> Res<()> {
    let m = manifest()?;
    let home = Home::find()?;
    let us = settle(&home, &m, false)?.units;
    let u = us.iter().skip(1).find(|u| u.name.rsplit_once('-').is_some_and(|x| x.0 == name));
    let u = u.ok_or_else(|| format!("nothing here needs {name}"))?;
    let mut ms: Vec<&String> = u.exposed.iter().flatten().chain(u.reexported.iter().map(|r| &r.0)).collect();
    ms.sort();
    ms.iter().for_each(|m| println!("{m}"));
    Ok(())
}

/// Hashes the whole store again.
fn verify() -> Res<()> {
    let bad = Home::find()?.verify()?;
    if bad.1.is_empty() {
        println!("{} packages, all as they were fetched", bad.0);
        return Ok(());
    }
    Err(format!("changed since they were fetched; delete these directories to fetch them again:\n{}", bad.1.join("\n")))
}

fn clean() -> Res<()> {
    let home = Home::find()?;
    for d in ["build", "store", "archives", "cabal"] {
        let d = home.dir.join(d);
        if d.exists() {
            std::fs::remove_dir_all(&d).map_err(|e| store::io(&d, e))?;
        }
    }
    println!("Removed all packages and compiled programs from {}", home.dir.display());
    Ok(())
}

// ----- compiling -----

/// A project that is being compiled.
pub struct Project {
    pub m: Manifest,
    home: Home,
    units: Vec<load::Unit>,
    plan: String,
}

impl Project {
    /// The project around a source file or directory, if there is one.
    pub fn around(path: &Path, locked: bool) -> Res<Option<Project>> {
        let dir = if path.is_dir() { path } else { path.parent().filter(|p| !p.as_os_str().is_empty()).unwrap_or(Path::new(".")) };
        if !dir.is_dir() {
            return Ok(None);
        }
        let Some(m) = Manifest::find(dir)? else { return Ok(None) };
        let home = Home::find()?;
        let units: Vec<load::Unit> = settle(&home, &m, locked)?.units.into_iter().map(unit).collect();
        let plan = format!("{units:?}");
        Ok(Some(Project { m, home, units, plan }))
    }

    pub fn units(&self, main: &Path, extra: &[PathBuf]) -> Vec<load::Unit> {
        let mut us = self.units.clone();
        let mut dirs: Vec<PathBuf> = main.parent().map(Path::to_path_buf).into_iter().chain(extra.iter().cloned()).collect();
        dirs.append(&mut us[0].dirs);
        us[0].dirs = dirs;
        us
    }

    fn cache(&self, main: &Path, extra: &[PathBuf], lib: &Path, optimize: bool) -> Res<PathBuf> {
        let exe = std::env::current_exe().map_err(|e| e.to_string())?;
        let me = std::fs::metadata(&exe).map_err(|e| store::io(&exe, e))?;
        let key = format!("{exe:?} {} {:?} {:?}\n{main:?}\n{extra:?}\n{lib:?}\n{optimize}\n{}", me.len(), me.modified(), env!("CARGO_PKG_VERSION"), self.plan);
        Ok(self.home.dir.join("build").join(fetch::sha256(key.as_bytes())))
    }

    /// Copies the program from an earlier build to `out`, if nothing changed that
    /// went into it.
    pub fn reuse(&self, main: &Path, extra: &[PathBuf], lib: &Path, optimize: bool, out: &Path) -> bool {
        let go = || -> Option<()> {
            let c = self.cache(main, extra, lib, optimize).ok()?;
            let list = std::fs::read_to_string(c.with_extension("in")).ok()?;
            let mut lines = list.lines();
            let exe = lines.next()?;
            for l in lines {
                let (hash, file) = l.split_once(' ')?;
                let now = std::fs::read(file).ok().map(|b| fetch::sha256(&b));
                if now.as_deref().unwrap_or("-") != hash {
                    return None;
                }
            }
            let b = std::fs::read(c.with_extension("exe")).ok()?;
            if fetch::sha256(&b) != exe {
                return None;
            }
            let _ = std::fs::File::options().append(true).open(c.with_extension("in")).and_then(|f| f.set_modified(std::time::SystemTime::now()));
            program_file(out, &b).ok()
        };
        go().is_some()
    }

    /// Remembers a finished build.
    pub fn keep(&self, main: &Path, extra: &[PathBuf], lib: &Path, optimize: bool, out: &Path, inputs: &Inputs) {
        let go = || -> Res<()> {
            let c = self.cache(main, extra, lib, optimize)?;
            let b = std::fs::read(out).map_err(|e| store::io(out, e))?;
            // Files in the store never change; their directory is part of the key.
            let store = self.home.dir.join("store");
            let mut list = fetch::sha256(&b) + "\n";
            for (p, h) in inputs.borrow().iter().filter(|i| !i.0.starts_with(&store)) {
                let p = std::path::absolute(p).map_err(|e| store::io(p, e))?;
                list.push_str(&format!("{} {}\n", h.as_deref().unwrap_or("-"), p.display()));
            }
            store::write_file(&c.with_extension("exe"), &b)?;
            store::write_file(&c.with_extension("in"), list.as_bytes())?;
            self.home.trim_builds();
            Ok(())
        };
        // A full disk must not fail a build that has worked.
        let _ = go();
    }
}

/// Writes a program so that a running copy of it does not get in the way.
fn program_file(out: &Path, b: &[u8]) -> Res<()> {
    use std::os::unix::fs::PermissionsExt;
    let t = store::temp(out.parent().filter(|p| !p.as_os_str().is_empty()).unwrap_or(Path::new(".")), "exe");
    let r = std::fs::write(&t, b)
        .and_then(|()| std::fs::set_permissions(&t, std::fs::Permissions::from_mode(0o755)))
        .and_then(|()| std::fs::rename(&t, out));
    if r.is_err() {
        let _ = std::fs::remove_file(&t);
    }
    r.map_err(|e| store::io(out, e))
}

/// Files that went into a build with their hashes, and those that were missing.
pub type Inputs = Rc<RefCell<Vec<(PathBuf, Option<String>)>>>;

pub fn watch(inputs: &Inputs) -> load::Watch {
    let inputs = inputs.clone();
    Box::new(move |p, b| inputs.borrow_mut().push((p.to_path_buf(), b.map(fetch::sha256))))
}

/// The units of the project in `dir`. An editor must not wait for the network or
/// have files changed under it, so this only uses what `shsc install` has fetched.
pub fn for_editor(dir: &Path) -> Res<Vec<load::Unit>> {
    let (m, home) = (Manifest::read(dir)?, Home::find()?);
    let lock = project::ready(&home, &m)?;
    Ok(project::units(&home, &m, &lock)?.into_iter().map(unit).collect())
}

fn unit(u: project::Unit) -> load::Unit {
    load::Unit {
        name: u.name,
        dirs: u.dirs,
        exposed: u.exposed,
        reexported: u.reexported,
        deps: u.deps,
        exts: u.extensions,
        macros: u.macros,
        includes: u.includes,
        generated: u.generated,
        hidden: u.hidden,
    }
}
