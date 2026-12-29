//! The commands for packages, and what they change about compiling: with a
//! `shsc.mod` around, a program sees the packages that it lists.
use front::load;
use pkg::project::{self, Lock, Manifest, Require, Update};
use pkg::store::{self, Home};
use pkg::version::{Range, Version};
use pkg::{fetch, index::Index};
use std::cell::RefCell;
use std::path::{Path, PathBuf};
use std::rc::Rc;

pub const USAGE: &str = "
packages (shsc.mod lists what a project needs, shsc.lock the exact versions):
       shsc init [NAME]                 start a project here
       shsc get PACKAGE[@VERSION]...    add or change packages from Hackage or GitHub
       shsc get PACKAGE@none            remove one
       shsc get [-u]                    fetch everything; -u moves to newer versions
       shsc build [-o OUT] | run [ARGS] the project's main program
       shsc pkg list | why PACKAGE | modules PACKAGE | verify | update | clean";

type Res<T> = Result<T, String>;

pub fn command(args: &[&str]) -> Option<Res<()>> {
    Some(match args {
        ["init"] => init(None),
        ["init", name] => init(Some(name)),
        ["get", rest @ ..] => get(rest),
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
    store::write_file(&file, format!("name {name}\nversion 0.1.0\n").as_bytes())?;
    eprintln!("Made {}", file.display());
    Ok(())
}

fn get(args: &[&str]) -> Res<()> {
    let home = Home::find()?;
    let up = args.contains(&"-u");
    let names: Vec<&str> = args.iter().copied().filter(|a| *a != "-u").collect();
    if let Some(a) = names.iter().find(|a| a.starts_with('-')) {
        return Err(format!("unknown option `{a}'"));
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
                if !m.set(&r, None) {
                    return Err(format!("{} does not ask for it", project::FILE));
                }
            }
            Require::Github { repo, .. } => {
                let (_, at) = repo.commit(at.as_deref().filter(|a| *a != "latest"))?;
                m.set(&r, Some(Require::Github { repo: repo.clone(), at }));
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
                m.set(&r, Some(Require::Hackage { name: name.clone(), libs: libs.clone(), range }));
            }
        }
    }
    let how = if up { Update::All } else { Update::Only(&only) };
    let mut lock = project::resolve(&home, &m, old.as_ref(), how)?;
    for name in &open {
        let v = &lock.packages.iter().find(|l| l.name == *name).unwrap().version;
        let range = Range::Major(v.clone());
        let r = Require::Hackage { name: name.clone(), libs: vec![String::new()], range };
        m.set(&r.clone(), Some(r));
    }
    lock.set_key(&m);
    let was = old.unwrap_or_default().packages;
    let label = |l: &project::Locked| match &l.from {
        project::From::Github { commit, .. } => format!("{} ({})", l.version, &commit[..12]),
        _ => l.version.to_string(),
    };
    for l in &lock.packages {
        match was.iter().find(|w| w.name == l.name).map(label) {
            None => println!("+ {} {}", l.name, label(l)),
            Some(w) if w != label(l) => println!("~ {} {w} -> {}", l.name, label(l)),
            _ => {}
        }
    }
    for w in was.iter().filter(|w| !lock.packages.iter().any(|l| l.name == w.name)) {
        println!("- {} {}", w.name, w.version);
    }
    m.save()?;
    lock.save(&m.dir)?;
    for u in project::units(&home, &m, &lock)? {
        for w in u.warnings {
            eprintln!("note: {} {w}, so it may not compile", u.name);
        }
    }
    Ok(())
}

fn list() -> Res<()> {
    let m = manifest()?;
    let home = Home::find()?;
    let lock = project::lock(&home, &m)?;
    for l in &lock.packages {
        println!("{} {}  {}", l.name, l.version, project::entry(&home, l)?.dir.display());
    }
    Ok(())
}

fn why(name: &str) -> Res<()> {
    let m = manifest()?;
    let home = Home::find()?;
    let who = project::who_needs(&home, &m, &project::lock(&home, &m)?, name)?;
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
    let us = project::units(&home, &m, &project::lock(&home, &m)?)?;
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
    pub fn around(path: &Path) -> Res<Option<Project>> {
        let dir = if path.is_dir() { path } else { path.parent().filter(|p| !p.as_os_str().is_empty()).unwrap_or(Path::new(".")) };
        if !dir.is_dir() {
            return Ok(None);
        }
        let Some(m) = Manifest::find(dir)? else { return Ok(None) };
        let home = Home::find()?;
        let lock = project::lock(&home, &m)?;
        let units: Vec<load::Unit> = project::units(&home, &m, &lock)?.into_iter().map(unit).collect();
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

    fn cache(&self, main: &Path, extra: &[PathBuf], lib: &Path) -> Res<PathBuf> {
        let exe = std::env::current_exe().map_err(|e| e.to_string())?;
        let me = std::fs::metadata(&exe).map_err(|e| store::io(&exe, e))?;
        let key = format!("{exe:?} {} {:?} {:?}\n{main:?}\n{extra:?}\n{lib:?}\n{}", me.len(), me.modified(), env!("CARGO_PKG_VERSION"), self.plan);
        Ok(self.home.dir.join("build").join(fetch::sha256(key.as_bytes())))
    }

    /// Copies the program from an earlier build to `out`, if nothing changed that
    /// went into it.
    pub fn reuse(&self, main: &Path, extra: &[PathBuf], lib: &Path, out: &Path) -> bool {
        let go = || -> Option<()> {
            let c = self.cache(main, extra, lib).ok()?;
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
    pub fn keep(&self, main: &Path, extra: &[PathBuf], lib: &Path, out: &Path, inputs: &Inputs) {
        let go = || -> Res<()> {
            let c = self.cache(main, extra, lib)?;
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
/// have files changed under it, so this only uses what `shsc get` has fetched.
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
