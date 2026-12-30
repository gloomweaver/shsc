//! The commands for packages, and what they change about compiling: with a
//! `shsc.toml` around, a program sees the packages that it lists.
use crate::{init, single};
use front::load;
use pkg::cbuild;
use pkg::clib::{self, CLib, How, Origin};
use pkg::ctools::Tool;
use pkg::github::Repo;
use pkg::project::{self, Lock, LockedC, Manifest, Require, Settled, Update};
use pkg::store::{self, Home};
use pkg::version::{Range, Version};
use pkg::{fetch, index::Index};
use std::cell::RefCell;
use std::path::{Path, PathBuf};
use std::rc::Rc;

pub const USAGE: &str = "
projects (shsc.toml says what a project is and needs, shsc.lock the exact versions):
       shsc init [FOLDER]               start a project here, or in a new folder
       shsc install                     fetch the packages in shsc.lock; without one, or if it
                                        does not fit shsc.toml, choose versions and write it
       shsc install --locked            only what is in shsc.lock, or fail
       shsc install --update            ignore shsc.lock and take the newest that shsc.toml allows
       shsc install PACKAGE[@VERSION]...   add or change packages from Hackage or GitHub
       shsc install PACKAGE@none        remove one
       shsc link LIB[@RANGE]...         use a C library, for `import C \"x.h\" as X'
       shsc link [LIB] --cflags FLAGS --libs FLAGS   say where it is
       shsc link FILE.c... | FOLDER | github.com/USER/REPO[@REF]   build it from source
           [--build cmake|meson|autotools|make|files] [-DOPTION=VALUE for cmake and meson]
           [--configure \"OPTION ...\"] [--make \"TARGET VAR=VALUE ...\"] [--command COMMAND]...
           [--library FILE.a] [--include FOLDER] [--sources \"FILE.c ...\"]
       shsc link | shsc unlink LIB...   show what is linked; remove some
       shsc build [--bin NAME] [--release] [--locked] [-o OUT]
       shsc run [--bin NAME] [--release] [--locked] [ARGS]
       shsc pkg list | why PACKAGE | modules PACKAGE | verify | update | clean";

type Res<T> = Result<T, String>;

pub fn command(args: &[&str]) -> Option<Res<()>> {
    Some(match args {
        ["init"] => init::command(None),
        ["init", folder] => init::command(Some(folder)),
        ["install", rest @ ..] => install(rest),
        ["get", ..] => Err("`shsc get' is now `shsc install', with the same packages behind it".into()),
        ["link", rest @ ..] => link(rest),
        ["unlink", rest @ ..] => unlink(rest),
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
    let was = old.map_or(&[][..], |l| &l.c_libs);
    for l in &new.c_libs {
        match was.iter().find(|w| w.name == l.name).map(|w| w.version()) {
            None => out.push(format!("+ C library {} {}", l.name, l.version())),
            Some(w) if w != l.version() => out.push(format!("~ C library {} {w} -> {}", l.name, l.version())),
            _ => {}
        }
    }
    let gone = was.iter().filter(|w| !new.c_libs.iter().any(|l| l.name == w.name));
    out.extend(gone.map(|w| format!("- C library {} {}", w.name, w.version())));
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
        let m = manifest()?;
        let s = settle(&home, &m, locked)?;
        return done(&home, &m, &s.lock, &s.units);
    }
    let targets = names.iter().map(|n| folder(n).unwrap_or_else(|| project::target(n))).collect::<Res<Vec<_>>>()?;
    let mut m = match Manifest::find(&here()?)? {
        Some(m) => m,
        None if names.is_empty() => return manifest().map(|_| ()),
        None => {
            init::make(&here()?, false)?;
            let m = manifest()?;
            eprintln!("Made {}", m.dir.join(project::FILE).display());
            m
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
            Require::Path { name, path } => {
                let path = relative(Path::new(path), &m.dir);
                only.push(name.clone());
                m.set(&r, Some(Require::Path { name: name.clone(), path }))?;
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
    done(&home, &m, &lock, &project::units(&home, &m, &lock)?)
}

/// A package in a folder, given as `../core`. The path is the whole one.
fn folder(s: &str) -> Option<Res<(Require, Option<String>)>> {
    if !s.contains('/') && s != ".." || !Path::new(s).is_dir() {
        return None;
    }
    let p = std::fs::canonicalize(s).ok()?;
    Some(project::name_in(&p, s).map(|name| (Require::Path { name, path: p.display().to_string() }, None)))
}

/// The C libraries of the project and of the packages in folders that it uses, with
/// the folder that each is described in. Packages from elsewhere get no say.
fn links(m: &Manifest, lock: &Lock) -> Vec<(PathBuf, CLib)> {
    let mut out: Vec<(PathBuf, CLib)> = m.links.iter().map(|l| (m.dir.clone(), l.clone())).collect();
    for l in &lock.packages {
        let project::From::Path(p) = &l.from else { continue };
        let dir = m.dir.join(p);
        let Ok(inner) = Manifest::read(&dir) else { continue };
        for l in inner.links {
            // A repository has to be pinned in this project's lockfile.
            if !matches!(l.origin, Origin::Github { .. }) && !out.iter().any(|x| x.1.name == l.name) {
                out.push((dir.clone(), l));
            }
        }
    }
    out
}

/// Finds all C libraries of the project, builds those that come as source, and says
/// where they are not as locked.
fn c_libs(home: &Home, m: &Manifest, lock: &Lock) -> Res<clib::Found> {
    let (mut all, mut lost) = (clib::Found::default(), Vec::new());
    for (dir, l) in &links(m, lock) {
        let locked = lock.c_lib(l);
        match cbuild::find(home, dir, l, locked.and_then(|x| x.pin.as_ref()), true) {
            Ok(f) => {
                let note = locked.filter(|x| x.pin.is_none()).and_then(|x| x.differs(&f));
                note.iter().for_each(|n| eprintln!("note: {n}"));
                all.cflags.extend(f.cflags);
                all.libs.extend(f.libs);
                all.files.extend(f.files);
            }
            Err(e) => lost.push(e),
        }
    }
    if lost.is_empty() { Ok(all) } else { Err(lost.join("\n")) }
}

/// Installing cannot bring C libraries of the system, but says which ones are missing.
fn done(home: &Home, m: &Manifest, lock: &Lock, units: &[project::Unit]) -> Res<()> {
    unlinked(&links(m, lock), units).iter().for_each(|w| eprintln!("note: {w}"));
    for u in units {
        u.warnings.iter().for_each(|w| eprintln!("note: {} {w}, so it may not compile", u.name));
    }
    match lock.packages.len() {
        0 if m.links.is_empty() => println!("Nothing to install: {} asks for no packages", project::FILE),
        0 => {}
        1 => println!("1 package installed"),
        n => println!("{n} packages installed"),
    }
    c_libs(home, m, lock).map(|_| ())
}

/// What `shsc link` was asked for: a repository, a folder, or a name. C files are
/// collected by the caller, as they make one library together.
fn asked(name: &str, dir: &Path, old: &[CLib]) -> Res<CLib> {
    let mut l = CLib::default();
    if name.contains("github.com/") {
        let (url, at) = name.rsplit_once('@').map_or((name, None), |(u, a)| (u, Some(a.to_string())));
        let (repo, inner) = Repo::parse(url)?;
        l.name = project::repo_name(&repo);
        let at = at.or(inner).filter(|a| a != "latest");
        let at = repo.commit(at.as_deref())?.1;
        l.origin = Origin::Github { repo, at };
        return Ok(l);
    }
    if name.contains('/') || name == "." || name == ".." {
        let p = std::fs::canonicalize(name).map_err(|e| store::io(Path::new(name), e))?;
        l.name = plain(&p.file_name().unwrap_or_default().to_string_lossy());
        l.origin = Origin::Path(relative(&p, dir));
        return Ok(l);
    }
    // A range stays until another one is given.
    match name.split_once('@') {
        Some((n, r)) => (l.name, l.range) = (n.into(), clib::range(r)?),
        None => {
            l.name = name.into();
            l.range = old.iter().find(|x| x.name == l.name).map(|x| x.range.clone()).unwrap_or_default();
        }
    }
    Ok(l)
}

/// The name of a library for that of a file or folder.
fn plain(s: &str) -> String {
    let s: String = s.chars().map(|c| if c.is_ascii_alphanumeric() || "_-+.".contains(c) { c } else { '-' }).collect();
    s.trim_start_matches(['-', '+', '.']).into()
}

/// The way from `dir` to `p`, both without links.
fn relative(p: &Path, dir: &Path) -> String {
    let up = dir.ancestors().position(|d| p.starts_with(d)).unwrap_or(0);
    let base = dir.ancestors().nth(up).unwrap_or(dir);
    let mut out = "../".repeat(up);
    out += &p.strip_prefix(base).unwrap_or(p).to_string_lossy();
    if out.is_empty() { ".".into() } else { out.trim_end_matches('/').into() }
}

/// Adds C libraries to the project, once they are found or built.
fn link(args: &[&str]) -> Res<()> {
    let (mut names, mut custom, mut given, mut defines) = (Vec::new(), CLib::default(), false, Vec::new());
    let mut it = args.iter();
    while let Some(a) = it.next() {
        let (key, value) = match a.strip_prefix("-D") {
            Some("") => ("-D", None),
            Some(o) => ("-D", Some(o)),
            None => a.split_once('=').filter(|x| x.0.starts_with("--")).map_or((*a, None), |(k, v)| (k, Some(v))),
        };
        if !["--cflags", "--libs", "--sources", "--build", "--configure", "--make", "--command", "--library", "--include", "-D"].contains(&key) {
            if a.starts_with('-') {
                return Err(format!("unknown option `{a}'; put flags in --cflags or --libs"));
            }
            names.push(*a);
            continue;
        }
        given = true;
        let v = value.or_else(|| it.next().copied()).ok_or_else(|| format!("{key} needs a value"))?;
        match key {
            "--cflags" => custom.cflags.extend(clib::words(v)?),
            "--libs" => custom.libs.extend(clib::words(v)?),
            "--sources" => custom.sources.extend(clib::words(v)?),
            "--build" => custom.build = v.into(),
            "--configure" => custom.configure.extend(clib::words(v)?),
            "--make" => custom.make.extend(clib::words(v)?),
            "--command" => custom.commands.push(v.into()),
            "--library" => custom.library.extend(clib::words(v)?),
            "--include" => custom.include.extend(clib::words(v)?),
            _ => {
                let (k, v) = v.split_once('=').ok_or_else(|| format!("write -D{v}=VALUE"))?;
                defines.push((k.to_string(), v.to_string()));
            }
        }
    }
    let home = Home::find()?;
    let old = Manifest::find(&here()?)?;
    let dir = old.as_ref().map_or_else(|| std::fs::canonicalize(here()?).map_err(|e| e.to_string()), |m| Ok(m.dir.clone()))?;
    let known = old.as_ref().map_or(&[][..], |m| &m.links);
    // C files that are given together belong together.
    let (files, names): (Vec<&str>, Vec<&str>) = names.into_iter().partition(|n| cbuild::source(Path::new(n)) && !n.contains("github.com/"));
    let mut libs = names.iter().map(|n| asked(n, &dir, known)).collect::<Res<Vec<_>>>()?;
    if let Some(f) = files.first() {
        let mut l = CLib { origin: Origin::Path(String::new()), ..CLib::default() };
        for f in &files {
            let p = std::fs::canonicalize(f).map_err(|e| store::io(Path::new(f), e))?;
            l.sources.push(relative(&p, &dir));
        }
        let one = |p: Option<&std::ffi::OsStr>| plain(&p.unwrap_or_default().to_string_lossy());
        let first = dir.join(&l.sources[0]);
        let folder = first.parent().filter(|d| *d != dir);
        l.name = if files.len() == 1 { one(Path::new(f).file_stem()) } else { one(folder.map_or(first.file_stem(), Path::file_name)) };
        libs.push(l);
    }
    if given {
        if libs.is_empty() {
            let name = custom.libs.iter().find_map(|l| l.strip_prefix("-l").filter(|n| clib::valid_name(n)));
            libs.push(CLib { name: name.ok_or("name the library: shsc link NAME --cflags ... --libs ...")?.into(), ..CLib::default() });
        }
        let [l] = &mut libs[..] else { return Err("options are for one library at a time".into()) };
        let built = !defines.is_empty() || !CLib { cflags: vec![], libs: vec![], ..custom.clone() }.plain();
        if l.origin == Origin::System && built {
            return Err("only --cflags and --libs are for a library of the system; the others are for a folder or a repository, such as `shsc link ./FOLDER'".into());
        }
        let sources = [std::mem::take(&mut l.sources), std::mem::take(&mut custom.sources)].concat();
        *l = CLib { name: std::mem::take(&mut l.name), range: std::mem::take(&mut l.range), origin: std::mem::take(&mut l.origin), sources, ..custom };
    }
    if libs.is_empty() {
        let m = manifest()?;
        let lock = Lock::read(&m.dir)?.unwrap_or_default();
        for l in &m.links {
            match cbuild::find(&home, &m.dir, l, lock.c_lib(l).and_then(|x| x.pin.as_ref()), false) {
                Ok(f) => println!("{}", linked(l, &f)),
                Err(e) => println!("{}  {e}", l.name),
            }
        }
        return Ok(());
    }
    // All of them have to work before the file changes.
    let (mut found, mut now) = (Vec::new(), Vec::new());
    for l in &mut libs {
        l.check()?;
        let locked = match l.origin {
            Origin::Github { .. } => Some(project::lock_c(&home, &dir, l)?),
            _ => None,
        };
        let pin = locked.as_ref().and_then(|x| x.pin.as_ref());
        if !defines.is_empty() {
            match l.tool().or_else(|| cbuild::tool(&home, &dir, l, pin)) {
                // `-DX:BOOL=ON` is the same option.
                Some(Tool::Cmake) => l.cmake = defines.iter().map(|(k, v)| (k.split(':').next().unwrap().into(), v.clone())).collect(),
                Some(Tool::Meson) => l.meson = defines.clone(),
                _ => return Err(format!("-D is for cmake and meson, and {} is not built with them; there are --configure, --make and --cflags", l.name)),
            }
            l.check()?;
        }
        let f = cbuild::find(&home, &dir, l, pin, true)?;
        if l.origin == Origin::System {
            now.push(LockedC::new(l, &f));
        }
        now.extend(locked);
        found.push(f);
    }
    let mut m = match old {
        Some(m) => m,
        None => {
            init::make(&here()?, false)?;
            let m = manifest()?;
            eprintln!("Made {}", m.dir.join(project::FILE).display());
            m
        }
    };
    for (l, f) in libs.into_iter().zip(found) {
        println!("Linked {}", linked(&l, &f));
        m.set_link(&l.name.clone(), Some(l))?;
    }
    m.save()?;
    lock_c(&m, now)
}

fn linked(l: &CLib, f: &clib::Found) -> String {
    let own = match &l.origin {
        Origin::System => None,
        Origin::Github { repo, at } => Some(format!("{} {at}", repo.url())),
        Origin::Path(p) if !l.sources.is_empty() => Some(l.sources.iter().map(|s| Path::new(p).join(s).display().to_string()).collect::<Vec<_>>().join(" ")),
        Origin::Path(p) => Some(p.clone()),
    };
    if let Some(o) = own {
        return format!("{}, built from {o}", l.name);
    }
    let how = match f.how {
        How::Flags | How::Built => "flags given by hand",
        How::PkgConfig => "pkg-config",
        How::Linker => "found by the linker",
    };
    let v = f.version.as_ref().map(|v| format!(" {v}")).unwrap_or_default();
    format!("{}{v} with {} ({how})", l.name, [&f.cflags[..], &f.libs].concat().join(" "))
}

/// Brings the C libraries in the lockfile up to date with the project. Without a
/// lockfile, a project that has packages gets one when they are installed.
fn lock_c(m: &Manifest, now: Vec<LockedC>) -> Res<()> {
    let old = Lock::read(&m.dir)?;
    if old.is_none() && !m.requires.is_empty() {
        return Ok(());
    }
    let mut lock = old.clone().unwrap_or_default();
    let kept: Vec<LockedC> = m.links.iter().filter_map(|l| old.as_ref()?.c_lib(l).cloned()).collect();
    lock.c_libs = kept.into_iter().filter(|l| !now.iter().any(|x| x.name == l.name)).collect();
    lock.c_libs.extend(now);
    lock.c_libs.sort_by(|a, b| a.name.cmp(&b.name));
    if old.unwrap_or_default() == lock { Ok(()) } else { lock.save(&m.dir) }
}

fn unlink(names: &[&str]) -> Res<()> {
    let mut m = manifest()?;
    if names.is_empty() {
        return Err("name a library".into());
    }
    for n in names {
        let is = |l: &&CLib| matches!(&l.origin, Origin::Github { repo, .. } if Repo::parse(n).is_ok_and(|r| r.0 == *repo));
        let name = m.links.iter().find(is).map_or(n.to_string(), |l| l.name.clone());
        if !m.set_link(&name, None)? {
            return Err(format!("{} does not link `{n}'", project::FILE));
        }
    }
    m.save()?;
    lock_c(&m, Vec::new())?;
    names.iter().for_each(|n| println!("Unlinked {n}"));
    Ok(())
}

/// C libraries that packages ask for and the project does not link. They are only
/// named: what goes to the linker is for the project to say.
fn unlinked(links: &[(PathBuf, CLib)], us: &[project::Unit]) -> Vec<String> {
    let mut out: Vec<String> = Vec::new();
    for u in us {
        for l in u.c_libs.iter().filter(|l| !clib::always(l) && !links.iter().any(|(_, x)| x.name.eq_ignore_ascii_case(l) || matches!(&x.origin, Origin::Github { repo, .. } if l.split('@').next() == Some(&repo.url())))) {
            out.push(format!("{} needs the C library {l}; add it with `shsc link {l}'", u.name));
        }
    }
    out.sort();
    out.dedup();
    out
}

fn list() -> Res<()> {
    let m = manifest()?;
    let home = Home::find()?;
    let lock = settle(&home, &m, false)?.lock;
    for l in &lock.packages {
        println!("{} {}  {}", l.name, l.version, project::entry(&home, &m.dir, l)?.dir.display());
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
    for d in ["build", "checked", "c", "store", "archives", "cabal"] {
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
    pub units: Vec<load::Unit>,
    plan: String,
    /// For when the linker misses something.
    pub unlinked: Vec<String>,
    /// What shsc cannot do for a package, by its name.
    pub warnings: Vec<(String, String)>,
    lock: Lock,
    c_libs: std::cell::OnceCell<Res<clib::Found>>,
}

impl Project {
    /// The project around a source file or directory, if there is one.
    pub fn around(path: &Path, locked: bool) -> Res<Option<Project>> {
        let dir = if path.is_dir() { path } else { path.parent().filter(|p| !p.as_os_str().is_empty()).unwrap_or(Path::new(".")) };
        if !dir.is_dir() {
            return Ok(None);
        }
        Manifest::find(dir)?.map(|m| Project::of(m, locked)).transpose()
    }

    /// The same for a program, which may also name packages itself.
    pub fn of_file(file: &Path, dirs: &[PathBuf], locked: bool) -> Res<Option<Project>> {
        if let Some(p) = Project::around(file, locked)? {
            return Ok(Some(p));
        }
        let Some((m, _)) = single::manifest(file, dirs, single::How::Fetch)? else { return Ok(None) };
        if locked {
            return Err(format!("--locked is for projects; {} has no {}", file.display(), project::LOCK));
        }
        Ok(Some(single::apart(Project::of(m, true)?)))
    }

    pub fn of(m: Manifest, locked: bool) -> Res<Project> {
        let home = Home::find()?;
        let Settled { lock, units, .. } = settle(&home, &m, locked)?;
        let links = links(&m, &lock);
        let unlinked = unlinked(&links, &units);
        let warnings = units.iter().flat_map(|u| u.warnings.iter().map(|w| (u.name.clone(), w.clone()))).collect();
        let units: Vec<load::Unit> = units.into_iter().map(|u| unit(u, &home.dir.join("store"))).collect();
        // What is in a folder is not known by its files, since there may be new ones.
        let folders = links.iter().filter(|l| l.1.sources.is_empty()).filter_map(|(dir, l)| if let Origin::Path(p) = &l.origin { Some(cbuild::stamp_all(&dir.join(p))) } else { None });
        let plan = format!("{units:?} {:?} {:?} {:?}", links, lock.c_libs, folders.collect::<Vec<_>>());
        Ok(Project { m, home, units, plan, unlinked, warnings, lock, c_libs: Default::default() })
    }

    /// Finds the C libraries of the project.
    pub fn c_libs(&self) -> Res<&clib::Found> {
        self.c_libs.get_or_init(|| c_libs(&self.home, &self.m, &self.lock)).as_ref().map_err(String::clone)
    }

    pub fn units(&self, main: &Path, extra: &[PathBuf]) -> Vec<load::Unit> {
        let mut us = load::units_for(self.units.clone(), main);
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

pub fn hash(b: &[u8]) -> String {
    fetch::sha256(b)
}

/// Where checked library modules and packages are kept. They depend on the compiler and
/// on how the packages are set up; `SHSC_SAVED=0` does without.
pub fn saved(units: &[load::Unit], hashed: bool) -> Option<front::saved::Place> {
    if std::env::var_os("SHSC_SAVED").is_some_and(|v| v == "0") {
        return None;
    }
    use std::os::unix::fs::MetadataExt;
    let exe = std::env::current_exe().ok()?;
    let m = std::fs::metadata(&exe).ok()?;
    let me = (m.len(), m.mtime(), m.mtime_nsec(), m.ctime(), m.ctime_nsec(), m.ino());
    let fixed: Vec<(usize, &load::Unit)> = units.iter().enumerate().filter(|u| u.1.fixed).collect();
    // Packages with C or `.hsc` files are compiled for these flags.
    let c = if fixed.is_empty() { None } else { Some((cimport::compiler(), units.first().map(|u| &u.cflags))) };
    let maker = format!("{} {exe:?} {me:?}", env!("CARGO_PKG_VERSION"));
    let key = format!("{maker} {hashed}\n{:?}\n{c:?}\n{fixed:?}", crate::lib_dir());
    Some(front::saved::Place { dir: Home::find().ok()?.dir.join("checked"), maker, key, hash })
}

/// Files that went into a build with their hashes, and those that were missing.
pub type Inputs = Rc<RefCell<Vec<(PathBuf, Option<String>)>>>;

pub fn watch(inputs: &Inputs) -> load::Watch {
    let inputs = inputs.clone();
    Box::new(move |p, b| inputs.borrow_mut().push((p.to_path_buf(), b.map(fetch::sha256))))
}

/// What the C libraries of the project here need, if there is one.
pub fn c_flags() -> Res<(Vec<String>, Vec<String>)> {
    let Some(m) = Manifest::find(Path::new("."))?.filter(|m| !m.links.is_empty()) else { return Ok(Default::default()) };
    let home = Home::find()?;
    let lock = Lock::read(&m.dir)?.unwrap_or_default();
    let lock = if lock.fits_c(&m).is_ok() { lock } else { settle(&home, &m, false)?.lock };
    c_libs(&home, &m, &lock).map(|f| (f.cflags, f.libs))
}

/// The units of the project in `dir`. An editor must not wait for the network or
/// have files changed under it, so this only uses what `shsc install` has fetched.
/// For a file without a project there are the packages that it names.
pub fn for_editor(dir: &Path, named: &[front::named::Named]) -> Res<Vec<load::Unit>> {
    if !named.is_empty() {
        return Ok(single::for_editor(dir, named));
    }
    let (m, home) = (Manifest::read(dir)?, Home::find()?);
    let lock = project::ready(&home, &m)?;
    let mut us: Vec<load::Unit> = project::units(&home, &m, &lock)?.into_iter().map(|u| unit(u, &home.dir.join("store"))).collect();
    // One that is missing is a problem of the imports that need it.
    for (dir, l) in &links(&m, &lock) {
        match cbuild::find(&home, dir, l, lock.c_lib(l).and_then(|x| x.pin.as_ref()), false) {
            Ok(f) => {
                us[0].cflags.extend(f.cflags);
                us[0].libs.extend(f.libs);
                us[0].c_dirs.extend(f.dirs);
                us[0].c_watch.extend(f.watch);
                us[0].c_code.extend(f.code);
            }
            Err(e) => us[0].c_errors.push(e),
        }
    }
    Ok(us)
}

fn unit(u: project::Unit, store: &Path) -> load::Unit {
    load::Unit {
        fixed: !u.dirs.is_empty() && u.dirs.iter().chain(&u.includes).all(|d| d.starts_with(store)),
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
        known_as: u.known_as,
        parts: u.parts,
        apart: u.apart.into_iter().map(|a| load::Apart { main: a.main, dirs: a.dirs, exts: a.extensions }).collect(),
        ..Default::default()
    }
}
