//! Programs of a single file, without a `shsc.yaml`, that name packages in their imports:
//! `import "split@0.2.5" Data.List.Split`. Nothing is written next to the file. The
//! versions that were chosen are kept in `~/.shsc/files`, in the form of a lockfile, so
//! that a program stays the same on this machine until `shsc fetch --update`.
use crate::packages::Project;
use front::load;
use front::named::{self, Named};
use pkg::project::{self, From, Lock, Manifest, Require, Update};
use pkg::store::Home;
use pkg::version::{Range, Version};
use std::collections::HashMap;
use std::path::{Path, PathBuf};

type Res<T> = Result<T, String>;

/// How much may be done to get packages.
#[derive(Clone, Copy, PartialEq)]
pub enum How {
    /// Fetch what is missing.
    Fetch,
    /// The same, with versions chosen again.
    Update,
    /// Only use what is here.
    Ready,
}

/// The project that a file would be, if it or the modules next to it name packages that
/// do not come with shsc.
pub fn manifest(file: &Path, dirs: &[PathBuf], how: How) -> Res<Option<(Manifest, Vec<String>)>> {
    of(Some(file), &named::packages(file, dirs, &HashMap::new()), how)
}

/// Packages by themselves, as in `shsc fetch split@0.2.5`.
pub fn alone(names: &[&str], how: How) -> Res<Option<Vec<String>>> {
    let l: Vec<Named> = names.iter().map(|n| Named { package: n.to_string(), file: "the command line".into(), line: 0 }).collect();
    Ok(of(None, &l, how)?.map(|m| m.1))
}

/// A package with the version that was asked for, and the place of that.
struct Want<'a> {
    what: Require,
    at: Option<String>,
    place: &'a Named,
}

/// Returns also what there is, with versions. Without a file nothing is remembered.
pub fn of(file: Option<&Path>, named: &[Named], how: How) -> Res<Option<(Manifest, Vec<String>)>> {
    let show = |n: &Named| if n.line == 0 { n.file.display().to_string() } else { format!("{}:{}", n.file.display(), n.line) };
    let mut wants: Vec<Want> = Vec::new();
    for n in named {
        // `this' is the program itself.
        if n.package == "this" {
            continue;
        }
        let bad = |e: String| if n.line == 0 { e } else { format!("{}:1: error: {e}", show(n)) };
        let (what, at) = project::target(&n.package).map_err(bad)?;
        if let Require::Hackage { name, .. } = &what {
            if let Some(v) = project::builtin(name) {
                if at.as_ref().is_none_or(|a| *a == v.to_string()) {
                    continue;
                }
                if project::fixed(name) {
                    return Err(bad(format!("{name} is always the version {v} that comes with shsc")));
                }
            }
        }
        match wants.iter_mut().find(|w| w.what.same(&what)) {
            None => wants.push(Want { what, at, place: n }),
            Some(w) => match (&w.at, &at) {
                (Some(a), Some(b)) if a != b => {
                    return Err(bad(format!("this asks for {} {b}, but {} asks for {a}; a program has one version of each package", what.key(), show(w.place))));
                }
                (None, Some(_)) => (w.at, w.place) = (at, n),
                _ => {}
            },
        }
    }
    if wants.is_empty() {
        return Ok(None);
    }
    let home = Home::find()?;
    let dir = file.map_or(home.dir.join("files"), |f| memory(&home, f));
    let old = Lock::read(&dir).unwrap_or(None);
    let mut m = Manifest { name: "main".into(), version: "0".into(), dir, ..Manifest::default() };
    for w in &wants {
        m.requires.push(match &w.what {
            Require::Hackage { name, libs, .. } => {
                let range = match &w.at {
                    None => Range::Any,
                    Some(a) => Version::parse(a).map_or_else(|| Range::parse(a), |v| Ok(Range::Eq(v)))?,
                };
                Require::Hackage { name: name.clone(), libs: libs.clone(), range }
            }
            Require::Github { repo, .. } => {
                // What a tag or branch means is only looked up once.
                let known = old.iter().flat_map(|l| &l.packages).find_map(|l| match &l.from {
                    From::Github { repo: r, at, commit, .. } if r == repo && w.at.as_ref().is_none_or(|a| a == at || a.len() >= 7 && commit.starts_with(a.as_str())) => Some(at.clone()),
                    _ => None,
                });
                let at = match known.filter(|_| how != How::Update || w.at.is_some()) {
                    Some(at) => at,
                    None if how == How::Ready => return Err(missing(&wants)),
                    None => repo.commit(w.at.as_deref())?.1,
                };
                Require::Github { repo: repo.clone(), at }
            }
            r => r.clone(),
        });
    }
    let choose = |up| project::resolve(&home, &m, old.as_ref(), up).map_err(|e| e.replace("the project needs", "the program needs"));
    let lock = match (how, &old) {
        (How::Ready, _) => match project::ready(&home, &m) {
            Ok(l) => return Ok(Some((m, told(&l)))),
            // Another file may have brought all of them.
            Err(_) => match choose(Update::Keep) {
                Err(e) if !e.contains("fit together") => return Err(missing(&wants)),
                l => l?,
            },
        },
        (How::Fetch, Some(l)) if l.fits(&m).is_ok() => {
            let l = told(l);
            return Ok(Some((m, l)));
        }
        (How::Fetch, _) => choose(Update::Keep)?,
        (How::Update, _) => choose(Update::All)?,
    };
    // Fetched before it is remembered, so that this is not left half done.
    let r = project::units(&home, &m, &lock);
    if how == How::Ready && r.is_err() {
        return Err(missing(&wants));
    }
    r?;
    if file.is_some() {
        lock.save(&m.dir)?;
    }
    if how != How::Ready {
        for w in &wants {
            let is = |l: &&project::Locked| match (&w.what, &l.from) {
                (Require::Github { repo, .. }, From::Github { repo: r, .. }) => r == repo,
                (r, From::Hackage { .. }) => r.key() == l.name,
                _ => false,
            };
            let Some(l) = lock.packages.iter().find(is) else { continue };
            let before = old.iter().flat_map(|o| &o.packages).find(is);
            if before.is_some_and(|b| b.version == l.version && b.from == l.from) {
                continue;
            }
            let (now, key) = (if let From::Github { at, .. } = &l.from { at.clone() } else { l.version.to_string() }, w.what.key());
            match &w.at {
                None => eprintln!("note: {key} is {now} here, the newest that fits; write \"{key}@{now}\" in the import to have it everywhere"),
                Some(at) if before.is_some() && how == How::Update => eprintln!("note: {key} {at} has changed"),
                _ => {}
            }
        }
    }
    let l = told(&lock);
    Ok(Some((m, l)))
}

fn told(l: &Lock) -> Vec<String> {
    let at = |l: &project::Locked| if let From::Github { repo, at, .. } = &l.from { format!("{} {at}", repo.url()) } else { format!("{} {}", l.name, l.version) };
    l.packages.iter().filter(|p| l.roots.contains(&p.name)).map(at).collect()
}

/// All of them in one command, because versions are chosen for all together.
fn missing(wants: &[Want]) -> String {
    let l: Vec<String> = wants.iter().map(|w| load::quoted(&w.place.package)).collect();
    let (has, them) = if l.len() == 1 { ("this package has", "it") } else { ("these packages have", "them") };
    format!("{has} not been fetched yet; `{FETCH}{}' gets {them}", l.join(" "))
}
/// Editors offer what is behind these words in a message.
const FETCH: &str = "shsc fetch ";

/// The units of a file for an editor, or a reason that every import of a package gets.
pub fn for_editor(file: &Path, named: &[Named]) -> Vec<load::Unit> {
    let mut first = load::Unit::default();
    let got = of(Some(file), named, How::Ready).and_then(|m| m.map(|m| Project::of(m.0, true)).transpose());
    if let Ok(home) = Home::find() {
        // These change when something was fetched.
        first.c_watch = vec![home.dir.join("store"), home.dir.join("index/hackage.pack"), memory(&home, file).join(project::LOCK)];
    }
    match got {
        Ok(None) => vec![first],
        Ok(Some(p)) => {
            let mut us = apart(p).units;
            us[0].c_watch = first.c_watch;
            us
        }
        Err(e) => {
            // The place is where it is shown.
            let e = e.split_once(": error: ").map_or(e.as_str(), |x| x.1).to_string();
            vec![load::Unit { wrong: Some(e), ..first }]
        }
    }
}

/// The packages for the prompt: of the project here, or those that are named.
pub fn for_prompt(file: Option<&Path>, named: &[Named]) -> Res<Vec<load::Unit>> {
    let p = match Project::around(file.filter(|f| f.is_file()).unwrap_or(Path::new(".")), false)? {
        Some(p) => Some(p),
        // Versions chosen here before stay, for each folder.
        None => of(Some(file.unwrap_or(Path::new("shsci"))), named, How::Fetch)?.map(|m| Project::of(m.0, true)).transpose()?.map(apart),
    };
    Ok(p.map_or_else(|| vec![load::Unit::default()], |p| p.units))
}

/// Takes out what a project would have, but not a file.
pub fn apart(mut p: Project) -> Project {
    let u = std::mem::take(&mut p.units[0]);
    p.units[0] = load::Unit { deps: u.deps, macros: u.macros, hidden: u.hidden, ..load::Unit::default() };
    p
}

/// The folder for what is known about a file.
fn memory(home: &Home, file: &Path) -> PathBuf {
    let whole = std::fs::canonicalize(file).or_else(|_| std::path::absolute(file)).unwrap_or(file.into());
    let hash = pkg::fetch::sha256(whole.to_string_lossy().as_bytes());
    let stem: String = file.file_stem().unwrap_or_default().to_string_lossy().chars().filter(|c| c.is_ascii_alphanumeric() || "-_".contains(*c)).take(40).collect();
    home.dir.join("files").join(format!("{stem}-{}", &hash[..16]))
}
