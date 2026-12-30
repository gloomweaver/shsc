//! `shsc init` in a project of Cabal, Stack or hpack: writes a `shsc.toml` for each of its
//! packages, chooses versions, and says what was left out and what does not compile yet.
use crate::{init, packages};
use front::load::{Loader, Unit};
use front::{rename, typecheck};
use pkg::cabal::Newer;
use pkg::date::Moment;
use pkg::import::{folder, Package, Project};
use pkg::project::{self, Lock, Require, Update, FILE};
use pkg::store::Home;
use pkg::version::{Range, Version};
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use syntax::intern::Interner;

type Res<T> = Result<T, String>;

/// Notes of these kinds are decisions that somebody may want to change.
const DECIDED: [&str; 4] = ["condition", "flag", "version", "name"];

pub fn finish(root: &Path, shown: &Path, mut p: Project) -> Res<()> {
    let at = |k: &Package| if k.path == "." { shown.to_path_buf() } else { shown.join(&k.path) };
    let many = p.packages.len() > 1;
    eprintln!("From {}:", if p.files.is_empty() { shown.join(&p.packages[0].file).display().to_string() } else { p.files.iter().map(|f| shown.join(f).display().to_string()).collect::<Vec<_>>().join(", ") });
    for k in &mut p.packages {
        let dir = folder(root, k);
        let mut names: Vec<(String, String)> = Vec::new();
        for b in &mut k.m.bins {
            let name = init::free(&dir, &names, b.name.clone());
            if name != b.name {
                k.notes.push(("name", format!("{} is called {name}, because a folder has its name", b.name)));
            }
            names.push((name.clone(), String::new()));
            b.name = name;
        }
        let file = dir.join(FILE);
        let kept = file.symlink_metadata().is_ok() || project::is_project(&dir);
        k.kept = kept;
        if !kept {
            init::write(&file, &init::manifest(&k.m))?;
        }
        let n = |n: usize, what: &str| if n == 1 { format!("1 {what}") } else { format!("{n} {}", if what.ends_with('y') { format!("{}ies", &what[..what.len() - 1]) } else { format!("{what}s") }) };
        let mut has = vec![n(k.m.bins.len(), "program"), n(k.m.requires.len(), "dependency")];
        if !k.m.links.is_empty() {
            has.push(n(k.m.links.len(), "C library"));
        }
        let path = at(k).join(FILE);
        eprintln!("{} {} ({})", if kept { "Kept" } else { "Made" }, path.display(), if kept { "it was there".into() } else { has.join(", ") });
    }

    let home = Home::find()?;
    let (failed, changed) = versions(root, &mut p, &home);
    // One line for each package and kind.
    let mut decided: Vec<(String, Vec<String>)> = Vec::new();
    let mut left = decided.clone();
    let all = p.notes.iter().map(|n| (String::new(), n)).chain(p.packages.iter().flat_map(|k| k.notes.iter().map(|n| (if many { format!("{}: ", k.m.name) } else { String::new() }, n))));
    for (who, (kind, what)) in all {
        let to = if DECIDED.contains(kind) { &mut decided } else { &mut left };
        let key = format!("{who}{kind}");
        match to.iter_mut().find(|x| x.0 == key) {
            Some(x) => push(&mut x.1, what.clone()),
            None => to.push((key, vec![what.clone()])),
        }
    }
    for (title, l) in [("Not taken over:", left), ("Settled for this system and written down that way:", decided)] {
        if !l.is_empty() {
            eprintln!("{title}");
            show(&l.into_iter().map(|(k, v)| format!("{k}{} {}", if v.len() > 1 { "s" } else { "" }, v.join(", "))).collect::<Vec<_>>());
        }
    }
    changed.iter().for_each(|c| eprintln!("{c}"));
    if !failed.is_empty() {
        eprintln!("No versions were chosen for {}; `shsc install' tries again there:", if failed.len() == p.packages.len() { "the packages".into() } else { format!("{} of {} packages", failed.len(), p.packages.len()) });
        show(&failed);
    }

    let (mut wrong, mut c_libs) = (Trouble::default(), Vec::new());
    for k in p.packages.iter().filter(|k| !failed.iter().any(|f| f.starts_with(&format!("{}: ", k.m.name)))) {
        if let Err(e) = attempt(&folder(root, k), &mut wrong, &mut c_libs) {
            wrong.add(&k.m.name, &e);
        }
    }
    if !c_libs.is_empty() {
        eprintln!("These C libraries have to be installed:");
        show(&c_libs);
    }
    let own: Vec<&str> = p.packages.iter().map(|k| k.m.name.as_str()).collect();
    let l = wrong.lines(&own, &std::fs::canonicalize(root).unwrap_or(root.into()), &home.dir.join("store"));
    if !l.is_empty() {
        eprintln!("shsc cannot compile all of it yet. {} not work, for the first reason found:", if l.len() == 1 { "This does".into() } else { format!("These {} packages do", l.len()) });
        show(&l);
        return Ok(());
    }
    if !failed.is_empty() || !c_libs.is_empty() {
        return Ok(());
    }
    let run = p.packages.iter().find(|k| !k.m.bins.is_empty());
    let Some(k) = run else {
        eprintln!("shsc can compile all modules; there is no program to run");
        return Ok(());
    };
    let to = at(k);
    let cd = if to.as_os_str().is_empty() { String::new() } else { format!("cd {} && ", front::load::quoted(&to.to_string_lossy())) };
    eprintln!("Next: {cd}shsc run{}", if k.m.bins.len() > 1 { format!(" --bin {}", k.m.bins[0].name) } else { String::new() });
    Ok(())
}

/// Chooses versions and writes a lockfile for each package, so that it can also be built
/// and edited alone. Returns what failed, and what had to change for the others.
fn versions(root: &Path, p: &mut Project, home: &Home) -> (Vec<String>, Vec<String>) {
    let (mut same, mut other, mut failed, mut changed) = (Vec::new(), Vec::new(), Vec::new(), Vec::new());
    // What was chosen for one is tried first for the others.
    let mut known: Vec<(String, Version)> = Vec::new();
    let mut order: Vec<&Package> = p.packages.iter().filter(|k| !k.m.requires.is_empty()).collect();
    order.sort_by_key(|k| std::cmp::Reverse(k.m.requires.len()));
    // Whose versions are of the date.
    let mut dated: Vec<String> = Vec::new();
    for k in order {
        let dir = folder(root, k);
        let mut go = || -> Res<()> {
            let mut m = project::Manifest::read(&dir)?;
            if Lock::read(&dir)?.is_some() {
                return Ok(());
            }
            // Those that are missing here are found out later, and are no reason to stop.
            m.links.clear();
            m.tries = Some(20_000);
            let from = k.m.prefer.iter().chain(&known).cloned().collect::<Vec<_>>();
            let own = m.newer.clone();
            let fits = |m: &project::Manifest| project::resolve(home, m, None, Update::All);
            let start = [Some(&from), Some(&known).filter(|k| **k != from)].into_iter().flatten().map(|l| project::Manifest { prefer: l.clone(), ..m.clone() });
            let mut first = None;
            let mut found = None;
            for m in start {
                match fits(&m) {
                    Ok(l) => {
                        found = Some((m, l));
                        break;
                    }
                    Err(e) => first = first.or(Some(e)),
                }
            }
            m.prefer = from;
            // Older projects do not allow the `base' that shsc has. What packages from
            // Hackage say about it is mostly right, so that is ignored last. A date that
            // nobody chose goes before that.
            let with = |more: Vec<String>| Newer([own.0.clone(), more.into_iter().filter(|n| !own.covers("", n)).collect()].concat());
            let of_project = |dep: &dyn Fn(&str) -> bool| {
                let of = |k: &Package| k.m.requires.iter().filter_map(|r| if let Require::Hackage { name, range, .. } = r { (dep(name) && *range != Range::Any).then(|| format!("{}:{name}", k.m.name)) } else { None }).collect::<Vec<_>>();
                with(p.packages.iter().flat_map(of).collect())
            };
            let ours = of_project(&|n| OURS.contains(&n));
            let ghcs = of_project(&|n| OURS.contains(&n) || project::from_ghc().any(|g| g == n));
            let all = with(OURS.into_iter().chain(project::from_ghc()).map(String::from).collect());
            let guess = p.guessed && m.state.is_some() && !k.kept;
            let dates = if guess { vec![m.state.clone(), None] } else { vec![m.state.clone()] };
            let way = |d: &Option<Moment>, n: &Newer| {
                let mut m = project::Manifest { state: d.clone(), newer: n.clone(), ..m.clone() };
                let l = fits(&m).ok()?;
                // Only those that there are.
                m.newer.0.retain(|n| own.0.contains(n) || n.contains(':') || OURS.contains(&n.as_str()) || l.packages.iter().any(|p| p.name == *n));
                Some((m, l))
            };
            let polite = dates.iter().flat_map(|d| [&own, &ours, &ghcs].map(|n| (d, n)));
            let mut ways = polite.chain(dates.iter().map(|d| (d, &all))).skip(1);
            let Some(mut found) = found.or_else(|| ways.find_map(|(d, n)| way(d, n))) else { return Err(first.unwrap()) };
            if !k.kept {
                let write = |(m, l): &(project::Manifest, Lock)| -> Res<()> {
                    let text = init::manifest(&project::Manifest { newer: m.newer.clone(), state: m.state.clone(), requires: m.requires.clone(), ..k.m.clone() });
                    pkg::store::write_file(&dir.join(FILE), text.as_bytes())?;
                    l.save(&dir)
                };
                // Newer packages may not have what the project uses, and older ones may
                // work although they do not say so. Only compiling tells which is better.
                let broken = |f: &(project::Manifest, Lock)| -> Res<(bool, usize)> {
                    write(f)?;
                    let mut t = Trouble::default();
                    attempt(&dir, &mut t, &mut Vec::new())?;
                    Ok((t.0.contains_key(&k.m.name), t.0.len()))
                };
                let dropped = guess && found.0.state.is_none();
                let mtl = older_mtl(&found.0, &found.1);
                if dropped || mtl.is_some() {
                    let mut now = broken(&found).unwrap_or((true, usize::MAX));
                    let mut other = Vec::new();
                    if now.0 {
                        other.extend(mtl.and_then(|m| fits(&m).ok().map(|l| (m, l))));
                        other.extend(dates.first().filter(|_| dropped).and_then(|d| way(d, &all)));
                    }
                    for o in other {
                        if let Some(b) = broken(&o).ok().filter(|b| *b < now) {
                            (found, now) = (o, b);
                        }
                    }
                }
                write(&found)?;
            }
            let (m, l) = found;
            let file = dir.join(FILE).display().to_string();
            if let (None, Some(s)) = (&m.state, &k.m.state) {
                push(&mut changed, format!("The versions of {s}, when {} was last changed, do not fit shsc, so newer ones were chosen", k.m.name));
            }
            if m.newer.covers("", "base") && !own.covers("", "base") {
                push(&mut changed, format!("No versions allow the base of shsc and the libraries of its GHC, so `allow-newer' in {file} lets them"));
            } else if m.newer != own {
                push(&mut changed, format!("{} asks for older libraries of GHC than shsc has, so `allow-newer' in {file} lets it use these", k.m.name));
            }
            if !k.kept && m.requires != k.m.requires {
                push(&mut changed, format!("{} uses what mtl had before 2.3, so {file} asks for an older one", k.m.name));
            }
            if m.state.is_some() {
                push(&mut dated, k.m.name.clone());
            }
            for q in &l.packages {
                match k.m.prefer.iter().rev().find(|v| v.0 == q.name) {
                    Some(v) if v.1 == q.version => push(&mut same, q.name.clone()),
                    Some(v) => push(&mut other, format!("{} {} instead of {}", q.name, q.version, v.1)),
                    None => {}
                }
                known.retain(|x| x.0 != q.name);
                known.push((q.name.clone(), q.version.clone()));
            }
            l.save(&dir)
        };
        if let Err(e) = go() {
            push(&mut failed, format!("{}: {e}", k.m.name));
        }
    }
    if let Some(s) = p.packages[0].m.state.as_ref().filter(|_| !dated.is_empty()) {
        let from = if p.guessed { "the day of the last commit" } else { "as the project says" };
        let of = if dated.len() < p.packages.len() { format!(" for {}", dated.join(", ")) } else { String::new() };
        eprintln!("Versions: the newest of {s}, {from}{of}; `index-state' in {FILE} says so and can be changed or removed");
    }
    if let Some(from) = &p.versions {
        if !same.is_empty() || !other.is_empty() {
            eprintln!("Versions: {} as in {from}, {} others", same.len(), other.len());
            show(&other);
        }
    }
    (failed, changed)
}

/// The same with an older `mtl`, if a new one was chosen. Until 2.3 its modules also had
/// those of `Control.Monad`, and much code relies on that.
fn older_mtl(m: &project::Manifest, l: &Lock) -> Option<project::Manifest> {
    let before = Range::parse("<2.3").unwrap();
    l.packages.iter().find(|p| p.name == "mtl" && !before.has(&p.version))?;
    let mut m = m.clone();
    let range = m.requires.iter_mut().find_map(|r| match r {
        Require::Hackage { name, range, .. } if name == "mtl" => Some(range),
        _ => None,
    })?;
    *range = if *range == Range::Any { before } else { Range::And(Box::new(range.clone()), Box::new(before)) };
    Some(m)
}

/// Packages of which there is only the version that comes with shsc.
const OURS: [&str; 5] = ["base", "ghc-prim", "ghc-bignum", "template-haskell", "ghc-boot-th"];

fn push(to: &mut Vec<String>, s: String) {
    if !to.contains(&s) {
        to.push(s);
    }
}

fn show(l: &[String]) {
    const MOST: usize = 20;
    l.iter().take(MOST).for_each(|s| eprintln!("  {}", s.replace('\n', "\n    ")));
    if l.len() > MOST {
        eprintln!("  and {} more", l.len() - MOST);
    }
}

/// What does not compile, by package: the first problem, and the files that have any.
#[derive(Default)]
struct Trouble(BTreeMap<String, (String, Vec<String>)>);

impl Trouble {
    fn add(&mut self, package: &str, what: &str) {
        self.0.entry(package.into()).or_insert_with(|| (what.into(), Vec::new()));
    }
    /// The project's own packages first.
    fn lines(self, own: &[&str], root: &Path, store: &Path) -> Vec<String> {
        // A package of this project is `name-version' to the others.
        let mut all = Trouble::default();
        for (p, (first, files)) in self.0 {
            let p = match own.iter().find(|o| p.strip_prefix(**o).is_some_and(|v| v.starts_with('-') && Version::parse(&v[1..]).is_some())) {
                Some(o) => o.to_string(),
                None => p,
            };
            let e = all.0.entry(p).or_insert_with(|| (first, Vec::new()));
            files.into_iter().for_each(|f| push(&mut e.1, f));
        }
        let cut = |s: &str| {
            let s = s.lines().next().unwrap_or("").replace(&format!("{}/", root.display()), "");
            // The folder in the store has the package's name again.
            match s.strip_prefix(&format!("{}/", store.display())).and_then(|r| r.split_once('/')) {
                Some((_, r)) => r.trim_start_matches("./").to_string(),
                None => s,
            }
        };
        let more = |n: usize| if n > 1 { format!(" ({n} files have errors)") } else { String::new() };
        let mut l: Vec<_> = all.0.iter().collect();
        l.sort_by_key(|x| !own.contains(&x.0.as_str()));
        l.into_iter().map(|(p, (first, files))| format!("{p}: {}{}", cut(first), more(files.len()))).collect()
    }
}

/// Runs the front end over all modules of a project and its programs.
fn attempt(dir: &Path, out: &mut Trouble, c_libs: &mut Vec<String>) -> Res<()> {
    let mut m = project::Manifest::read(dir)?;
    let links = std::mem::take(&mut m.links);
    let mut p = packages::Project::of(m.clone(), false)?;
    // All that are missing, not only the first.
    let lost: Vec<String> = links.iter().filter_map(|l| pkg::cbuild::find(&Home::find().ok()?, dir, l, None, true).err()).collect();
    if !links.is_empty() && lost.is_empty() {
        m.links = links;
        match packages::Project::of(m, false) {
            Ok(all) => p = all,
            Err(e) => push(c_libs, e),
        }
    }
    lost.into_iter().for_each(|e| push(c_libs, e));
    for (name, w) in &p.warnings {
        out.add(name, w);
    }
    if let Err(e) = p.c_libs() {
        push(c_libs, e);
    }
    let mut own = p.m.modules()?;
    own.retain(|m| m != "Setup");
    let plain = p.units(&p.m.dir.join("x"), &[]);
    if !own.is_empty() {
        look(plain, &own, None, &p.m.name, out)?;
    }
    for b in p.m.bins().unwrap_or_default() {
        look(p.units(&b.main, &[]), &[], Some(b.main), &p.m.name, out)?;
    }
    Ok(())
}

fn look(units: Vec<Unit>, modules: &[String], main: Option<PathBuf>, project: &str, out: &mut Trouble) -> Res<()> {
    let mut names = Interner::new();
    let mut l = Loader::with_units(&mut names, units.clone(), crate::lib_dir());
    l.recover = true;
    let base = l.names.intern(front::load::BASE);
    l.library(base)?;
    for m in modules {
        let m = l.names.intern(m);
        l.module(m, project)?;
    }
    if let Some(f) = &main {
        l.file(f, None)?;
    }
    let (mods, mut errors) = (std::mem::take(&mut l.mods), std::mem::take(&mut l.errors));
    if errors.is_empty() {
        // Only with everything in place do these say what is wrong.
        let r = rename::rename(&mods, &mut names);
        let mut found = r.errors;
        if found.is_empty() {
            found = typecheck::check(&r.hir, &mut names, r.main).1;
        }
        errors.extend(found.into_iter().map(|(m, d)| (mods[m.0 as usize].file.clone(), d)));
    }
    let shown = |file: &str| mods.iter().find(|m| m.file == file).map_or("", |m| m.src.as_str());
    for (file, d) in &errors {
        let of = units.iter().skip(1).find(|u| u.dirs.iter().any(|d| Path::new(file).starts_with(d))).map_or(project, |u| u.name.as_str());
        // A `Setup.hs' among the modules, or a program that is not one of ours.
        if d.msg == "file defines module `Main'" {
            continue;
        }
        let path = project::join("", file);
        let e = out.0.entry(of.into()).or_insert_with(|| (d.show(&path, shown(file)), Vec::new()));
        push(&mut e.1, path);
    }
    Ok(())
}
