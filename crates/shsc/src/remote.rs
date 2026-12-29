//! Imports that name their library, as in
//! `import C "github.com/raysan5/raylib@6.2/raylib.h" as R`, for programs of a
//! single file. In a project, `shsc.yaml` says what is linked.
use crate::packages::Project;
use front::load::{self, Remote};
use pkg::clib::Origin;
use pkg::project::Manifest;
use pkg::refs::{self, Address, Known};
use pkg::store::Home;
use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, Ordering::Relaxed};
use std::sync::Mutex;
use syntax::intern::Interner;

pub const USAGE: &str = "
       shsc fetch FILE.hs | ADDRESS     get the libraries that the imports of a file name, as in
                                        `import C \"github.com/USER/REPO@VERSION/x.h\" as X'
           [--update]                   and look again what their tags and branches mean";

type Res<T> = Result<T, String>;

/// `shsc fetch --update'.
static UPDATE: AtomicBool = AtomicBool::new(false);

/// For programs that may wait for the network and for a build.
pub fn fetch(address: &str, file: &Path) -> Res<(String, Option<Remote>)> {
    // The same address is asked for many times, and a failed build is slow as well.
    static DONE: Mutex<Option<HashMap<String, Res<(String, Remote)>>>> = Mutex::new(None);
    let a = match listed(address, file)? {
        Ok(header) => return Ok((header, None)),
        Err(a) => a,
    };
    let known = DONE.lock().unwrap().as_ref().and_then(|d| d.get(address).cloned());
    let r = known.unwrap_or_else(|| {
        let r = get(&a);
        DONE.lock().unwrap().get_or_insert_default().insert(address.into(), r.clone());
        r
    });
    r.map(|(h, r)| (h, Some(r)))
}
fn get(a: &Address) -> Res<(String, Remote)> {
    let home = Home::find()?;
    let k = match refs::known(&home, a)?.filter(|_| !UPDATE.load(Relaxed)) {
        Some(k) => k,
        None => {
            let (k, notes) = refs::look(&home, a)?;
            notes.iter().for_each(|n| eprintln!("note: {n}"));
            k
        }
    };
    let r = remote(&home, &k, true)?;
    Ok((k.header, r))
}

/// For editors, which only use what is there.
pub fn ready(address: &str, file: &Path) -> Res<(String, Option<Remote>)> {
    let a = match listed(address, file)? {
        Ok(header) => return Ok((header, None)),
        Err(a) => a,
    };
    let home = Home::find()?;
    let missing = || format!("{} has not been fetched yet; `{FETCH}{address}' does that", a.repo.url());
    let k = refs::known(&home, &a)?.ok_or_else(missing)?;
    let r = remote(&home, &k, false).map_err(|_| missing())?;
    Ok((k.header, Some(r)))
}
/// The editor offers what is behind these words in a message.
const FETCH: &str = "shsc fetch ";

fn remote(home: &Home, k: &Known, build: bool) -> Res<Remote> {
    let f = k.find(home, build)?;
    Ok(Remote {
        name: k.pin.repo.url(),
        at: k.pin.at.clone(),
        commit: k.pin.commit.clone(),
        cflags: f.cflags,
        libs: f.libs,
        dirs: f.dirs,
        home: home.dir.clone(),
        source: k.source(home),
        code: f.code,
        place: String::new(),
    })
}

/// In a project the header alone, if the library is linked as the import says.
fn listed(address: &str, file: &Path) -> Res<Result<String, Address>> {
    let a = Address::parse(address)?;
    let dir = file.parent().filter(|p| p.is_dir()).unwrap_or(Path::new("."));
    let Some(m) = Manifest::find(dir)? else { return Ok(Err(a)) };
    let file = pkg::project::FILE;
    let first = &a.ways[0];
    let same = |o: &Origin| matches!(o, Origin::Github { repo, .. } if *repo == a.repo);
    // One of the same name takes its place, such as a copy in a folder.
    let name = refs::name(&a.repo);
    let Some(l) = m.links.iter().find(|l| same(&l.origin)).or_else(|| m.links.iter().find(|l| l.name == name)) else {
        let at = first.0.as_ref().map(|r| format!("@{r}")).unwrap_or_default();
        return Err(format!("{file} does not link {}; `shsc link {}{at}' adds it", a.repo.url(), a.repo.url()));
    };
    let at = match &l.origin {
        Origin::Github { at, .. } if same(&l.origin) => at,
        _ => return Ok(Ok(first.1.clone())),
    };
    match a.ways.iter().find(|w| w.0.as_ref().is_none_or(|r| r == at)) {
        Some(w) => Ok(Ok(w.1.clone())),
        None => {
            let r = first.0.as_deref().unwrap_or("");
            Err(format!("{file} links {} at {at}, but this import asks for {r}; change one of them. `shsc link {}@{r}' changes {file}", a.repo.url(), a.repo.url()))
        }
    }
}

pub fn command(args: &[&str]) -> Option<Res<()>> {
    let ["fetch", rest @ ..] = args else { return None };
    Some(run(rest))
}
fn run(args: &[&str]) -> Res<()> {
    let (options, names): (Vec<&str>, Vec<&str>) = args.iter().partition(|a| a.starts_with('-'));
    if let Some(a) = options.iter().find(|a| !["--update", "-u"].contains(a)) {
        return Err(format!("unknown option `{a}'"));
    }
    if names.is_empty() {
        return Err("name a file, or an address such as github.com/USER/REPO@VERSION/x.h".into());
    }
    UPDATE.store(!options.is_empty(), Relaxed);
    for n in names {
        // Packages of Haskell belong here too, once imports can name them.
        let got = if n.ends_with(".hs") || n.ends_with(".lhs") {
            of_file(Path::new(n))?
        } else if cimport::is_address(n) {
            fetch(n, Path::new(""))?.1.into_iter().collect()
        } else {
            return Err(format!("`{n}' is neither a Haskell file nor an address such as github.com/USER/REPO@VERSION/x.h"));
        };
        got.iter().for_each(|r| println!("{} {} is ready", r.name, r.at));
        if got.is_empty() {
            println!("{n} names no libraries to fetch");
        }
    }
    Ok(())
}
/// Reads a program, which gets what it needs.
fn of_file(file: &Path) -> Res<Vec<Remote>> {
    let mut names = Interner::new();
    let units = match Project::around(file, false)? {
        Some(p) => {
            let mut us = p.units(file, &[]);
            us[0].cflags = p.c_libs()?.cflags.clone();
            us
        }
        None => vec![load::Unit { dirs: vec![file.parent().map(PathBuf::from).unwrap_or_default()], ..Default::default() }],
    };
    let mut l = load::Loader::with_units(&mut names, units, crate::lib_dir());
    l.program(file)?;
    Ok(load::remotes(&l.mods).iter().map(|r| Remote::clone(r)).collect())
}
