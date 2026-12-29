//! Takes over projects of Cabal, Stack and hpack: reads what they say and makes the
//! same as a `shsc.yaml`. Their files stay as they are, and nothing of them is run.
//!
//! What has no counterpart becomes a note, so that nothing is lost in silence.
use crate::cabal::{self, Newer, split_commas, words, Cabal, Component, Env, Node};
use crate::clib::{self, CLib, Origin};
use crate::date::Moment;
use crate::github::Repo;
use crate::hpack::{self, glob};
use crate::manifest::{Bin, Manifest, Require};
use crate::project::{builtin, cabal_files, fixed, join, name_of};
use crate::solve::Flags;
use crate::store::{io, Home};
use crate::version::{Range, Version};
use crate::{cbuild, fetch, yaml};
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

type Res<T> = Result<T, String>;

/// Something that was not taken over: what kind of thing, and which.
pub type Note = (&'static str, String);

pub struct Package {
    /// From the project's folder, `.` for that itself.
    pub path: String,
    /// The file that it was read from.
    pub file: String,
    /// What `shsc.yaml` should say. The files of programs are relative.
    pub m: Manifest,
    pub notes: Vec<Note>,
    /// Whether there was a `shsc.yaml` already, which stays.
    pub kept: bool,
}

#[derive(Default)]
pub struct Project {
    /// The files that describe the whole, besides those of the packages.
    pub files: Vec<String>,
    pub packages: Vec<Package>,
    /// Where the versions to prefer are from.
    pub versions: Option<String>,
    /// Whether the `index-state` of the packages is a guess, from the last commit.
    pub guessed: bool,
    pub notes: Vec<Note>,
}

/// What `cabal.project` or `stack.yaml` say about all packages.
#[derive(Default)]
struct Whole {
    files: Vec<String>,
    /// Folders of packages.
    dirs: Vec<String>,
    repos: Vec<(Repo, String)>,
    flags: BTreeMap<String, Flags>,
    /// For the packages of the project.
    own_flags: Flags,
    ranges: Vec<(String, Range)>,
    newer: Newer,
    versions: Vec<(String, Version)>,
    from: Option<String>,
    state: Option<Moment>,
    notes: Vec<Note>,
}

/// Reads what is in `dir`, if it is a project of one of these tools.
pub fn read(dir: &Path) -> Res<Option<Project>> {
    let has = |f: &str| dir.join(f).is_file();
    let mut w = match (has("cabal.project"), has("stack.yaml")) {
        (true, _) => cabal_project(dir)?,
        (_, true) => stack(dir)?,
        _ if !cabal_files(dir).is_empty() || has(hpack::FILE) => {
            let w = Whole { dirs: vec![".".into()], ..Whole::default() };
            outer(dir)?;
            w
        }
        _ => return Ok(None),
    };
    // Cabal's own lockfile is more exact than what Stack goes by.
    if has("cabal.project.freeze") {
        freeze(dir, &mut w)?;
    } else if has("stack.yaml") && w.from.is_none() {
        stack_versions(dir, &mut w);
    }
    let mut read = Vec::new();
    for d in &w.dirs {
        let at = dir.join(d);
        let (c, file, notes) = match &cabal_files(&at)[..] {
            [f] => {
                let text = std::fs::read(f).map_err(|e| io(f, e))?;
                let c = Cabal::parse(&String::from_utf8_lossy(&text)).map_err(|e| format!("{}: {e}", f.display()))?;
                (c, f.file_name().unwrap().to_string_lossy().into_owned(), vec![])
            }
            [] if at.join(hpack::FILE).is_file() => {
                let (c, notes) = hpack::read(&at)?;
                (c, hpack::FILE.into(), notes)
            }
            [] => {
                w.notes.push(("a package", format!("{d}, where there is no .cabal file")));
                continue;
            }
            _ => return Err(format!("{} has several .cabal files", at.display())),
        };
        if read.iter().any(|r: &(String, Cabal, String, Vec<String>)| r.1.name == c.name) {
            return Err(format!("there are two packages {}", c.name));
        }
        read.push((d.clone(), c, file, notes));
    }
    if read.is_empty() {
        return Err(format!("{} names no package that is here", w.files.join(", ")));
    }
    let mut repos = BTreeMap::new();
    let home = Home::find()?;
    for (repo, at) in std::mem::take(&mut w.repos) {
        let name = name_of(&home, &repo, &at).unwrap_or_else(|e| {
            let guess = crate::manifest::repo_name(&repo);
            w.notes.push(("the name of a package", format!("in {}, taken to be {guess}: {e}", repo.url())));
            guess
        });
        repos.insert(name, (repo, at));
    }
    let local: BTreeMap<String, String> = read.iter().map(|r| (r.1.name.clone(), r.0.clone())).collect();
    let mut p = Project { versions: w.from.clone(), ..Project::default() };
    for (path, c, file, notes) in read {
        let mut k = package(&dir.join(&path), &path, &c, &local, &repos, &w).map_err(|e| format!("{}: {e}", if path == "." { file.clone() } else { format!("{path}/{file}") }))?;
        k.notes.extend(notes.into_iter().map(|n| ("settings", n)));
        k.file = file;
        p.packages.push(k);
    }
    // Nothing of the project itself uses these, but its packages may.
    let used = |n: &str| p.packages.iter().any(|k| k.m.requires.iter().any(|r| matches!(r, Require::Github { repo, .. } if repos.get(n).is_some_and(|x| x.0 == *repo))));
    let more: Vec<Require> = repos.iter().filter(|r| !used(r.0)).map(|(_, (repo, at))| Require::Github { repo: repo.clone(), at: at.clone() }).collect();
    if w.state.is_none() && w.from.is_none() {
        w.state = last_commit(dir).filter(|t| old(*t)).map(Moment::of);
        p.guessed = w.state.is_some();
    }
    p.packages.iter_mut().for_each(|k| k.m.state = w.state.clone());
    let all = p.packages.len() == 1;
    for k in p.packages.iter_mut().filter(|k| all || !k.m.bins.is_empty()) {
        k.m.requires.extend(more.iter().cloned());
    }
    (p.files, p.notes) = (w.files, w.notes);
    Ok(Some(p))
}

/// When the project changed last, if it is in a git repository. The repository may come
/// from anywhere, so no program that its settings name may run, and nothing is fetched.
fn last_commit(dir: &Path) -> Option<u64> {
    let mut c = std::process::Command::new("git");
    c.args(["--no-pager", "-c", "log.showSignature=false", "-c", "core.fsmonitor=false", "log", "-1", "--no-show-signature", "--format=%ct", "--", "."]);
    c.current_dir(dir).env("GIT_NO_LAZY_FETCH", "1").env("GIT_ALLOW_PROTOCOL", "").env("GIT_TERMINAL_PROMPT", "0").stdin(std::process::Stdio::null());
    String::from_utf8(c.output().ok().filter(|o| o.status.success())?.stdout).ok()?.trim().parse().ok()
}
/// A project that is still worked on should get what is new.
fn old(time: u64) -> bool {
    let now = std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).map_or(0, |d| d.as_secs());
    time + 182 * 86400 < now
}
/// `index-state`, for Hackage if there are several.
fn state(v: &str, w: &mut Whole) {
    for s in split_commas(v) {
        let s = s.trim().strip_prefix("hackage.haskell.org").unwrap_or(s).trim();
        match Moment::parse(s) {
            Some(m) => w.state = Some(m),
            None if s == "HEAD" || s.contains(' ') => {}
            None => w.notes.push(("settings", format!("index-state: {s}"))),
        }
    }
}

/// A package of a larger project needs its neighbours, which only the project knows.
fn outer(dir: &Path) -> Res<()> {
    let dir = std::fs::canonicalize(dir).map_err(|e| io(dir, e))?;
    if dir.join(".git").exists() {
        return Ok(());
    }
    let mut up = String::from("..");
    for a in dir.ancestors().skip(1).take(5) {
        if let Some(f) = ["cabal.project", "stack.yaml"].iter().find(|f| a.join(f).is_file()) {
            let w = if *f == "stack.yaml" { stack(a)? } else { cabal_project(a)? };
            if w.dirs.iter().any(|d| a.join(d).canonicalize().is_ok_and(|d| d == dir)) && w.dirs.len() > 1 {
                return Err(format!("this package belongs to the project in {up}, see {up}/{f}; `shsc init {up}' takes over all of its packages"));
            }
        }
        if a.join(".git").exists() {
            break;
        }
        up += "/..";
    }
    Ok(())
}

// ----- one package -----

fn add<T: PartialEq + Clone>(to: &mut Vec<T>, l: &[T]) {
    for x in l {
        if !to.contains(x) {
            to.push(x.clone());
        }
    }
}

fn same(a: &[String], b: &[String]) -> bool {
    a.iter().all(|x| b.contains(x)) && b.iter().all(|x| a.contains(x))
}

/// The extensions that are on in all modules of a part.
fn extensions(c: &Component) -> Vec<String> {
    let mut out = Vec::new();
    // The compiler's own default is GHC2021, and what older ones lack does no harm.
    if c.language == "GHC2024" {
        out.push(c.language.clone());
    }
    add(&mut out, &c.extensions);
    for o in &c.ghc_options {
        match o.strip_prefix("-X") {
            Some(x) => add(&mut out, &[x.to_string()]),
            None if o == "-cpp" => add(&mut out, &["CPP".to_string()]),
            None => {}
        }
    }
    out
}

fn and(a: Range, b: Range) -> Range {
    match (a, b) {
        (Range::Any, r) | (r, Range::Any) => r,
        (a, b) if a == b => a,
        (a, b) => Range::And(Box::new(a), Box::new(b)),
    }
}

fn package(dir: &Path, path: &str, c: &Cabal, local: &BTreeMap<String, String>, repos: &BTreeMap<String, (Repo, String)>, w: &Whole) -> Res<Package> {
    let mut notes: Vec<Note> = Vec::new();
    let mut flags: Flags = c.flags.iter().map(|f| (f.name.clone(), f.default)).collect();
    for (f, on) in w.own_flags.iter().chain(w.flags.get(&c.name).into_iter().flatten()) {
        if let Some(x) = flags.get_mut(f) {
            *x = *on;
        }
    }
    let env = Env { flags: &flags };
    let mut parts = Vec::new();
    for (l, exe) in c.libs.iter().map(|l| (l, false)).chain(c.exes.iter().map(|l| (l, true))) {
        let k = l.component(&env)?;
        if k.buildable {
            parts.push((l.name.clone(), exe, k));
        } else {
            let what = if exe { "program" } else { "library" };
            notes.push((what, format!("{}, which is not built with these flags or on this system", if l.name.is_empty() { &c.name } else { &l.name })));
        }
    }
    let libs: Vec<&Component> = parts.iter().filter(|p| !p.1).map(|p| &p.2).collect();
    let mut m = Manifest { dir: dir.into(), name: c.name.clone(), version: c.version.clone().unwrap_or(Version(vec![0])).to_string(), ..Manifest::default() };

    // Folders outside of the package cannot be named.
    let mut inside = |c: &Component| {
        let mut out = Vec::new();
        for d in &c.source_dirs {
            let d = join("", d);
            if d.starts_with("..") || d.starts_with('/') {
                notes.push(("source folder", format!("{d}, which is outside of the package")));
            } else {
                add(&mut out, &[d]);
            }
        }
        out
    };
    let dirs: Vec<Vec<String>> = parts.iter().map(|p| inside(&p.2)).collect();
    for (p, d) in parts.iter().zip(&dirs) {
        if !p.1 || libs.is_empty() {
            add(&mut m.sources, d);
        }
    }
    match libs.first() {
        Some(l) => m.extensions = extensions(l),
        None => m.extensions = parts.first().map(|p| extensions(&p.2)).unwrap_or_default(),
    }
    for (name, exe, k) in &parts {
        if !exe && !same(&extensions(k), &m.extensions) {
            notes.push(("settings", format!("the extensions of the library {name}, which are not those of the others")));
        }
    }

    for ((name, _, k), dirs) in parts.iter().zip(&dirs).filter(|p| p.0 .1) {
        if !(k.main.ends_with(".hs") || k.main.ends_with(".lhs")) {
            notes.push(("program", format!("{name}, whose main file is `{}'", k.main)));
            continue;
        }
        let file = dirs.iter().map(|d| join(d, &k.main)).find(|f| dir.join(f).is_file());
        let Some(file) = file else {
            notes.push(("program", format!("{name}, because there is no {}", k.main)));
            continue;
        };
        if let Some(i) = k.ghc_options.iter().position(|o| o == "-main-is") {
            notes.push(("settings", format!("-main-is {} of the program {name}; `main' has to be in the module Main", k.ghc_options.get(i + 1).map_or("", |s| s))));
        }
        let near = file.rsplit_once('/').map_or(".", |x| x.0).to_string();
        let own = extensions(k);
        let mut b = Bin { name: name.clone(), main: file.into(), ..Bin::default() };
        if same(&own, &m.extensions) {
            b.sources = dirs.iter().filter(|d| **d != near && !m.sources.contains(d)).cloned().collect();
        } else {
            b.sources = dirs.iter().filter(|d| **d != near).cloned().collect();
            b.extensions = Some(own);
        }
        m.bins.push(b);
    }

    let mut wants: Vec<(String, Vec<String>, Range)> = Vec::new();
    for d in parts.iter().flat_map(|p| &p.2.deps) {
        if d.name == c.name || c.libs.iter().any(|l| l.name == d.name) {
            continue;
        }
        match wants.iter_mut().find(|x| x.0 == d.name) {
            Some(x) => {
                add(&mut x.1, &d.libs);
                x.2 = and(x.2.clone(), d.range.clone());
            }
            None => wants.push((d.name.clone(), d.libs.clone(), d.range.clone())),
        }
    }
    for (name, libs, range) in wants {
        let range = w.ranges.iter().filter(|r| r.0 == name).fold(range, |a, r| and(a, r.1.clone()));
        if fixed(&name) {
            // There is only the one that comes with shsc, so a range says nothing.
            let v = builtin(&name).unwrap();
            if !range.has(&v) {
                notes.push(("version", format!("{name} {range}, because shsc comes with {v}")));
            }
        } else if let Some(p) = local.get(&name) {
            m.requires.push(Require::Path { name, path: between(path, p) });
        } else if let Some((repo, at)) = repos.get(&name) {
            m.requires.push(Require::Github { repo: repo.clone(), at: at.clone() });
        } else {
            m.requires.push(Require::Hackage { name, libs, range });
        }
    }
    m.flags = w.flags.iter().filter(|f| !local.contains_key(f.0)).map(|(p, f)| (p.clone(), f.clone())).collect();
    m.prefer = w.versions.clone();
    m.newer = w.newer.clone();

    let mut c_lib = CLib { name: c.name.clone(), origin: Origin::Path(String::new()), ..CLib::default() };
    match join("", &c.data_dir) {
        d if d.starts_with("..") || d.starts_with('/') => notes.push(("data folder", format!("{d}, which is outside of the package"))),
        d if d != "." => m.data_dir = d,
        _ => {}
    }
    for (_, _, k) in &parts {
        for o in &k.cpp_options {
            let ok = o.strip_prefix("-D").is_some_and(|d| d.starts_with(|c: char| c.is_ascii_alphabetic() || c == '_'));
            if ok {
                add(&mut m.cpp_options, &[o.clone()]);
            } else {
                notes.push(("cpp-options", o.clone()));
            }
        }
        for d in k.include_dirs.iter().map(|d| join("", d)) {
            if d.starts_with("..") || d.starts_with('/') {
                notes.push(("include folder", format!("{d}, which is outside of the package")));
            } else {
                add(&mut m.include_dirs, &[d]);
            }
        }
        for s in &k.c_sources {
            if cbuild::source(Path::new(s)) {
                add(&mut c_lib.sources, &[s.clone()]);
            } else {
                notes.push(("C code", s.clone()));
            }
        }
        for o in &k.cc_options {
            if clib::check(std::slice::from_ref(o), false).is_ok() {
                add(&mut c_lib.cflags, &[o.clone()]);
            } else {
                notes.push(("cc-options", o.clone()));
            }
        }
        for p in &k.pkgconfig {
            let (name, range) = p.split_once(' ').unwrap_or((p, ""));
            let range = clib::range(if range == "-any" { "" } else { range }).unwrap_or_else(|_| {
                notes.push(("version", format!("of the C library {p}")));
                String::new()
            });
            let l = CLib { name: name.into(), range, ..CLib::default() };
            if l.check().is_ok() && !m.links.iter().any(|x| x.name == l.name) {
                m.links.push(l);
            }
        }
        for n in &k.c_libs {
            let l = CLib { name: n.clone(), ..CLib::default() };
            // Those of C++ come with code in it.
            if !clib::always(n) && !["stdc++", "c++"].contains(&&**n) && l.check().is_ok() && !m.links.iter().any(|x| x.name == *n) {
                m.links.push(l);
            }
        }
        k.unused.iter().for_each(|u| notes.push(("settings", u.clone())));
        k.tools.iter().for_each(|t| notes.push(("build tool", t.clone())));
        if !k.signatures.is_empty() {
            notes.push(("settings", "signatures of Backpack".into()));
        }
        for (cond, now) in &k.platform {
            notes.push(("condition", format!("{cond} (here {})", if *now { "true" } else { "false" })));
        }
    }
    if !c_lib.sources.is_empty() {
        for d in &m.include_dirs {
            c_lib.cflags.push(format!("-I{d}"));
        }
        // One of the system may have the package's name.
        if m.links.iter().any(|l| l.name == c_lib.name) {
            c_lib.name += "-cbits";
        }
        m.links.push(c_lib);
    }
    if !matches!(c.build_type.as_str(), "Simple" | "Configure" | "") {
        notes.push(("build", format!("the {} build of Setup.hs", c.build_type.to_lowercase())));
    }
    let mut made = Vec::new();
    for d in dirs.iter().flatten() {
        for (ext, tool) in [("chs", "c2hs")] {
            // Without the module itself, which somebody may have put there.
            let l = glob(&dir.join(d), &format!("**/*.{ext}")).into_iter().filter(|f| f.starts_with(char::is_uppercase) && !dir.join(d).join(f).with_extension("hs").exists());
            add(&mut made, &l.map(|f| ("module", format!("{}, which {tool} would write", join(d, &f)))).collect::<Vec<_>>());
        }
    }
    notes.extend(made);
    for (kind, name) in &c.others {
        let kind = match kind.as_str() {
            "benchmark" => "benchmark",
            "test-suite" => "test suite",
            _ => "foreign library",
        };
        notes.push((kind, name.clone()));
    }
    for f in &c.flags {
        if c.libs.iter().chain(&c.exes).any(|l| l.flags_used().contains(&f.name)) {
            notes.push(("flag", format!("{} (taken as {})", f.name, if flags[&f.name] { "on" } else { "off" })));
        }
    }
    let mut out: Vec<Note> = Vec::new();
    add(&mut out, &notes);
    Ok(Package { path: path.into(), file: String::new(), m, notes: out, kept: false })
}

/// The way from one folder of the project to another.
fn between(from: &str, to: &str) -> String {
    let split = |p: &str| p.split('/').filter(|p| !p.is_empty() && *p != ".").map(str::to_string).collect::<Vec<_>>();
    let (a, b) = (split(from), split(to));
    let n = a.iter().zip(&b).take_while(|x| x.0 == x.1).count();
    let l: Vec<String> = a[n..].iter().map(|_| "..".to_string()).chain(b[n..].iter().cloned()).collect();
    if l.is_empty() { ".".into() } else { l.join("/") }
}

// ----- Cabal -----

/// The fields of a project file, with conditions decided and those of the files that
/// it imports.
fn fields(p: &Path, depth: u32) -> Res<Vec<Node>> {
    let text = std::fs::read(p).map_err(|e| io(p, e))?;
    let bad = |e: String| format!("{}: {e}", p.display());
    let ns = cabal::tree(&String::from_utf8_lossy(&text)).map_err(bad)?;
    let mut out = Vec::new();
    for n in cabal::decide(ns, &Env { flags: &Flags::new() }).map_err(bad)? {
        match &n {
            Node::Field { name, value } if name == "import" && !value.contains("://") && depth < 10 => {
                for f in words(value) {
                    out.extend(fields(&p.parent().unwrap_or(p).join(f), depth + 1)?);
                }
            }
            _ => out.push(n),
        }
    }
    Ok(out)
}

/// `allow-newer`, where `all`, `pkg-1.2:dep` and `^` are ways to write it.
fn newer(v: &str, w: &mut Whole) {
    let name = |p: &str| -> Option<String> {
        let p = p.trim().trim_start_matches('^');
        let p = p.rsplit_once('-').filter(|x| Version::parse(x.1).is_some()).map_or(p, |x| x.0);
        match p {
            "all" | "*" | "True" | "true" => Some("*".into()),
            p => crate::manifest::package_name(p).then(|| p.to_string()),
        }
    };
    for r in split_commas(v) {
        let new = match r.split_once(':') {
            Some((a, b)) => name(a).zip(name(b)).map(|(a, b)| if a == "*" { b } else { format!("{a}:{b}") }),
            None => name(r),
        };
        match new {
            Some(n) => add(&mut w.newer.0, &[n]),
            None if ["none", "False", "false"].contains(&r) => {}
            None => w.notes.push(("settings", format!("allow-newer: {r}"))),
        }
    }
}

fn cabal_project(dir: &Path) -> Res<Whole> {
    let mut w = Whole { files: vec!["cabal.project".into()], ..Whole::default() };
    let mut listed = false;
    let folders = |v: &str, must: bool, w: &mut Whole| {
        for p in words(v) {
            if p.contains("://") {
                w.notes.push(("a package", p));
                continue;
            }
            let found = if p.contains('*') { glob(dir, &p) } else { Some(join("", &p)).into_iter().filter(|p| dir.join(p).exists()).collect() };
            let mut any = false;
            for f in found {
                let d = if f.ends_with(".cabal") { f.rsplit_once('/').map_or(".", |x| x.0).to_string() } else { f };
                if !cabal_files(&dir.join(&d)).is_empty() || dir.join(&d).join(hpack::FILE).is_file() {
                    any = true;
                    add(&mut w.dirs, &[d]);
                }
            }
            if !any && must {
                w.notes.push(("a package", format!("{p}, where there is no .cabal file")));
            }
        }
    };
    let mut constraints = Vec::new();
    for n in fields(&dir.join("cabal.project"), 0)? {
        match n {
            Node::Field { name, value } => match name.as_str() {
                "packages" => {
                    listed = true;
                    folders(&value, true, &mut w);
                }
                "optional-packages" => folders(&value, false, &mut w),
                "constraints" => constraints.push(value),
                "flags" => signs(&value, &mut w.own_flags),
                "extra-packages" => split_commas(&value).iter().for_each(|p| w.notes.push(("a package", p.to_string()))),
                "allow-newer" => newer(&value, &mut w),
                "index-state" => state(&value, &mut w),
                "allow-older" | "import" if !value.trim().is_empty() => w.notes.push(("settings", format!("{name}: {}", value.split_whitespace().collect::<Vec<_>>().join(" ")))),
                _ => {}
            },
            Node::Section { kind, arg, body } => {
                let get = |k: &str| body.iter().find_map(|n| match n {
                    Node::Field { name, value } if name == k => Some(value.trim().to_string()),
                    _ => None,
                });
                match kind.as_str() {
                    "source-repository-package" => {
                        let at = get("tag").or(get("branch")).unwrap_or_default();
                        let subdirs = get("subdir").unwrap_or_default();
                        repositories(&get("location").unwrap_or_default(), &at, words(&subdirs).collect(), &mut w);
                    }
                    "package" => {
                        if let Some(f) = get("flags") {
                            signs(&f, if arg == "*" { &mut w.own_flags } else { w.flags.entry(arg).or_default() });
                        }
                    }
                    _ => {}
                }
            }
        }
    }
    if !listed {
        folders("./*.cabal", false, &mut w);
    }
    for c in constraints {
        for (name, rest) in split_commas(&c).into_iter().map(constraint) {
            match Range::parse(rest) {
                _ if rest.starts_with(['+', '-']) => signs(rest, w.flags.entry(name.into()).or_default()),
                Ok(r) => w.ranges.push((name.into(), r)),
                Err(_) => {}
            }
        }
    }
    w.flags.retain(|_, f| !f.is_empty());
    Ok(w)
}

/// `any.NAME WHAT`, as in `constraints`.
fn constraint(c: &str) -> (&str, &str) {
    let c = c.trim();
    let end = c.find(|c: char| !c.is_alphanumeric() && !"-.:".contains(c)).unwrap_or(c.len());
    (c[..end].rsplit(['.', ':']).next().unwrap(), c[end..].trim())
}

/// `+on -off`
fn signs(v: &str, to: &mut Flags) {
    for w in words(v) {
        if let Some(f) = w.strip_prefix(['+', '-']) {
            to.insert(f.to_ascii_lowercase(), w.starts_with('+'));
        }
    }
}

fn repositories(url: &str, at: &str, subdirs: Vec<String>, w: &mut Whole) {
    let t = ["git://", "ssh://", "git+https://", "https://", "http://"].iter().find_map(|p| url.strip_prefix(p)).unwrap_or(url);
    let t = t.strip_prefix("git@").unwrap_or(t).replacen("github.com:", "github.com/", 1);
    let subdirs = if subdirs.is_empty() { vec![String::new()] } else { subdirs };
    for d in subdirs {
        let d = join("", &d);
        match Repo::parse(&t) {
            Ok((r, _)) if !at.is_empty() && !d.starts_with("..") => w.repos.push((Repo { dir: if d == "." { String::new() } else { d }, ..r }, at.into())),
            _ => w.notes.push(("a package", format!("in the repository {url}; only those on GitHub with a tag or commit work"))),
        }
    }
}

fn freeze(dir: &Path, w: &mut Whole) -> Res<()> {
    let f = "cabal.project.freeze";
    for n in fields(&dir.join(f), 0)? {
        let Node::Field { name, value } = n else { continue };
        if name == "index-state" && w.state.is_none() {
            state(&value, w);
        }
        if name == "constraints" {
            for (name, rest) in split_commas(&value).into_iter().map(constraint) {
                if let Ok(Range::Eq(v)) = Range::parse(rest) {
                    w.versions.push((name.into(), v));
                }
            }
        }
    }
    w.from = Some(f.into());
    Ok(())
}

// ----- Stack -----

fn yaml_file(p: &Path) -> Res<yaml::Node> {
    let text = std::fs::read(p).map_err(|e| io(p, e))?;
    yaml::parse_any(&String::from_utf8_lossy(&text)).map_err(|e| format!("{}:{e}", p.display()))
}

fn stack(dir: &Path) -> Res<Whole> {
    let p = dir.join("stack.yaml");
    let bad = |e: String| format!("{}:{e}", p.display());
    let root = yaml_file(&p)?;
    let mut w = Whole { files: vec!["stack.yaml".into()], ..Whole::default() };
    match root.get("packages") {
        None => w.dirs.push(".".into()),
        Some(l) => {
            for d in l.list().map_err(bad)? {
                // Old files had repositories here as well.
                match d.word() {
                    Ok(d) if !d.contains("://") => add(&mut w.dirs, &[join("", d)]),
                    _ => extra(dir, d, &mut w),
                }
            }
        }
    }
    for d in root.get("extra-deps").map_or(Ok(&[][..]), yaml::Node::list).map_err(bad)? {
        extra(dir, d, &mut w);
    }
    stack_flags(&root, &mut w).map_err(bad)?;
    if root.get("allow-newer").is_some_and(|v| v.yes() == Ok(true)) {
        w.newer.0.push("*".into());
    }
    Ok(w)
}

fn stack_flags(root: &yaml::Node, w: &mut Whole) -> Res<()> {
    for (p, fs) in root.get("flags").map_or(Ok(&[][..]), yaml::Node::map)? {
        let to = w.flags.entry(p.word()?.into()).or_default();
        for (f, on) in fs.map()? {
            to.insert(f.word()?.to_ascii_lowercase(), on.yes()?);
        }
    }
    w.flags.retain(|_, f| !f.is_empty());
    Ok(())
}

/// `NAME-VERSION@…`
fn release(s: &str) -> Option<(String, Version)> {
    let (n, v) = s.split('@').next()?.trim().rsplit_once('-')?;
    Some((n.into(), Version::parse(v)?))
}

/// One of the `extra-deps`: a version from Hackage, a repository or a folder.
fn extra(dir: &Path, d: &yaml::Node, w: &mut Whole) {
    let get = |k: &str| d.get(k).and_then(|v| v.word().ok()).unwrap_or("");
    if let Ok(s) = d.word() {
        match release(s) {
            Some(r) => w.versions.push(r),
            None if !s.contains("://") && dir.join(s).is_dir() => add(&mut w.dirs, &[join("", s)]),
            None => w.notes.push(("a package", s.into())),
        }
    } else if d.get("git").is_some() || d.get("github").is_some() {
        let url = if get("git").is_empty() { format!("github.com/{}", get("github")) } else { get("git").into() };
        let subdirs = d.get("subdirs").and_then(|s| s.words().ok()).unwrap_or_default();
        repositories(&url, get("commit"), subdirs.into_iter().map(str::to_string).collect(), w);
    } else {
        w.notes.push(("a package", ["url", "archive", "hg", "location"].iter().map(|k| get(k)).find(|v| !v.is_empty()).unwrap_or("in stack.yaml").into()));
    }
}

const SNAPSHOTS: &str = "https://raw.githubusercontent.com/commercialhaskell/stackage-snapshots/master/";

/// The versions of the snapshot. Not having them is no reason to fail.
fn stack_versions(dir: &Path, w: &mut Whole) {
    match snapshot(dir) {
        Ok((name, l)) => {
            // The project's own `extra-deps` come first.
            let own = std::mem::take(&mut w.versions);
            w.versions = l.into_iter().filter(|v| !own.iter().any(|o| o.0 == v.0)).collect();
            w.versions.extend(own);
            w.from = Some(format!("the snapshot {name}"));
        }
        Err(e) => w.notes.push(("versions", format!("of Stack's snapshot: {e}"))),
    }
}

fn snapshot(dir: &Path) -> Res<(String, Vec<(String, Version)>)> {
    let root = yaml_file(&dir.join("stack.yaml"))?;
    let s = root.get("snapshot").or(root.get("resolver")).ok_or("stack.yaml names none")?;
    let s = s.word().or_else(|_| s.get("url").ok_or("it cannot be understood")?.word().map_err(|_| "it cannot be understood"))?;
    let path = match s.split_once('-') {
        Some(("lts", v)) if Version::parse(v).is_some_and(|v| v.0.len() == 2) => format!("lts/{}.yaml", v.replace('.', "/")),
        Some(("nightly", d)) => {
            let l: Option<Vec<u32>> = d.split('-').map(|n| n.parse().ok()).collect();
            let l = l.filter(|l| l.len() == 3).ok_or_else(|| format!("there is no {s}"))?;
            format!("nightly/{}/{}/{}.yaml", l[0], l[1], l[2])
        }
        _ => s.strip_prefix(SNAPSHOTS).ok_or_else(|| format!("{s} is not one of Stackage"))?.to_string(),
    };
    let text = fetch::get(&format!("{SNAPSHOTS}{path}"), "text/plain", 16 << 20)?;
    // Stack's lockfile knows the hash of the file.
    let lock = yaml_file(&dir.join("stack.yaml.lock")).ok();
    let first = lock.as_ref().and_then(|l| l.get("snapshots")?.list().ok()?.first()?.get("completed"));
    let hash = first.filter(|f| f.get("url").and_then(|u| u.word().ok()).is_some_and(|u| u.ends_with(&path))).and_then(|f| f.get("sha256")?.word().ok());
    if hash.is_some_and(|h| h != fetch::sha256(&text)) {
        return Err(format!("{path} does not have the hash in stack.yaml.lock"));
    }
    let n = yaml::parse_any(&String::from_utf8_lossy(&text)).map_err(|e| format!("{path}:{e}"))?;
    let l = n.get("packages").map_or(Ok(&[][..]), yaml::Node::list)?;
    Ok((s.rsplit('/').next().unwrap().into(), l.iter().filter_map(|p| release(p.get("hackage")?.word().ok()?)).collect()))
}

/// Where the packages of a project are.
pub fn folder(root: &Path, k: &Package) -> PathBuf {
    if k.path == "." { root.into() } else { root.join(&k.path) }
}
