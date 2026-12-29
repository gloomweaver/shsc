//! C libraries that are built from source: files or folders of the project, and
//! repositories on GitHub.
//!
//! ```text
//! c/obj/HASH.o                  one compiled file, with what it was made from
//! c/vec-1a2b/libvec-HASH.a      the files of a library
//! c/raylib-1a2b/out-HASH/       what a project with a build system installs
//! c/raylib-1a2b/out-HASH/bodies where its functions are written, for editors
//! c/raylib-1a2b/current         how to use it
//! ```
//!
//! Plain C files are only compiled. A project with a build system (`ctools`) runs its
//! own scripts, so this is only for libraries that the project itself asks for, and an
//! editor never builds.
use crate::clib::{always, harmless, pkg_config, units, CLib, Found, How, Origin};
use crate::fetch::sha256;
use crate::ctools::{archives, closed, copy_archive, ext, files, first, library, missing, run, Build, Compiled, Tool};
use crate::lock::{Pin, LOCK};
use crate::store::{copy_all, io, temp, write_file, Home};
use cimport::bodies::{self, Code, Unit};
use std::time::{Duration, SystemTime, UNIX_EPOCH};
use std::collections::{BTreeSet, HashMap};
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

type Res<T> = Result<T, String>;

/// Finds or builds a library. `pin` is what the lockfile says about a repository.
/// Without `build` this takes what is there already.
pub fn find(home: &Home, dir: &Path, l: &CLib, pin: Option<&Pin>, build: bool) -> Res<Found> {
    let name = &l.name;
    let (src, id) = match &l.origin {
        Origin::System => return l.find(dir),
        Origin::Path(p) => {
            let src = if p.is_empty() { dir.to_path_buf() } else { dir.join(p) };
            if !src.is_dir() {
                return Err(format!("the C library {name}: there is no folder {}", src.display()));
            }
            let id = src.display().to_string();
            (src, id)
        }
        Origin::Github { repo, .. } => {
            let pin = pin.ok_or_else(|| format!("{name} is not in {LOCK} yet; run `shsc install'"))?;
            let e = match repo.fetched_with(home, &pin.commit, &pin.modules) {
                Some(e) => e,
                None if build => repo.fetch_with(home, &pin.commit, &pin.modules)?,
                None => return Err(format!("{name} has not been fetched yet; run `shsc install'")),
            };
            if e.tree != pin.tree {
                return Err(format!("the files of {} have the hash {}, but {LOCK} says {}", repo.url(), e.tree, pin.tree));
            }
            let src = e.dir.join(&repo.dir);
            if !src.is_dir() {
                return Err(format!("{} has no folder {}", repo.path, repo.dir));
            }
            (src, format!("{} {}", pin.tree, repo.dir))
        }
    };
    let own = matches!(l.origin, Origin::Path(_));
    let extra = l.given(dir);
    let plain = |files| Files { home, l, src: &src, own, cflags: &extra.0 }.find(files, &id, build);
    let mut f = match kind(l, &src)? {
        Kind::Files(files) => plain(files)?,
        Kind::Tool(tool) => match (Project { home, l, src: &src, own, cflags: &extra.0, tool }).find(&id, build)? {
            Some(f) => f,
            None => plain(sources(&src))?,
        },
    };
    // Behind the library, which may need them.
    f.libs.extend(extra.1);
    f.cflags.extend(extra.0);
    f.how = How::Built;
    Ok(f)
}

/// Where the source of a library is, once it was fetched.
fn source_of(home: &Home, dir: &Path, l: &CLib, pin: Option<&Pin>) -> Option<PathBuf> {
    match &l.origin {
        Origin::System => None,
        Origin::Path(p) => Some(dir.join(p)),
        Origin::Github { repo, .. } => pin.and_then(|p| repo.fetched_with(home, &p.commit, &p.modules)).map(|e| e.dir.join(&repo.dir)),
    }
}

/// The build system for a library that was fetched, if it needs one.
pub fn tool(home: &Home, dir: &Path, l: &CLib, pin: Option<&Pin>) -> Option<Tool> {
    match kind(l, &source_of(home, dir, l, pin)?) {
        Ok(Kind::Tool(t)) => Some(t),
        _ => None,
    }
}

enum Kind {
    /// To compile one by one, perhaps none.
    Files(Vec<PathBuf>),
    Tool(Tool),
}

fn kind(l: &CLib, src: &Path) -> Res<Kind> {
    let name = &l.name;
    if !l.commands.is_empty() {
        return Ok(Kind::Tool(Tool::Commands));
    }
    if !l.sources.is_empty() {
        let files: Vec<PathBuf> = l.sources.iter().map(|s| src.join(s)).collect();
        if let Some(f) = files.iter().find(|f| !f.is_file()) {
            return Err(format!("the C library {name}: there is no file {}", f.display()));
        }
        return Ok(Kind::Files(files));
    }
    let there = Tool::all(src);
    if let Some(t) = l.tool() {
        // `-C src` or `-f x.mk` says where it is.
        let elsewhere = t == Tool::Make && l.make.iter().any(|w| w == "-C" || w == "-f");
        return match there.contains(&t) || elsewhere {
            true => Ok(Kind::Tool(t)),
            false => Err(format!("{name} has nothing for {}, only for: {}", t.name(), if there.is_empty() { "nothing else".into() } else { there.iter().map(|t| t.name()).collect::<Vec<_>>().join(", ") })),
        };
    }
    if l.build.is_empty() {
        if let Some(t) = there.first() {
            return Ok(Kind::Tool(*t));
        }
        let others = [("build.zig", "zig build"), ("SConstruct", "scons"), ("MODULE.bazel", "bazel build //..."), ("WORKSPACE", "bazel build //..."), ("xmake.lua", "xmake"), ("premake5.lua", "premake5 gmake && make"), ("build.sh", "sh build.sh")];
        if let Some((f, command)) = others.iter().find(|t| src.join(t.0).is_file()) {
            return Err(format!(
                "{name} is built with {}, which shsc does not know. Give the commands, and what they make:\n  \
                 shsc link {} --command \"{command}\" --library FILE.a --include include\n\
                 or, if a few C files are all of it, name them:\n  shsc link {} --sources \"FILE.c ...\"",
                if *f == "build.sh" { "a script (build.sh)" } else { f }, asked(l, src), asked(l, src)
            ));
        }
    }
    let c = sources(src);
    let header = |d: &Path| list(d).iter().any(|p| ext(p) == "h");
    if c.is_empty() && !header(src) && !header(&src.join("include")) {
        return Err(format!("{} has no C files, headers or build system that shsc knows", src.display()));
    }
    Ok(Kind::Files(c))
}

/// How to name a library to `shsc link`.
fn asked(l: &CLib, src: &Path) -> String {
    match &l.origin {
        Origin::Github { .. } => l.address(),
        _ => src.display().to_string(),
    }
}

fn list(d: &Path) -> Vec<PathBuf> {
    fs::read_dir(d).into_iter().flatten().flatten().map(|e| e.path()).filter(|p| p.is_file()).collect()
}
/// The C files of a project that does not say more.
fn sources(src: &Path) -> Vec<PathBuf> {
    let mut c = [list(src), list(&src.join("src"))].concat();
    c.retain(|p| source(p));
    c.sort();
    c
}

fn cxx(p: &Path) -> bool {
    ["cc", "cpp", "cxx", "C"].contains(&ext(p))
}
pub fn source(p: &Path) -> bool {
    ext(p) == "c" || cxx(p)
}
pub(crate) const CXX: &str = if cfg!(target_os = "macos") { "-lc++" } else { "-lstdc++" };

/// Changes when the file does.
fn stamp(p: &Path) -> String {
    let Ok(m) = fs::metadata(p) else { return "-".into() };
    let t = m.modified().ok().and_then(|t| t.duration_since(std::time::UNIX_EPOCH).ok());
    format!("{}.{}", t.map_or(0, |t| t.as_nanos()), m.len())
}

/// Changes when anything in a folder does.
pub fn stamp_all(dir: &Path) -> String {
    fn walk(d: &Path, out: &mut Vec<String>) {
        for e in fs::read_dir(d).into_iter().flatten().flatten() {
            let (p, name) = (e.path(), e.file_name());
            match e.file_type() {
                Ok(t) if t.is_dir() && name != ".git" => walk(&p, out),
                Ok(t) if !t.is_dir() => out.push(format!("{} {}", p.display(), stamp(&p))),
                _ => {}
            }
        }
    }
    let mut out = Vec::new();
    walk(dir, &mut out);
    out.sort();
    sha256(out.join("\n").as_bytes())
}

/// The C compiler, as something that changes when it is updated.
fn compiler() -> Res<String> {
    let path = std::env::var_os("PATH").unwrap_or_default();
    let cc = std::env::split_paths(&path).map(|d| d.join("cc")).find(|p| p.is_file()).ok_or_else(|| missing(&["cc"]))?;
    let cc = fs::canonicalize(&cc).unwrap_or(cc);
    Ok(format!("{} {} {}-{}", cc.display(), stamp(&cc), std::env::consts::ARCH, std::env::consts::OS))
}

/// The folder for what is made of a library.
fn place(home: &Home, name: &str, id: &[&str]) -> Res<PathBuf> {
    let d = home.dir.join("c").join(format!("{name}-{}", &sha256(id.join("\0").as_bytes())[..12]));
    fs::create_dir_all(&d).map_err(|e| io(&d, e))?;
    Ok(d)
}

/// Removes what newer builds replaced, unless a program may just be using it.
fn sweep(dir: &Path, keep: &Path, like: &str) {
    for e in fs::read_dir(dir).into_iter().flatten().flatten() {
        let p = e.path();
        let old = e.metadata().and_then(|m| m.modified()).ok().and_then(|t| t.elapsed().ok()).is_some_and(|d| d.as_secs() > 3600);
        if p != keep && old && e.file_name().to_string_lossy().starts_with(like) {
            let _ = if p.is_dir() { fs::remove_dir_all(&p) } else { fs::remove_file(&p) };
        }
    }
}

// ----- plain files -----

struct Files<'a> {
    home: &'a Home,
    l: &'a CLib,
    src: &'a Path,
    /// Not from elsewhere, so warnings are of interest.
    own: bool,
    cflags: &'a [String],
}

/// A compiled file.
struct Object {
    file: PathBuf,
    /// It and all headers it read, each with a stamp in front.
    from: Vec<String>,
    /// It has a function `main`.
    main: bool,
}

impl Files<'_> {
    fn find(&self, files: Vec<PathBuf>, id: &str, build: bool) -> Res<Found> {
        let name = &self.l.name;
        let mut dirs: Vec<PathBuf> = files.iter().filter_map(|f| f.parent()).map(Path::to_path_buf).collect();
        let all = [self.src.to_path_buf(), self.src.join("include"), self.src.join("src")];
        if self.l.sources.is_empty() {
            dirs.extend(all.iter().cloned());
        }
        dirs.sort();
        dirs.dedup();
        let mut seen = BTreeSet::new();
        let given: Vec<PathBuf> = self.l.include.iter().map(|d| self.src.join(d)).collect();
        if let Some(d) = given.iter().find(|d| !d.is_dir()) {
            return Err(format!("the C library {name}: there is no folder {}", d.display()));
        }
        dirs.extend(given.iter().cloned());
        let include = given.iter().chain(&dirs).chain(&all).filter(|d| d.is_dir() && seen.insert(d.to_path_buf()));
        let cflags: Vec<String> = include.map(|d| format!("-I{}", d.display())).collect();
        let mut out = Found { cflags: cflags.clone(), dirs, ..Found::default() };
        if files.is_empty() {
            return Ok(out);
        }
        let mut flags: Vec<String> = ["-O2", "-fPIC", "-ffunction-sections", "-fdata-sections"].map(String::from).to_vec();
        if !self.own {
            flags.push("-w".into());
        }
        flags.extend(cflags);
        flags.extend(self.cflags.iter().cloned());
        let args = [vec!["cc".to_string()], flags.clone()].concat();
        let unit = |f: &PathBuf| Unit { dir: self.src.into(), args: args.clone(), file: f.clone(), unless_main: self.l.sources.is_empty() };
        out.code.push(Code::Units(files.iter().map(unit).collect()));
        if !build {
            return Ok(out);
        }
        let key = format!("{}\n{}", compiler()?, flags.join("\n"));
        let objects = crate::project::parallel(&files, |f| self.object(f, &flags, &key))?;
        let mut objects: Vec<Object> = objects.into_iter().collect::<Res<_>>()?;
        out.files = objects.iter().flat_map(|o| &o.from).filter_map(|l| Some(l.split_once(' ')?.1.into())).collect();
        if self.l.sources.is_empty() {
            // Examples and tests between the files.
            objects.retain(|o| !o.main);
        }
        let dir = place(self.home, name, &[id, &key, &self.l.sources.join("\0")])?;
        let all: Vec<String> = objects.iter().map(|o| format!("{} {}", o.file.display(), o.from.join("\n"))).collect();
        let lib = dir.join(format!("lib{name}-{}.a", &sha256(all.join("\n").as_bytes())[..12]));
        if !lib.is_file() {
            let tmp = temp(&dir, "a");
            let (ok, e) = run(Command::new("ar").arg("rcs").arg(&tmp).args(objects.iter().map(|o| &o.file)))?;
            if !ok {
                return Err(format!("ar failed for {name}:\n{e}"));
            }
            fs::rename(&tmp, &lib).map_err(|e| io(&lib, e))?;
            sweep(&dir, &lib, "lib");
        }
        out.libs.push(lib.display().to_string());
        if files.iter().any(|f| cxx(f)) {
            out.libs.push(CXX.into());
        }
        Ok(out)
    }

    fn object(&self, f: &Path, flags: &[String], key: &str) -> Res<Res<Object>> {
        let dir = self.home.dir.join("c/obj");
        let base = dir.join(sha256(format!("{}\n{key}", f.display()).as_bytes()));
        let (obj, list) = (base.with_extension("o"), base.with_extension("in"));
        let read = || -> Option<Object> {
            let t = fs::read_to_string(&list).ok()?;
            let (main, from) = t.split_once('\n')?;
            let from: Vec<String> = from.lines().map(str::to_string).collect();
            let fresh = from.iter().all(|l| l.split_once(' ').is_some_and(|(s, f)| stamp(Path::new(f)) == s));
            (fresh && obj.is_file()).then(|| Object { file: obj.clone(), from, main: main == "main" })
        };
        if let Some(o) = read() {
            return Ok(Ok(o));
        }
        fs::create_dir_all(&dir).map_err(|e| io(&dir, e))?;
        // Taken before compiling, so that a change during it is not lost.
        let before = std::time::SystemTime::now();
        let (tmp, deps) = (temp(&dir, "o"), temp(&dir, "d"));
        let (ok, text) = run(Command::new("cc").args(flags).args(["-c", "-MMD", "-MF"]).arg(&deps).arg("-o").arg(&tmp).arg(f))?;
        let made = fs::read_to_string(&deps).unwrap_or_default();
        let _ = fs::remove_file(&deps);
        if !ok {
            let _ = fs::remove_file(&tmp);
            // All files get their turn, so this is no failure of the others.
            return Ok(Err(format!("the C code of {} does not compile:\n{}", self.l.name, first(&text, 40))));
        }
        if !text.trim().is_empty() {
            eprintln!("{}", text.trim_end());
        }
        let main = run(Command::new("nm").arg("-g").arg(&tmp)).is_ok_and(|(_, t)| t.lines().any(|l| l.ends_with(" T main") || l.ends_with(" T _main")));
        let changed = |p: &Path| fs::metadata(p).and_then(|m| m.modified()).is_ok_and(|t| t > before);
        let from: Vec<String> = prerequisites(&made).iter().map(|p| std::path::absolute(p).unwrap_or(p.into())).map(|p| format!("{} {}", if changed(&p) { "?".into() } else { stamp(&p) }, p.display())).collect();
        fs::rename(&tmp, &obj).map_err(|e| io(&obj, e))?;
        write_file(&list, format!("{}\n{}\n", if main { "main" } else { "-" }, from.join("\n")).as_bytes())?;
        Ok(Ok(Object { file: obj, from, main }))
    }
}

/// The files in a rule for make, as compilers write it.
fn prerequisites(s: &str) -> Vec<String> {
    let s = s.replace("\\\n", " ");
    let s = s.split_once(": ").map_or("", |x| x.1);
    let (mut out, mut cur, mut cs) = (Vec::new(), String::new(), s.chars().peekable());
    while let Some(c) = cs.next() {
        match c {
            '\\' if matches!(cs.peek(), Some(' ' | '#')) => cur.extend(cs.next()),
            '$' if cs.peek() == Some(&'$') => cur.extend(cs.next()),
            c if c.is_whitespace() => out.extend(Some(std::mem::take(&mut cur)).filter(|w| !w.is_empty())),
            c => cur.push(c),
        }
    }
    out.extend(Some(cur).filter(|w| !w.is_empty()));
    out
}

// ----- projects with a build system -----

struct Project<'a> {
    home: &'a Home,
    l: &'a CLib,
    src: &'a Path,
    /// A folder of this machine, which may change, so only what changed is built again.
    /// Others are copied for one build.
    own: bool,
    cflags: &'a [String],
    tool: Tool,
}

impl Project<'_> {
    /// Nothing if the project has no library to build, only C files.
    fn find(&self, id: &str, build: bool) -> Res<Option<Found>> {
        let (l, name) = (self.l, &self.l.name);
        let pairs = |p: &[(String, String)]| p.iter().map(|(k, v)| format!("-D{k}={v}")).collect::<Vec<_>>().join("\0");
        let options = match self.tool {
            Tool::Cmake => pairs(&l.cmake),
            Tool::Meson => pairs(&l.meson),
            Tool::Autotools => [&l.configure[..], &["\n".into()], &l.make].concat().join("\0"),
            Tool::Make => l.make.join("\0"),
            Tool::Commands => l.commands.join("\0"),
        };
        let results = if l.library.is_empty() && l.include.is_empty() { String::new() } else { format!("{:?} {:?}", l.library, l.include) };
        let version = if self.tool == Tool::Cmake { "cmake 4".into() } else { format!("{} 4", self.tool.name()) };
        let dir = place(self.home, name, &[&version, id, &compiler()?, &options, &(self.cflags.join("\0") + &results)])?;
        let current = dir.join("current");
        let key = || if self.own { stamp_all(self.src) } else { "1".into() };
        let read = |key: Option<&str>| -> Option<Option<Found>> {
            let t = fs::read_to_string(&current).ok()?;
            let mut lines = t.lines();
            let mut f = Found { watch: vec![current.clone()], ..Found::default() };
            let made_for = lines.next()?;
            if key.is_some_and(|k| k != made_for) {
                return None;
            }
            for l in lines {
                match l.split_once('\t')? {
                    ("files", _) => return Some(None),
                    ("c", w) => f.cflags.push(w.into()),
                    ("l", w) => f.libs.push(w.into()),
                    ("v", w) => f.version = Some(w.into()),
                    ("b", w) => f.code.push(Code::List(w.into())),
                    ("d", w) if !Path::new(w).is_dir() => return None,
                    _ => {}
                }
            }
            Some(Some(f))
        };
        if !build {
            return read(None).ok_or_else(|| format!("{name} has not been built yet; run `shsc install'"));
        }
        if let Some(f) = read(Some(&key())) {
            return Ok(f);
        }
        // Two builds at once would be in each other's way.
        let lock = dir.join("lock");
        let lock = fs::File::create(&lock).map_err(|e| io(&lock, e))?;
        lock.lock().map_err(|e| e.to_string())?;
        let key = key();
        if let Some(f) = read(Some(&key)) {
            return Ok(f);
        }
        let f = self.build(&dir, &sha256(key.as_bytes())[..12])?;
        let mut t = key + "\n";
        let Some(f) = f else {
            write_file(&current, (t + "files\t\n").as_bytes())?;
            return Ok(None);
        };
        f.cflags.iter().for_each(|w| t += &format!("c\t{w}\n"));
        f.libs.iter().for_each(|w| t += &format!("l\t{w}\n"));
        f.version.iter().for_each(|w| t += &format!("v\t{w}\n"));
        f.dirs.iter().for_each(|w| t += &format!("d\t{}\n", w.display()));
        for c in &f.code {
            if let Code::List(p) = c {
                t += &format!("b\t{}\n", p.display());
            }
        }
        write_file(&current, t.as_bytes())?;
        Ok(Some(Found { watch: vec![current], dirs: vec![], ..f }))
    }

    fn build(&self, dir: &Path, key: &str) -> Res<Option<Found>> {
        let (work, copy, own) = (dir.join("build"), dir.join("src"), dir.join("tool"));
        let once = if self.own { "" } else { ", once for this machine" };
        eprintln!("Building {} with {}{once}", self.l.name, self.tool.name());
        let Origin::Github { repo, .. } = &self.l.origin else {
            if self.tool.apart() {
                return self.build_in(dir, self.src, &work, &own, key, String::new());
            }
            // Kept, so that make sees what changed.
            mirror(self.src, &copy, &dir.join("copied"))?;
            return self.build_in(dir, &copy, &work, &own, key, String::new());
        };
        let clean = || {
            for d in [&copy, &work, &own] {
                let _ = fs::remove_dir_all(d);
            }
        };
        clean();
        let mut root = self.src;
        for _ in Path::new(&repo.dir).components() {
            root = root.parent().unwrap();
        }
        copy_all(root, &copy)?;
        settle(&copy);
        // Without a slash at the end, as paths are compared.
        let src: PathBuf = copy.join(self.src.strip_prefix(root).unwrap()).components().collect();
        // Linked before shsc knew about them.
        let empty = fs::read_to_string(root.join(".gitmodules")).is_ok_and(|t| t.lines().filter_map(|l| l.trim().strip_prefix("path")?.trim_start().strip_prefix('=')).any(|p| fs::read_dir(root.join(p.trim())).map_or(true, |mut d| d.next().is_none())));
        let hint = if empty { format!("\nSome of its git submodules are not there, which may be why. If {LOCK} is from an older shsc, `shsc link {}' fetches them.", self.l.address()) } else { String::new() };
        let r = self.build_in(dir, &src, &work, &own, key, hint);
        clean();
        r
    }

    fn build_in(&self, dir: &Path, src: &Path, work: &Path, own: &Path, key: &str, hint: String) -> Res<Option<Found>> {
        let (l, name) = (self.l, &self.l.name);
        let (prefix, stage, out, log) = (dir.join("prefix"), dir.join("stage"), dir.join(format!("out-{key}")), dir.join("log"));
        for d in [&stage, &prefix, &out] {
            let _ = fs::remove_dir_all(d);
        }
        let mut b = Build { l, tool: self.tool, src, work, prefix: &prefix, stage: &stage, own, cflags: self.cflags, log: &log, said: String::new(), hint };
        b.go()?;
        // What was installed, whichever way.
        let staged = stage.join(prefix.strip_prefix("/").unwrap_or(&prefix));
        let from = [staged, prefix.clone(), stage.join("usr/local"), stage.join("usr"), stage.clone()].into_iter().find(|d| d.is_dir());
        match from {
            Some(d) => fs::rename(&d, &out).map_err(|e| io(&out, e))?,
            None => fs::create_dir_all(&out).map_err(|e| io(&out, e))?,
        }
        let _ = (fs::remove_dir_all(&stage), fs::remove_dir_all(&prefix));

        let made = if self.tool.apart() { work } else { src };
        let mut libs = self.libraries(made, &out)?;
        libs.sort();
        let include = out.join("include");
        if libs.is_empty() && !include.is_dir() && self.tool != Tool::Cmake {
            // Many a small project only has a Makefile for its tests.
            if self.tool == Tool::Make && l.make.is_empty() && l.build.is_empty() && !sources(self.src).is_empty() {
                eprintln!("note: the Makefile of {name} makes no library, so its C files are compiled as they are");
                return Ok(None);
            }
            return Err(self.unclear(&log));
        }
        let headers = self.headers(made, &include)?;
        if libs.is_empty() && !include.is_dir() {
            return Err(self.unclear(&log));
        }
        let mut f = Found { dirs: vec![out.clone()], ..Found::default() };

        // What the project itself says about using it.
        let mut pcs = Vec::new();
        files(&out, &mut |p| if ext(p) == "pc" { pcs.push(p.to_path_buf()) });
        pcs.sort();
        let names: Vec<&str> = pcs.iter().filter_map(|p| p.file_stem()?.to_str()).collect();
        let dirs: Vec<PathBuf> = pcs.iter().filter_map(|p| Some(p.parent()?.to_path_buf())).collect::<BTreeSet<_>>().into_iter().collect();
        if let Some(pc) = pkg_config(&names, &dirs) {
            let moved = |w: &String| w.replace(&prefix.display().to_string(), &out.display().to_string());
            f.cflags = pc.cflags.iter().map(moved).collect();
            f.libs = pc.libs.iter().map(moved).collect();
            f.version = pc.version;
        }
        // In front, so that nothing of the system comes before them.
        let mut own: Vec<String> = headers.iter().map(|d| format!("-I{}", d.display())).collect();
        own.retain(|d| !f.cflags.contains(d));
        f.cflags = [own, f.cflags].concat();
        // `#include "x.h"' for a header that was installed as `x/x.h'. It comes last, so
        // that names such as `string.h' still mean those of the system.
        if self.tool != Tool::Cmake && include.is_dir() && list(&include).is_empty() {
            let inner: Vec<PathBuf> = fs::read_dir(&include).into_iter().flatten().flatten().map(|e| e.path()).collect();
            if let [d] = &inner[..] {
                if !f.cflags.contains(&format!("-I{}", d.display())) {
                    f.cflags.extend(["-idirafter".to_string(), d.display().to_string()]);
                }
            }
        }
        // Archives by their path, for the same reason.
        let at = |w: &str| {
            let n = w.strip_prefix("-l")?;
            // `-l:libx.a` names a file.
            let n = n.strip_prefix(":lib").and_then(|n| n.strip_suffix(".a")).unwrap_or(n);
            libs.iter().find(|p| ext(p) == "a" && p.file_stem().is_some_and(|s| s.to_str().and_then(|s| s.strip_prefix("lib")) == Some(n)))
        };
        let mut more: Vec<Vec<String>> = Vec::new();
        let mut archives: Vec<PathBuf> = Vec::new();
        for u in units(&std::mem::take(&mut f.libs)) {
            match at(&u[0]) {
                Some(p) if archives.contains(p) => {}
                Some(p) => archives.push(p.clone()),
                None if u[0].strip_prefix("-L").is_some_and(|d| Path::new(d).starts_with(&out)) => {}
                None => more.push(u),
            }
        }
        // Next to `libx.a', `libx.1.dylib' is the same library.
        let twin = |p: &Path| libs.iter().any(|a| ext(a) == "a" && (stem(a) == stem(p) || stem(p).strip_prefix(stem(a)).is_some_and(|r| r.starts_with('.'))));
        for p in &libs {
            if ext(p) == "a" && !archives.contains(p) {
                archives.push(p.clone());
            } else if ext(p) != "a" && !twin(p) {
                if cfg!(target_os = "macos") {
                    // It says itself where it is, and it was moved.
                    let _ = run(Command::new("install_name_tool").arg("-id").arg(p).arg(p));
                }
                let d = p.parent().unwrap().display();
                for w in [format!("-l{}", stem(p)), format!("-Wl,-rpath,{d}"), format!("-L{d}")] {
                    if !more.contains(&vec![w.clone()]) {
                        more.insert(0, vec![w]);
                    }
                }
            }
        }
        for u in needed(&fs::read_to_string(work.join("deps.dot")).unwrap_or_default()) {
            let w = &u[0];
            let own = w.strip_prefix("-l").is_some_and(|n| libs.iter().any(|p| stem(p) == n));
            // Some names are only of targets that cmake lost sight of.
            let there = || w.strip_prefix("-l").is_none_or(|n| always(n) || crate::clib::probe(n).is_some());
            if !own && !more.contains(&u) && there() {
                more.push(u);
            }
        }
        let compiled = b.compiled();
        let members = members(&libs);
        let mut cpp = compiled.iter().any(|c| cxx(&c.unit.file) && members.contains(&c.object));
        files(work, &mut |p| cpp |= p.to_str().is_some_and(|p| [".cpp.o", ".cc.o", ".cxx.o"].iter().any(|e| p.ends_with(e))));
        // An archive does not say what it needs, so try, with what the project itself used.
        if !archives.is_empty() && !closed(dir, &archives, &more.concat(), cpp) {
            let own = |u: &Vec<String>| u.last().and_then(|w| w.strip_prefix("-l")).is_some_and(|n| libs.iter().any(|p| stem(p) == n));
            let mut used: Vec<Vec<String>> = b.used().into_iter().filter(|u| !own(u) && !more.contains(u)).collect();
            let with = |used: &[Vec<String>]| closed(dir, &archives, &[more.concat(), used.concat()].concat(), cpp);
            if cfg!(target_os = "macos") && !with(&used) {
                // Makefiles for a static library do not name these.
                let more = ["Foundation", "CoreFoundation", "CoreServices", "CoreGraphics", "Cocoa", "IOKit", "CoreVideo", "CoreAudio", "AudioToolbox", "OpenGL", "Metal", "QuartzCore", "Security", "SystemConfiguration"];
                used.extend(more.iter().map(|f| vec!["-framework".to_string(), f.to_string()]).filter(|u| !used.contains(u)).collect::<Vec<_>>());
            }
            if with(&used) {
                for i in (0..used.len()).rev() {
                    let u = used.remove(i);
                    if !with(&used) {
                        used.insert(i, u);
                    }
                }
            }
            more.extend(used);
        }
        if cpp && !archives.is_empty() {
            more.push(vec![CXX.into()]);
        }
        let mut archives: Vec<String> = archives.iter().map(|p| p.display().to_string()).collect();
        if archives.len() > 1 && !cfg!(target_os = "macos") {
            archives.insert(0, "-Wl,--start-group".into());
            archives.push("-Wl,--end-group".into());
        }
        let list = out.join("bodies");
        write_file(&list, self.bodies(compiled, src, &members, &out.join("src")).as_bytes())?;
        f.code = vec![Code::List(list)];
        // Editors open the headers, and all projects share them.
        files(&out, &mut |p| {
            if let Ok(m) = fs::metadata(p) {
                let mut m = m.permissions();
                m.set_readonly(true);
                let _ = fs::set_permissions(p, m);
            }
        });
        f.libs = [archives, more.concat()].concat();
        sweep(dir, &out, "out-");
        Ok(Some(f))
    }

    /// The libraries, copied from where they were built if nothing installed them.
    fn libraries(&self, made: &Path, out: &Path) -> Res<Vec<PathBuf>> {
        let (l, mut libs) = (self.l, Vec::new());
        files(out, &mut |p| if library(p) { libs.push(p.to_path_buf()) });
        let mut take = Vec::new();
        if !l.library.is_empty() {
            let mut chosen = Vec::new();
            for w in &l.library {
                let name = Path::new(w).file_name().unwrap_or_default();
                match libs.iter().find(|p| p.file_name() == Some(name)) {
                    Some(p) => chosen.push(p.clone()),
                    None if made.join(w).is_file() => take.push(made.join(w)),
                    None => {
                        let l: Vec<String> = archives(made).iter().chain(&libs).filter_map(|p| Some(p.strip_prefix(made).ok()?.display().to_string())).collect();
                        let there = if l.is_empty() { String::new() } else { format!("; there are: {}", l.join(", ")) };
                        return Err(format!("the build of {} left no {w}{there}", self.l.name));
                    }
                }
            }
            libs = chosen;
        } else if !libs.iter().any(|p| ext(p) == "a") {
            // Not every project says what to install, and some only install shared ones.
            take = archives(made);
            if !libs.is_empty() {
                take.retain(|p| libs.iter().any(|l| stem(l) == stem(p)));
            } else if take.is_empty() {
                files(made, &mut |p| if p.file_name().is_some_and(|n| n.to_string_lossy().starts_with("lib")) && (ext(p) == "dylib" || p.to_string_lossy().contains(".so")) { take.push(p.to_path_buf()) });
            }
        }
        for p in take {
            let to = out.join("lib").join(p.file_name().unwrap());
            copy_archive(&p, &to)?;
            if library(&to) || !l.library.is_empty() {
                libs.push(to);
            }
        }
        Ok(libs)
    }

    /// Folders with the headers. Those that were not installed are copied, as a build
    /// can make some.
    fn headers(&self, made: &Path, include: &Path) -> Res<Vec<PathBuf>> {
        let copy = |from: &Path| -> Res<()> {
            let mut l = Vec::new();
            files(from, &mut |p| if ["h", "hh", "hpp", "inc"].contains(&ext(p)) { l.push(p.to_path_buf()) });
            for p in l {
                let to = include.join(p.strip_prefix(from).unwrap());
                if !to.exists() {
                    copy_archive(&p, &to)?;
                }
            }
            Ok(())
        };
        if !self.l.include.is_empty() {
            for d in &self.l.include {
                if !made.join(d).is_dir() && !self.src.join(d).is_dir() {
                    return Err(format!("{} has no folder {d}", self.l.name));
                }
                copy(&made.join(d))?;
                if made != self.src {
                    copy(&self.src.join(d))?;
                }
            }
            return Ok(vec![include.to_path_buf()]);
        }
        if include.is_dir() {
            return Ok(vec![include.to_path_buf()]);
        }
        let usual = |d: &Path| ["", "include", "src"].iter().map(|s| d.join(s).components().collect::<PathBuf>()).filter(|d| d.is_dir()).collect::<Vec<_>>();
        if self.tool.apart() {
            return Ok(usual(self.src));
        }
        if made.join("include").is_dir() {
            copy(&made.join("include"))?;
            return Ok(vec![include.to_path_buf()]);
        }
        copy(made)?;
        let mut out = usual(include);
        out.extend(["lib", "source", &self.l.name].iter().map(|s| include.join(s)).filter(|d| list(d).iter().any(|p| ext(p) == "h")));
        out.dedup();
        Ok(out)
    }

    fn unclear(&self, log: &Path) -> String {
        let (name, asked) = (&self.l.name, asked(self.l, self.src));
        let file = if name.starts_with("lib") { format!("{name}.a") } else { format!("lib{name}.a") };
        let said = fs::read_to_string(log).unwrap_or_default();
        // The first is the build itself, before other attempts.
        let said: Vec<&str> = said.split("\n$ ").next().unwrap_or("").lines().skip(1).filter(|l| !l.trim().is_empty()).collect();
        let said: String = said[said.len().saturating_sub(4)..].iter().map(|l| format!("  {l}\n")).collect();
        format!(
            "{name} was built with {}, but it installed nothing and left no lib*.a. The last it said:\n{said}Say what to make and where it is then, such as\n  \
             shsc link {asked} --make \"TARGET\" --library {file} --include src\n\
             or name the C files that belong to the library:\n  shsc link {asked} --sources \"FILE.c ...\"\n\
             Everything it said is in {}",
            self.tool.name(), log.display()
        )
    }

    /// Where the functions of the archives are written. Files that may still change
    /// are only named, with how they are compiled. Nothing here is worth an error.
    fn bodies(&self, compiled: Vec<Compiled>, src: &Path, members: &BTreeSet<String>, made: &Path) -> String {
        let units: Vec<Unit> = compiled.into_iter().filter(|c| members.contains(&c.object)).map(|c| c.unit).collect();
        if src == self.src {
            return bodies::list(&units, &[]);
        }
        // The copy that was built goes away, and the store keeps what it was made of.
        // Files that only the build made are kept next to the library.
        let real = fs::canonicalize(src).unwrap_or_default();
        let mut found = bodies::read_all(&units);
        found.retain_mut(|b| {
            let Some(p) = b.file.strip_prefix(src).or_else(|_| b.file.strip_prefix(&real)).ok().map(Path::to_path_buf) else { return false };
            let from = std::mem::replace(&mut b.file, self.src.join(&p));
            if !b.file.is_file() {
                b.file = made.join(&p);
                return b.file.is_file() || copy_archive(&from, &b.file).is_ok();
            }
            true
        });
        let mut seen = BTreeSet::new();
        found.retain(|b| seen.insert((b.name.clone(), b.file.clone(), b.line)));
        bodies::list(&[], &found)
    }
}

/// The names of the files in archives.
fn members(libs: &[PathBuf]) -> BTreeSet<String> {
    let ar = |p: &PathBuf| run(Command::new("ar").arg("t").arg(p)).map_or(String::new(), |r| r.1);
    libs.iter().filter(|p| ext(p) == "a").map(ar).flat_map(|t| t.lines().map(|l| l.rsplit('/').next().unwrap().to_string()).collect::<Vec<_>>()).collect()
}

/// `x` for `libx.a`.
fn stem(p: &Path) -> &str {
    p.file_stem().and_then(|s| s.to_str()).and_then(|s| s.strip_prefix("lib")).unwrap_or("")
}

/// Makes a copy ready to be built: with files that can be changed, all from the same
/// time. An archive does not say which are older, and make would otherwise think that
/// `configure` has to be made again.
fn settle(dir: &Path) {
    use std::os::unix::fs::PermissionsExt;
    let time = UNIX_EPOCH + Duration::from_secs(1_600_000_000);
    files(dir, &mut |p| {
        let Ok(m) = fs::metadata(p) else { return };
        let _ = fs::set_permissions(p, fs::Permissions::from_mode(m.permissions().mode() | 0o200));
        let _ = fs::File::options().append(true).open(p).and_then(|f| f.set_modified(time));
    });
}

/// Brings a copy of a folder up to date. `list` says what it was made from, so that files
/// which the build changed or added stay. Files have their own times at first and later the
/// time of the copy, as one that was moved here may be older than what was made before.
fn mirror(from: &Path, to: &Path, list: &Path) -> Res<()> {
    use std::os::unix::fs::PermissionsExt;
    fn walk(d: &Path, rel: &Path, out: &mut Vec<(PathBuf, bool)>) {
        for e in fs::read_dir(d).into_iter().flatten().flatten() {
            let (p, r) = (e.path(), rel.join(e.file_name()));
            match e.file_type() {
                Ok(t) if t.is_dir() && e.file_name() != ".git" => walk(&p, &r, out),
                Ok(t) if t.is_symlink() && p.is_dir() => out.push((r, true)),
                Ok(t) if !t.is_dir() && p.is_file() => out.push((r, false)),
                _ => {}
            }
        }
    }
    let mut now = Vec::new();
    walk(from, Path::new(""), &mut now);
    now.sort();
    let old = fs::read_to_string(list).unwrap_or_default();
    let first = old.is_empty();
    let mut changed = Vec::new();
    let mut old: HashMap<&str, &str> = old.lines().filter_map(|l| l.split_once(' ')).map(|(s, p)| (p, s)).collect();
    let mut text = String::new();
    for (r, link) in &now {
        let (p, t) = (from.join(r), to.join(r));
        let name = r.display().to_string();
        let s = if *link { "link".into() } else { stamp(&p) };
        text += &format!("{s} {name}\n");
        if old.remove(name.as_str()) == Some(&s) {
            continue;
        }
        fs::create_dir_all(t.parent().unwrap()).map_err(|e| io(&t, e))?;
        let _ = fs::remove_file(&t);
        if *link {
            let target = fs::canonicalize(&p).map_err(|e| io(&p, e))?;
            std::os::unix::fs::symlink(target, &t).map_err(|e| io(&t, e))?;
            continue;
        }
        let m = fs::metadata(&p).map_err(|e| io(&p, e))?;
        fs::copy(&p, &t).and_then(|_| fs::set_permissions(&t, fs::Permissions::from_mode(m.permissions().mode() | 0o200))).map_err(|e| io(&t, e))?;
        let _ = fs::File::options().append(true).open(&t).and_then(|f| f.set_modified(m.modified().unwrap_or(SystemTime::now())));
        changed.push(t);
    }
    if !first && !changed.is_empty() {
        // The make of macOS compares whole seconds.
        let last = fs::metadata(list.with_file_name("current")).and_then(|m| m.modified()).ok();
        let second = |t: SystemTime| t.duration_since(UNIX_EPOCH).map_or(0, |d| d.as_secs());
        while last.is_some_and(|l| second(l) == second(SystemTime::now())) {
            std::thread::sleep(Duration::from_millis(20));
        }
        for t in &changed {
            let _ = fs::File::options().append(true).open(t).and_then(|f| f.set_modified(SystemTime::now()));
        }
    }
    for gone in old.keys() {
        let _ = fs::remove_file(to.join(gone));
    }
    fs::create_dir_all(to).map_err(|e| io(to, e))?;
    write_file(list, text.as_bytes())
}

/// Libraries of the system that static libraries need, from cmake's graph of what
/// uses what. An archive does not say this itself.
fn needed(dot: &str) -> Vec<Vec<String>> {
    let quoted = |s: &str| -> Vec<String> { s.split('"').skip(1).step_by(2).map(str::to_string).collect() };
    let (mut nodes, mut edges) = (HashMap::new(), Vec::new());
    let mut order = Vec::new();
    for l in dot.lines().map(str::trim).filter(|l| l.starts_with("\"node")) {
        let q = quoted(l);
        match (&q[..], l.contains("\" -> \"")) {
            ([a, b, ..], true) => edges.push((a.clone(), b.clone())),
            ([a, label, ..], false) => {
                let label = label.split("\\n").next().unwrap().to_string();
                order.push(a.clone());
                nodes.insert(a.clone(), (label, l.contains("shape = octagon")));
            }
            _ => {}
        }
    }
    let mut todo: Vec<String> = order.into_iter().filter(|n| nodes[n].1).rev().collect();
    let (mut seen, mut out) = (BTreeSet::new(), Vec::new());
    while let Some(n) = todo.pop() {
        if !seen.insert(n.clone()) {
            continue;
        }
        todo.extend(edges.iter().filter(|e| e.0 == n).map(|e| e.1.clone()));
        let Some((label, false)) = nodes.get(&n) else { continue };
        let w: Vec<String> = match label.as_str() {
            "Threads::Threads" => vec!["-pthread".into()],
            "ZLIB::ZLIB" => vec!["-lz".into()],
            "OpenGL::GL" if cfg!(target_os = "macos") => vec!["-framework".into(), "OpenGL".into()],
            "OpenGL::GL" => vec!["-lGL".into()],
            l if l.starts_with('/') && ["/usr/lib", "/lib"].iter().any(|d| l.starts_with(d)) && library(Path::new(l)) => vec![format!("-l{}", stem(Path::new(l)))],
            // The SDK of macOS has descriptions of the system's libraries.
            l if l.starts_with('/') && l.contains(".sdk/usr/lib/lib") && l.ends_with(".tbd") => vec![format!("-l{}", stem(Path::new(l)))],
            l if l.starts_with('/') && l.ends_with(".framework") => vec!["-framework".into(), Path::new(l).file_stem().unwrap().to_string_lossy().into_owned()],
            l if l.starts_with(['/', '-']) => l.split_whitespace().map(String::from).collect(),
            l if always(l) || crate::clib::valid_name(l) && edges.iter().all(|e| e.0 != n) => vec![format!("-l{l}")],
            _ => continue,
        };
        // A target of the project itself has a shape of its own.
        for u in units(&w) {
            if harmless(&u[0], true) && (u[0].starts_with('-') || Path::new(&u[0]).is_file()) && !out.contains(&u) {
                out.push(u);
            }
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reads_rules() {
        assert_eq!(prerequisites("x.o: a.c b\\ c.h \\\n  /d$$e.h\n"), ["a.c", "b c.h", "/d$e.h"]);
    }

    #[test]
    fn reads_graphs() {
        let dot = r#"digraph "x" {
  legendNode1 [ label = "Static Library", shape = octagon ];
    "node0" [ label = "glfw", shape = hexagon ];
    "node1" [ label = "/usr/lib/aarch64-linux-gnu/libm.so", shape = septagon ];
    "node0" -> "node1"  // glfw -> /usr/lib/aarch64-linux-gnu/libm.so
    "node3" [ label = "Threads::Threads", shape = pentagon ];
    "node0" -> "node3" [ style = dotted ] // glfw -> Threads::Threads
    "node5" [ label = "raylib\n(raylib_static)", shape = octagon ];
    "node5" -> "node0"  // raylib -> glfw
    "node8" [ label = "-framework Cocoa", shape = septagon ];
    "node5" -> "node8"  // raylib -> -framework Cocoa
    "node11" [ label = "-framework IOKit -framework CoreFoundation", shape = septagon ];
    "node5" -> "node11"
    "node12" [ label = "/System/Library/Frameworks/OpenGL.framework", shape = septagon ];
    "node5" -> "node12"
    "node13" [ label = "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk/usr/lib/libz.tbd", shape = septagon ];
    "node5" -> "node13"
    "node9" [ label = "test", shape = egg ];
    "node10" [ label = "cunit", shape = septagon ];
    "node9" -> "node10"
}"#;
        let mut l = needed(dot);
        l.sort();
        let l: Vec<String> = l.iter().map(|u| u.join(" ")).collect();
        let frameworks = ["Cocoa", "CoreFoundation", "IOKit", "OpenGL"].map(|f| format!("-framework {f}"));
        assert_eq!(l, [&frameworks[..], &["-lm", "-lz", "-pthread"].map(String::from)].concat());
    }

    #[test]
    fn copies_what_changed() {
        let dir = temp(&std::env::temp_dir(), "mirror");
        let (a, b, list) = (dir.join("a"), dir.join("b"), dir.join("list"));
        let put = |p: &str, t: &str| write_file(&dir.join(p), t.as_bytes()).unwrap();
        put("a/x/one.c", "1");
        put("a/two.c", "2");
        mirror(&a, &b, &list).unwrap();
        assert_eq!(stamp(&a.join("two.c")), stamp(&b.join("two.c")));
        // What the build did stays, also to files that were copied.
        put("b/two.c", "built");
        put("b/new.o", "o");
        put("a/three.c", "3");
        fs::remove_file(a.join("x/one.c")).unwrap();
        mirror(&a, &b, &list).unwrap();
        let read = |p: &str| fs::read_to_string(b.join(p)).unwrap_or_default();
        assert_eq!(["two.c", "new.o", "three.c", "x/one.c"].map(read), ["built", "o", "3", ""]);
        fs::remove_dir_all(dir).unwrap();
    }
}
