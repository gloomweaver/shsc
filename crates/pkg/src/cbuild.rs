//! C libraries that are built from source: files or folders of the project, and
//! repositories on GitHub.
//!
//! ```text
//! c/obj/HASH.o                  one compiled file, with what it was made from
//! c/vec-1a2b/libvec-HASH.a      the files of a library
//! c/raylib-1a2b/out-HASH/       what a cmake project installs
//! c/raylib-1a2b/out-HASH/bodies where its functions are written, for editors
//! c/raylib-1a2b/current         how to use it
//! ```
//!
//! Plain C files are only compiled. A cmake project runs its own scripts, so this is
//! only for libraries that the project itself asks for, and an editor never builds.
use crate::clib::{always, harmless, pkg_config, units, CLib, Found, How, Origin};
use crate::fetch::sha256;
use crate::json::Json;
use crate::lock::{Pin, LOCK};
use crate::store::{io, temp, write_file, Home};
use cimport::bodies::{self, Code, Unit};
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
    let mut f = match kind(l, &src)? {
        Kind::Files(files) => Files { home, l, src: &src, own, cflags: &extra.0 }.find(files, &id, build)?,
        Kind::Cmake => Cmake { home, l, src: &src, own, cflags: &extra.0 }.find(&id, build)?,
    };
    // Behind the library, which may need them.
    f.libs.extend(extra.1);
    f.cflags.extend(extra.0);
    f.how = How::Built;
    Ok(f)
}

enum Kind {
    /// To compile one by one, perhaps none.
    Files(Vec<PathBuf>),
    Cmake,
}

fn kind(l: &CLib, src: &Path) -> Res<Kind> {
    let name = &l.name;
    if !l.sources.is_empty() {
        let files: Vec<PathBuf> = l.sources.iter().map(|s| src.join(s)).collect();
        if let Some(f) = files.iter().find(|f| !f.is_file()) {
            return Err(format!("the C library {name}: there is no file {}", f.display()));
        }
        return Ok(Kind::Files(files));
    }
    if src.join("CMakeLists.txt").is_file() {
        return Ok(Kind::Cmake);
    }
    let tools = [
        ("meson.build", "meson"), ("configure", "configure"), ("configure.ac", "autotools"), ("autogen.sh", "autotools"),
        ("Makefile", "make"), ("makefile", "make"), ("GNUmakefile", "make"), ("build.zig", "zig"), ("SConstruct", "scons"), ("BUILD.bazel", "bazel"),
    ];
    if let Some((f, tool)) = tools.iter().find(|t| src.join(t.0).is_file()) {
        let what = match &l.origin {
            Origin::Github { repo, .. } => repo.url(),
            _ => src.display().to_string(),
        };
        return Err(format!(
            "{name} is built with {tool} ({f}), which shsc does not run, only cmake. Either build it as it says and tell shsc where it is:\n  \
             shsc link {name} --cflags -I/WHERE/include --libs \"-L/WHERE/lib -l{name}\"\n\
             or, if a few C files are all of it, name them:\n  shsc link {what} --sources \"FILE.c ...\""
        ));
    }
    let list = |d: &Path| -> Vec<PathBuf> { fs::read_dir(d).into_iter().flatten().flatten().map(|e| e.path()).filter(|p| p.is_file()).collect() };
    let all = [list(src), list(&src.join("src"))].concat();
    let mut c: Vec<PathBuf> = all.iter().filter(|p| source(p)).cloned().collect();
    c.sort();
    let header = |d: &Path| list(d).iter().any(|p| p.extension().is_some_and(|e| e == "h"));
    if c.is_empty() && !header(src) && !header(&src.join("include")) {
        return Err(format!("{} has no CMakeLists.txt, C files or headers", src.display()));
    }
    Ok(Kind::Files(c))
}

fn ext(p: &Path) -> &str {
    p.extension().and_then(|e| e.to_str()).unwrap_or("")
}
fn cxx(p: &Path) -> bool {
    ["cc", "cpp", "cxx", "C"].contains(&ext(p))
}
pub fn source(p: &Path) -> bool {
    ext(p) == "c" || cxx(p)
}
const CXX: &str = if cfg!(target_os = "macos") { "-lc++" } else { "-lstdc++" };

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
    let cc = std::env::split_paths(&path).map(|d| d.join("cc")).find(|p| p.is_file()).ok_or("building C needs a C compiler, `cc'")?;
    let cc = fs::canonicalize(&cc).unwrap_or(cc);
    Ok(format!("{} {} {}-{}", cc.display(), stamp(&cc), std::env::consts::ARCH, std::env::consts::OS))
}

fn run(c: &mut Command) -> Res<(bool, String)> {
    let what = c.get_program().to_string_lossy().into_owned();
    let o = c.stdin(std::process::Stdio::null()).output().map_err(|e| match e.kind() {
        std::io::ErrorKind::NotFound => format!("cannot find `{what}'; install it first, such as with `{} install {what}'", if cfg!(target_os = "macos") { "brew" } else { "apt" }),
        _ => format!("cannot run {what}: {e}"),
    })?;
    Ok((o.status.success(), String::from_utf8_lossy(&[o.stdout, o.stderr].concat()).into_owned()))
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
        let include = dirs.iter().chain(&all).filter(|d| d.is_dir() && seen.insert(d.to_path_buf()));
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

fn first(s: &str, n: usize) -> String {
    let l: Vec<&str> = s.trim_end().lines().collect();
    match l.len() > n {
        true => format!("{}\n... and {} more lines", l[..n].join("\n"), l.len() - n),
        false => l.join("\n"),
    }
}

// ----- cmake -----

struct Cmake<'a> {
    home: &'a Home,
    l: &'a CLib,
    src: &'a Path,
    /// A folder of this machine, which may change. It is built where it is, and only
    /// what changed. Others are copied, since some builds write to their source.
    own: bool,
    cflags: &'a [String],
}

impl Cmake<'_> {
    fn find(&self, id: &str, build: bool) -> Res<Found> {
        let name = &self.l.name;
        let options: Vec<String> = self.l.cmake.iter().map(|(k, v)| format!("-D{k}={v}")).collect();
        let dir = place(self.home, name, &["cmake 4", id, &compiler()?, &options.join("\0"), &self.cflags.join("\0")])?;
        let current = dir.join("current");
        let key = || if self.own { stamp_all(self.src) } else { "1".into() };
        let read = |key: Option<&str>| -> Option<Found> {
            let t = fs::read_to_string(&current).ok()?;
            let mut lines = t.lines();
            let mut f = Found { watch: vec![current.clone()], ..Found::default() };
            let made_for = lines.next()?;
            if key.is_some_and(|k| k != made_for) {
                return None;
            }
            for l in lines {
                match l.split_once('\t')? {
                    ("c", w) => f.cflags.push(w.into()),
                    ("l", w) => f.libs.push(w.into()),
                    ("v", w) => f.version = Some(w.into()),
                    ("b", w) => f.code.push(Code::List(w.into())),
                    ("d", w) if !Path::new(w).is_dir() => return None,
                    _ => {}
                }
            }
            Some(f)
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
        let f = self.build(&dir, &options, &sha256(key.as_bytes())[..12])?;
        let mut t = key + "\n";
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
        Ok(Found { watch: vec![current], dirs: vec![], ..f })
    }

    fn build(&self, dir: &Path, options: &[String], key: &str) -> Res<Found> {
        let name = &self.l.name;
        let (work, log) = (dir.join("build"), dir.join("log"));
        let mut src = self.src.to_path_buf();
        let Origin::Github { repo, .. } = &self.l.origin else {
            eprintln!("Building {name} with cmake");
            return self.build_in(dir, &src, &work, &log, options, key, "");
        };
        eprintln!("Building {name} with cmake, once for this machine");
        let copy = dir.join("src");
        let clean = || {
            let _ = fs::remove_dir_all(&copy);
            let _ = fs::remove_dir_all(&work);
        };
        clean();
        let mut root = self.src;
        for _ in Path::new(&repo.dir).components() {
            root = root.parent().unwrap();
        }
        copy_all(root, &copy)?;
        src = copy.join(src.strip_prefix(root).unwrap());
        let hint = if root.join(".gitmodules").is_file() { "\nIt has git submodules, and what GitHub gives out leaves those empty. That may be why." } else { "" };
        let r = self.build_in(dir, &src, &work, &log, options, key, hint);
        clean();
        r
    }

    #[allow(clippy::too_many_arguments)]
    fn build_in(&self, dir: &Path, src: &Path, work: &Path, log: &Path, options: &[String], key: &str, hint: &str) -> Res<Found> {
        let name = &self.l.name;
        let (prefix, stage, out) = (dir.join("prefix"), dir.join("stage"), dir.join(format!("out-{key}")));
        for d in [&stage, &out] {
            let _ = fs::remove_dir_all(d);
        }
        let mut all = String::new();
        let mut step = |c: &mut Command| -> Res<()> {
            let (ok, text) = run(c)?;
            all += &format!("$ {c:?}\n{text}\n");
            let _ = fs::write(log, &all);
            match ok {
                true => Ok(()),
                false => Err(format!("cannot build {name} with cmake:\n{}\nEverything it said is in {}{hint}", reason(&text), log.display())),
            }
        };
        let dot = work.join("deps.dot");
        let jobs = std::thread::available_parallelism().map_or(2, |n| n.get());
        let mut c = Command::new("cmake");
        c.arg("-S").arg(src).arg("-B").arg(work).arg(format!("--graphviz={}", dot.display())).arg(format!("-DCMAKE_INSTALL_PREFIX={}", prefix.display()));
        c.args(["-DCMAKE_BUILD_TYPE=Release", "-DBUILD_SHARED_LIBS=OFF", "-DCMAKE_POSITION_INDEPENDENT_CODE=ON", "-DCMAKE_INSTALL_LIBDIR=lib", "-DCMAKE_EXPORT_COMPILE_COMMANDS=ON"]);
        c.args(["-DBUILD_TESTING=OFF", "-DBUILD_EXAMPLES=OFF", "-DBUILD_TESTS=OFF", "--no-warn-unused-cli"]);
        if !self.cflags.is_empty() {
            c.arg(format!("-DCMAKE_C_FLAGS={}", crate::clib::join(self.cflags)));
        }
        step(c.args(options))?;
        step(Command::new("cmake").arg("--build").arg(work).args(["--config", "Release", "-j", &jobs.to_string()]))?;
        step(Command::new("cmake").arg("--install").arg(work).args(["--config", "Release"]).env("DESTDIR", &stage))?;
        let staged = stage.join(prefix.strip_prefix("/").unwrap_or(&prefix));
        fs::create_dir_all(&staged).map_err(|e| io(&staged, e))?;
        fs::rename(&staged, &out).map_err(|e| io(&out, e))?;
        let _ = fs::remove_dir_all(&stage);

        let mut libs = Vec::new();
        files(&out, &mut |p| if library(p) { libs.push(p.to_path_buf()) });
        if libs.is_empty() {
            // Not every project says what to install.
            let mut made = Vec::new();
            files(work, &mut |p| if ext(p) == "a" { made.push(p.to_path_buf()) });
            for p in made {
                let to = out.join("lib").join(p.file_name().unwrap());
                fs::create_dir_all(out.join("lib")).and_then(|()| fs::copy(&p, &to)).map_err(|e| io(&to, e))?;
                libs.push(to);
            }
        }
        libs.sort();
        let mut f = Found { dirs: vec![out.clone()], ..Found::default() };
        let include = out.join("include");
        let own: Vec<PathBuf> = if include.is_dir() { vec![include] } else { ["", "include", "src"].iter().map(|d| self.src.join(d)).filter(|d| d.is_dir()).collect() };
        if libs.is_empty() && !out.join("include").is_dir() {
            return Err(format!("cmake built no library for {name}, only what is in {}; see {}", out.display(), log.display()));
        }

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
        for d in own {
            let d = format!("-I{}", d.display());
            if !f.cflags.contains(&d) {
                f.cflags.push(d);
            }
        }
        // Archives by their path, so that nothing of the system comes before them.
        let at = |w: &str| {
            let n = w.strip_prefix("-l")?;
            // `-l:libx.a` names a file.
            let n = n.strip_prefix(":lib").and_then(|n| n.strip_suffix(".a")).unwrap_or(n);
            libs.iter().find(|p| ext(p) == "a" && p.file_stem().is_some_and(|s| s.to_str().and_then(|s| s.strip_prefix("lib")) == Some(n)))
        };
        let mut more: Vec<Vec<String>> = Vec::new();
        let mut archives = Vec::new();
        for u in units(&std::mem::take(&mut f.libs)) {
            match at(&u[0]) {
                Some(p) => archives.push(p.display().to_string()),
                None if u[0].strip_prefix("-L").is_some_and(|d| Path::new(d).starts_with(&out)) => {}
                None => more.push(u),
            }
        }
        for p in &libs {
            let w = p.display().to_string();
            if ext(p) == "a" && !archives.contains(&w) {
                archives.push(w);
            } else if ext(p) != "a" && at(&format!("-l{}", stem(p))).is_none() {
                let w = vec![format!("-l{}", stem(p))];
                if !more.contains(&w) {
                    more.insert(0, w);
                }
                let l = vec![format!("-L{}", p.parent().unwrap().display())];
                if !more.contains(&l) {
                    more.insert(0, l);
                }
            }
        }
        for u in needed(&fs::read_to_string(&dot).unwrap_or_default()) {
            let w = &u[0];
            let own = w.strip_prefix("-l").is_some_and(|n| libs.iter().any(|p| stem(p) == n));
            // Some names are only of targets that cmake lost sight of.
            let there = || w.strip_prefix("-l").is_none_or(|n| always(n) || crate::clib::probe(n).is_some());
            if !own && !more.contains(&u) && there() {
                more.push(u);
            }
        }
        let mut cpp = false;
        files(work, &mut |p| cpp |= p.to_str().is_some_and(|p| [".cpp.o", ".cc.o", ".cxx.o"].iter().any(|e| p.ends_with(e))));
        if cpp && !archives.is_empty() {
            more.push(vec![CXX.into()]);
        }
        if archives.len() > 1 && !cfg!(target_os = "macos") {
            archives.insert(0, "-Wl,--start-group".into());
            archives.push("-Wl,--end-group".into());
        }
        let list = out.join("bodies");
        write_file(&list, self.bodies(work, src, &libs).as_bytes())?;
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
        Ok(f)
    }
}

impl Cmake<'_> {
    /// Where the functions of the archives are written. Files that may still change
    /// are only named, with how they are compiled. Nothing here is worth an error.
    fn bodies(&self, work: &Path, src: &Path, libs: &[PathBuf]) -> String {
        let ar = |p: &PathBuf| run(Command::new("ar").arg("t").arg(p)).map_or(String::new(), |r| r.1);
        let members: String = libs.iter().filter(|p| ext(p) == "a").map(ar).collect();
        let members: BTreeSet<&str> = members.lines().collect();
        let json = fs::read_to_string(work.join("compile_commands.json")).ok().and_then(|t| Json::parse(&t).ok());
        let Some(Json::List(all)) = json else { return String::new() };
        let unit = |j: &Json| {
            let s = |k| j.get(k).and_then(Json::str);
            let words = crate::clib::words(s("command")?).ok()?;
            let object = words.iter().skip_while(|w| *w != "-o").nth(1)?;
            let built = members.contains(object.rsplit('/').next()?);
            Some(Unit::of_command(s("directory")?, s("file")?, words.clone())).filter(|_| built)
        };
        let units: Vec<Unit> = all.iter().filter_map(unit).collect();
        if src == self.src {
            return bodies::list(&units, &[]);
        }
        // The copy that was built goes away, and the store keeps what it was made of.
        let real = fs::canonicalize(src).unwrap_or_default();
        let mut found = bodies::read_all(&units);
        found.retain_mut(|b| {
            let Some(p) = b.file.strip_prefix(src).or_else(|_| b.file.strip_prefix(&real)).ok().map(|p| self.src.join(p)) else { return false };
            b.file = p;
            b.file.is_file()
        });
        bodies::list(&[], &found)
    }
}

fn library(p: &Path) -> bool {
    ["a", "so", "dylib"].contains(&ext(p)) && p.file_name().is_some_and(|n| n.to_string_lossy().starts_with("lib"))
}
/// `x` for `libx.a`.
fn stem(p: &Path) -> &str {
    p.file_stem().and_then(|s| s.to_str()).and_then(|s| s.strip_prefix("lib")).unwrap_or("")
}

fn files(dir: &Path, f: &mut dyn FnMut(&Path)) {
    for e in fs::read_dir(dir).into_iter().flatten().flatten() {
        match e.file_type() {
            Ok(t) if t.is_dir() => files(&e.path(), f),
            Ok(_) => f(&e.path()),
            _ => {}
        }
    }
}

fn copy_all(from: &Path, to: &Path) -> Res<()> {
    use std::os::unix::fs::PermissionsExt;
    fs::create_dir_all(to).map_err(|e| io(to, e))?;
    for e in fs::read_dir(from).map_err(|e| io(from, e))? {
        let e = e.map_err(|e| io(from, e))?;
        let (p, t) = (e.path(), to.join(e.file_name()));
        if p.is_dir() {
            copy_all(&p, &t)?;
        } else {
            let mode = e.metadata().map_or(0o644, |m| m.permissions().mode() | 0o200);
            fs::copy(&p, &t).and_then(|_| fs::set_permissions(&t, fs::Permissions::from_mode(mode))).map_err(|e| io(&t, e))?;
        }
    }
    Ok(())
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

/// The lines that say why, out of all that a build prints.
fn reason(s: &str) -> String {
    let l: Vec<&str> = s.lines().collect();
    let bad = |l: &str| l.contains("CMake Error") || l.contains(": error") || l.contains("fatal error") || l.contains("undefined reference") || l.starts_with("error:");
    let mut out: Vec<&str> = Vec::new();
    for (i, x) in l.iter().enumerate() {
        if bad(x) {
            let n = if x.contains("CMake Error") { 5 } else { 1 };
            out.extend(l[i..].iter().take(n).filter(|l| !l.trim().is_empty()));
        }
    }
    let mut seen = BTreeSet::new();
    out.retain(|l| seen.insert(*l));
    if out.is_empty() {
        out = l[l.len().saturating_sub(12)..].to_vec();
    }
    first(&out.join("\n"), 16)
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
    fn says_why() {
        let r = reason("-- ok\nCMake Error at CMakeLists.txt:3 (find_package):\n  Could not find X11\n\n-- more\n");
        assert_eq!(r, "CMake Error at CMakeLists.txt:3 (find_package):\n  Could not find X11\n-- more");
    }
}
