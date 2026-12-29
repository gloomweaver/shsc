//! The build systems of C projects: which one a project has, and how to have it make
//! a static library.
//!
//! Each one leaves its results in a folder of its own, never in the system. Whatever
//! compiles with `cc` or `gcc` goes through small scripts that come first in `PATH`:
//! they ask for code that can go into any program, and write down each call. So there
//! is a list of what was compiled, which make and autotools do not keep themselves.
use crate::clib::{always, probe, units, words, CLib, Origin};
use crate::fetch::sha256;
use crate::json::Json;
use crate::store::{io, write_file};
use cimport::bodies::Unit;
use std::collections::BTreeSet;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

type Res<T> = Result<T, String>;

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Tool {
    Cmake,
    Meson,
    Autotools,
    Make,
    /// Those that the project's `shsc.yaml` gives.
    Commands,
}

/// What `build` in `shsc.yaml` can be. The last one is no tool: shsc compiles the files.
pub const NAMES: [&str; 5] = ["cmake", "meson", "autotools", "make", "files"];

const AUTOGEN: [&str; 4] = ["autogen.sh", "bootstrap", "bootstrap.sh", "buildconf"];

impl Tool {
    pub fn name(self) -> &'static str {
        match self {
            Tool::Commands => "its commands",
            t => NAMES[t as usize],
        }
    }
    pub fn named(s: &str) -> Option<Tool> {
        [Tool::Cmake, Tool::Meson, Tool::Autotools, Tool::Make].into_iter().find(|t| t.name() == s)
    }
    /// Does it leave the source as it is?
    pub fn apart(self) -> bool {
        matches!(self, Tool::Cmake | Tool::Meson)
    }

    /// The build systems of a project, the ones that say most about it first.
    pub fn all(src: &Path) -> Vec<Tool> {
        let has = |l: &[&str]| l.iter().any(|f| src.join(f).is_file());
        let mut out = Vec::new();
        for (t, there) in [
            (Tool::Cmake, has(&["CMakeLists.txt"])),
            (Tool::Meson, has(&["meson.build"])),
            (Tool::Autotools, has(&["configure", "configure.ac", "configure.in"])),
            (Tool::Make, makefile(src).is_some()),
        ] {
            if there {
                out.push(t);
            }
        }
        out
    }
}

fn makefile(src: &Path) -> Option<PathBuf> {
    // On some disks `Makefile' and `makefile' are the same.
    ["GNUmakefile", "makefile", "Makefile"].iter().map(|f| src.join(f)).find(|p| p.is_file())
}

// ----- programs -----

/// Names of packages for Homebrew, apt, dnf and pacman, where they are not the program's.
const PACKAGES: [(&str, [&str; 4]); 7] = [
    ("ninja", ["ninja", "ninja-build", "ninja-build", "ninja"]),
    ("autoreconf", ["autoconf", "autoconf", "autoconf", "autoconf"]),
    ("aclocal", ["automake", "automake", "automake", "automake"]),
    ("libtoolize", ["libtool", "libtool", "libtool", "libtool"]),
    ("pkg-config", ["pkgconf", "pkg-config", "pkgconf", "pkgconf"]),
    ("cc", ["llvm", "gcc", "gcc", "gcc"]),
    ("ar", ["binutils", "binutils", "binutils", "binutils"]),
];

fn on_path(name: &str) -> Option<PathBuf> {
    let path = std::env::var_os("PATH").unwrap_or_default();
    std::env::split_paths(&path).map(|d| d.join(name)).find(|p| p.is_file())
}

/// Says how to get programs that are not there.
pub fn missing(programs: &[&str]) -> String {
    let named = |i: usize| -> String {
        let l: Vec<&str> = programs.iter().map(|p| PACKAGES.iter().find(|x| x.0 == *p).map_or(*p, |x| x.1[i])).collect();
        l.join(" ")
    };
    let list = programs.iter().map(|p| format!("`{p}'")).collect::<Vec<_>>().join(" and ");
    let own = |p: &&str| ["make", "cc", "ar"].contains(p);
    let mac = if programs.iter().all(|p| own(&p)) { "xcode-select --install".into() } else { format!("brew install {}", named(0)) };
    let how = if cfg!(target_os = "macos") {
        mac
    } else if on_path("apt-get").is_some() {
        format!("sudo apt install {}", named(1))
    } else if on_path("dnf").is_some() {
        format!("sudo dnf install {}", named(2))
    } else if on_path("pacman").is_some() {
        format!("sudo pacman -S {}", named(3))
    } else {
        format!("{mac} (macOS) or sudo apt install {} (Debian, Ubuntu)", named(1))
    };
    format!("cannot find {list}; install it first:\n  {how}")
}

/// Runs a program and returns all it said.
pub fn run(c: &mut Command) -> Res<(bool, String)> {
    let what = c.get_program().to_string_lossy().into_owned();
    let o = c.stdin(std::process::Stdio::null()).output().map_err(|e| match e.kind() {
        std::io::ErrorKind::NotFound => missing(&[&what]),
        _ => format!("cannot run {what}: {e}"),
    })?;
    Ok((o.status.success(), String::from_utf8_lossy(&[o.stdout, o.stderr].concat()).into_owned()))
}

fn need(programs: &[&str]) -> Res<()> {
    let glib = |p: &str| p == "libtoolize" && on_path("glibtoolize").is_some();
    let l: Vec<&str> = programs.iter().copied().filter(|p| on_path(p).is_none() && !glib(p)).collect();
    if l.is_empty() { Ok(()) } else { Err(missing(&l)) }
}

// ----- building -----

/// One build.
pub struct Build<'a> {
    pub l: &'a CLib,
    pub tool: Tool,
    /// The project, or a copy of it if the tool writes there.
    pub src: &'a Path,
    /// For tools that build elsewhere.
    pub work: &'a Path,
    /// Where things are installed: `prefix` itself, or that path below `stage`.
    pub prefix: &'a Path,
    pub stage: &'a Path,
    /// For the scripts and what they write down.
    pub own: &'a Path,
    pub cflags: &'a [String],
    pub log: &'a Path,
    pub said: String,
    /// More to say if it fails.
    pub hint: String,
}

/// A file that was compiled, and the name of what came out.
pub struct Compiled {
    pub unit: Unit,
    pub object: String,
}

impl Build<'_> {
    fn try_it(&mut self, c: &mut Command) -> Res<(bool, String)> {
        if self.tool != Tool::Cmake {
            let path = std::env::var_os("PATH").unwrap_or_default();
            let all = std::iter::once(self.own.join("bin")).chain(std::env::split_paths(&path));
            c.env("PATH", std::env::join_paths(all).map_err(|e| e.to_string())?).env("SHSC_CALLS", self.own.join("calls"));
        }
        // Left over from a make around this, or meant for something else.
        for v in ["MAKEFLAGS", "MAKELEVEL", "MFLAGS", "PREFIX", "CFLAGS", "CXXFLAGS", "CPPFLAGS", "LDFLAGS"] {
            if self.tool != Tool::Cmake {
                c.env_remove(v);
            }
        }
        if c.get_envs().all(|e| e.0 != "DESTDIR") {
            c.env_remove("DESTDIR");
        }
        let r = run(c)?;
        let words: Vec<String> = std::iter::once(c.get_program()).chain(c.get_args()).map(|w| w.to_string_lossy().into_owned()).collect();
        self.said += &format!("$ {}\n{}\n", crate::clib::join(&words), r.1);
        let _ = fs::write(self.log, &self.said);
        Ok(r)
    }
    fn failed(&self, text: &str) -> String {
        format!("cannot build {} with {}:\n{}\nEverything it said is in {}{}", self.l.name, self.tool.name(), reason(text), self.log.display(), self.hint)
    }
    pub fn step(&mut self, c: &mut Command) -> Res<()> {
        let (ok, text) = self.try_it(c)?;
        if ok { Ok(()) } else { Err(self.failed(&text)) }
    }

    /// Builds and installs. What was not installed is still where it was built.
    pub fn go(&mut self) -> Res<()> {
        let jobs = std::thread::available_parallelism().map_or(2, |n| n.get()).to_string();
        if self.tool != Tool::Cmake {
            self.scripts()?;
        }
        match self.tool {
            Tool::Cmake => self.cmake(&jobs),
            Tool::Meson => self.meson(),
            Tool::Autotools => self.autotools(&jobs),
            Tool::Make => self.make(&jobs),
            Tool::Commands => {
                let mut c = Command::new("sh");
                c.args(["-e", "-c", &self.l.commands.join("\n")]).current_dir(self.src).env("PREFIX", self.prefix).env("JOBS", &jobs);
                self.step(&mut c)
            }
        }
    }

    fn cmake(&mut self, jobs: &str) -> Res<()> {
        let mut c = Command::new("cmake");
        c.arg("-S").arg(self.src).arg("-B").arg(self.work).arg(format!("--graphviz={}", self.work.join("deps.dot").display())).arg(format!("-DCMAKE_INSTALL_PREFIX={}", self.prefix.display()));
        c.args(["-DCMAKE_BUILD_TYPE=Release", "-DBUILD_SHARED_LIBS=OFF", "-DCMAKE_POSITION_INDEPENDENT_CODE=ON", "-DCMAKE_INSTALL_LIBDIR=lib", "-DCMAKE_EXPORT_COMPILE_COMMANDS=ON"]);
        c.args(["-DBUILD_TESTING=OFF", "-DBUILD_EXAMPLES=OFF", "-DBUILD_TESTS=OFF", "--no-warn-unused-cli"]);
        // cmake 4 refuses projects that name an older one, though most of them still work.
        c.arg("-DCMAKE_POLICY_VERSION_MINIMUM=3.5");
        if !self.cflags.is_empty() {
            c.arg(format!("-DCMAKE_C_FLAGS={}", crate::clib::join(self.cflags)));
        }
        self.step(c.args(self.l.cmake.iter().map(|(k, v)| format!("-D{k}={v}"))))?;
        self.step(Command::new("cmake").arg("--build").arg(self.work).args(["--config", "Release", "-j", jobs]))?;
        self.step(Command::new("cmake").arg("--install").arg(self.work).args(["--config", "Release"]).env("DESTDIR", self.stage))
    }

    fn meson(&mut self) -> Res<()> {
        need(&["meson", "ninja"])?;
        if !self.work.join("build.ninja").is_file() {
            // An option that the project does not have would be an error.
            let (_, text) = self.try_it(Command::new("meson").args(["introspect", "--buildoptions"]).arg(self.src.join("meson.build")))?;
            let json = text.find('[').and_then(|i| Json::parse(text[i..].trim_end()).ok());
            let known = if let Some(Json::List(l)) = json { l } else { Vec::new() };
            let mut c = Command::new("meson");
            c.arg("setup").arg(self.work).arg(self.src).arg(format!("--prefix={}", self.prefix.display()));
            c.args(["--libdir=lib", "--buildtype=release", "--default-library=static", "-Db_staticpic=true"]);
            for o in &known {
                let s = |k| o.get(k).and_then(Json::str).unwrap_or("");
                let extra = ["test", "tests", "example", "examples", "doc", "docs", "documentation", "benchmark", "benchmarks", "introspection"].contains(&s("name"));
                let off = match s("type") {
                    "boolean" => "false",
                    "combo" if matches!(o.get("choices"), Some(Json::List(l)) if l.contains(&Json::Str("disabled".into()))) => "disabled",
                    _ => continue,
                };
                if extra && self.l.meson.iter().all(|x| x.0 != s("name")) {
                    c.arg(format!("-D{}={off}", s("name")));
                }
            }
            c.args(self.l.meson.iter().map(|(k, v)| format!("-D{k}={v}")));
            self.step(&mut c)?;
        }
        self.step(Command::new("meson").args(["compile", "-C"]).arg(self.work))?;
        self.step(Command::new("meson").args(["install", "--no-rebuild", "-C"]).arg(self.work))
    }

    fn autotools(&mut self, jobs: &str) -> Res<()> {
        need(&["make"])?;
        let configure = self.src.join("configure");
        if !configure.is_file() {
            let text = ["configure.ac", "configure.in"].iter().find_map(|f| fs::read_to_string(self.src.join(f)).ok()).unwrap_or_default();
            let mut l = vec!["autoreconf"];
            if text.contains("AM_INIT_AUTOMAKE") {
                l.push("aclocal");
            }
            if text.contains("LT_INIT") || text.contains("PROG_LIBTOOL") {
                l.push("libtoolize");
            }
            need(&l)?;
            let glib = || on_path("libtoolize").is_none().then(|| ("LIBTOOLIZE", "glibtoolize"));
            // The project's own script may do more, but not all of them still work.
            if let Some(f) = AUTOGEN.iter().find(|f| self.src.join(f).is_file()) {
                let shebang = fs::read(self.src.join(f)).is_ok_and(|b| b.starts_with(b"#!"));
                let mut c = if shebang { Command::new(self.src.join(f)) } else { Command::new("sh") };
                if shebang {
                    use std::os::unix::fs::PermissionsExt;
                    let _ = fs::set_permissions(self.src.join(f), fs::Permissions::from_mode(0o755));
                } else {
                    c.arg(self.src.join(f));
                }
                self.try_it(c.current_dir(self.src).env("NOCONFIGURE", "1").envs(glib()))?;
            }
            if !configure.is_file() {
                self.step(Command::new("autoreconf").args(["--force", "--install"]).current_dir(self.src).envs(glib()))?;
            }
        }
        let mut text = fs::read(&configure).unwrap_or_default();
        // Some ask git for their version, which cannot say it for an archive.
        let mut patched = false;
        for unknown in ["\nPACKAGE_VERSION=''\n", "\n VERSION=''\n"].map(str::as_bytes) {
            if let Some(i) = text.windows(unknown.len()).position(|w| w == unknown) {
                let at = i + unknown.len() - 2;
                text.splice(at..at, version(self.l).bytes());
                patched = true;
            }
        }
        if patched {
            fs::write(&configure, &text).map_err(|e| io(&configure, e))?;
        }
        let made = self.own.join("configured");
        let now = sha256(&text);
        if fs::read_to_string(&made).ok().as_deref() != Some(&now) || makefile(self.src).is_none() {
            let gnu = String::from_utf8_lossy(&text[..text.len().min(4096)]).contains("Autoconf");
            let mut c = Command::new("sh");
            c.arg(&configure).current_dir(self.src).arg(format!("--prefix={}", self.prefix.display()));
            if gnu {
                c.args(["--enable-static", "--disable-shared", "--with-pic", "--disable-dependency-tracking"]).arg(format!("--libdir={}", self.prefix.join("lib").display()));
            } else {
                // Written by hand, so it only knows what it says it does.
                let help = self.try_it(Command::new("sh").arg(&configure).arg("--help").current_dir(self.src))?.1;
                let has = |w: &str| help.split(|c: char| !c.is_ascii_alphanumeric() && c != '-').any(|x| x == w);
                for (option, known) in [("--static", &["--static"][..]), ("--enable-static", &["--enable-static"]), ("--disable-shared", &["--disable-shared", "--enable-shared"]), ("--enable-pic", &["--enable-pic"])] {
                    if known.iter().any(|k| has(k)) {
                        c.arg(option);
                    }
                }
            }
            self.step(c.args(&self.l.configure))?;
            write_file(&made, now.as_bytes())?;
        }
        // Manuals need programs that few people have.
        let vars = vec!["MAKEINFO=true".to_string()];
        self.make_all(&vars, jobs)
    }

    fn make(&mut self, jobs: &str) -> Res<()> {
        need(&["make"])?;
        let p = self.prefix.display();
        // There is no standard, only habits.
        self.make_all(&[format!("PREFIX={p}"), format!("prefix={p}"), format!("INSTALL_TOP={p}")], jobs)
    }

    fn make_all(&mut self, vars: &[String], jobs: &str) -> Res<()> {
        let src = self.src.to_path_buf();
        // As they would be written behind `make'.
        let (mut flags, mut targets) = (vars.to_vec(), Vec::new());
        let mut it = self.l.make.iter();
        while let Some(w) = it.next() {
            match w.as_str() {
                "-f" | "-C" | "-I" => flags.extend(std::iter::once(w).chain(it.next()).cloned()),
                w if w.starts_with('-') || w.contains('=') => flags.push(w.into()),
                w => targets.push(w.to_string()),
            }
        }
        // LuaJIT does not build without it.
        let target = (cfg!(target_os = "macos") && std::env::var_os("MACOSX_DEPLOYMENT_TARGET").is_none()).then(|| run(Command::new("sw_vers").arg("-productVersion")).ok()).flatten();
        let target = target.and_then(|(ok, v)| Some(format!("{}.0", v.trim().split('.').next().filter(|_| ok)?)));
        let command = || {
            let mut c = Command::new("make");
            c.envs(target.iter().map(|t| ("MACOSX_DEPLOYMENT_TARGET", t)));
            c.args(&flags).current_dir(&src);
            c
        };
        let build = |me: &mut Self, targets: &[String]| -> Res<(bool, String)> {
            let r = me.try_it(command().args(["-j", jobs]).args(targets))?;
            // Not all of them say what has to come first.
            if r.0 { Ok(r) } else { me.try_it(command().args(targets)) }
        };
        let (mut ok, mut text) = build(self, &targets)?;
        if !targets.is_empty() {
            return if ok { Ok(()) } else { Err(self.failed(&text)) };
        }
        if ok && self.install(&command)? {
            return Ok(());
        }
        if !ok || archives(&src).is_empty() {
            // Maybe a program or test needs what is not here, but the library does not.
            let (_, db) = run(command().args(["-n", "-p", "-q"]))?;
            let l = libraries(&db);
            if !l.is_empty() {
                let (ok2, text2) = build(self, &l)?;
                (ok, text) = if ok { (ok2, text2) } else { (ok2, text) };
            }
        }
        if ok { Ok(()) } else { Err(self.failed(&text)) }
    }

    /// Runs `make install' if that stays in our folders.
    fn install(&mut self, command: &dyn Fn() -> Command) -> Res<bool> {
        let home = std::env::var("HOME").unwrap_or_default();
        for stage in [None, Some(self.stage.to_path_buf())] {
            let with = |c: &mut Command| {
                if let Some(s) = &stage {
                    c.arg(format!("DESTDIR={}", s.display()));
                }
            };
            let mut dry = command();
            with(&mut dry);
            let (ok, text) = self.try_it(dry.args(["-n", "install"]))?;
            if !ok {
                return Ok(false);
            }
            let ours = [self.src, self.prefix, self.stage].map(|p| p.display().to_string());
            // What autoconf made keeps to the prefix. Its texts name other places as well.
            let known = self.tool == Tool::Autotools && self.src.join("config.status").is_file();
            if !known && outside(&text, &ours, &home) {
                continue;
            }
            let mut c = command();
            with(&mut c);
            if self.try_it(c.arg("install"))?.0 {
                return Ok(true);
            }
            // Half of it is worse than nothing.
            let _ = fs::remove_dir_all(self.prefix);
            let _ = fs::remove_dir_all(self.stage);
        }
        Ok(false)
    }

    // ----- the compiler -----

    fn scripts(&self) -> Res<()> {
        let quoted = |s: &str| format!("'{}'", s.replace('\'', "'\\''"));
        let (bin, calls) = (self.own.join("bin"), self.own.join("calls"));
        for d in [&bin, &calls] {
            fs::create_dir_all(d).map_err(|e| io(d, e))?;
        }
        if self.tool == Tool::Meson {
            // It has flags and a list of its own.
            if !self.cflags.is_empty() {
                self.script(&bin, &quoted, "")?;
            }
            return Ok(());
        }
        let call = "f=\"$SHSC_CALLS/$$\"\n{ printf '%s\\0' \"$PWD\" NAME \"$@\"; printf '\\1\\0'; } >> \"$f\" 2>/dev/null\n";
        self.script(&bin, &quoted, call)
    }
    fn script(&self, bin: &Path, quoted: &dyn Fn(&str) -> String, call: &str) -> Res<()> {
        use std::os::unix::fs::PermissionsExt;
        for (name, c) in [("cc", true), ("gcc", true), ("clang", true), ("c99", true), ("c++", false), ("g++", false), ("clang++", false)] {
            let Some(real) = on_path(name) else { continue };
            let real = quoted(&real.display().to_string());
            let mut flags = String::new();
            if self.tool != Tool::Meson {
                flags += " -O2 -fPIC";
            }
            if c {
                self.cflags.iter().for_each(|f| flags += &format!(" {}", quoted(f)));
            }
            let text = format!("#!/bin/sh\n{}exec {real}{flags} \"$@\"\n", call.replace("NAME", &format!("{real}{flags}")));
            let p = bin.join(name);
            write_file(&p, text.as_bytes())?;
            fs::set_permissions(&p, fs::Permissions::from_mode(0o755)).map_err(|e| io(&p, e))?;
        }
        Ok(())
    }

    /// The calls of the compiler: the folder and the words.
    fn calls(&self) -> Vec<(String, Vec<String>)> {
        let mut out = Vec::new();
        for e in fs::read_dir(self.own.join("calls")).into_iter().flatten().flatten() {
            let text = fs::read(e.path()).unwrap_or_default();
            let text = String::from_utf8_lossy(&text);
            for call in text.split("\u{1}\0") {
                let mut l = call.split('\0').map(str::to_string);
                if let (Some(dir), words) = (l.next().filter(|d| !d.is_empty()), l.collect::<Vec<_>>()) {
                    out.push((dir, words[..words.len().saturating_sub(1)].to_vec()));
                }
            }
        }
        out
    }

    /// Everything that was compiled.
    pub fn compiled(&self) -> Vec<Compiled> {
        let base = |s: &str| s.rsplit('/').next().unwrap_or(s).to_string();
        let output = |l: &[String]| l.iter().skip_while(|w| *w != "-o").nth(1).map(|o| base(o));
        if self.tool.apart() {
            let json = fs::read_to_string(self.work.join("compile_commands.json")).ok().and_then(|t| Json::parse(&t).ok());
            let Some(Json::List(all)) = json else { return Vec::new() };
            let one = |j: &Json| {
                let s = |k| j.get(k).and_then(Json::str);
                let words = words(s("command")?).ok()?;
                Some(Compiled { object: output(&words)?, unit: Unit::of_command(s("directory")?, s("file")?, words) })
            };
            return all.iter().filter_map(one).collect();
        }
        let mut out = Vec::new();
        for (dir, l) in self.calls().into_iter().filter(|(_, l)| l.iter().any(|w| w == "-c")) {
            let is = |w: &&String| !w.starts_with('-') && crate::cbuild::source(Path::new(w)) && Path::new(&dir).join(w).is_file();
            let files: Vec<String> = l.iter().filter(is).cloned().collect();
            for f in &files {
                let rest = l.iter().filter(|w| *w == f || !files.contains(w)).cloned().collect();
                let object = output(&l).unwrap_or_else(|| Path::new(f).with_extension("o").file_name().unwrap().to_string_lossy().into_owned());
                out.push(Compiled { object, unit: Unit::of_command(&dir, f, rest) });
            }
        }
        out
    }

    /// Libraries of the system that the project linked its own programs with, or that
    /// it names in other ways. Not all of them have to be of use for the library.
    pub fn used(&self) -> Vec<Vec<String>> {
        let mut all: Vec<String> = Vec::new();
        match self.tool {
            Tool::Cmake => {}
            Tool::Meson => {
                let text = run(Command::new("meson").args(["introspect", "--dependencies"]).arg(self.work)).map_or(String::new(), |r| r.1);
                if let Some(Json::List(l)) = text.find('[').and_then(|i| Json::parse(text[i..].trim_end()).ok()) {
                    for a in l.iter().filter_map(|d| d.get("link_args")) {
                        if let Json::List(a) = a {
                            all.extend(a.iter().filter_map(Json::str).map(str::to_string));
                        }
                    }
                }
            }
            _ => {
                let mut l: Vec<_> = self.calls().into_iter().filter(|(_, l)| !l.iter().any(|w| w == "-c" || w.contains("conftest"))).collect();
                l.sort();
                all.extend(l.into_iter().flat_map(|x| x.1));
                files(self.src, &mut |p| {
                    if ext(p) == "la" {
                        let t = fs::read_to_string(p).unwrap_or_default();
                        let l = t.lines().find_map(|l| l.strip_prefix("dependency_libs='")?.strip_suffix('\''));
                        all.extend(l.and_then(|l| words(l).ok()).unwrap_or_default());
                    }
                });
            }
        }
        let mut out: Vec<Vec<String>> = Vec::new();
        for u in units(&all) {
            let w = &u[0];
            let l = match w.strip_prefix("-l") {
                Some(n) if always(n) || !crate::clib::valid_name(n) => continue,
                Some(n) => match probe(n) {
                    Some(f) => f.libs,
                    None => continue,
                },
                None if (w == "-framework" || w == "-weak_framework") && crate::clib::accepted(&u, true) => u,
                None if w == "-pthread" => u,
                // Homebrew and pkg-config give whole paths, too.
                None if w.starts_with('/') && !Path::new(w).starts_with(self.src) && library(Path::new(w)) && ext(Path::new(w)) != "a" => u,
                None => continue,
            };
            if !out.contains(&l) {
                out.push(l);
            }
        }
        out
    }
}

/// Targets of a Makefile that are static libraries, from all that `make -p' prints.
fn libraries(db: &str) -> Vec<String> {
    let (mut out, mut skip): (Vec<String>, _) = (Vec::new(), false);
    for l in db.lines() {
        if l.starts_with("# Not a target") {
            skip = true;
            continue;
        }
        let t = l.split_once(':').map(|x| x.0).filter(|t| t.ends_with(".a") && !t.contains(['#', '%', '=', ' ', '\t', '(', '$']));
        if let Some(t) = t.filter(|t| !std::mem::take(&mut skip) && !testing(Path::new(t)) && !out.iter().any(|o| o == t)) {
            out.push(t.to_string());
        }
        skip = false;
    }
    out
}

/// Would these commands write to the system? They come from `make -n`.
fn outside(text: &str, ours: &[String], home: &str) -> bool {
    const SYSTEM: [&str; 11] = ["/usr/local", "/usr/lib", "/usr/lib64", "/usr/include", "/usr/share", "/lib", "/opt", "/etc", "/Library", "/var", "/usr/bin"];
    let below = |p: &str, d: &str| p == d || p.strip_prefix(d).is_some_and(|r| r.starts_with('/'));
    text.split(|c: char| c.is_whitespace() || "\"'`;=()|&<>{},".contains(c)).any(|w| {
        if w == "sudo" || w == "~" || w.starts_with("~/") {
            return true;
        }
        if !w.starts_with('/') || ours.iter().any(|o| below(w, o)) {
            return false;
        }
        // The program that installs is in the system itself.
        let tool = ["/usr/bin/", "/usr/local/bin/", "/opt/homebrew/"].iter().any(|d| w.starts_with(d)) && Path::new(w).is_file();
        !tool && (SYSTEM.iter().any(|d| below(w, d)) || home.len() > 1 && below(w, home))
    })
}

/// Is this part of the tests or examples?
fn testing(p: &Path) -> bool {
    p.components().any(|c| ["test", "tests", "testing", "example", "examples", "bench", "benchmark", "benchmarks", "fuzz"].iter().any(|t| c.as_os_str() == *t))
}

/// Static libraries that a build left, but those of tests.
pub fn archives(dir: &Path) -> Vec<PathBuf> {
    let mut out = Vec::new();
    files(dir, &mut |p| {
        if ext(p) == "a" && !testing(p.strip_prefix(dir).unwrap_or(p)) {
            out.push(p.to_path_buf());
        }
    });
    // Of two with the same name, the one further up is the one to use.
    out.sort_by_key(|p| (p.components().count(), p.clone()));
    let mut seen = BTreeSet::new();
    out.retain(|p| seen.insert(p.file_name().map(|n| n.to_owned())));
    out
}

/// Copies an archive. Meson makes some that only name their files.
pub fn copy_archive(from: &Path, to: &Path) -> Res<()> {
    let dir = to.parent().unwrap();
    fs::create_dir_all(dir).map_err(|e| io(dir, e))?;
    if ext(from) == "a" && fs::read(from).is_ok_and(|b| b.starts_with(b"!<thin>")) {
        let (_, names) = run(Command::new("ar").arg("t").arg(from))?;
        let base = from.parent().unwrap();
        let members = names.lines().map(|n| if Path::new(n).is_file() { n.into() } else { base.join(n) });
        let (ok, e) = run(Command::new("ar").arg("rcs").arg(to).args(members))?;
        return if ok { Ok(()) } else { Err(format!("ar failed for {}:\n{e}", from.display())) };
    }
    fs::copy(from, to).map(|_| ()).map_err(|e| io(to, e))
}

/// The version in the tag of a repository, or 0.
fn version(l: &CLib) -> String {
    let at = if let Origin::Github { at, .. } = &l.origin { at.as_str() } else { "" };
    let v = at.find(|c: char| c.is_ascii_digit()).map_or("", |i| &at[i..]);
    // A commit is none.
    let good = !crate::github::is_commit(at) && !v.is_empty() && v.chars().all(|c| c.is_ascii_alphanumeric() || ".-_".contains(c));
    if good { v.into() } else { "0".into() }
}

/// Can all of the archives be linked with these libraries?
pub fn closed(dir: &Path, archives: &[PathBuf], libs: &[String], cpp: bool) -> bool {
    let (src, exe) = (dir.join("closed.c"), dir.join("closed"));
    if fs::write(&src, "int main(void) { return 0; }\n").is_err() {
        return true;
    }
    let (all, end) = if cfg!(target_os = "macos") { ("-Wl,-all_load", None) } else { ("-Wl,--whole-archive", Some("-Wl,--no-whole-archive")) };
    let mut c = Command::new("cc");
    c.arg("-o").arg(&exe).arg(&src).arg(all).args(archives).args(end).args(libs).args(["-lm", "-lpthread"]);
    if !cfg!(target_os = "macos") {
        c.arg("-ldl");
    }
    if cpp {
        c.arg(crate::cbuild::CXX);
    }
    let ok = run(&mut c).is_ok_and(|r| r.0);
    let _ = (fs::remove_file(&src), fs::remove_file(&exe));
    ok
}

pub fn ext(p: &Path) -> &str {
    p.extension().and_then(|e| e.to_str()).unwrap_or("")
}
pub fn library(p: &Path) -> bool {
    ["a", "so", "dylib"].contains(&ext(p)) && p.file_name().is_some_and(|n| n.to_string_lossy().starts_with("lib"))
}
pub fn files(dir: &Path, f: &mut dyn FnMut(&Path)) {
    for e in fs::read_dir(dir).into_iter().flatten().flatten() {
        match e.file_type() {
            Ok(t) if t.is_dir() => files(&e.path(), f),
            Ok(_) => f(&e.path()),
            _ => {}
        }
    }
}

pub fn first(s: &str, n: usize) -> String {
    let l: Vec<&str> = s.trim_end().lines().collect();
    match l.len() > n {
        true => format!("{}\n... and {} more lines", l[..n].join("\n"), l.len() - n),
        false => l.join("\n"),
    }
}

/// The lines that say why, out of all that a build prints.
fn reason(s: &str) -> String {
    let l: Vec<&str> = s.lines().collect();
    let bad = |l: &str| ["CMake Error", ": error", "fatal error", "undefined reference", "ERROR:", ": not found", "No rule to make"].iter().any(|e| l.contains(e)) || l.starts_with("error:");
    let mut out: Vec<&str> = Vec::new();
    for (i, x) in l.iter().enumerate() {
        if bad(x) {
            let n = if x.contains("CMake Error") { 5 } else if x.contains("configure: error") { 3 } else { 1 };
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
    fn says_why() {
        let r = reason("-- ok\nCMake Error at CMakeLists.txt:3 (find_package):\n  Could not find X11\n\n-- more\n");
        assert_eq!(r, "CMake Error at CMakeLists.txt:3 (find_package):\n  Could not find X11\n-- more");
        assert_eq!(reason("checking\nconfigure: error: no tcl\nsee docs\n"), "configure: error: no tcl\nsee docs");
    }

    #[test]
    fn targets() {
        let db = "# Files\n\nliba.a: a.o b.o\n#  recipe\n# Not a target:\nlibz.a:\n\nall: liba.a\ntests/libt.a: t.o\nX = y:z.a\nout/libb.a: c.o\nliba.a: d.o\n";
        assert_eq!(libraries(db), ["liba.a", "out/libb.a"]);
    }

    #[test]
    fn stays_inside() {
        let ours = ["/home/me/.shsc/c/x/prefix".to_string(), "/home/me/.shsc/c/x/stage".to_string()];
        let out = |s: &str| outside(s, &ours, "/home/me");
        assert!(!out("mkdir -p /home/me/.shsc/c/x/prefix/lib\ncp libx.a \"/home/me/.shsc/c/x/stage/usr/local/lib\"\ncc -I/usr/include/x -c a.c"));
        for bad in ["cp a /usr/local/lib", "install -d '/usr/include/x'", "cp x ~/bin", "cp x /home/me/.shsc/c/x/prefix2", "sudo make", "D=/etc; cp a $D", "cp x /usr/bin/", "cp x /usr/bin/no-such-program"] {
            assert!(out(bad), "{bad}");
        }
    }
}
