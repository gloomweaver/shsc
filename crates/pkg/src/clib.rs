//! C libraries that a project links with: `c-libs` in `shsc.yaml`, and what
//! they mean to the C compiler on this machine.
//!
//! Only the project's own file counts. A package can say which libraries it needs,
//! but its flags never reach a compiler or linker. Names and flags are arguments
//! of processes, no shell sees them, and flags that could load code into the
//! compiler or write files are refused, because an editor uses them as well.
use crate::ctools::{Tool, NAMES};
use crate::github::{inner_path, Repo};
use crate::manifest::FILE;
use cimport::bodies::Code;
use std::cmp::Ordering;
use std::path::{Path, PathBuf};
use std::process::Command;

/// Where a library comes from.
#[derive(Clone, Debug, Default, PartialEq)]
pub enum Origin {
    /// Installed on this machine.
    #[default]
    System,
    /// A folder to build, or for `""` the project's own.
    Path(String),
    Github { repo: Repo, at: String },
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct CLib {
    pub name: String,
    /// The versions that will do, such as `>=3.40 && <4`; empty for any.
    pub range: String,
    /// Given by hand. Without either, a library of the system is looked for. For one
    /// that is built, they are added to what it needs.
    pub cflags: Vec<String>,
    pub libs: Vec<String>,
    pub origin: Origin,
    /// To compile, instead of what the folder itself says.
    pub sources: Vec<String>,
    /// What to build it with, one of `ctools::NAMES`, or empty to go by its files.
    pub build: String,
    /// Options for cmake and Meson.
    pub cmake: Vec<(String, String)>,
    pub meson: Vec<(String, String)>,
    /// Words behind `configure` and `make`.
    pub configure: Vec<String>,
    pub make: Vec<String>,
    /// For the shell, instead of a build system.
    pub commands: Vec<String>,
    /// What the build makes, if that is not clear: files, and folders with headers.
    pub library: Vec<String>,
    pub include: Vec<String>,
}

/// What the compiler and the linker need.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Found {
    pub cflags: Vec<String>,
    pub libs: Vec<String>,
    /// Only pkg-config knows it.
    pub version: Option<String>,
    pub how: How,
    /// Of the project, that went into it.
    pub files: Vec<PathBuf>,
    /// Folders whose headers belong to it, though it may not be built yet.
    pub dirs: Vec<PathBuf>,
    /// Files that change when it is built again.
    pub watch: Vec<PathBuf>,
    /// Where its functions are written, if it is built from source.
    pub code: Vec<Code>,
}

/// How a library was found.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub enum How {
    PkgConfig,
    /// With `-lNAME`.
    #[default]
    Linker,
    /// It was not looked for: the project gives its flags.
    Flags,
    /// From source, by shsc.
    Built,
}

impl How {
    pub const ALL: [How; 3] = [How::PkgConfig, How::Linker, How::Flags];
    /// As in the lockfile.
    pub fn word(self) -> &'static str {
        match self {
            How::PkgConfig => "pkg-config",
            How::Linker => "linker",
            How::Flags => "flags",
            How::Built => "source",
        }
    }
}

/// Compares versions like pkg-config, which does it like RPM: by runs of digits and
/// of letters. So 1.1.1w is newer than 1.1.1k, and 1.10 than 1.9.
pub fn compare(a: &str, b: &str) -> Ordering {
    if a.eq_ignore_ascii_case(b) {
        return Ordering::Equal;
    }
    let skip = |s: &mut &str| *s = s.trim_start_matches(|c: char| !c.is_ascii_alphanumeric() && c != '~');
    let (mut a, mut b) = (a, b);
    loop {
        skip(&mut a);
        skip(&mut b);
        // What follows a tilde comes before the release.
        match (a.strip_prefix('~'), b.strip_prefix('~')) {
            (Some(x), Some(y)) => {
                (a, b) = (x, y);
                continue;
            }
            (Some(_), None) => return Ordering::Less,
            (None, Some(_)) => return Ordering::Greater,
            _ => {}
        }
        if a.is_empty() || b.is_empty() {
            return a.len().cmp(&b.len());
        }
        let number = a.starts_with(|c: char| c.is_ascii_digit());
        let run = |s: &str| s.find(|c: char| if number { !c.is_ascii_digit() } else { !c.is_ascii_alphabetic() }).unwrap_or(s.len());
        let ((x, ra), (y, rb)) = (a.split_at(run(a)), b.split_at(run(b)));
        if y.is_empty() {
            return if number { Ordering::Greater } else { Ordering::Less };
        }
        let o = if number {
            let (x, y) = (x.trim_start_matches('0'), y.trim_start_matches('0'));
            x.len().cmp(&y.len()).then(x.cmp(y))
        } else {
            x.cmp(y)
        };
        if o != Ordering::Equal {
            return o;
        }
        (a, b) = (ra, rb);
    }
}

fn version_word(s: &str) -> bool {
    !s.is_empty() && s.chars().all(|c| c.is_ascii_alphanumeric() || ".-_+~:".contains(c))
}

type Test = fn(Ordering) -> bool;
/// The parts of a range, all of which must hold.
fn tests(range: &str) -> Result<Vec<(Test, &str)>, String> {
    if range.is_empty() {
        return Ok(vec![]);
    }
    let ops: [(&str, Test); 5] = [(">=", Ordering::is_ge), ("<=", Ordering::is_le), ("==", Ordering::is_eq), (">", Ordering::is_gt), ("<", Ordering::is_lt)];
    let one = |p: &'_ str| -> Option<(Test, usize)> { ops.iter().find(|o| p.starts_with(o.0)).map(|o| (o.1, o.0.len())) };
    let mut out = Vec::new();
    for p in range.split("&&").map(str::trim) {
        match one(p).map(|(t, n)| (t, p[n..].trim())) {
            Some((t, v)) if version_word(v) => out.push((t, v)),
            None if version_word(p) && p.starts_with(|c: char| c.is_ascii_digit()) => return Err(format!("write `>={p}' for {p} or newer, or `=={p}' for exactly this one")),
            _ => return Err(format!("`{range}' is not a range of versions for a C library; write such as `>=3.40 && <4', or `*' for any")),
        }
    }
    Ok(out)
}

/// `*` is stored as nothing.
pub fn range(s: &str) -> Result<String, String> {
    let s = if s.trim() == "*" { "" } else { s.trim() };
    tests(s).map(|_| s.to_string())
}

/// Where libraries are that pkg-config does not know.
const PLACES: [&str; 3] = ["/usr", "/usr/local", "/opt/homebrew"];

/// Part of every C system, so they need no line.
const ALWAYS: [&str; 8] = ["c", "m", "dl", "pthread", "rt", "util", "gcc", "gcc_s"];
pub fn always(name: &str) -> bool {
    ALWAYS.contains(&name)
}

pub fn valid_name(s: &str) -> bool {
    s.starts_with(|c: char| c.is_ascii_alphanumeric() || c == '_') && s.chars().all(|c| c.is_ascii_alphanumeric() || "_-+.".contains(c))
}

/// Splits as pkg-config writes: a backslash or quotes keep a space in a word.
pub fn words(s: &str) -> Result<Vec<String>, String> {
    let (mut out, mut cur, mut quote) = (Vec::new(), None::<String>, None);
    let mut cs = s.chars();
    while let Some(c) = cs.next() {
        match (c, quote) {
            (c, Some(q)) if c == q => quote = None,
            ('\\', q) if q != Some('\'') => {
                let c = cs.next().ok_or("a backslash at the end")?;
                cur.get_or_insert_default().push(c);
            }
            (c, Some(_)) => cur.get_or_insert_default().push(c),
            ('"' | '\'', None) => {
                quote = Some(c);
                cur.get_or_insert_default();
            }
            (c, None) if c.is_whitespace() => out.extend(cur.take()),
            (c, None) => cur.get_or_insert_default().push(c),
        }
    }
    if quote.is_some() {
        return Err("a quote that is not closed".into());
    }
    out.extend(cur);
    Ok(out)
}
/// The reverse of `words`.
pub fn join(l: &[String]) -> String {
    let quoted = |w: &String| w.chars().map(|c| if c.is_whitespace() || "\\\"'".contains(c) { format!("\\{c}") } else { c.into() }).collect::<String>();
    l.iter().map(quoted).collect::<Vec<_>>().join(" ")
}

/// Flags whose value may be the next word.
const TAKES: [&str; 13] =
    ["-I", "-D", "-U", "-L", "-l", "-F", "-isystem", "-iquote", "-idirafter", "-include", "-framework", "-weak_framework", "-needed_framework"];

/// Flags with the words that belong to them, such as `-framework Cocoa`. Only
/// these may be compared, left out or put in another order. What compilers take
/// as one word is one: `-L /x` becomes `-L/x`, and `-Xlinker a -Xlinker b`
/// becomes `-Wl,a,b`.
pub(crate) fn units(l: &[String]) -> Vec<Vec<String>> {
    let mut out: Vec<Vec<String>> = Vec::new();
    let mut it = l.iter().peekable();
    while let Some(w) = it.next() {
        let next = if TAKES.contains(&w.as_str()) || w == "-Xlinker" { it.next() } else { None };
        out.push(match next {
            Some(v) if w == "-Xlinker" => {
                let mut all = format!("-Wl,{v}");
                while it.next_if(|w| *w == "-Xlinker").is_some() {
                    it.next().iter().for_each(|v| all += &format!(",{v}"));
                }
                vec![all]
            }
            Some(v) if w.len() == 2 => vec![format!("{w}{v}")],
            Some(v) => vec![w.clone(), v.clone()],
            None => vec![w.clone()],
        });
    }
    out
}

/// A value that the compiler takes as it is. One that starts with `@` would be read as a
/// file with more arguments, and one with `-` as a flag.
fn value(v: &str) -> bool {
    !v.is_empty() && !v.starts_with(['@', '-']) && !v.contains(['\0', '\n'])
}
fn word(v: &str, more: &str) -> bool {
    !v.is_empty() && v.chars().all(|c| c.is_ascii_alphanumeric() || more.contains(c))
}

/// What `-f` flags may be, without `-f` and `no-`: those that say how to read or compile
/// the code. Everything else is refused, as some of the others load code or write files.
const SETTINGS: [&str; 62] = [
    "PIC", "pic", "PIE", "pie", "wrapv", "trapv", "strict-aliasing", "strict-overflow", "strict-enums", "strict-flex-arrays", "signed-char",
    "unsigned-char", "short-enums", "short-wchar", "common", "exceptions", "unwind-tables", "asynchronous-unwind-tables", "omit-frame-pointer",
    "stack-protector", "stack-protector-strong", "stack-protector-all", "stack-clash-protection", "stack-check", "cf-protection", "fast-math",
    "math-errno", "finite-math-only", "associative-math", "reciprocal-math", "signed-zeros", "trapping-math", "unsafe-math-optimizations",
    "rounding-math", "fp-contract", "fp-model", "excess-precision", "builtin", "inline", "inline-functions", "keep-inline-functions",
    "function-sections", "data-sections", "ms-extensions", "gnu89-inline", "blocks", "lax-vector-conversions", "openmp", "tree-vectorize",
    "vectorize", "slp-vectorize", "unroll-loops", "plt", "semantic-interposition", "delete-null-pointer-checks", "merge-all-constants",
    "visibility", "visibility-inlines-hidden", "pack-struct", "tls-model", "dollars-in-identifiers", "freestanding",
];

fn setting(w: &str) -> bool {
    let Some(w) = w.strip_prefix("-f") else { return false };
    let w = w.strip_prefix("no-").unwrap_or(w);
    let (name, v) = w.split_once('=').map_or((w, None), |(n, v)| (n, Some(v)));
    let known = SETTINGS.contains(&name) || name.strip_prefix("builtin-").is_some_and(|n| word(n, "_"));
    known && v.is_none_or(|v| word(v, "_.+,-"))
}

/// Whether a flag, with the word that belongs to it, only says where things are and how
/// to read the code. Flags that are not known here are refused.
pub(crate) fn accepted(u: &[String], linking: bool) -> bool {
    let Some(w) = u.first().map(String::as_str) else { return false };
    if u.len() > 2 || u.iter().any(|w| w.starts_with('@') || w.contains(['\0', '\n'])) {
        return false;
    }
    if let Some(v) = u.get(1) {
        return match w {
            "-framework" | "-weak_framework" | "-needed_framework" => valid_name(v),
            "-isystem" | "-iquote" | "-idirafter" | "-include" => !linking && value(v),
            _ => false,
        };
    }
    if TAKES.contains(&w) {
        return false;
    }
    let after = |l: &[&str]| l.iter().find_map(|p| w.strip_prefix(p));
    if linking {
        if let Some(n) = w.strip_prefix("-l") {
            return n.strip_prefix(':').map_or_else(|| valid_name(n), value);
        }
        if let Some(d) = after(&["-L", "-F"]) {
            return value(d);
        }
        let file = |e: &str| w.ends_with(e) || w.contains(&format!("{e}."));
        return w == "-pthread" || linker(w) || !w.starts_with('-') && (w.ends_with(".a") || w.ends_with(".o") || w.ends_with(".dylib") || file(".so"));
    }
    if let Some(d) = after(&["-isystem", "-iquote", "-idirafter", "-include", "-I", "-F"]) {
        return value(d);
    }
    if let Some(n) = after(&["-D", "-U"]) {
        return n.starts_with(|c: char| c.is_ascii_alphabetic() || c == '_');
    }
    if let Some(v) = w.strip_prefix("-std=") {
        return word(v, "+:.");
    }
    if let Some(m) = w.strip_prefix("-m") {
        return word(m, "_.+=,-") && m.starts_with(|c: char| c.is_ascii_alphanumeric()) && !["llvm", "link", "odule", "ain-"].iter().any(|p| m.starts_with(p));
    }
    if let Some(x) = w.strip_prefix("-W") {
        return word(x, "_+=-");
    }
    w == "-pthread" || setting(w)
}

/// Settings of the linker that only say how to use the libraries.
fn linker(w: &str) -> bool {
    let Some(w) = w.strip_prefix("-Wl,") else { return false };
    // The linker reads a word with `@` as a file of arguments, but for these of macOS.
    let place = |v: &str| value(v) || ["@loader_path", "@executable_path", "@rpath"].iter().any(|p| v == *p || v.strip_prefix(p).is_some_and(|r| r.starts_with('/')));
    let mut l = w.split(',');
    while let Some(o) = l.next() {
        let ok = match o {
            "-rpath" | "-rpath-link" => l.next().is_some_and(place),
            "-z" => l.next().is_some_and(|v| word(v, "=-_")),
            "-framework" => l.next().is_some_and(valid_name),
            "--as-needed" | "--no-as-needed" | "--start-group" | "--end-group" | "--whole-archive" | "--no-whole-archive" | "-Bstatic" | "-Bdynamic" | "--enable-new-dtags" | "-search_paths_first" | "-headerpad_max_install_names" => true,
            o => o.strip_prefix("-rpath=").is_some_and(place),
        };
        if !ok {
            return false;
        }
    }
    true
}

/// Checks flags that were given by hand.
pub fn check(flags: &[String], linking: bool) -> Result<(), String> {
    if flags.iter().any(|w| w == "-Xlinker") {
        return Err("write `-Wl,FLAG' for `-Xlinker FLAG'".into());
    }
    for u in units(flags) {
        if !accepted(&u, linking) {
            if u.len() == 1 && TAKES.contains(&u[0].as_str()) {
                return Err(format!("`{}' needs a value", u[0]));
            }
            let what = if linking { "--libs" } else { "--cflags" };
            return Err(format!("the flag `{}' is not accepted in {what}", u.join(" ")));
        }
    }
    Ok(())
}

impl CLib {
    pub fn check(&self) -> Result<(), String> {
        if !valid_name(&self.name) {
            return Err(format!("`{}' cannot be the name of a C library", self.name));
        }
        tests(&self.range)?;
        if self.origin != Origin::System && !self.range.is_empty() {
            return Err(format!("`version' is for libraries of the system; {} is built from source", self.name));
        }
        for (what, l, more) in [("cmake", &self.cmake, "_"), ("Meson", &self.meson, "_-.:")] {
            if let Some((k, _)) = l.iter().find(|(k, _)| k.is_empty() || !k.chars().all(|c| c.is_ascii_alphanumeric() || more.contains(c))) {
                return Err(format!("`{k}' is not the name of a {what} option"));
            }
        }
        if !self.build.is_empty() && !NAMES.contains(&self.build.as_str()) {
            return Err(format!("`{}' is no build system that shsc knows; there are {}, or give `commands'", self.build, NAMES.join(", ")));
        }
        if let Some(p) = self.library.iter().chain(&self.include).find(|p| p.as_str() != "." && !inner_path(p.trim_end_matches('/').trim_start_matches("./"))) {
            return Err(format!("`{p}' is not a path inside the project of {}", self.name));
        }
        if let Some(p) = self.library.iter().find(|p| ![".a", ".so", ".dylib"].iter().any(|e| p.ends_with(e))) {
            return Err(format!("`{p}' is not the file of a library, such as lib{}.a", self.name));
        }
        if !self.library.is_empty() && (!self.sources.is_empty() || self.build == "files") {
            return Err(format!("shsc makes the library of {} from its C files, so `library' has no use", self.name));
        }
        // Options that nothing would read are a mistake.
        let given: Vec<&str> = self.options().into_iter().filter(|o| o.1).map(|o| o.0).collect();
        let ways = [(!self.commands.is_empty(), "commands"), (!self.sources.is_empty(), "sources"), (!self.build.is_empty(), "build")];
        let ways: Vec<&str> = ways.iter().filter(|w| w.0).map(|w| w.1).collect();
        if let [a, b, ..] = ways[..] {
            return Err(format!("`{a}' and `{b}' of {} say different things about how to build it; keep one", self.name));
        }
        let tool = self.tool().map_or(ways.first().copied().unwrap_or(""), |t| t.name());
        if let Some(o) = given.iter().find(|o| !(**o == tool || **o == "configure" && tool == "autotools" || **o == "make" && tool == "autotools")) {
            return Err(format!("{} is built with {tool}, so `{o}' has no use", self.name));
        }
        if let Some(s) = self.sources.iter().find(|s| s.starts_with('-') || !crate::cbuild::source(Path::new(s))) {
            return Err(format!("`{s}' is not a C file"));
        }
        check(&self.cflags, false)?;
        check(&self.libs, true)
    }
    fn options(&self) -> [(&'static str, bool); 4] {
        [("cmake", !self.cmake.is_empty()), ("meson", !self.meson.is_empty()), ("configure", !self.configure.is_empty()), ("make", !self.make.is_empty())]
    }
    /// The build system that was asked for, which also options for it do.
    pub fn tool(&self) -> Option<Tool> {
        if !self.build.is_empty() || !self.commands.is_empty() || !self.sources.is_empty() {
            return Tool::named(&self.build);
        }
        let l = [Tool::Cmake, Tool::Meson, Tool::Autotools, Tool::Make];
        l.into_iter().zip(self.options()).find(|x| x.1 .1).map(|x| x.0)
    }
    /// Is there nothing to say but where it comes from?
    pub fn plain(&self) -> bool {
        let none = CLib { name: self.name.clone(), range: self.range.clone(), origin: self.origin.clone(), ..CLib::default() };
        *self == none
    }
    /// The flags given by hand.
    pub fn given(&self, dir: &Path) -> (Vec<String>, Vec<String>) {
        let all = |l| absolute(&units(l).concat(), dir);
        (all(&self.cflags), all(&self.libs))
    }
    /// What a person writes for it.
    pub fn address(&self) -> String {
        match &self.origin {
            Origin::Github { repo, at } => format!("{}@{at}", repo.url()),
            _ => self.name.clone(),
        }
    }

    /// Finds a library of the system: as given, with pkg-config, or as `-lNAME`. Paths that
    /// were given are relative to the project in `dir`.
    pub fn find(&self, dir: &Path) -> Result<Found, String> {
        let name = &self.name;
        let found = if !self.cflags.is_empty() || !self.libs.is_empty() {
            let (cflags, libs) = self.given(dir);
            Found { cflags, libs, how: How::Flags, ..Found::default() }
        } else {
            pkg_config(&[name], &[]).or_else(|| probe(name)).ok_or_else(|| format!("Could not find C library '{name}' via pkg-config or -l{name}"))?
        };
        let want = tests(&self.range)?;
        match &found.version {
            _ if want.is_empty() => {}
            Some(v) if want.iter().all(|(ok, w)| ok(compare(v, w))) => {}
            Some(v) => return Err(format!("{FILE} asks for the C library {name} {}, but this machine has {v}", self.range)),
            None => return Err(format!("{FILE} asks for the C library {name} {}, but its version is not known, because pkg-config does not have it; write `*' to take it as it is", self.range)),
        }
        Ok(found)
    }
}

fn absolute(l: &[String], dir: &Path) -> Vec<String> {
    let mut path = false;
    let one = |w: &String| {
        let join = |p: &str| dir.join(p).display().to_string();
        if std::mem::take(&mut path) || !w.starts_with('-') {
            return join(w);
        }
        let dirs = ["-isystem", "-iquote", "-idirafter", "-I", "-L", "-F"];
        match dirs.iter().find(|d| w.starts_with(**d) && !w.starts_with("-include")) {
            Some(d) if w.len() == d.len() => path = true,
            Some(d) => return format!("{d}{}", join(&w[d.len()..])),
            None => {}
        }
        w.clone()
    };
    let mut out: Vec<String> = Vec::new();
    let mut one = one;
    for w in l {
        // The word after `-framework` is no path.
        let name = out.last().is_some_and(|p| ["-framework", "-weak_framework", "-needed_framework"].contains(&p.as_str()));
        out.push(if name { w.clone() } else { one(w) });
    }
    out
}

/// Asks pkg-config about libraries. Descriptions in `dirs` are of static ones, which
/// need more to link with.
pub(crate) fn pkg_config(names: &[&str], dirs: &[PathBuf]) -> Option<Found> {
    let command = || {
        let mut c = Command::new("pkg-config");
        if !dirs.is_empty() {
            let old = std::env::var_os("PKG_CONFIG_PATH").unwrap_or_default();
            let all = dirs.iter().cloned().chain(std::env::split_paths(&old));
            c.arg("--static").env("PKG_CONFIG_PATH", std::env::join_paths(all).unwrap_or_default());
        }
        c
    };
    if names.is_empty() {
        return None;
    }
    let ask = |what: &str, linking: bool| -> Option<Vec<String>> {
        let o = command().arg(what).args(names).output().ok()?;
        if !o.status.success() {
            return None;
        }
        // Leave out what has no place here, such as `-R`.
        let l = words(&String::from_utf8(o.stdout).ok()?).ok()?;
        Some(units(&l).into_iter().filter(|u| accepted(u, linking)).collect::<Vec<_>>().concat())
    };
    let (cflags, libs) = (ask("--cflags", false)?, ask("--libs", true)?);
    let v = command().arg("--modversion").arg(names[0]).output().ok().and_then(|o| String::from_utf8(o.stdout).ok());
    let version = v.map(|v| v.trim().to_string()).filter(|v| version_word(v));
    Some(Found { cflags, libs, version, how: How::PkgConfig, ..Found::default() })
}

/// Tries to link an empty program with the library.
pub(crate) fn probe(name: &str) -> Option<Found> {
    let dir = std::env::temp_dir().join(format!("shsc-link-{}-{name}", std::process::id()));
    std::fs::create_dir_all(&dir).ok()?;
    let (src, exe) = (dir.join("probe.c"), dir.join("probe"));
    let try_it = |libs: &[String]| {
        let cc = |c: &str| Command::new(c).arg("-o").arg(&exe).arg(&src).args(libs).output().is_ok_and(|o| o.status.success());
        cc("clang") || cc("cc")
    };
    let l = format!("-l{name}");
    let mut found = None;
    if std::fs::write(&src, "int main(void) { return 0; }\n").is_ok() {
        for p in PLACES {
            let (lib, inc) = (format!("{p}/lib"), format!("{p}/include"));
            // The system's own place needs no flags.
            let libs = if p == "/usr" { vec![l.clone()] } else { vec![format!("-L{lib}"), l.clone()] };
            if (p == "/usr" || Path::new(&lib).is_dir()) && try_it(&libs) {
                let cflags = if p != "/usr" && Path::new(&inc).is_dir() { vec![format!("-I{inc}")] } else { vec![] };
                found = Some(Found { cflags, libs, ..Found::default() });
                break;
            }
        }
    }
    let _ = std::fs::remove_dir_all(&dir);
    found
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn versions() {
        // Compared with what pkg-config itself says.
        let l = ["0.9", "1.0~rc1", "1.0", "1.0a", "1.0.1", "1.1.1k", "1.1.1w", "1.1.2", "1.9", "1.10", "3.45.1"];
        for (i, a) in l.iter().enumerate() {
            for (j, b) in l.iter().enumerate() {
                assert_eq!(compare(a, b), i.cmp(&j), "{a} {b}");
            }
        }
        assert_eq!(compare("1.01", "1.1"), Ordering::Equal);
        let has = |r: &str, v: &str| tests(r).unwrap().iter().all(|(ok, w)| ok(compare(v, w)));
        assert!(has(">=3.40 && < 4", "3.45.1") && !has(">=3.40 && <4", "4.0") && has("==1.1.1w", "1.1.1w") && !has(">3", "3"));
        assert_eq!(range("*").unwrap(), "");
        assert!(range("3.40").unwrap_err().starts_with("write `>=3.40'"));
        for bad in ["^>=3", ">=", ">=1 || <0", "new", ">=1 &&"] {
            assert!(range(bad).is_err(), "{bad}");
        }
    }
    #[test]
    fn flags_with_a_value() {
        let l = words("-framework IOKit -framework Cocoa -weak_framework Metal -L /l -l x -Xlinker -rpath -Xlinker /r -isystem i -lm").unwrap();
        let u = units(&l);
        assert_eq!(u[..3], [["-framework", "IOKit"], ["-framework", "Cocoa"], ["-weak_framework", "Metal"]]);
        assert_eq!(u[3..].concat(), ["-L/l", "-lx", "-Wl,-rpath,/r", "-isystem", "i", "-lm"]);
        let c = CLib { libs: words("-framework IOKit -framework Cocoa -L l -l x").unwrap(), cflags: words("-isystem i -include a.h -I j").unwrap(), ..CLib::default() };
        let (cflags, libs) = c.given(Path::new("/p"));
        assert_eq!(libs, ["-framework", "IOKit", "-framework", "Cocoa", "-L/p/l", "-lx"]);
        assert_eq!(cflags, ["-isystem", "/p/i", "-include", "/p/a.h", "-I/p/j"]);
    }
    #[test]
    fn flags() {
        let l = words("-I/a\\ b '-DY=\"1\"' -L /l").unwrap();
        assert_eq!(l, ["-I/a b", "-DY=\"1\"", "-L", "/l"]);
        assert_eq!(words(&join(&l)).unwrap(), l);
        assert!(words("'a").is_err());
        let ok = |s: &str, linking| check(&words(s).unwrap(), linking).is_ok();
        for good in ["-I x -DA=1 -std=c11", "-include a.h -Wno-all"] {
            assert!(ok(good, false), "{good}");
        }
        for good in ["-fPIC -fno-strict-aliasing -fvisibility=hidden -fno-builtin-memcpy", "-march=native -msse4.2 -Wall -Wno-unused", "-isystem i -iquote q -framework Cocoa"] {
            assert!(ok(good, false), "{good}");
        }
        for bad in ["-fplugin=e.so", "-Xclang", "@f", "-I", "-lx", "-o y", "-fsomething-new=x", "-fvisibility=a/b", "-Wp,x", "-mllvm", "-D", "-D=1"] {
            assert!(!ok(bad, false), "{bad}");
        }
        // A value is checked like the flag that it belongs to.
        for (bad, linking) in [("-framework @f", false), ("-framework @f", true), ("-framework -x", true), ("-include @f", false), ("-isystem -x", false), ("-I @f", false), ("-L @f", true), ("-l @f", true), ("-Wl,-rpath,@f", true), ("-Wl,-rpath=@f", true), ("-Wl,-z,@f", true), ("-Wl,-framework,@f", true)] {
            assert!(!ok(bad, linking), "{bad}");
        }
        assert!(ok("-Wl,-rpath,@loader_path/../lib -Wl,-rpath,/l -Wl,-z,relro -l:libx.a", true));
        assert!(ok("-L/l -lx -Wl,-rpath,/l -framework Cocoa /l/libx.a", true));
        for bad in ["-o y", "@f", "-Wl,-plugin,e.so", "-Wl,-Map=x", "-fuse-ld=x", "-Wl,-rpath,/l,-plugin,e.so"] {
            assert!(!ok(bad, true), "{bad}");
        }
    }
}
