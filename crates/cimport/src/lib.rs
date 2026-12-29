//! `import C "x.h" as X`: reads a C header with clang and writes the Haskell
//! module that stands for it, with a file of C helpers for what Haskell cannot
//! call by itself. SPEC.md says how C names and types look in Haskell.
//!
//! clang only parses here. Nothing that it reads is run, and it gets its
//! arguments directly, not through a shell.
pub mod bodies;
mod gen;
mod json;
pub mod parts;
mod types;
pub mod view;

use json::{Node, Reader};
use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::{Arc, Mutex, OnceLock};
use std::time::UNIX_EPOCH;

/// A name of the module and where it comes from.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Item {
    pub name: String,
    pub is_type: bool,
    /// For a function that a library has to bring: its name in C.
    pub symbol: String,
    pub file: String,
    pub line: u32,
    pub col: u32,
    /// As it is written in the header.
    pub decl: String,
}

#[derive(Debug, Default)]
pub struct CModule {
    pub header: String,
    pub text: String,
    pub items: Vec<Item>,
    /// C names that are left out, and why.
    pub skipped: Vec<(String, String)>,
    /// All files that were read, the header first.
    pub files: Vec<PathBuf>,
    /// Definitions for `object`; empty if none are needed.
    shim: String,
    dir: PathBuf,
    flags: Vec<String>,
}

/// Constants have names that Haskell keeps for constructors. In the text they
/// start with this, and outside of it they do not.
pub const CONSTANT: &str = "k'";

type Res<T> = Result<T, String>;

pub enum Error {
    /// The header is nowhere.
    Missing,
    Other(String),
}

/// Finds clang. The program sets this, as the search is not made here.
pub static CLANG: OnceLock<fn() -> Res<PathBuf>> = OnceLock::new();
fn clang() -> Res<PathBuf> {
    CLANG.get().ok_or("this program cannot read C headers")?().map_err(|_| {
        let how = if cfg!(target_os = "macos") { "`xcode-select --install' installs it" } else { "for example, `apt install clang'" };
        format!("reading C headers needs clang ({how}); SHSC_CC can name it")
    })
}

/// Changes when another clang is used, on which the text of `.hsc` files depends.
pub fn compiler() -> String {
    clang().map_or(String::new(), |c| format!("{} {}", c.display(), stamp(&c)))
}

pub fn hash(parts: &[&str]) -> String {
    let mut h = [0xcbf29ce484222325u64, 0x9e3779b97f4a7c15];
    for p in parts {
        for b in p.bytes().chain([0]) {
            h[0] = (h[0] ^ b as u64).wrapping_mul(0x100000001b3);
            h[1] = (h[1] ^ b as u64).wrapping_mul(0x100000001b3).rotate_left(7);
        }
    }
    format!("{:016x}{:016x}", h[0], h[1])
}

fn cache() -> PathBuf {
    std::env::var_os("XDG_CACHE_HOME")
        .map(PathBuf::from)
        .or_else(|| std::env::var_os("HOME").map(|h| Path::new(&h).join(".cache")))
        .unwrap_or_else(std::env::temp_dir)
        .join("shsc/c")
}

/// Changes when the file does.
fn stamp(p: &Path) -> String {
    let m = std::fs::metadata(p).ok();
    let t = m.as_ref().and_then(|m| m.modified().ok()).and_then(|t| t.duration_since(UNIX_EPOCH).ok());
    format!("{}.{}", t.map_or(0, |t| t.as_nanos()), m.map_or(0, |m| m.len()))
}

pub fn valid_header(h: &str) -> bool {
    !h.is_empty() && !h.starts_with(['/', '-']) && h.chars().all(|c| c.is_ascii_alphanumeric() || "_-+./".contains(c))
}

/// Does an import name a repository with the header, instead of only the header?
pub fn is_address(h: &str) -> bool {
    let h = h.strip_prefix("https://").unwrap_or(h);
    h.strip_prefix("www.").unwrap_or(h).starts_with("github.com/")
}

type Known = HashMap<String, (Arc<CModule>, Vec<String>)>;
static KNOWN: OnceLock<Mutex<Known>> = OnceLock::new();

/// The module for a header, which is first looked for in `dirs`. Kept in memory
/// and on disk until one of its files changes.
pub fn module(header: &str, cflags: &[String], dirs: &[PathBuf]) -> Result<Arc<CModule>, Error> {
    if !valid_header(header) {
        return Err(Error::Other(format!("`{header}' cannot be the name of a header; put directories in --cflags of `shsc link'")));
    }
    let clang = clang().map_err(Error::Other)?;
    let mut flags: Vec<String> = Vec::new();
    for d in dirs {
        let d = std::path::absolute(d).unwrap_or(d.clone());
        flags.extend(["-iquote".into(), d.display().to_string()]);
    }
    flags.extend(cflags.iter().cloned());
    for d in ["/usr/local/include", "/opt/homebrew/include"].iter().filter(|d| Path::new(d).is_dir()) {
        flags.extend(["-idirafter".into(), d.to_string()]);
    }
    let env: Vec<String> = ["CPATH", "C_INCLUDE_PATH", "SDKROOT"].iter().map(|v| std::env::var(v).unwrap_or_default()).collect();
    let me = [include_str!("lib.rs"), include_str!("gen.rs"), include_str!("types.rs"), include_str!("json.rs"), include_str!("view.rs")].concat();
    let key = hash(&[&me, header, &flags.join("\0"), &clang.display().to_string(), &stamp(&clang), &env.join("\0")]);
    let fresh = |m: &CModule, s: &[String]| m.files.iter().zip(s).all(|(f, s)| stamp(f) == *s);
    let known = KNOWN.get_or_init(Default::default);
    if let Some((m, _)) = known.lock().unwrap().get(&key).filter(|(m, s)| fresh(m, s)) {
        return Ok(m.clone());
    }
    let dir = cache().join(&key);
    let (m, stamps) = match load(&dir, Some(&flags)).filter(|(m, s)| fresh(m, s)) {
        Some(x) => x,
        None => {
            let m = read(&clang, header, &flags, &dir)?;
            let s: Vec<String> = m.files.iter().map(|f| stamp(f)).collect();
            // It works without a cache as well.
            let _ = save(&m, &s);
            (m, s)
        }
    };
    let m = Arc::new(m);
    known.lock().unwrap().insert(key, (m.clone(), stamps));
    Ok(m)
}

fn save(m: &CModule, stamps: &[String]) -> std::io::Result<()> {
    std::fs::create_dir_all(&m.dir)?;
    let line = |s: &str| s.replace('\\', "\\\\").replace('\n', "\\n").replace('\t', "\\t");
    let mut s = format!("header\t{}\n", line(&m.header));
    for f in &m.flags {
        s.push_str(&format!("flag\t{}\n", line(f)));
    }
    for (f, t) in m.files.iter().zip(stamps) {
        s.push_str(&format!("file\t{t}\t{}\n", line(&f.display().to_string())));
    }
    for i in &m.items {
        let k = if i.is_type { "type" } else { "value" };
        s.push_str(&format!("{k}\t{}\t{}\t{}\t{}\t{}\t{}\n", i.name, i.symbol, i.line, i.col, line(&i.file), line(&i.decl)));
    }
    for (n, why) in &m.skipped {
        s.push_str(&format!("skipped\t{n}\t{}\n", line(why)));
    }
    // The list comes last, so that the other files are whole when it is there.
    for (name, text) in [("module.hs", &m.text), ("shim.c", &m.shim), ("list", &s)] {
        let tmp = m.dir.join(format!("{name}.{}", std::process::id()));
        std::fs::write(&tmp, text)?;
        std::fs::rename(&tmp, m.dir.join(name))?;
    }
    Ok(())
}

/// `flags` are those that it has to have been read with.
fn load(dir: &Path, flags: Option<&[String]>) -> Option<(CModule, Vec<String>)> {
    let list = std::fs::read_to_string(dir.join("list")).ok()?;
    let text = |n: &str| std::fs::read_to_string(dir.join(n)).ok();
    let mut m = CModule {
        text: text("module.hs")?,
        shim: text("shim.c")?,
        dir: dir.into(),
        ..Default::default()
    };
    let word = |s: &str| {
        let (mut o, mut cs) = (String::new(), s.chars());
        while let Some(c) = cs.next() {
            o.push(match c {
                '\\' => match cs.next() {
                    Some('n') => '\n',
                    Some('t') => '\t',
                    c => c.unwrap_or('\\'),
                },
                c => c,
            });
        }
        o
    };
    let mut stamps = Vec::new();
    for l in list.lines() {
        match l.split('\t').collect::<Vec<_>>()[..] {
            ["header", h] => m.header = word(h),
            ["flag", f] => m.flags.push(word(f)),
            ["file", t, f] => {
                stamps.push(t.to_string());
                m.files.push(word(f).into());
            }
            [k @ ("type" | "value"), name, symbol, line, col, file, decl] => m.items.push(Item {
                name: name.into(),
                symbol: symbol.into(),
                is_type: k == "type",
                line: line.parse().ok()?,
                col: col.parse().ok()?,
                file: word(file),
                decl: word(decl),
            }),
            ["skipped", n, why] => m.skipped.push((n.into(), word(why))),
            _ => return None,
        }
    }
    flags.is_none_or(|f| f == m.flags).then_some((m, stamps))
}

/// Runs clang on a text and gives its output, its messages and its success.
fn run(clang: &Path, flags: &[String], more: &[&str], src: &str) -> Res<(String, String, bool)> {
    command(clang, flags, &[more, &["-"]].concat(), src)
}
fn command(clang: &Path, flags: &[String], more: &[&str], src: &str) -> Res<(String, String, bool)> {
    use std::io::Write;
    let mut c = Command::new(clang)
        .args(flags)
        .args(["-x", "c", "-w", "-fno-color-diagnostics", "-fno-caret-diagnostics"])
        .args(more)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .map_err(|e| format!("cannot run {}: {e}", clang.display()))?;
    let mut input = c.stdin.take().unwrap();
    std::thread::scope(|s| {
        s.spawn(move || input.write_all(src.as_bytes()));
        let o = c.wait_with_output().map_err(|e| e.to_string())?;
        let text = |b: Vec<u8>| String::from_utf8(b).unwrap_or_else(|e| String::from_utf8_lossy(e.as_bytes()).into_owned());
        Ok((text(o.stdout), text(o.stderr), o.status.success()))
    })
}

/// The functions that the linker did not find, from its messages.
pub fn lost(errors: &str) -> Vec<String> {
    let mut out: Vec<String> = Vec::new();
    for l in errors.lines() {
        let l = match l.find("undefined reference to") {
            Some(i) => &l[i..],
            None if l.contains("referenced from") => l,
            None => continue,
        };
        let Some((_, l)) = l.split_once(['`', '\'', '"']) else { continue };
        let n = l.split(['\'', '"']).next().unwrap_or("");
        let n = if cfg!(target_os = "macos") { n.trim_start_matches('_') } else { n };
        if !out.iter().any(|o| o == n) {
            out.push(n.into());
        }
    }
    out
}
/// `raylib` for `raylib.h`: a guess at the library.
pub fn stem(header: &str) -> &str {
    header.rsplit('/').next().unwrap_or("").trim_end_matches(".h").trim_end_matches(".c")
}
/// `import C "x.c"`: the file itself becomes part of the program.
pub(crate) fn is_source(header: &str) -> bool {
    header.ends_with(".c")
}

pub(crate) struct Macro {
    pub name: String,
    pub body: String,
    pub file: String,
    pub line: u32,
}

fn read(clang: &Path, header: &str, flags: &[String], dir: &Path) -> Result<CModule, Error> {
    let other = Error::Other;
    let src = format!("#include \"{header}\"\n");
    let (ast, pre) = std::thread::scope(|s| {
        let pre = s.spawn(|| run(clang, flags, &["-E", "-dD"], &src));
        (run(clang, flags, &["-fsyntax-only", "-Xclang", "-ast-dump=json"], &src), pre.join().unwrap())
    });
    let ((ast, errors, ok), (pre, ..)) = (ast.map_err(other)?, pre.map_err(other)?);
    if !ok {
        let all: Vec<String> = errors.lines().filter(|l| l.contains("error: ")).map(|l| l.replacen("fatal error", "error", 1)).collect();
        let first = all.first().map_or("it gave no reason", |s| s);
        if first.contains(&format!("'{header}' file not found")) {
            return Err(Error::Missing);
        }
        let more: String = all.iter().skip(1).take(4).map(|l| format!("\n  {l}")).collect();
        return Err(other(format!("clang cannot read `{header}': {first}{more}")));
    }
    let tree = Reader::new(&ast).next().map_err(other)?.unwrap_or_default();
    drop(ast);
    let (macros, files) = macros(&pre);
    if files.is_empty() {
        return Err(Error::Missing);
    }
    let prefix = format!("shsc_{}_", &hash(&[&files[0], &flags.join("\0")])[..8]);
    let mut g = gen::Gen::new(tree.inner, macros, prefix);
    let mut values = HashMap::new();
    let probe = g.probe(&src);
    let more = ["-fsyntax-only", "-ferror-limit=0", "-Xclang", "-ast-dump=json", "-Xclang", "-ast-dump-filter=shsc_"];
    // Errors are expected: they tell which macros are no values.
    let (out, ..) = run(clang, flags, &more, &probe).map_err(other)?;
    let mut r = Reader::new(&out);
    while let Some(n) = r.next().map_err(other)? {
        if let (Some(v), false) = (n.inner.first().and_then(|e| find_value(e)), n.invalid) {
            values.insert(n.name, v);
        }
    }
    let files = files.into_iter().map(PathBuf::from).collect();
    let mut m = CModule { header: header.into(), files, dir: dir.into(), flags: flags.to_vec(), ..Default::default() };
    g.module(&values, &mut m);
    if !m.shim.is_empty() || is_source(header) {
        m.shim.insert_str(0, &src);
    }
    Ok(m)
}

/// The value of a constant expression.
pub(crate) fn find_value(n: &Node) -> Option<i128> {
    match n.kind.as_str() {
        "ConstantExpr" => n.value.as_ref()?.parse().ok(),
        "ImplicitCastExpr" | "ParenExpr" => find_value(n.inner.first()?),
        _ => None,
    }
}

/// Macros without parameters, and all files, from the preprocessor's output.
fn macros(pre: &str) -> (Vec<Macro>, Vec<String>) {
    let (mut out, mut files): (Vec<Macro>, Vec<String>) = (Vec::new(), Vec::new());
    let mut seen = HashSet::new();
    let mut at: HashMap<&str, usize> = HashMap::new();
    let (mut file, mut line) = ("", 0);
    for l in pre.lines() {
        if let Some((n, f)) = l.strip_prefix("# ").and_then(|r| r.split_once(" \"")) {
            if let (Ok(n), Some((f, _))) = (n.parse::<u32>(), f.rsplit_once('"')) {
                (file, line) = (f, n);
                if !f.starts_with('<') && seen.insert(f) {
                    files.push(f.to_string());
                }
                continue;
            }
        }
        let here = line;
        line += 1;
        if file.starts_with('<') {
            continue;
        }
        if let Some(n) = l.strip_prefix("#undef ") {
            if let Some(i) = at.remove(n.trim()) {
                out[i].name.clear();
            }
        }
        let Some(d) = l.strip_prefix("#define ") else { continue };
        let n = d.find(|c: char| !c.is_alphanumeric() && c != '_').unwrap_or(d.len());
        let (name, body) = d.split_at(n);
        if name.starts_with('_') || body.starts_with('(') || body.trim().is_empty() {
            continue;
        }
        if let Some(i) = at.insert(name, out.len()) {
            out[i].name.clear();
        }
        out.push(Macro { name: name.into(), body: body.trim().into(), file: file.into(), line: here });
    }
    out.retain(|m| !m.name.is_empty());
    (out, files)
}

impl CModule {
    /// The code of `import C "x.c"`, which is no library.
    pub fn code(&self) -> Option<bodies::Code> {
        let file = self.files.first().filter(|_| is_source(&self.header))?.clone();
        let args = [vec![clang().ok()?.display().to_string()], self.flags.clone()].concat();
        Some(bodies::Code::Units(vec![bodies::Unit { dir: PathBuf::new(), args, file, unless_main: false }]))
    }
    /// Is it a function of the header, by its name in C?
    pub fn declares(&self, c: &str) -> bool {
        self.items.iter().any(|i| i.symbol == c && !c.is_empty())
    }
    /// What to do when a library is missing, with an example of a function.
    pub fn advice(&self, c: &str) -> String {
        let h = &self.header;
        let near = self.files.first().map(|f| f.with_extension("c")).filter(|f| f.is_file() && !is_source(h));
        if let Some(f) = near {
            let here = std::env::current_dir().ok().and_then(|d| Some(f.strip_prefix(d).ok()?.to_path_buf())).unwrap_or(f);
            let here = if here.is_absolute() { here } else { Path::new("./").join(here.strip_prefix(".").unwrap_or(&here)) };
            return format!("`{h}' declares `{c}', but nothing that is linked has it; add the C file next to it with `shsc link {}'", here.display());
        }
        format!("`{h}' declares `{c}', but no linked library has it; add the library with `shsc link LIBRARY', such as `shsc link {}'", stem(h))
    }

    /// Functions of the header that are in none of the libraries, so that a
    /// program with them cannot be linked. Asks the linker once for each `libs`.
    pub fn undefined(&self, libs: &[String]) -> Arc<HashSet<String>> {
        type Asked = HashMap<(PathBuf, Vec<String>), Arc<HashSet<String>>>;
        static ASKED: OnceLock<Mutex<Asked>> = OnceLock::new();
        let key = (self.dir.clone(), libs.to_vec());
        let asked = ASKED.get_or_init(Default::default);
        if let Some(r) = asked.lock().unwrap().get(&key) {
            return r.clone();
        }
        let names: Vec<&str> = self.items.iter().map(|i| i.symbol.as_str()).filter(|s| !s.is_empty()).collect();
        let decls: String = names.iter().map(|n| format!("extern char {n}[] __asm__(US \"{n}\");\n")).collect();
        let src = format!("#ifdef __APPLE__\n#define US \"_\"\n#else\n#define US\n#endif\n{decls}char *shsc_all[] = {{ {} 0 }};\nint main(void) {{ return !shsc_all[0]; }}\n", names.iter().map(|n| format!("{n}, ")).collect::<String>());
        let mut args = vec!["-fno-builtin", "-o", "/dev/null"];
        let own = if is_source(&self.header) { self.object(false).ok().flatten() } else { None };
        let own = own.map(|p| p.display().to_string());
        let libs: Vec<&str> = own.iter().chain(libs).map(String::as_str).collect();
        // The libraries come behind the code that needs them.
        let tail: Vec<&str> = ["-", "-x", "none"].into_iter().chain(libs).chain(["-lm"]).collect();
        args.extend(tail);
        let lost = clang().and_then(|c| command(&c, &[], &args, &src)).map(|(_, e, _)| lost(&e)).unwrap_or_default();
        let r = Arc::new(lost.into_iter().filter(|n| self.declares(n)).collect::<HashSet<_>>());
        asked.lock().unwrap().insert(key, r.clone());
        r
    }

    pub fn item(&self, name: &str, is_type: bool) -> Option<&Item> {
        self.items.iter().find(|i| i.is_type == is_type && i.name == name)
    }

    /// The compiled helpers, as an object file or as a library to load. Those that
    /// do not compile are left out; only a use of one is an error, for the linker.
    pub fn object(&self, shared: bool) -> Res<Option<PathBuf>> {
        if self.shim.is_empty() {
            return Ok(None);
        }
        let out = self.dir.join(if shared { "shim.so" } else { "shim.o" });
        // `list` is newer when the header was read again.
        let time = |p: &Path| std::fs::metadata(p).and_then(|m| m.modified()).ok();
        let list = time(&self.dir.join("list"));
        if time(&out).is_some_and(|t| list.is_some_and(|l| t >= l)) {
            return Ok(Some(out));
        }
        std::fs::create_dir_all(&self.dir).map_err(|e| format!("{}: {e}", self.dir.display()))?;
        let tmp = self.dir.join(format!("shim.{}", std::process::id()));
        let (clang, name) = (clang()?, tmp.display().to_string());
        let mut args = vec![if is_source(&self.header) { "-O2" } else { "-O1" }, "-fPIC", "-ffunction-sections", "-ferror-limit=0", "-o", &name];
        if shared {
            let undefined = if cfg!(target_os = "macos") { "-Wl,-undefined,dynamic_lookup" } else { "-Wl,-z,lazy" };
            args.extend(["-shared", undefined]);
        } else {
            args.push("-c");
        }
        let mut src = self.shim.clone();
        for round in 0..2 {
            let (_, errors, ok) = run(&clang, &self.flags, &args, &src)?;
            if ok {
                std::fs::rename(&tmp, &out).map_err(|e| format!("{}: {e}", out.display()))?;
                return Ok(Some(out));
            }
            if round == 1 {
                return Err(format!("clang failed for helpers of `{}':\n{errors}", self.header));
            }
            // Each helper is a line of its own.
            let bad: Vec<usize> = errors.lines().filter_map(|l| l.strip_prefix("<stdin>:")?.split(':').next()?.parse().ok()).collect();
            src = src.lines().enumerate().map(|(i, l)| if i > 0 && bad.contains(&(i + 1)) { "\n".into() } else { format!("{l}\n") }).collect();
        }
        unreachable!()
    }
}

/// A new folder for temporary files that only this user can look into or write to.
/// A folder that is already there is never taken, whoever made it.
pub fn private_folder(what: &str) -> std::io::Result<std::path::PathBuf> {
    static N: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);
    let mut b = std::fs::DirBuilder::new();
    #[cfg(unix)]
    std::os::unix::fs::DirBuilderExt::mode(&mut b, 0o700);
    loop {
        let t = std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).map_or(0, |t| t.subsec_nanos());
        let k = N.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let dir = std::env::temp_dir().join(format!("shsc-{what}-{}-{k}-{t:x}", std::process::id()));
        match b.create(&dir) {
            Ok(()) => return Ok(dir),
            Err(e) if e.kind() == std::io::ErrorKind::AlreadyExists && k < 1000 => {}
            Err(e) => return Err(e),
        }
    }
}

#[cfg(test)]
mod private_folders {
    #[test]
    fn are_new_and_closed() {
        let (a, b) = (super::private_folder("test").unwrap(), super::private_folder("test").unwrap());
        assert!(a != b && a.is_dir() && b.is_dir());
        #[cfg(unix)]
        assert_eq!(std::os::unix::fs::PermissionsExt::mode(&std::fs::metadata(&a).unwrap().permissions()) & 0o777, 0o700);
        std::fs::remove_dir(a).unwrap();
        std::fs::remove_dir(b).unwrap();
    }
}
