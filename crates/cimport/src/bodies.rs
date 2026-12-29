//! Where C functions have their bodies, for editors. A header only declares them.
//!
//! The preprocessor runs as it did for the build, so what `#if` leaves out does not
//! count, files that are included do, and a function that a macro makes is found where
//! the macro is used. What comes out is only searched for functions, not parsed.
use std::collections::HashMap;
use std::path::{Component, Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::{Arc, Mutex, OnceLock};

/// A function and the line that its name is on. If a macro makes the name, the line
/// has it only in part.
#[derive(Clone, Debug, PartialEq)]
pub struct Body {
    pub name: String,
    pub file: PathBuf,
    pub line: u32,
}

/// A C file and how it is compiled.
#[derive(Clone, Debug, PartialEq)]
pub struct Unit {
    pub dir: PathBuf,
    /// The compiler and its flags, without those for the output.
    pub args: Vec<String>,
    pub file: PathBuf,
    /// Left out of the library if it is a program.
    pub unless_main: bool,
}

/// The code of one library.
#[derive(Clone, Debug, PartialEq)]
pub enum Code {
    /// Files that may change, which are read when they are needed.
    Units(Vec<Unit>),
    /// A list that the build left, of either kind.
    List(PathBuf),
}

impl Unit {
    /// From an entry of cmake's `compile_commands.json`.
    pub fn of_command(dir: &str, file: &str, words: Vec<String>) -> Unit {
        let (mut args, mut it) = (Vec::new(), words.into_iter());
        while let Some(w) = it.next() {
            match w.as_str() {
                "-o" | "-MF" | "-MT" | "-MQ" => drop(it.next()),
                "-c" | "-MD" | "-MMD" | "-MP" | "--" => {}
                w if w == file => {}
                _ => args.push(w),
            }
        }
        Unit { dir: dir.into(), args, file: Path::new(dir).join(file), unless_main: false }
    }

    /// The bodies in this file and all it includes, and what was read for that.
    pub fn read(&self) -> Option<(Vec<Body>, Vec<PathBuf>)> {
        let (program, args) = self.args.split_first()?;
        let mut c = Command::new(program);
        // `import C "x.c"` has no folder of its own.
        if !self.dir.as_os_str().is_empty() {
            c.current_dir(&self.dir);
        }
        let o = c.args(args).args(["-w", "-E"]).arg(&self.file).stdin(Stdio::null()).stderr(Stdio::null()).output().ok()?;
        o.status.success().then(|| scan(&String::from_utf8_lossy(&o.stdout), &self.dir))
    }

    /// As `read`, but only once until one of the files changes.
    fn known(&self) -> Arc<Vec<Body>> {
        type Known = HashMap<String, (Arc<Vec<Body>>, Vec<(PathBuf, String)>)>;
        static KNOWN: OnceLock<Mutex<Known>> = OnceLock::new();
        let known = KNOWN.get_or_init(Default::default);
        let key = format!("{self:?}");
        let fresh = |s: &[(PathBuf, String)]| s.iter().all(|(f, s)| super::stamp(f) == *s);
        if let Some((b, _)) = known.lock().unwrap().get(&key).filter(|k| fresh(&k.1)) {
            return b.clone();
        }
        let (b, mut files) = self.read().unwrap_or_default();
        files.push(self.file.clone());
        let stamps = files.into_iter().map(|f| (f.clone(), super::stamp(&f))).collect();
        let b = Arc::new(b);
        known.lock().unwrap().insert(key, (b.clone(), stamps));
        b
    }
}

/// Runs `f` on all, several at a time.
fn parallel<T: Sync, R: Send>(all: &[T], f: impl Fn(&T) -> R + Sync) -> Vec<R> {
    let n = std::thread::available_parallelism().map_or(2, |n| n.get());
    let size = all.len().div_ceil(n).max(1);
    std::thread::scope(|s| {
        let hs: Vec<_> = all.chunks(size).map(|c| s.spawn(|| c.iter().map(&f).collect::<Vec<R>>())).collect();
        hs.into_iter().flat_map(|h| h.join().unwrap()).collect()
    })
}

/// The bodies in all of the files, for a list.
pub fn read_all(units: &[Unit]) -> Vec<Body> {
    parallel(units, |u| u.read().unwrap_or_default().0).concat()
}

fn escape(s: &str) -> String {
    s.replace('\\', "\\\\").replace('\n', "\\n").replace('\t', "\\t")
}
fn unescape(s: &str) -> String {
    let (mut o, mut cs) = (String::new(), s.chars());
    while let Some(c) = cs.next() {
        o.push(match (c, c == '\\') {
            (_, true) => match cs.next() {
                Some('n') => '\n',
                Some('t') => '\t',
                c => c.unwrap_or('\\'),
            },
            (c, _) => c,
        });
    }
    o
}

/// The text of a list.
pub fn list(units: &[Unit], bodies: &[Body]) -> String {
    let path = |p: &Path| escape(&p.display().to_string());
    let mut s = String::new();
    for b in bodies {
        s += &format!("body\t{}\t{}\t{}\n", b.name, b.line, path(&b.file));
    }
    for u in units {
        let args: String = u.args.iter().map(|a| format!("\t{}", escape(a))).collect();
        s += &format!("unit\t{}\t{}{args}\n", path(&u.dir), path(&u.file));
    }
    s
}

impl Code {
    /// The body of a function of the library.
    pub fn find(&self, name: &str) -> Option<Body> {
        let units = match self {
            Code::Units(u) => u.clone(),
            Code::List(p) => {
                let (mut units, text) = (Vec::new(), std::fs::read_to_string(p).ok()?);
                for l in text.lines() {
                    match l.split('\t').collect::<Vec<_>>()[..] {
                        ["body", n, line, file] if n == name => {
                            return Some(Body { name: n.into(), line: line.parse().ok()?, file: unescape(file).into() });
                        }
                        ["unit", dir, file, ref args @ ..] => {
                            let args = args.iter().map(|a| unescape(a)).collect();
                            units.push(Unit { dir: unescape(dir).into(), file: unescape(file).into(), args, unless_main: false });
                        }
                        _ => {}
                    }
                }
                units
            }
        };
        // Mostly it is in a file that has the name in it.
        let has = |u: &&Unit| std::fs::read(&u.file).is_ok_and(|t| String::from_utf8_lossy(&t).contains(name));
        let (first, rest): (Vec<&Unit>, Vec<&Unit>) = units.iter().partition(has);
        [first, rest].iter().find_map(|us| {
            let all = parallel(us, |u| (u.unless_main, u.known()));
            let mut all = all.iter().filter(|(unless, b)| !unless || name == "main" || b.iter().all(|b| b.name != "main"));
            all.find_map(|(_, b)| b.iter().find(|b| b.name == name).cloned())
        })
    }
}

/// Without `.` and `..`.
fn plain(p: &Path) -> PathBuf {
    let mut out = PathBuf::new();
    for c in p.components() {
        match c {
            Component::CurDir => {}
            Component::ParentDir if out.file_name().is_some() => drop(out.pop()),
            c => out.push(c),
        }
    }
    out
}

/// What a declaration at the top level has shown so far.
#[derive(Default)]
struct Decl {
    /// The name in front of the first parentheses, and its line and file.
    name: Option<(String, u32, usize)>,
    /// The name before that may still turn out to be the function's.
    last: Option<(String, u32, usize)>,
    /// `(name)` or `(*name(int))`, which are names if more parentheses follow.
    inner: Option<(String, u32, usize)>,
    /// What came last was the end of `inner`.
    closed: bool,
    is_static: bool,
    is_extern: bool,
    is_inline: bool,
    value: bool,
    empty: bool,
    /// Something other than attributes follows the parentheses.
    more: bool,
    member: bool,
}

/// Functions with a body that other files can call, in preprocessed C, and all files.
fn scan(text: &str, dir: &Path) -> (Vec<Body>, Vec<PathBuf>) {
    let new = || Decl { empty: true, ..Decl::default() };
    let (mut out, mut names): (Vec<(String, u32, usize)>, Vec<String>) = (Vec::new(), vec![String::new()]);
    let mut at: HashMap<String, usize> = HashMap::new();
    let (mut file, mut line) = (0, 1u32);
    // Open braces, not counting those of `extern "C"`; and parentheses.
    let (mut depth, mut parens) = (0usize, 0usize);
    let (mut d, mut old) = (new(), None);
    let b = text.as_bytes();
    let (mut i, mut fresh) = (0, true);
    let word = |c: u8| c.is_ascii_alphanumeric() || c == b'_' || c == b'$' || c >= 128;
    while i < b.len() {
        let c = b[i];
        if c == b'\n' {
            (i, line, fresh) = (i + 1, line.wrapping_add(1), true);
            continue;
        }
        if c.is_ascii_whitespace() {
            i += 1;
            continue;
        }
        if c == b'#' && fresh {
            let end = text[i..].find('\n').map_or(b.len(), |n| i + n);
            let l = text[i + 1..end].trim_start();
            let l = l.strip_prefix("line ").unwrap_or(l);
            if let Some((n, f)) = l.split_once(" \"").and_then(|(n, f)| Some((n.parse::<u32>().ok()?, f.rsplit_once('"')?.0))) {
                file = *at.entry(f.to_string()).or_insert_with(|| {
                    names.push(f.replace("\\\\", "\\").replace("\\\"", "\""));
                    names.len() - 1
                });
                // The end of this line adds one.
                line = n.wrapping_sub(1);
            }
            i = end;
            continue;
        }
        fresh = false;
        if c == b'"' || c == b'\'' {
            i += 1;
            while i < b.len() && b[i] != c && b[i] != b'\n' {
                i += if b[i] == b'\\' && b.get(i + 1) != Some(&b'\n') { 2 } else { 1 };
            }
            i += (b.get(i) == Some(&c)) as usize;
            continue;
        }
        if word(c) {
            let from = i;
            let number = c.is_ascii_digit();
            while i < b.len() && (word(b[i]) || number && b[i] == b'\'' && b.get(i + 1).is_some_and(|c| c.is_ascii_alphanumeric())) {
                i += 1;
            }
            if depth > 0 || number {
                continue;
            }
            let w = &text[from..i];
            if parens > 0 {
                d.inner.get_or_insert_with(|| (w.into(), line, file));
                continue;
            }
            match w {
                "static" => d.is_static = true,
                "extern" => d.is_extern = true,
                "inline" | "__inline" | "__inline__" => d.is_inline = true,
                _ => {}
            }
            let marks = ["const", "noexcept", "override", "final", "throw", "asm"];
            d.more |= d.name.is_some() && !w.starts_with("__") && !marks.contains(&w);
            d.last = Some((w.into(), line, file));
            (d.closed, d.empty) = (false, false);
            continue;
        }
        i += 1;
        match c {
            b'{' => {
                let block = depth == 0 && parens == 0 && d.is_extern && d.name.is_none() && d.last.as_ref().is_some_and(|l| l.0 == "extern");
                if block {
                    d = new();
                    continue;
                }
                depth += 1;
            }
            b'}' if depth == 0 => d = new(),
            b'}' => {
                depth -= 1;
                if depth > 0 || parens > 0 || d.value {
                    continue;
                }
                // Between the parameters and the body, old C declares their types.
                let name = if d.empty { old.take() } else { d.name.take() };
                if let Some(n) = name {
                    if !(d.is_static || d.is_extern && d.is_inline || d.member) {
                        out.push(n);
                    }
                    d = new();
                }
                old = None;
            }
            _ if depth > 0 => {}
            b'(' => {
                if parens == 0 && d.name.is_none() && !d.value {
                    let skip = ["__attribute", "__declspec", "__asm", "asm", "_Alignas", "alignas", "__typeof", "typeof", "decltype", "_Atomic", "_Pragma"];
                    if d.closed {
                        d.name = d.inner.take();
                    } else if let Some(l) = d.last.take() {
                        let type_name = ["void", "int", "char", "short", "long", "float", "double", "signed", "unsigned"].contains(&l.0.as_str());
                        if !type_name && !skip.iter().any(|s| l.0.starts_with(s)) {
                            // `T (name)(...)` is settled by what follows.
                            d.name = Some(l);
                        }
                    }
                    d.inner = None;
                } else if parens == 0 && d.closed && !d.more && !d.value {
                    // `T (name)(int)`, after all.
                    if let Some(n) = d.inner.take() {
                        d.name = Some(n);
                    }
                }
                parens += 1;
                (d.closed, d.empty) = (false, false);
            }
            b')' => {
                parens = parens.saturating_sub(1);
                d.closed = parens == 0;
            }
            _ if parens > 0 => {}
            b';' => {
                if d.name.is_some() && d.more && !d.value && !d.is_extern {
                    old = d.name.take().filter(|_| !d.is_static);
                }
                d = new();
            }
            b'=' => d.value = true,
            b':' if b.get(i) == Some(&b':') => {
                i += 1;
                d.member |= d.name.is_none();
            }
            // The end of a class of Objective-C, which has no semicolon.
            b'@' if text[i..].starts_with("end") => {
                i += 3;
                d = new();
            }
            _ => d.closed = false,
        }
    }
    let files: Vec<PathBuf> = names.iter().map(|n| plain(&dir.join(n))).collect();
    let real = |f: &usize| !names[*f].is_empty() && !names[*f].starts_with('<');
    let bodies = out.into_iter().filter(|x| real(&x.2)).map(|(name, line, f)| Body { name, line, file: files[f].clone() }).collect();
    (bodies, (0..names.len()).filter(real).map(|f| files[f].clone()).collect())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn found(s: &str) -> Vec<String> {
        let name = |b: &Body| format!("{}:{}:{}", b.name, b.file.display(), b.line);
        scan(s, Path::new("/d")).0.iter().map(name).collect()
    }

    #[test]
    fn functions_with_bodies() {
        let c = r#"# 1 "a.c"
# 1 "<built-in>" 1
int builtin(void) { return 0; }
# 1 "../d/./x.h" 1
extern int twice(int) __attribute__((nothrow));
extern __inline int atoi(const char *s) { return 0; }
static inline int hidden(int n) { return n; }
# 5 "a.c" 2
__attribute__((visibility("default"))) int
twice(int n)
{ if (n) { return '}' + "{(\""[0]; } return more(n); }
struct p { int (*f)(int); } table[] = { { twice }, };
int value = sizeof(int);
struct p *make(void (*done)(int), int n) { return 0; }
int (lua_like)(int x) { return x; }
mytype (other)(int x) { return x; }
void (*signal2(int s, void (*f)(int)))(int) { return 0; }
int old(a, b)
  int a;
  char *b;
{ return a; }
int declared(int) __asm("_declared");
enum e { A, B };
static int after(void) { return 0; }
void last(void) {}
"#;
        let want = ["twice:/d/a.c:6", "make:/d/a.c:10", "lua_like:/d/a.c:11", "other:/d/a.c:12", "signal2:/d/a.c:13", "old:/d/a.c:14", "last:/d/a.c:21"];
        assert_eq!(found(c), want);
    }

    #[test]
    fn other_languages() {
        let c = "# 1 \"/s.cc\"\nnamespace n { int f(int) { return 1'000; } }\nextern \"C\" {\nint g(int) noexcept { return 1; }\n}\nint C::h(int) { return 1; }\nextern \"C\" int i() { return 1; }\n";
        assert_eq!(found(c), ["g:/s.cc:3", "i:/s.cc:6"]);
        let m = "# 1 \"/s.m\"\n@interface W : NSObject { int a; }\n- (void)run:(id)x;\n@end\nvoid f(void) { [w run:@\"}\"]; }\n";
        assert_eq!(found(m), ["f:/s.m:4"]);
    }

    #[test]
    fn lists() {
        let dir = std::env::temp_dir().join(format!("shsc-bodies-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let body = Body { name: "f".into(), line: 3, file: "/a\tb.c".into() };
        std::fs::write(dir.join("c.c"), "#define F(x) int lib_##x(void) { return 1; }\n#ifdef YES\n\nF(one)\n#else\nint lib_one(void) { return 2; }\n#endif\n").unwrap();
        let words = ["cc", "-DYES", "-o", "x.o", "-c", "c.c"].map(String::from).to_vec();
        let unit = Unit::of_command(dir.to_str().unwrap(), "c.c", words);
        assert_eq!(unit.args, ["cc", "-DYES"]);
        std::fs::write(dir.join("list"), list(&[unit], std::slice::from_ref(&body))).unwrap();
        let code = Code::List(dir.join("list"));
        assert_eq!(code.find("f"), Some(body));
        assert_eq!(code.find("lib_one").map(|b| (b.line, b.file)), Some((4, dir.join("c.c"))));
        assert_eq!(code.find("lib_two"), None);
        std::fs::remove_dir_all(&dir).unwrap();
    }
}
