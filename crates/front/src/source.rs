//! What happens to a file before lexing: literate Haskell and a small C
//! preprocessor. Both keep every line where it was.
use std::collections::HashMap;
use std::path::PathBuf;

/// Keeps the program lines of a literate file and blanks out the text.
pub fn unlit(src: &str) -> String {
    let mut out = String::with_capacity(src.len());
    let mut block = false;
    for l in src.lines() {
        if l.starts_with("\\begin{code}") {
            block = true;
        } else if l.starts_with("\\end{code}") {
            block = false;
        } else if block || l.starts_with('#') {
            out.push_str(l);
        } else if let Some(r) = l.strip_prefix('>') {
            out.push(' ');
            out.push_str(r);
        }
        out.push('\n');
    }
    out
}

/// Is there a `LANGUAGE CPP` pragma or a `-cpp` option at the top?
pub fn wants_cpp(src: &str) -> bool {
    let mut rest = src;
    while let Some(i) = rest.find("{-#") {
        let Some(n) = rest[i..].find("#-}") else { return false };
        let p = &rest[i + 3..i + n];
        let mut words = p.split(|c: char| c.is_whitespace() || c == ',').filter(|w| !w.is_empty());
        let yes = match words.next() {
            Some(w) if w.eq_ignore_ascii_case("LANGUAGE") => words.any(|w| w == "CPP"),
            Some(w) if w.to_ascii_uppercase().starts_with("OPTIONS") => words.any(|w| w == "-cpp" || w == "-XCPP"),
            // For other tools.
            Some(w) if ["HLINT", "ANN"].iter().any(|x| w.eq_ignore_ascii_case(x)) => false,
            // Pragmas further down no longer count.
            _ => return false,
        };
        if yes {
            return true;
        }
        rest = &rest[i + n..];
    }
    false
}

/// A macro: parameters, if it takes any, and what replaces it.
type Macro = (Option<Vec<String>>, String);

pub struct Cpp {
    dir: PathBuf,
    includes: Vec<PathBuf>,
    /// Are the versions of all packages known?
    versions: bool,
    /// Included files, and places where one was looked for and missing.
    pub read: Vec<(PathBuf, Option<Vec<u8>>)>,
    macros: HashMap<String, Macro>,
    depth: u32,
    /// The directories of the included files that are being read.
    inside: Vec<PathBuf>,
}

type Res<T> = Result<T, (usize, String)>;

fn ident(c: char) -> bool {
    c.is_alphanumeric() || c == '_' || c == '\''
}

/// Where the C compiler finds the headers of the system.
pub fn system_headers() -> Vec<PathBuf> {
    if cfg!(target_os = "macos") {
        return vec!["/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk/usr/include".into()];
    }
    let arch = if cfg!(target_arch = "aarch64") { "aarch64" } else { "x86_64" };
    vec!["/usr/include".into(), format!("/usr/include/{arch}-linux-gnu").into()]
}

impl Cpp {
    pub fn new(dir: PathBuf) -> Cpp {
        let os = if cfg!(target_os = "macos") { "darwin" } else { "linux" };
        let defs = [
            ("__GLASGOW_HASKELL__", "910"),
            ("WORD_SIZE_IN_BITS", "64"),
            ("SIZEOF_HSWORD", "8"),
            ("__LINE__", "0"),
            (if os == "darwin" { "darwin_HOST_OS" } else { "linux_HOST_OS" }, "1"),
            (if cfg!(target_arch = "aarch64") { "aarch64_HOST_ARCH" } else { "x86_64_HOST_ARCH" }, "1"),
        ];
        let macros = defs.iter().map(|(k, v)| (k.to_string(), (None, v.to_string()))).collect();
        Cpp { dir, includes: Vec::new(), versions: false, read: Vec::new(), macros, depth: 0, inside: Vec::new() }
    }

    /// More places to look for included files.
    pub fn include(&mut self, dirs: &[PathBuf]) {
        self.includes.extend_from_slice(dirs);
    }

    pub fn define(&mut self, macros: &[crate::load::Macro]) {
        for (n, ps, b) in macros {
            self.versions |= n.starts_with("MIN_VERSION_");
            self.macros.insert(n.clone(), (ps.clone(), b.clone()));
        }
    }

    fn open(&mut self, name: &str) -> Result<String, String> {
        for d in self.inside.last().cloned().into_iter().chain([self.dir.clone()]).chain(self.includes.clone()) {
            let p = d.join(name);
            let b = std::fs::read(&p).ok();
            self.read.push((p, b.clone()));
            if let Some(b) = b {
                let at = self.read.last().and_then(|r| r.0.parent()).map(PathBuf::from);
                self.inside.push(at.unwrap_or_default());
                return String::from_utf8(b).map_err(|_| "the file is not UTF-8".into());
            }
        }
        // What a `configure` script would write from this template.
        for d in std::iter::once(self.dir.clone()).chain(self.includes.clone()) {
            let p = d.join(format!("{name}.in"));
            let b = std::fs::read(&p).ok();
            self.read.push((p, b.clone()));
            if let Some(b) = b {
                let text = String::from_utf8(b).map_err(|_| "the file is not UTF-8")?;
                self.inside.push(d);
                return Ok(configured(&text));
            }
        }
        Err("file not found".into())
    }

    pub fn run(&mut self, src: &str) -> Res<String> {
        let mut out = String::with_capacity(src.len());
        // For each open `#if`: is this branch on, was one taken, is the outside on.
        let mut ifs: Vec<(bool, bool, bool)> = Vec::new();
        let mut lines = src.lines().enumerate().peekable();
        // The last line ended inside of a string.
        let mut gap = false;
        while let Some((n, l)) = lines.next() {
            let on = ifs.last().is_none_or(|i| i.0);
            let Some(d) = l.strip_prefix('#').filter(|d| d.trim_start().starts_with(|c| ident(c)) || d.trim().is_empty()) else {
                let mut l = std::borrow::Cow::Borrowed(l);
                let mut extra = 1;
                // The arguments of a macro may go on for some lines.
                while on && extra < 100 && self.unclosed(&l) {
                    let Some((_, next)) = lines.next() else { break };
                    l = format!("{l} {}", next.trim_start()).into();
                    extra += 1;
                }
                // A C preprocessor removes a `\` with the end of its line, so there are strings
                // that go on without another `\`, and gaps that begin with two.
                let was = gap && l.trim_start().starts_with('\\');
                while l.ends_with('\\') && in_string(&l, was) {
                    let one = &l[..l.len() - 1];
                    if (l.len() - l.trim_end_matches('\\').len()) % 2 == 0 {
                        l = one.to_string().into();
                    } else if lines.peek().is_none_or(|n| n.1.trim_start().starts_with('\\')) {
                        break;
                    } else {
                        l = format!("{one}{}", lines.next().unwrap().1).into();
                        extra += 1;
                    }
                }
                gap = l.ends_with('\\') && in_string(&l, was);
                if on {
                    out.push_str(&self.expand(&l, 0));
                }
                for _ in 0..extra {
                    out.push('\n');
                }
                continue;
            };
            let mut d = d.trim().to_string();
            let mut extra = 1;
            while d.ends_with('\\') {
                d.pop();
                d.push_str(lines.next().map_or("", |l| l.1));
                extra += 1;
            }
            let word = d.split(|c: char| !ident(c)).next().unwrap().to_string();
            let rest = strip_comments(&d[word.len()..]);
            let rest = rest.trim();
            let err = |m: String| (n + 1, m);
            match word.as_str() {
                "if" | "ifdef" | "ifndef" => {
                    let v = on
                        && match word.as_str() {
                            "if" => self.cond(rest).map_err(err)?,
                            w => self.macros.contains_key(rest) == (w == "ifdef"),
                        };
                    ifs.push((v, v, on));
                }
                "elif" => {
                    let Some(&(_, taken, outer)) = ifs.last() else { return Err(err("#elif without #if".into())) };
                    let v = outer && !taken && self.cond(rest).map_err(err)?;
                    *ifs.last_mut().unwrap() = (v, taken || v, outer);
                }
                "else" => {
                    let Some(i) = ifs.last_mut() else { return Err(err("#else without #if".into())) };
                    *i = (i.2 && !i.1, true, i.2);
                }
                "endif" => {
                    ifs.pop().ok_or_else(|| err("#endif without #if".into()))?;
                }
                _ if !on => {}
                "define" => {
                    let end = rest.find(|c| !ident(c)).unwrap_or(rest.len());
                    let (name, body) = rest.split_at(end);
                    let m = match body.strip_prefix('(').and_then(|b| b.split_once(')')) {
                        Some((ps, b)) => {
                            (Some(ps.split(',').map(|p| p.trim().to_string()).collect()), b.trim().to_string())
                        }
                        None => (None, body.trim().to_string()),
                    };
                    self.macros.insert(name.to_string(), m);
                }
                "undef" => {
                    self.macros.remove(rest);
                }
                "include" => {
                    let name = rest.trim_matches(|c| c == '"' || c == '<' || c == '>');
                    if name == "MachDeps.h" {
                        for (k, v) in MACH_DEPS {
                            self.macros.insert(k.to_string(), (None, v.to_string()));
                        }
                    }
                    if name == "ghcplatform.h" || name == "ghcconfig.h" {
                        for (what, of) in PLATFORM {
                            for on in ["BUILD", "HOST"] {
                                self.macros.insert(format!("{of}_{on}_{what}"), (None, "1".into()));
                                self.macros.insert(format!("{on}_{what}"), (None, format!("\"{of}\"")));
                            }
                        }
                    }
                    // Headers of GHC only define what is built in here.
                    if !matches!(name, "MachDeps.h" | "ghcautoconf.h" | "ghcplatform.h" | "ghcconfig.h") {
                        self.depth += 1;
                        if self.depth > 50 {
                            return Err(err("#include nested too deeply".into()));
                        }
                        let text = self
                            .open(name)
                            .map_err(|e| err(format!("#include {rest}: {e}")))?;
                        let text = self.run(&blank_comments(&text)).map_err(|(l, m)| err(format!("{name}:{l}: {m}")))?;
                        // Only macros leave the line count alone.
                        if !text.trim().is_empty() {
                            out.push_str(&text);
                        }
                        self.inside.pop();
                        self.depth -= 1;
                    }
                }
                "error" => return Err(err(format!("#error {rest}"))),
                _ => {}
            }
            for _ in 0..extra {
                out.push('\n');
            }
        }
        if ifs.is_empty() { Ok(out) } else { Err((src.lines().count(), "unterminated #if".into())) }
    }

    /// Whether a line ends inside of the arguments of a macro.
    fn unclosed(&self, l: &str) -> bool {
        self.macros.iter().filter(|m| m.1.0.is_some()).any(|(name, _)| {
            l.match_indices(name.as_str()).any(|(i, _)| {
                let rest = &l[i + name.len()..];
                !l[..i].ends_with(ident) && !l[..i].contains("--") && rest.starts_with('(') && {
                    let cs: Vec<char> = rest.chars().collect();
                    !arguments(&cs, 1).2
                }
            })
        })
    }

    /// Replaces macros outside of strings and comments.
    fn expand(&self, l: &str, depth: u32) -> String {
        if depth > 20 {
            return l.to_string();
        }
        let cs: Vec<char> = l.chars().collect();
        let mut out = String::with_capacity(l.len());
        let mut i = 0;
        while i < cs.len() {
            let c = cs[i];
            if c == '"' {
                let start = i;
                i += 1;
                while i < cs.len() && cs[i] != '"' {
                    i += if cs[i] == '\\' { 2 } else { 1 };
                }
                i = (i + 1).min(cs.len());
                out.extend(&cs[start..i]);
            } else if c == '-' && cs.get(i + 1) == Some(&'-') {
                out.extend(&cs[i..]);
                break;
            } else if ident(c) {
                let start = i;
                while i < cs.len() && ident(cs[i]) {
                    i += 1;
                }
                let w: String = cs[start..i].iter().collect();
                match self.macros.get(&w) {
                    Some((None, b)) if *b != w => out.push_str(&self.expand(b, depth + 1)),
                    Some((Some(ps), b)) if cs.get(i) == Some(&'(') => {
                        let (args, end, _) = arguments(&cs, i + 1);
                        i = end;
                        out.push_str(&self.expand(&subst(b, ps, &args), depth + 1));
                    }
                    _ => out.push_str(&w),
                }
            } else {
                out.push(c);
                i += 1;
            }
        }
        out
    }

    fn defined(&self, s: &str) -> String {
        let mut t = String::new();
        let mut rest = s;
        while let Some(i) = rest.find("defined") {
            t.push_str(&rest[..i]);
            let r = rest[i + 7..].trim_start();
            let paren = r.starts_with('(');
            let r = r.trim_start_matches('(').trim_start();
            let end = r.find(|c| !ident(c)).unwrap_or(r.len());
            t.push_str(if self.macros.contains_key(&r[..end]) || (!self.versions && r.starts_with("MIN_VERSION")) { "1" } else { "0" });
            rest = &r[end..];
            if paren {
                rest = rest.trim_start().strip_prefix(')').unwrap_or(rest);
            }
        }
        t.push_str(rest);
        t
    }
    fn cond(&self, s: &str) -> Result<bool, String> {
        // `defined X` goes first, before X is replaced; macros may have more.
        let t = self.defined(&self.expand(&self.defined(s), 0));
        let mut p = Cond { s: t.chars().filter(|c| !c.is_whitespace()).collect(), i: 0 };
        let v = p.binary(0)?;
        if p.i < p.s.len() { Err(format!("cannot understand the condition `{s}'")) } else { Ok(v != 0) }
    }
}

/// What this runs on, and what it makes programs for, which is the same.
const PLATFORM: [(&str, &str); 3] = [
    ("ARCH", if cfg!(target_arch = "aarch64") { "aarch64" } else { "x86_64" }),
    ("OS", if cfg!(target_os = "macos") { "darwin" } else { "linux" }),
    ("VENDOR", if cfg!(target_os = "macos") { "apple" } else { "unknown" }),
];

/// Sizes and alignments of the types of `Foreign.Storable`.
const MACH_DEPS: [(&str, &str); 33] = [
    ("SIZEOF_HSCHAR", "4"),
    ("ALIGNMENT_HSCHAR", "4"),
    ("SIZEOF_HSINT", "8"),
    ("ALIGNMENT_HSINT", "8"),
    ("SIZEOF_HSWORD", "8"),
    ("ALIGNMENT_HSWORD", "8"),
    ("SIZEOF_HSDOUBLE", "8"),
    ("ALIGNMENT_HSDOUBLE", "8"),
    ("SIZEOF_HSFLOAT", "4"),
    ("ALIGNMENT_HSFLOAT", "4"),
    ("SIZEOF_HSPTR", "8"),
    ("ALIGNMENT_HSPTR", "8"),
    ("SIZEOF_HSFUNPTR", "8"),
    ("ALIGNMENT_HSFUNPTR", "8"),
    ("SIZEOF_HSSTABLEPTR", "8"),
    ("ALIGNMENT_HSSTABLEPTR", "8"),
    ("SIZEOF_INT8", "1"),
    ("ALIGNMENT_INT8", "1"),
    ("SIZEOF_WORD8", "1"),
    ("ALIGNMENT_WORD8", "1"),
    ("SIZEOF_INT16", "2"),
    ("ALIGNMENT_INT16", "2"),
    ("SIZEOF_WORD16", "2"),
    ("ALIGNMENT_WORD16", "2"),
    ("SIZEOF_INT32", "4"),
    ("ALIGNMENT_INT32", "4"),
    ("SIZEOF_WORD32", "4"),
    ("ALIGNMENT_WORD32", "4"),
    ("SIZEOF_INT64", "8"),
    ("ALIGNMENT_INT64", "8"),
    ("SIZEOF_WORD64", "8"),
    ("ALIGNMENT_WORD64", "8"),
    ("TAG_BITS", "3"),
];

/// A header template with what Linux and macOS have defined.
fn configured(text: &str) -> String {
    let missing = ["HAVE_MINIX", "HAVE_DECL_ALTZONE", "HAVE_WINDOWS", "HAVE_WINSOCK"];
    let line = |l: &str| match l.strip_prefix("#undef HAVE_") {
        Some(n) if !missing.iter().any(|m| m[5..].len() <= n.len() && n.starts_with(&m[5..])) => format!("#define HAVE_{n} 1"),
        _ => l.to_string(),
    };
    text.lines().map(|l| line(l) + "\n").collect()
}

/// Comments of C as spaces, with their line breaks.
/// Whether a line ends inside of a string.
fn in_string(l: &str, mut inside: bool) -> bool {
    let b = l.as_bytes();
    let mut i = if inside { l.find('\\').map_or(0, |i| i + 1) } else { 0 };
    while i < b.len() {
        match b[i] {
            b'\\' if inside => i += 1,
            b'"' if inside => inside = false,
            b'"' if i > 0 && b[i - 1] == b'\'' && b.get(i + 1) == Some(&b'\'') => {}
            b'"' if l[..i].ends_with("'\\") && b.get(i + 1) == Some(&b'\'') => {}
            b'"' => inside = true,
            b'-' if !inside && b.get(i + 1) == Some(&b'-') => return false,
            _ => {}
        }
        i += 1;
    }
    inside
}

fn blank_comments(s: &str) -> String {
    let mut out = String::new();
    let mut rest = s;
    while let Some(i) = rest.find("/*") {
        out.push_str(&rest[..i]);
        let end = rest[i..].find("*/").map_or(rest.len(), |j| i + j + 2);
        out.push(' ');
        out.extend(rest[i..end].chars().filter(|c| *c == '\n'));
        rest = &rest[end..];
    }
    out + rest
}

fn strip_comments(s: &str) -> String {
    let mut out = String::new();
    let mut rest = s;
    while let Some(i) = rest.find("/*") {
        out.push_str(&rest[..i]);
        rest = rest[i..].find("*/").map_or("", |j| &rest[i + j + 2..]);
    }
    out + rest
}

/// The end of the string literal at `i`, if that is one that ends in this line.
fn string_end(cs: &[char], i: usize) -> Option<usize> {
    if cs[i] != '"' || i > 0 && cs[i - 1] == '\'' && cs.get(i + 1) == Some(&'\'') {
        return None;
    }
    let mut j = i + 1;
    while *cs.get(j)? != '"' {
        j += if cs[j] == '\\' { 2 } else { 1 };
    }
    Some(j + 1)
}

/// The arguments of a macro, where they end, and whether the last parenthesis is there.
fn arguments(cs: &[char], mut i: usize) -> (Vec<String>, usize, bool) {
    let (mut args, mut depth) = (vec![String::new()], 0);
    while i < cs.len() {
        if let Some(end) = string_end(cs, i) {
            args.last_mut().unwrap().extend(&cs[i..end]);
            i = end;
            continue;
        }
        match cs[i] {
            ')' if depth == 0 => return (args, i + 1, true),
            ',' if depth == 0 => args.push(String::new()),
            c => {
                depth += (c == '(') as i32 - (c == ')') as i32;
                args.last_mut().unwrap().push(c);
            }
        }
        i += 1;
    }
    (args, i, false)
}

fn subst(body: &str, ps: &[String], args: &[String]) -> String {
    let mut out = String::new();
    let mut word = String::new();
    for c in body.chars().chain([' ']) {
        if ident(c) {
            word.push(c);
            continue;
        }
        // To the preprocessor `x'` is `x` and a quote.
        let name = word.trim_end_matches('\'');
        match ps.iter().position(|p| *p == name) {
            Some(i) => {
                out.push_str(args.get(i).map_or("", |a| a.trim()));
                out.push_str(&word[name.len()..]);
            }
            None => out.push_str(&word),
        }
        word.clear();
        out.push(c);
    }
    // Without the space that ended the last word.
    out.pop();
    // `##` is no operator of the traditional preprocessor, which GHC uses.
    out
}

struct Cond {
    s: Vec<char>,
    i: usize,
}

impl Cond {
    const OPS: [(&'static str, u32); 13] = [
        ("||", 1),
        ("&&", 2),
        ("==", 3),
        ("!=", 3),
        ("<=", 4),
        (">=", 4),
        ("<", 4),
        (">", 4),
        ("+", 5),
        ("-", 5),
        ("*", 6),
        ("/", 6),
        ("%", 6),
    ];
    fn eat(&mut self, t: &str) -> bool {
        let n = t.chars().count();
        let yes = self.s[self.i..].iter().take(n).collect::<String>() == t;
        self.i += if yes { n } else { 0 };
        yes
    }
    fn binary(&mut self, min: u32) -> Result<i64, String> {
        let mut a = self.unary()?;
        'next: loop {
            let at = self.i;
            for (op, p) in Self::OPS {
                if p >= min.max(1) && self.eat(op) {
                    let b = self.binary(p + 1)?;
                    a = match op {
                        "||" => (a != 0 || b != 0) as i64,
                        "&&" => (a != 0 && b != 0) as i64,
                        "==" => (a == b) as i64,
                        "!=" => (a != b) as i64,
                        "<=" => (a <= b) as i64,
                        ">=" => (a >= b) as i64,
                        "<" => (a < b) as i64,
                        ">" => (a > b) as i64,
                        "+" => a.wrapping_add(b),
                        "-" => a.wrapping_sub(b),
                        "*" => a.wrapping_mul(b),
                        "/" => a.checked_div(b).ok_or("division by zero")?,
                        _ => a.checked_rem(b).ok_or("division by zero")?,
                    };
                    continue 'next;
                }
            }
            self.i = at;
            return Ok(a);
        }
    }
    fn unary(&mut self) -> Result<i64, String> {
        if self.eat("!") {
            return Ok((self.unary()? == 0) as i64);
        }
        if self.eat("-") {
            return Ok(-self.unary()?);
        }
        if self.eat("(") {
            let v = self.binary(0)?;
            return if self.eat(")") { Ok(v) } else { Err("missing `)' in a condition".into()) };
        }
        let start = self.i;
        while self.i < self.s.len() && ident(self.s[self.i]) {
            self.i += 1;
        }
        let w: String = self.s[start..self.i].iter().collect();
        if w.is_empty() {
            return Err("missing operand in a condition".into());
        }
        if w.starts_with("MIN_VERSION") && self.eat("(") {
            // Every package is as new as the question asks for.
            while self.i < self.s.len() && !self.eat(")") {
                self.i += 1;
            }
            return Ok(1);
        }
        // An unknown name counts as zero.
        Ok(w.trim_end_matches(['L', 'U', 'l', 'u']).parse().unwrap_or(0))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn literate() {
        assert_eq!(unlit("text\n\n> x = 1\n>  y\n\\begin{code}\nz\n\\end{code}\nend"), "\n\n  x = 1\n   y\n\nz\n\n\n");
    }
    #[test]
    fn cpp() {
        let src = "#define F(x) (x+1)\n#if defined(A) || (__GLASGOW_HASKELL__ >= 800 && !defined B)\na = F(2) \"F(2)\"\n#else\nb\n#endif\n";
        assert_eq!(Cpp::new(".".into()).run(src).unwrap(), "\n\na = (2+1) \"F(2)\"\n\n\n\n");
        assert!(wants_cpp("{-# LANGUAGE MagicHash, CPP #-}\nmodule M where"));
        assert!(!wants_cpp("module M where\n{-# INLINE CPP #-}"));
    }
}
