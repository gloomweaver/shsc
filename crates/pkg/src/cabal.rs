//! Reads `.cabal` files: the part that matters for building a library.
//!
//! First the text becomes a tree of fields and sections, then the tree becomes
//! a `Cabal`. Conditionals stay in it, because what they mean depends on flags
//! that the resolver chooses. Nothing of a package is ever run.
use crate::version::{Range, Version};
use std::collections::BTreeMap;

#[derive(Debug, Clone)]
pub enum Node {
    Field { name: String, value: String },
    Section { kind: String, arg: String, body: Vec<Node> },
}

#[derive(Debug, Clone, Default)]
pub struct Cabal {
    pub name: String,
    pub version: Option<Version>,
    pub build_type: String,
    pub synopsis: String,
    /// The folder with its data files, if not the package's own.
    pub data_dir: String,
    pub flags: Vec<Flag>,
    /// The main library first, if there is one, then the named ones.
    pub libs: Vec<Library>,
    pub has_exe: bool,
    pub exes: Vec<Library>,
    /// Test suites, benchmarks and foreign libraries: the kind and the name.
    pub others: Vec<(String, String)>,
    /// Whose upper bounds do not count, as in `allow-newer`.
    pub newer: Newer,
}

/// `NAME` for what everyone says about that package, `WHO:NAME` for what one says,
/// where `*` stands for all.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Newer(pub Vec<String>);

impl Newer {
    pub fn covers(&self, who: &str, name: &str) -> bool {
        let is = |p: &str, n: &str| p == "*" || p == n;
        self.0.iter().any(|r| r.split_once(':').map_or(is(r, name), |(w, n)| is(w, who) && is(n, name)))
    }
    /// What `who` accepts of a package.
    pub fn range(&self, who: &str, name: &str, r: &Range) -> Range {
        if self.covers(who, name) { r.newer() } else { r.clone() }
    }
}

#[derive(Debug, Clone)]
pub struct Flag {
    pub name: String,
    pub default: bool,
    pub manual: bool,
}

#[derive(Debug, Clone)]
pub struct Library {
    /// Empty for the main library.
    pub name: String,
    body: Vec<Node>,
}

/// A library after its conditionals were decided.
#[derive(Debug, Clone, Default)]
pub struct Component {
    pub deps: Vec<Dep>,
    pub tools: Vec<String>,
    pub exposed: Vec<String>,
    pub other: Vec<String>,
    /// `Name` as other packages see it, and the module it stands for.
    pub reexported: Vec<(String, String)>,
    pub source_dirs: Vec<String>,
    pub extensions: Vec<String>,
    pub cpp_options: Vec<String>,
    pub include_dirs: Vec<String>,
    pub c_sources: Vec<String>,
    pub c_libs: Vec<String>,
    /// Of macOS.
    pub frameworks: Vec<String>,
    pub signatures: Vec<String>,
    pub buildable: bool,
    // What only matters to a project that is taken over from Cabal.
    pub main: String,
    pub language: String,
    pub ghc_options: Vec<String>,
    pub cc_options: Vec<String>,
    /// Fields that shsc has nothing for, which are not empty.
    pub unused: Vec<String>,
    /// `NAME RANGE`, for pkg-config.
    pub pkgconfig: Vec<String>,
    /// Conditions about the system or processor, and whether they hold here.
    pub platform: Vec<(String, bool)>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Dep {
    pub name: String,
    /// Named libraries asked for; the main one is the empty name.
    pub libs: Vec<String>,
    pub range: Range,
}

/// What conditionals can ask about.
pub struct Env<'a> {
    pub flags: &'a BTreeMap<String, bool>,
}

/// The GHC version that shsc answers to in `impl(ghc ...)` and in CPP.
pub fn ghc_version() -> Version {
    Version(vec![9, 10, 3])
}

#[derive(Clone, Copy)]
struct Line<'a> {
    no: usize,
    indent: usize,
    text: &'a str,
}

struct Tree<'a> {
    lines: Vec<Line<'a>>,
    i: usize,
    depth: usize,
}

pub fn tree(src: &str) -> Result<Vec<Node>, String> {
    let src = src.strip_prefix('\u{feff}').unwrap_or(src);
    let mut lines = Vec::new();
    for (no, l) in src.lines().enumerate() {
        let text = l.trim();
        if text.is_empty() || text.starts_with("--") {
            continue;
        }
        let indent = l.len() - l.trim_start().len();
        lines.push(Line { no: no + 1, indent, text });
    }
    let mut t = Tree { lines, i: 0, depth: 0 };
    let nodes = t.body(None)?;
    if t.i < t.lines.len() {
        return Err(format!("line {}: unexpected `{}'", t.lines[t.i].no, t.lines[t.i].text));
    }
    Ok(nodes)
}

fn field_start(t: &str) -> Option<(&str, &str)> {
    let (name, rest) = t.split_once(':')?;
    let name = name.trim_end();
    let ok = !name.is_empty() && name.chars().all(|c| c.is_alphanumeric() || c == '-' || c == '_');
    ok.then_some((name, rest))
}

impl<'a> Tree<'a> {
    /// The nodes indented more than `outer`, or with `None` everything up to a
    /// closing brace or the end.
    fn body(&mut self, outer: Option<usize>) -> Result<Vec<Node>, String> {
        self.depth += 1;
        if self.depth > 100 {
            return Err("sections are nested too deeply".into());
        }
        let mut out = Vec::new();
        while self.i < self.lines.len() {
            let Line { indent, text, no } = self.lines[self.i];
            if text.starts_with('}') || outer.is_some_and(|o| indent <= o) {
                break;
            }
            if let Some((name, rest)) = field_start(text) {
                self.i += 1;
                let mut value = rest.trim().to_string();
                if value.is_empty() && self.lines.get(self.i).is_some_and(|l| l.text.starts_with('{')) {
                    self.lines[self.i].text = self.lines[self.i].text[1..].trim_start();
                    value.push('{');
                }
                if value == "{" {
                    value.clear();
                    self.close(no)?;
                    while !self.lines[self.i].text.starts_with('}') {
                        value.push('\n');
                        value.push_str(self.lines[self.i].text);
                        self.i += 1;
                    }
                    self.after_brace();
                } else {
                    let open = |v: &str| v.matches('{').count() > v.matches('}').count();
                    while let Some(l) = self.lines.get(self.i) {
                        // A brace on its own closes the section around the field.
                        if !open(&value) && l.indent <= indent || (!open(&value) && outer.is_none() && l.text.starts_with('}')) {
                            break;
                        }
                        value.push('\n');
                        value.push_str(l.text);
                        self.i += 1;
                    }
                }
                // `if x { field: value }` and the like on one line.
                out.push(Node::Field { name: name.to_ascii_lowercase(), value });
                continue;
            }
            let end = text.find(|c: char| !c.is_alphanumeric() && c != '-' && c != '_').unwrap_or(text.len());
            if end == 0 {
                return Err(format!("line {no}: cannot understand `{text}'"));
            }
            let (kind, arg) = text.split_at(end);
            // Only conditions are known to have comments behind them.
            let arg = arg.split(" -- ").next().unwrap();
            let mut arg = arg.trim().to_string();
            self.i += 1;
            let braces = if let Some(at) = text.find('{') {
                arg = text[end..at].trim().to_string();
                self.i -= 1;
                // What follows the brace becomes a line of its own.
                self.lines[self.i].text = text[at + 1..].trim_start();
                true
            } else if self.lines.get(self.i).is_some_and(|l| l.text.starts_with('{')) {
                self.lines[self.i].text = self.lines[self.i].text[1..].trim_start();
                true
            } else {
                false
            };
            let body = if braces {
                self.close(no)?;
                let b = self.body(None)?;
                self.after_brace();
                b
            } else {
                self.body(Some(indent))?
            };
            out.push(Node::Section { kind: kind.to_ascii_lowercase(), arg, body });
        }
        self.depth -= 1;
        Ok(out)
    }
}

impl Tree<'_> {
    /// Finds the brace that closes the one just passed and puts it at the start of
    /// a line. Drops the current line if nothing is left of it.
    fn close(&mut self, no: usize) -> Result<(), String> {
        let mut depth = 1;
        for j in self.i..self.lines.len() {
            let Line { no, indent, text } = self.lines[j];
            for (k, c) in text.char_indices() {
                depth += (c == '{') as i32 - (c == '}') as i32;
                if depth == 0 {
                    if k > 0 {
                        self.lines[j].text = text[..k].trim_end();
                        self.lines.insert(j + 1, Line { no, indent, text: &text[k..] });
                    }
                    if self.lines[self.i].text.is_empty() {
                        self.i += 1;
                    }
                    return Ok(());
                }
            }
        }
        Err(format!("line {no}: `{{' is never closed"))
    }

    /// Goes past a closing brace. Something may follow it: `} else {`.
    fn after_brace(&mut self) {
        let l = &mut self.lines[self.i];
        l.text = l.text[1..].trim_start();
        if l.text.is_empty() {
            self.i += 1;
        }
    }
}

/// Words separated by commas or space.
pub fn words(v: &str) -> impl Iterator<Item = String> + '_ {
    v.split(|c: char| c.is_whitespace() || c == ',').filter(|w| !w.is_empty()).map(|w| {
        let inner = w.strip_prefix('"').and_then(|w| w.strip_suffix('"'));
        inner.unwrap_or(w).to_string()
    })
}

impl Cabal {
    pub fn parse(src: &str) -> Result<Cabal, String> {
        Cabal::from_nodes(tree(src)?)
    }
    pub fn from_nodes(nodes: Vec<Node>) -> Result<Cabal, String> {
        let mut c = Cabal { build_type: "Simple".into(), ..Cabal::default() };
        let mut commons: Vec<(String, Vec<Node>)> = Vec::new();
        let mut top = Vec::new();
        for n in nodes {
            match n {
                Node::Field { ref name, ref value } => {
                    match name.as_str() {
                        "name" => c.name = value.trim().to_string(),
                        "version" => {
                            c.version = Some(Version::parse(value.trim()).ok_or_else(|| format!("bad version `{value}'"))?)
                        }
                        "build-type" => c.build_type = value.trim().to_string(),
                        "data-dir" => c.data_dir = value.trim().trim_matches('"').to_string(),
                        "synopsis" => c.synopsis = value.split_whitespace().collect::<Vec<_>>().join(" "),
                        _ => {}
                    }
                    top.push(n);
                }
                Node::Section { kind, arg, body } => match kind.as_str() {
                    "common" => {
                        let body = inline(body, &commons)?;
                        commons.push((arg, body));
                    }
                    "library" => {
                        let lib = Library { name: arg, body: inline(body, &commons)? };
                        let at = if lib.name.is_empty() { 0 } else { c.libs.len() };
                        c.libs.insert(at, lib);
                    }
                    "executable" => {
                        c.has_exe = true;
                        c.exes.push(Library { name: arg, body: inline(body, &commons)? });
                    }
                    "test-suite" | "benchmark" | "foreign-library" => c.others.push((kind, arg)),
                    "flag" => {
                        let get = |k: &str| {
                            body.iter().find_map(|n| match n {
                                Node::Field { name, value } if name == k => Some(value.trim().eq_ignore_ascii_case("true")),
                                _ => None,
                            })
                        };
                        c.flags.push(Flag {
                            name: arg.to_ascii_lowercase(),
                            default: get("default").unwrap_or(true),
                            manual: get("manual").unwrap_or(false),
                        });
                    }
                    _ => {}
                },
            }
        }
        // Files from before sections existed describe the library at the top.
        let old = |n: &Node| matches!(n, Node::Field { name, .. } if name == "exposed-modules");
        if c.libs.is_empty() && top.iter().any(old) {
            c.libs.push(Library { name: String::new(), body: top });
        }
        if c.name.is_empty() {
            return Err("the package has no name".into());
        }
        Ok(c)
    }

    /// Makes the main library depend on another package.
    pub fn add_dep(&mut self, name: &str) {
        for l in self.libs.iter_mut().filter(|l| l.name.is_empty()) {
            l.body.push(Node::Field { name: "build-depends".into(), value: name.into() });
        }
    }

    pub fn lib(&self, name: &str) -> Option<&Library> {
        // A package may also call its main library by its own name.
        let name = if name == self.name { "" } else { name };
        self.libs.iter().find(|l| l.name == name)
    }
}

/// Puts the `common` stanzas in place of `import:`.
fn inline(body: Vec<Node>, commons: &[(String, Vec<Node>)]) -> Result<Vec<Node>, String> {
    let mut out = Vec::new();
    for n in body {
        match n {
            Node::Field { name, value } if name == "import" => {
                for w in words(&value) {
                    let c = commons.iter().find(|c| c.0 == w).ok_or_else(|| format!("unknown common stanza `{w}'"))?;
                    out.extend(c.1.iter().cloned());
                }
            }
            Node::Section { kind, arg, body } => out.push(Node::Section { kind, arg, body: inline(body, commons)? }),
            n => out.push(n),
        }
    }
    Ok(out)
}

impl Library {
    /// The flags that its conditionals mention.
    pub fn flags_used(&self) -> Vec<String> {
        fn go(ns: &[Node], out: &mut Vec<String>) {
            for n in ns {
                if let Node::Section { kind, arg, body } = n {
                    if kind == "if" || kind == "elif" {
                        let mut rest = arg.as_str();
                        while let Some(i) = rest.find("flag(").or_else(|| rest.find("flag (")) {
                            rest = &rest[i..];
                            let open = rest.find('(').unwrap() + 1;
                            let end = rest.find(')').unwrap_or(rest.len());
                            let f = rest[open..end].trim().to_ascii_lowercase();
                            if !out.contains(&f) {
                                out.push(f);
                            }
                            rest = &rest[end..];
                        }
                    }
                    go(body, out);
                }
            }
        }
        let mut out = Vec::new();
        go(&self.body, &mut out);
        out
    }

    pub fn component(&self, env: &Env) -> Result<Component, String> {
        let mut c = Component { buildable: true, ..Component::default() };
        fill(&self.body, env, &mut c)?;
        if c.source_dirs.is_empty() {
            c.source_dirs.push(".".into());
        }
        Ok(c)
    }
}

fn fill(ns: &[Node], env: &Env, c: &mut Component) -> Result<(), String> {
    // Was a branch of the current `if` taken?
    let mut taken = true;
    for n in ns {
        match n {
            Node::Field { name, value } => match name.as_str() {
                "build-depends" => c.deps.extend(deps(value)?),
                "build-tool-depends" | "build-tools" => {
                    for d in split_commas(value) {
                        let n = d.split(|c: char| c == ':' || c.is_whitespace() || "<>=^".contains(c)).next().unwrap();
                        if !n.is_empty() {
                            c.tools.push(n.to_string());
                        }
                    }
                }
                "exposed-modules" => c.exposed.extend(words(value)),
                "other-modules" => c.other.extend(words(value)),
                "signatures" => c.signatures.extend(words(value)),
                "reexported-modules" => {
                    for m in split_commas(value) {
                        let w: Vec<&str> = m.split_whitespace().collect();
                        // `package:Module` picks one of several packages.
                        let from = w.first().map_or("", |f| f.rsplit(':').next().unwrap()).to_string();
                        match w[..] {
                            [_] => c.reexported.push((from.clone(), from)),
                            [_, "as", to] => c.reexported.push((to.to_string(), from)),
                            _ => return Err(format!("cannot understand the reexport `{m}'")),
                        }
                    }
                }
                "hs-source-dirs" | "hs-source-dir" => c.source_dirs.extend(words(value)),
                "default-extensions" | "extensions" => c.extensions.extend(words(value)),
                "cpp-options" => c.cpp_options.extend(words(value)),
                "extra-libraries" => c.c_libs.extend(words(value)),
                "main-is" => c.main = value.trim().trim_matches('"').to_string(),
                "default-language" => c.language = value.trim().to_string(),
                "ghc-options" => {
                    // `-optc=-DX=1` and `-optc-DX=1` are for the C compiler.
                    let (cc, own): (Vec<String>, Vec<String>) = words(value).into_iter().partition(|w| w.starts_with("-optc") && w.len() > 5 && !w.starts_with("-optcxx"));
                    c.cc_options.extend(cc.into_iter().map(|w| w[5..].trim_start_matches('=').to_string()));
                    c.ghc_options.extend(own);
                }
                "cc-options" | "cxx-options" => {
                    // `-D NAME` is `-DNAME`.
                    let mut l = words(value);
                    while let Some(w) = l.next() {
                        c.cc_options.push(if w == "-D" { w + &l.next().unwrap_or_default() } else { w });
                    }
                }
                "frameworks" | "ld-options" | "extra-lib-dirs" | "extra-bundled-libraries" if !value.trim().is_empty() => {
                    if name == "frameworks" {
                        c.frameworks.extend(words(value));
                    }
                    c.unused.push(format!("{name}: {}", words(value).collect::<Vec<_>>().join(" ")))
                }
                // `NAME >= 1, NAME`
                "pkgconfig-depends" => {
                    c.pkgconfig.extend(value.split(',').map(|d| d.split_whitespace().collect::<Vec<_>>().join(" ")).filter(|d| !d.is_empty()));
                    c.c_libs.extend(value.split(',').filter_map(|d| d.split_whitespace().next()).map(str::to_string))
                }
                "include-dirs" => c.include_dirs.extend(words(value)),
                "c-sources" | "cxx-sources" | "asm-sources" | "cmm-sources" | "js-sources" => {
                    if name != "js-sources" {
                        c.c_sources.extend(words(value))
                    }
                }
                "buildable" => c.buildable &= !value.trim().eq_ignore_ascii_case("false"),
                _ => {}
            },
            Node::Section { kind, arg, body } => match kind.as_str() {
                "if" | "elif" if ["os(", "os (", "arch(", "arch ("].iter().any(|w| arg.contains(w)) && (kind == "if" || !taken) => {
                    let now = cond(arg, env)?;
                    let p = (arg.clone(), now);
                    if !c.platform.contains(&p) {
                        c.platform.push(p);
                    }
                    taken = now;
                    if now {
                        fill(body, env, c)?;
                    }
                }
                "if" => {
                    taken = cond(arg, env)?;
                    if taken {
                        fill(body, env, c)?;
                    }
                }
                "elif" => {
                    if !taken && cond(arg, env)? {
                        taken = true;
                        fill(body, env, c)?;
                    }
                }
                "else" => {
                    if !taken {
                        taken = true;
                        fill(body, env, c)?;
                    }
                }
                _ => {}
            },
        }
    }
    Ok(())
}

/// The fields that count, with conditionals decided; other sections stay.
pub fn decide(ns: Vec<Node>, env: &Env) -> Result<Vec<Node>, String> {
    let (mut out, mut taken) = (Vec::new(), true);
    for n in ns {
        match n {
            Node::Section { kind, arg, body } if matches!(&*kind, "if" | "elif" | "else") => {
                let go = match &*kind {
                    "if" => cond(&arg, env)?,
                    "elif" => !taken && cond(&arg, env)?,
                    _ => !taken,
                };
                taken = go || kind != "if" && taken;
                if go {
                    out.extend(decide(body, env)?);
                }
            }
            n => out.push(n),
        }
    }
    Ok(out)
}

/// Splits at commas outside of braces and parentheses.
pub fn split_commas(v: &str) -> Vec<&str> {
    let (mut out, mut depth, mut start) = (Vec::new(), 0i32, 0);
    for (i, c) in v.char_indices() {
        match c {
            '{' | '(' => depth += 1,
            '}' | ')' => depth -= 1,
            ',' if depth == 0 => {
                out.push(&v[start..i]);
                start = i + 1;
            }
            _ => {}
        }
    }
    out.push(&v[start..]);
    out.into_iter().map(str::trim).filter(|s| !s.is_empty()).collect()
}

pub fn deps(v: &str) -> Result<Vec<Dep>, String> {
    let mut out = Vec::new();
    for d in split_commas(v) {
        let end = d.find(|c: char| !c.is_alphanumeric() && c != '-').unwrap_or(d.len());
        let (name, rest) = d.split_at(end);
        // `foo-1.2` cannot happen here, but `foo -any` can.
        let mut rest = rest.trim_start();
        if name.is_empty() {
            return Err(format!("cannot understand the dependency `{d}'"));
        }
        let mut libs = vec![String::new()];
        if let Some(r) = rest.strip_prefix(':') {
            let r = r.trim_start();
            if let Some(r) = r.strip_prefix('{') {
                let (inner, r) = r.split_once('}').ok_or_else(|| format!("cannot understand the dependency `{d}'"))?;
                libs = words(inner).collect();
                rest = r;
            } else {
                let e = r.find(|c: char| !c.is_alphanumeric() && c != '-' && c != '_').unwrap_or(r.len());
                libs = vec![r[..e].to_string()];
                rest = &r[e..];
            }
            for l in &mut libs {
                if l == name {
                    l.clear();
                }
            }
        }
        let range = Range::parse(rest).map_err(|e| format!("dependency `{name}': {e}"))?;
        out.push(Dep { name: name.to_string(), libs, range });
    }
    Ok(out)
}

fn cond(s: &str, env: &Env) -> Result<bool, String> {
    let mut p = CondParser { s, i: 0, depth: 0, env };
    let v = p.or()?;
    p.space();
    if p.i < s.len() { Err(p.bad()) } else { Ok(v) }
}

struct CondParser<'a> {
    s: &'a str,
    i: usize,
    depth: u32,
    env: &'a Env<'a>,
}

impl CondParser<'_> {
    fn bad(&self) -> String {
        format!("cannot understand the condition `{}'", self.s)
    }
    fn space(&mut self) {
        let r = &self.s[self.i..];
        self.i += r.len() - r.trim_start().len();
    }
    fn eat(&mut self, t: &str) -> bool {
        self.space();
        let yes = self.s[self.i..].starts_with(t);
        self.i += if yes { t.len() } else { 0 };
        yes
    }
    fn or(&mut self) -> Result<bool, String> {
        let mut a = self.and()?;
        while self.eat("||") {
            a |= self.and()?;
        }
        Ok(a)
    }
    fn and(&mut self) -> Result<bool, String> {
        let mut a = self.atom()?;
        while self.eat("&&") {
            a &= self.atom()?;
        }
        Ok(a)
    }
    fn atom(&mut self) -> Result<bool, String> {
        self.depth += 1;
        if self.depth > 100 {
            return Err(self.bad());
        }
        let v = self.atom1();
        self.depth -= 1;
        v
    }
    fn atom1(&mut self) -> Result<bool, String> {
        if self.eat("!") {
            return Ok(!self.atom()?);
        }
        if self.eat("(") {
            let v = self.or()?;
            return if self.eat(")") { Ok(v) } else { Err(self.bad()) };
        }
        self.space();
        let r = &self.s[self.i..];
        let n = r.find(|c: char| !c.is_alphanumeric() && c != '_' && c != '-').unwrap_or(r.len());
        let word = r[..n].to_ascii_lowercase();
        self.i += n;
        match word.as_str() {
            "true" => return Ok(true),
            "false" => return Ok(false),
            _ => {}
        }
        if !self.eat("(") {
            return Err(self.bad());
        }
        let r = &self.s[self.i..];
        // Version ranges may hold parentheses of their own.
        let mut depth = 1;
        let end = r.find(|c| {
            depth += (c == '(') as i32 - (c == ')') as i32;
            depth == 0
        });
        let arg = r[..end.ok_or_else(|| self.bad())?].trim();
        self.i += end.unwrap() + 1;
        let is = |names: &[&str]| names.iter().any(|n| arg.eq_ignore_ascii_case(n));
        Ok(match word.as_str() {
            "flag" => {
                let f = arg.to_ascii_lowercase();
                *self.env.flags.get(&f).ok_or_else(|| format!("unknown flag `{arg}'"))?
            }
            "os" if cfg!(target_os = "macos") => is(&["osx", "darwin", "macos"]),
            "os" => is(&["linux"]),
            "arch" if cfg!(target_arch = "aarch64") => is(&["aarch64", "arm64"]),
            "arch" => is(&["x86_64", "amd64"]),
            "impl" => {
                let e = arg.find(|c: char| !c.is_alphanumeric()).unwrap_or(arg.len());
                arg[..e].eq_ignore_ascii_case("ghc") && Range::parse(&arg[e..])?.has(&ghc_version())
            }
            _ => return Err(self.bad()),
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn comp(src: &str, flags: &[(&str, bool)]) -> Component {
        let c = Cabal::parse(src).unwrap();
        let flags = flags.iter().map(|(k, v)| (k.to_string(), *v)).collect();
        c.libs[0].component(&Env { flags: &flags }).unwrap()
    }

    #[test]
    fn layout() {
        let src = "name: demo\nVersion: 1.2\nflag Fast\n  default: False\n  manual: True\n\
            common warn\n  default-extensions: LambdaCase\n    , CPP\n\
            library\n  import: warn\n  exposed-modules:\n    A\n    -- not B\n    A.C\n  hs-source-dirs: src\n\
            \x20 build-depends: base >=4 && <5, foo:{bar,foo} ^>= {1.0, 2.0}\n\
            \x20 if flag(fast) && !os(windows)\n    build-depends: vector\n  elif impl(ghc >= 9.0)\n    build-depends: array\n  else\n    buildable: False\n\
            executable x\n  main-is: X.hs\n";
        let c = Cabal::parse(src).unwrap();
        assert!(c.has_exe && c.flags[0].name == "fast" && c.flags[0].manual && !c.flags[0].default);
        assert_eq!(c.libs[0].flags_used(), ["fast"]);
        let k = comp(src, &[("fast", false)]);
        assert_eq!(k.exposed, ["A", "A.C"]);
        assert_eq!(k.extensions, ["LambdaCase", "CPP"]);
        assert_eq!(k.deps.iter().map(|d| d.name.as_str()).collect::<Vec<_>>(), ["base", "foo", "array"]);
        assert_eq!(k.deps[1].libs, ["bar", ""]);
        assert!(k.buildable);
        assert_eq!(comp(src, &[("fast", true)]).deps[2].name, "vector");
    }

    #[test]
    fn braces() {
        let src = "name: old\nversion: 1\nlibrary {\n  exposed-modules: A\n  if flag(x) {\n    build-depends: a\n  } else {\n    build-depends: b\n  }\n}\n";
        let deps = |x| comp(src, &[("x", x)]).deps[0].name.clone();
        assert_eq!((deps(true), deps(false)), ("a".into(), "b".into()));
    }

    #[test]
    fn braces_on_one_line() {
        let src = "name: one\nversion: 1\ncommon b { build-depends: base ^>= { 4, 5 } }\nlibrary\n  import: b\n  if true { build-depends:\n    c\n    }\n  exposed-modules:\n  { A\n    B }\n  if false { buildable: False } else { c-sources: x.c }\n";
        let c = comp(src, &[]);
        assert_eq!((c.deps.len(), c.exposed.len(), c.buildable, c.c_sources.len()), (2, 2, true, 1));
        assert!(Cabal::parse("name: x\nlibrary {\n a: b\n").is_err());
    }

    #[test]
    fn no_sections() {
        let src = "Name: ancient\nVersion: 0.1\nBuild-Depends: base, haskell98\nExposed-Modules: A, B\n";
        assert_eq!(comp(src, &[]).exposed, ["A", "B"]);
    }

    #[test]
    fn hostile() {
        assert!(Cabal::parse(&format!("name: x\nlibrary\n  if {}true\n    a: b", "(".repeat(100_000))).is_ok());
        let deep: String = (0..5000).map(|i| format!("{}if true\n", " ".repeat(i))).collect();
        assert!(Cabal::parse(&deep).is_err());
    }
}
