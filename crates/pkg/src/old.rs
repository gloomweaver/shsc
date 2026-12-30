//! `shsc.yaml`, before that `shsc.mod`, and the lockfiles of their time, to turn them into
//! the files of today.
use crate::github::{is_commit, Repo};
use crate::lock::{From, Lock, Locked, LOCK};
use crate::manifest::package_name;
use crate::version::Version;
use crate::node::{Node, Val};
use crate::store::{io, write_file};
use crate::{toml, yaml};
use std::collections::BTreeSet;
use std::path::Path;

pub const YAML: &str = "shsc.yaml";
pub const MOD: &str = "shsc.mod";

/// Writes the lockfile of a project as one of today, with the same versions.
pub fn update_lock(dir: &Path) -> Result<(), String> {
    let p = dir.join(LOCK);
    match std::fs::read_to_string(&p) {
        // A lockfile that cannot be read is an error later, with what to do.
        Ok(t) if is_yaml_lock(&t) => Lock::parse(&t).map_or(Ok(()), |l| write_file(&p, l.text().as_bytes())),
        Err(e) if e.kind() != std::io::ErrorKind::NotFound => Err(io(&p, e)),
        _ => Ok(()),
    }
}
pub fn is_yaml_lock(text: &str) -> bool {
    text.lines().find(|l| !l.is_empty() && !l.starts_with('#')).is_some_and(|l| l.starts_with("version:"))
}

/// `shsc.toml` from the text of a `shsc.yaml`, with its comments. What is not in a table
/// has to come first there, so the order can change.
pub fn yaml(text: &str) -> Result<String, String> {
    let root = yaml::parse(text)?;
    let c = Comments { lines: text.lines().collect(), text, used: BTreeSet::new() };
    Ok(Converter { c, plain: String::new(), tables: String::new() }.file(root.map()?))
}

/// Those that are not in the file yet.
struct Comments<'a> {
    lines: Vec<&'a str>,
    text: &'a str,
    used: BTreeSet<usize>,
}

const KEYS: [&str; 14] = ["name", "version", "source", "extensions", "cpp-options", "include-dirs", "data-dir", "bins", "dependencies", "allow-newer", "index-state", "flags", "c-libs", "profiles"];

fn is_table(key: &str) -> bool {
    ["bins", "dependencies", "flags", "c-libs", "profiles"].contains(&key)
}

impl Comments<'_> {
    /// The lines that only hold a comment, from this one to before that one, without
    /// what is in front of the `#`. An empty line is an empty text.
    fn take(&mut self, from: usize, to: usize) -> Vec<String> {
        let mut out: Vec<String> = Vec::new();
        for n in from..to.min(self.lines.len() + 1) {
            let t = self.lines[n - 1].trim();
            if t.is_empty() && out.last().is_none_or(|l| !l.is_empty()) {
                out.push(String::new());
            } else if t.starts_with('#') && self.used.insert(n) {
                out.push(t.into());
            }
        }
        out
    }
    /// `new` with the comment that is on the line behind this byte, in its column.
    fn beside(&mut self, new: String, hi: usize) -> String {
        let lo = self.text[..hi].rfind('\n').map_or(0, |n| n + 1);
        let line = self.text[lo..].lines().next().unwrap_or("");
        let mut from = hi - lo;
        while let Some(i) = line[from..].find('#') {
            from += i;
            if line[..from].ends_with([' ', '\t']) {
                if !self.used.insert(self.text[..hi].matches('\n').count() + 1) {
                    break;
                }
                let column = line[..from].chars().count().min(40).max(new.chars().count() + 1);
                return format!("{new:<column$}{}", line[from..].trim_end());
            }
            from += 1;
        }
        new
    }
}

struct Converter<'a> {
    c: Comments<'a>,
    plain: String,
    tables: String,
}

fn put(out: &mut String, l: Vec<String>) {
    l.into_iter().for_each(|l| out.push_str(&(l + "\n")));
}

impl Converter<'_> {
    fn file(mut self, l: &[(Node, Node)]) -> String {
        let mut line = 1;
        for (i, (k, v)) in l.iter().enumerate() {
            let key = k.word().unwrap_or("").to_string();
            let above = examples(self.c.take(line, k.line), None);
            // What is indented below belongs to this one.
            let next = l.get(i + 1).map_or(self.c.lines.len() + 1, |n| n.0.line);
            let end = (k.line + 1..next).rev().find(|n| self.c.lines[n - 1].starts_with([' ', '-']) && !self.c.lines[n - 1].trim().is_empty()).map_or(k.line + 1, |n| n + 1);
            if is_table(&key) {
                self.table(&key, k, v, above, end);
            } else {
                put(&mut self.plain, above);
                let new = format!("{} = {}", toml::key(&key), self.long(&key, v));
                let hi = if matches!(v.v, Val::Empty) { k.hi } else { v.hi };
                let new = self.c.beside(new, hi);
                self.plain += &(new + "\n");
                let rest = self.c.take(k.line, end);
                put(&mut self.plain, rest);
            }
            line = end;
        }
        let rest = examples(self.c.take(line, usize::MAX), None);
        put(&mut self.tables, rest);
        let mut out = String::new();
        for l in (self.plain + "\n" + &self.tables).lines() {
            // One empty line between parts, and none at the ends.
            if !l.is_empty() || !out.is_empty() && !out.ends_with("\n\n") {
                out.push_str(&format!("{l}\n"));
            }
        }
        out.truncate(out.trim_end().len());
        out + "\n"
    }

    /// A list that is not on one line stays like that, with its comments.
    fn long(&mut self, key: &str, v: &Node) -> String {
        let l = match &v.v {
            Val::List(l) if l.last().is_some_and(|x| x.line > v.line) => l,
            _ => return value(key, v),
        };
        let mut out = String::from("[\n");
        let mut line = v.line;
        for x in l {
            self.c.take(line, x.line).iter().filter(|c| !c.is_empty()).for_each(|c| out += &format!("  {c}\n"));
            out += &(self.c.beside(format!("  {},", value("", x)), x.hi) + "\n");
            line = x.line;
        }
        out + "]"
    }

    fn table(&mut self, name: &str, k: &Node, v: &Node, above: Vec<String>, end: usize) {
        let mut out = String::from("\n");
        put(&mut out, above);
        let mut line = k.line + 1;
        // Tables inside of it have to follow what is no table.
        let mut inner = String::new();
        if ["bins", "profiles"].contains(&name) {
            let one: Vec<(String, usize, usize, &Node)> = match &v.v {
                Val::List(l) => l.iter().map(|b| ("[[bins]]".into(), b.line, k.hi, b)).collect(),
                Val::Map(l) => l.iter().map(|(p, v)| (format!("[profiles.{}]", toml::key(p.word().unwrap_or(""))), p.line, p.hi, v)).collect(),
                _ => vec![],
            };
            if one.is_empty() {
                out += &(self.c.beside(String::new(), k.hi) + "\n");
            }
            for (i, (head, at, hi, v)) in one.into_iter().enumerate() {
                let above = self.c.take(line, at);
                if i > 0 {
                    out += "\n";
                }
                put(&mut out, above.into_iter().filter(|l| !l.is_empty()).collect());
                if i == 0 && name == "profiles" {
                    let c = self.c.beside(String::new(), k.hi);
                    if !c.is_empty() {
                        out += &(c.trim_start().to_string() + "\n");
                    }
                }
                out += &(self.c.beside(head, hi) + "\n");
                line = at;
                for (k, v) in v.map().unwrap_or_default() {
                    put(&mut out, self.c.take(line, k.line).into_iter().filter(|l| !l.is_empty()).collect());
                    let key = k.word().unwrap_or("");
                    let new = format!("{} = {}", toml::key(key), self.long(key, v));
                    out += &(self.c.beside(new, if matches!(v.v, Val::Empty) { k.hi } else { v.hi }) + "\n");
                    line = k.line;
                }
            }
        } else {
            out += &(self.c.beside(format!("[{name}]"), k.hi) + "\n");
            for (k, v) in v.map().unwrap_or_default() {
                let above = self.c.take(line, k.line);
                let key = toml::key(k.word().unwrap_or(""));
                match &v.v {
                    // One over several lines, as a table of its own.
                    Val::Map(l) if name == "c-libs" && l.last().is_some_and(|x| x.0.line > k.line) => {
                        inner += "\n";
                        put(&mut inner, above.into_iter().filter(|l| !l.is_empty()).collect());
                        inner += &(self.c.beside(format!("[c-libs.{key}]"), k.hi) + "\n");
                        line = k.line + 1;
                        for (k, v) in l {
                            put(&mut inner, self.c.take(line, k.line).into_iter().filter(|l| !l.is_empty()).collect());
                            let new = format!("{} = {}", toml::key(k.word().unwrap_or("")), self.long("", v));
                            inner += &(self.c.beside(new, v.hi) + "\n");
                            line = k.line;
                        }
                    }
                    _ => {
                        put(&mut out, above);
                        out += &(self.c.beside(format!("{key} = {}", value(if name == "flags" { "flags" } else { "" }, v)), v.hi) + "\n");
                        line = k.line;
                    }
                }
            }
        }
        let rest = examples(self.c.take(line, end), Some(name));
        if name == "bins" && !rest.is_empty() {
            out += "\n";
        }
        let to = if inner.is_empty() { &mut out } else { &mut inner };
        put(to, rest);
        self.tables += &(out + &inner);
    }
}

/// A value as TOML. In YAML `true` can be a word; only some keys want a yes or no.
fn value(key: &str, v: &Node) -> String {
    match &v.v {
        Val::Word(w) if ["optimize", "flags", "allow-newer"].contains(&key) && ["true", "false"].contains(&w.as_str()) => w.clone(),
        Val::Word(w) if key == "index-state" => toml::date(w),
        Val::Word(w) | Val::Other(w) => toml::quote(w),
        Val::Bool(b) => b.to_string(),
        Val::Empty if key == "flags" => "{}".into(),
        Val::Empty => "[]".into(),
        Val::List(l) => format!("[{}]", l.iter().map(|x| value("", x)).collect::<Vec<_>>().join(", ")),
        Val::Map(l) => format!("{{{}}}", l.iter().map(|(k, v)| format!("{} = {}", toml::key(k.word().unwrap_or("")), value(key, v))).collect::<Vec<_>>().join(", ")),
    }
}

/// Settings that are commented out, as `shsc init` writes them, become TOML too. `inside`
/// is the part that the comments are in.
fn examples(l: Vec<String>, inside: Option<&str>) -> Vec<String> {
    let mut out = Vec::new();
    for (i, part) in l.split(|l| l.is_empty()).enumerate() {
        if i > 0 {
            out.push(String::new());
        }
        let bare = |l: &String| l.strip_prefix("# ").or(l.strip_prefix('#')).unwrap_or(l).to_string();
        let text: String = part.iter().map(|l| format!("{}{}\n", if inside.is_some() { "  " } else { "" }, bare(l))).collect();
        let new = inside.map_or(text.clone(), |k| format!("{k}:\n{text}"));
        let known = |n: &Node| n.map().is_ok_and(|m| !m.is_empty() && m.iter().all(|(k, v)| KEYS.contains(&k.word().unwrap_or("")) && v.v != Val::Empty));
        let ok = !part.is_empty() && yaml::parse(&new).is_ok_and(|n| known(&n)) && crate::manifest::Manifest::reads_yaml(&new);
        match Some(new).filter(|_| ok).and_then(|t| yaml(&t).ok()) {
            Some(t) => {
                let head = inside.map(|k| format!("[{k}]"));
                let t: Vec<&str> = t.lines().filter(|l| Some(*l) != head.as_deref()).collect();
                out.extend(t.iter().map(|l| if l.is_empty() { String::new() } else { format!("# {l}") }));
            }
            None => out.extend(part.iter().cloned()),
        }
    }
    out
}

/// A word as YAML, with quotes where this or another reader could take it for
/// something else.
fn quote(s: &str) -> String {
    let odd = s.is_empty()
        || s.starts_with(|c: char| "-?:,[]{}#&*!|>'\"%@`~".contains(c) || c.is_whitespace())
        || s.ends_with([':', ' '])
        || [": ", " #", ", "].iter().any(|x| s.contains(x))
        || s.contains(|c: char| c.is_control())
        || s.parse::<f64>().is_ok()
        || s.starts_with("0x") || s.starts_with("0o")
        || ["true", "false", "null", "yes", "no", "on", "off", "y", "n"].contains(&s.to_ascii_lowercase().as_str());
    if odd { format!("\"{}\"", s.replace('\\', "\\\\").replace('"', "\\\"")) } else { s.into() }
}

/// The `shsc.yaml` for a `shsc.mod`, with its comments.
pub fn manifest(text: &str) -> Result<String, String> {
    // Lines of the parts, in the order they get in the new file.
    let mut parts: [(&str, Vec<String>); 7] = ["", "source", "extensions", "bins", "dependencies", "flags", ""].map(|p| (p, vec![]));
    let mut notes: Vec<String> = Vec::new();
    let mut name = String::new();
    for (n, l) in text.lines().enumerate() {
        let t = l.trim();
        if let Some(c) = t.strip_prefix("--") {
            notes.push(format!("#{c}"));
            continue;
        }
        let (t, note) = t.split_once(" --").map_or((t, String::new()), |(t, c)| (t.trim_end(), format!(" #{c}")));
        let Some((key, rest)) = t.split_once(char::is_whitespace) else {
            if t.is_empty() {
                continue;
            }
            return Err(format!("{}: `{t}' needs a value", n + 1));
        };
        let rest = rest.trim();
        let (i, lines) = match key {
            "name" => {
                name = rest.into();
                (0, vec![format!("name: {}{note}", quote(rest))])
            }
            "version" => (0, vec![format!("version: {}{note}", quote(rest))]),
            "source" => (1, vec![format!("- {}{note}", quote(rest))]),
            "extensions" => (2, rest.split_whitespace().map(|e| format!("- {e}{note}")).collect()),
            // The name may follow later.
            "main" => (3, vec![format!("- name: \0{note}"), format!("  main: {}", quote(rest))]),
            "require" => {
                let at = rest.find(|c: char| c.is_whitespace() || "<>=^".contains(c)).unwrap_or(rest.len());
                let range = if at == rest.len() { ">=0" } else { rest[at..].trim() };
                (4, vec![format!("{}: {}{note}", quote(&rest[..at]), quote(range))])
            }
            "flag" => {
                let mut w = rest.split_whitespace();
                let p = w.next().unwrap();
                let l: Vec<String> = w.map(|f| format!("{}: {}", quote(&f[1..]), f.starts_with('+'))).collect();
                (5, vec![format!("{p}: {{{}}}{note}", l.join(", "))])
            }
            _ => return Err(format!("{}: unknown word `{key}'", n + 1)),
        };
        parts[i].1.append(&mut notes);
        parts[i].1.extend(lines);
    }
    parts[6].1 = notes;
    let mut out = String::new();
    for (p, l) in parts.iter().filter(|p| !p.1.is_empty()) {
        if !out.is_empty() {
            out.push('\n');
        }
        if !p.is_empty() {
            out.push_str(&format!("{p}:\n"));
        }
        let ind = if p.is_empty() { "" } else { "  " };
        l.iter().for_each(|l| out.push_str(&format!("{ind}{}\n", l.replace('\0', &name))));
    }
    Ok(out)
}

pub fn is_lock(text: &str) -> bool {
    text.lines().find(|l| !l.starts_with("--")).is_some_and(|l| l.starts_with("shsc-lock "))
}

/// Without what the project asks for, so that it is made again, from these versions.
pub fn lock(text: &str) -> Result<Lock, String> {
    let mut l = Lock::default();
    for (n, line) in text.lines().enumerate() {
        let w: Vec<&str> = line.split_whitespace().collect();
        let [kind @ ("hackage" | "github"), name, version, rest @ ..] = &w[..] else { continue };
        let bad = || format!("{}: cannot understand this line", n + 1);
        let get = |k: &str| rest.iter().find_map(|r| r.strip_prefix(k)?.strip_prefix('=')).ok_or_else(bad);
        let hash = |k: &str| get(k).and_then(|h| if h.len() == 64 && h.bytes().all(|c| c.is_ascii_hexdigit()) { Ok(h.to_string()) } else { Err(bad()) });
        let from = if *kind == "hackage" {
            From::Hackage { archive: hash("archive")?, cabal: hash("cabal")?, revision: get("revision")?.parse().map_err(|_| bad())? }
        } else {
            let (repo, _) = Repo::parse(get("repo")?).map_err(|_| bad())?;
            let commit = Some(get("commit")?).filter(|c| is_commit(c)).ok_or_else(bad)?;
            From::Github { repo, at: get("at")?.into(), commit: commit.into(), tree: hash("tree")? }
        };
        let flags = get("flags").unwrap_or("").split(',').filter(|f| f.len() > 1).map(|f| (f[1..].to_string(), f.starts_with('+'))).collect();
        let version = Version::parse(version).filter(|_| package_name(name)).ok_or_else(bad)?;
        l.packages.push(Locked { name: name.to_string(), version, from, flags, deps: vec![] });
    }
    Ok(l)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn converts() {
        let old = "-- my project\nname demo\nmain app/X.hs\nversion 1.10\nsource src\n\n-- for lists\nrequire split ^>=0.2 -- why\nrequire a >=1 && <2\nrequire github.com/a/b v1\nflag split +x -y\n-- end\n";
        let new = "# my project\nname: demo\nversion: \"1.10\"\n\nsource:\n  - src\n\nbins:\n  - name: demo\n    main: app/X.hs\n\ndependencies:\n  # for lists\n  split: ^>=0.2 # why\n  a: \">=1 && <2\"\n  github.com/a/b: v1\n\nflags:\n  split: {x: true, \"y\": false}\n\n# end\n";
        assert_eq!(manifest(old).unwrap(), new);
        let m = crate::manifest::Manifest::parse(Path::new("/p"), yaml(new).unwrap()).unwrap();
        assert_eq!((m.requires.len(), m.version.as_str(), m.flags["split"]["y"]), (3, "1.10", false));
        let h = "a".repeat(64);
        let l = Lock::parse(&format!("-- Written by shsc.\nshsc-lock 1\nfor x\nhackage split 0.2 archive={h} cabal={h} revision=0 tree={h} flags=+x,-y\n")).unwrap();
        assert_eq!((l.packages.len(), l.packages[0].flags["y"], l.fits(&m).is_err()), (1, false, true));
        assert!(Lock::parse("shsc-lock 1\nhackage split 0.2 archive=../../x cabal=x revision=0 tree=x").is_err());
    }

    const OLD: &str = r#"# my project
# with two lines
name: hello   # the name
version: 1.10

# extensions: [LambdaCase]   # on in every module
source: [src, lib]
cpp-options:
  - -DA=1   # why
  # and
  - -DB="x"

bins:                        # the programs
  - name: server
    main: app/Server.hs
  # the other
  - {name: cli, main: app/Cli.hs, extensions: [GADTs]}
  # - name: tool
  #   main: app/Tool.hs

dependencies:                # `shsc install split` adds a package
  # for lists
  split: ^>=0.2.5            # why
  random: ">=1.2 && <1.4"
  github.com/user/repo: v1.2
  core: {path: ../core}
  # aeson: "*"
allow-newer: true
index-state: 2018-05-01  # then

# flags:                     # cabal flags of packages
#   hashable: {random-initial-seed: true}
flags:
  split: {fast: true}
  b:
    x: false # no x

c-libs:
  mine:                          # not looked for
    cflags: -I/opt/mine/include
    # here
    libs: -L/opt/mine/lib -lmine
  sqlite3: ">=3.40"
  github.com/raysan5/raylib:
    ref: "5.5"
    cmake: {PLATFORM: Desktop}

profiles:
  dev:                       # quick to compile
    optimize: false
  release: {optimize: true}  # slow
# end
"#;
    const NEW: &str = r#"# my project
# with two lines
name = "hello" # the name
version = "1.10"

# extensions = ["LambdaCase"] # on in every module
source = ["src", "lib"]
cpp-options = [
  "-DA=1",  # why
  # and
  '-DB="x"',
]
allow-newer = true
index-state = 2018-05-01 # then

[[bins]]                     # the programs
name = "server"
main = "app/Server.hs"

# the other
[[bins]]
name = "cli"
main = "app/Cli.hs"
extensions = ["GADTs"]

# [[bins]]
# name = "tool"
# main = "app/Tool.hs"

[dependencies]               # `shsc install split` adds a package
# for lists
split = "^>=0.2.5"           # why
random = ">=1.2 && <1.4"
"github.com/user/repo" = "v1.2"
core = {path = "../core"}
# aeson = "*"

# [flags]                    # cabal flags of packages
# hashable = {random-initial-seed = true}
[flags]
split = {fast = true}
b = {x = false} # no x

[c-libs]
sqlite3 = ">=3.40"

[c-libs.mine]                    # not looked for
cflags = "-I/opt/mine/include"
# here
libs = "-L/opt/mine/lib -lmine"

[c-libs."github.com/raysan5/raylib"]
ref = "5.5"
cmake = {PLATFORM = "Desktop"}

[profiles.dev]               # quick to compile
optimize = false

[profiles.release]           # slow
optimize = true
# end
"#;

    #[test]
    fn yaml_to_toml() {
        let new = yaml(OLD).unwrap();
        assert_eq!(new, NEW, "{new}");
        let of = |n: Node| format!("{:?}", crate::manifest::Manifest::of(Path::new("/p"), &n).unwrap()).replace("raylib", "");
        let count = |s: &str| s.matches("CLib {").count();
        let (a, b) = (of(yaml::parse(OLD).unwrap()), of(toml::parse(NEW).unwrap()));
        // C libraries can change places.
        assert_eq!((a.len(), count(&a)), (b.len(), 3));
        for t in ["name: a", "name: a\ndependencies:\nflags: {}\nextensions:\n", "name: a\nprofiles:\n# x\n", "# only\nname: a # b\n#c", "name: 'a' # it's\nbins: []\nc-libs:\n  x: {sources: [a.c, b.c]} # d\n"] {
            let (t, new) = (yaml::parse(t).unwrap(), yaml(t).unwrap());
            assert_eq!(of(t), of(toml::parse(&new).unwrap()), "{new}");
        }
    }
}
