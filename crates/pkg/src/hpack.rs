//! Reads `package.yaml`, from which hpack makes a `.cabal` file. This makes the same
//! tree of fields and sections, without writing a file.
use crate::cabal::{Cabal, Node};
use crate::yaml::{self, at, Val};
use std::path::{Path, PathBuf};

pub const FILE: &str = "package.yaml";

type Res<T> = Result<T, String>;
type Yaml = yaml::Node;

/// Fields that mean the same in both, and whether commas stand between the values.
const FIELDS: [(&str, &str, bool); 24] = [
    ("source-dirs", "hs-source-dirs", false),
    ("default-extensions", "default-extensions", false),
    ("ghc-options", "ghc-options", false),
    ("cpp-options", "cpp-options", false),
    ("cc-options", "cc-options", false),
    ("cxx-options", "cxx-options", false),
    ("ld-options", "ld-options", false),
    ("c-sources", "c-sources", false),
    ("cxx-sources", "cxx-sources", false),
    ("asm-sources", "asm-sources", false),
    ("cmm-sources", "cmm-sources", false),
    ("extra-libraries", "extra-libraries", false),
    ("extra-lib-dirs", "extra-lib-dirs", false),
    ("include-dirs", "include-dirs", false),
    ("frameworks", "frameworks", false),
    ("pkg-config-dependencies", "pkgconfig-depends", true),
    ("system-build-tools", "build-tools", true),
    ("buildable", "buildable", false),
    ("language", "default-language", false),
    ("exposed-modules", "exposed-modules", false),
    ("other-modules", "other-modules", false),
    ("reexported-modules", "reexported-modules", true),
    ("signatures", "signatures", false),
    ("main", "main-is", false),
];

/// The package in `dir`, and what in its file this does not know.
pub fn read(dir: &Path) -> Res<(Cabal, Vec<String>)> {
    let p = dir.join(FILE);
    let text = std::fs::read(&p).map_err(|e| crate::store::io(&p, e))?;
    convert(&String::from_utf8_lossy(&text), dir).map_err(|e| format!("{}:{e}", p.display()))
}

fn convert(text: &str, dir: &Path) -> Res<(Cabal, Vec<String>)> {
    let root = yaml::parse_any(text)?;
    let mut notes = Vec::new();
    let word = |k: &str, or: &str| root.get(k).map_or(Ok(or.to_string()), |v| v.word().map(str::to_string));
    let folder = dir.file_name().map(|n| n.to_string_lossy().into_owned()).unwrap_or_default();
    let mut out = vec![
        field("name", word("name", &folder)?),
        field("version", word("version", "0.0.0")?),
        field("build-type", word("build-type", if root.get("custom-setup").is_some() { "Custom" } else { "Simple" })?),
    ];
    for k in ["synopsis", "data-dir"] {
        if let Some(s) = root.get(k) {
            out.push(field(k, s.word()?.into()));
        }
    }
    if root.get("defaults").is_some() {
        notes.push("`defaults' in package.yaml, which are in another repository".to_string());
    }
    for (name, f) in root.get("flags").map_or(Ok(&[][..]), Yaml::map)? {
        let mut body = Vec::new();
        for (k, v) in f.map()? {
            body.push(field(k.word()?, v.word().unwrap_or("").into()));
        }
        out.push(section("flag", name.word()?, body));
    }
    let common = section_body(&root, dir)?;
    let mut add = |kind: &str, name: &str, v: &Yaml| -> Res<()> {
        let mut body = common.clone();
        match &v.v {
            // Only the file with `main`.
            Val::Word(w) => body.push(field("main-is", w.clone())),
            _ => body.extend(section_body(v, dir)?),
        }
        if kind == "library" && v.get("exposed-modules").is_none() {
            let mut all = Vec::new();
            for d in [Some(&root), Some(v)].into_iter().flatten().filter_map(|n| n.get("source-dirs")) {
                for d in d.words()? {
                    let _ = crate::manifest::modules(&dir.join(d), "", &mut all);
                }
            }
            body.push(field("exposed-modules", all.join(" ")));
        }
        out.push(section(kind, name, body));
        Ok(())
    };
    if let Some(l) = root.get("library") {
        add("library", "", l)?;
    }
    if let Some(e) = root.get("executable") {
        add("executable", &word("name", &folder)?, e)?;
    }
    for (key, kind) in [("internal-libraries", "library"), ("executables", "executable"), ("tests", "test-suite"), ("benchmarks", "benchmark")] {
        for (name, v) in root.get(key).map_or(Ok(&[][..]), Yaml::map)? {
            add(kind, name.word()?, v)?;
        }
    }
    Ok((Cabal::from_nodes(out)?, notes))
}

fn field(name: &str, value: String) -> Node {
    Node::Field { name: name.to_ascii_lowercase(), value }
}
fn section(kind: &str, arg: &str, body: Vec<Node>) -> Node {
    Node::Section { kind: kind.into(), arg: arg.into(), body }
}

fn section_body(n: &Yaml, dir: &Path) -> Res<Vec<Node>> {
    let mut out = Vec::new();
    for (k, v) in n.map()? {
        let key = k.word()?;
        match key {
            "dependencies" => out.push(field("build-depends", deps(v)?.join(", "))),
            "build-tools" => out.push(field("build-tool-depends", deps(v)?.join(", "))),
            "when" => {
                let l = if let Val::List(l) = &v.v { &l[..] } else { std::slice::from_ref(v) };
                for w in l {
                    let Some(c) = w.get("condition") else { return at(w.line, "`when' without a `condition'") };
                    let c = c.word()?.to_string();
                    match (w.get("then"), w.get("else")) {
                        (None, None) => out.push(section("if", &c, section_body(w, dir)?)),
                        (a, b) => {
                            for (kind, b) in [("if", a), ("else", b)] {
                                out.push(section(kind, if kind == "if" { &c } else { "" }, b.map_or(Ok(vec![]), |b| section_body(b, dir))?));
                            }
                        }
                    }
                }
            }
            _ => {
                let Some((_, to, commas)) = FIELDS.iter().find(|f| f.0 == key) else { continue };
                let mut l: Vec<String> = v.words()?.into_iter().map(str::to_string).collect();
                if key.ends_with("-sources") {
                    l = l.iter().flat_map(|p| if p.contains('*') { glob(dir, p) } else { vec![p.clone()] }).collect();
                }
                out.push(field(to, l.join(if *commas { ", " } else { " " })));
            }
        }
    }
    Ok(out)
}

/// Dependencies are `NAME RANGE`, or maps from names to ranges or more.
fn deps(n: &Yaml) -> Res<Vec<String>> {
    let entry = |name: &str, v: Option<&Yaml>| match v.map(Yaml::word) {
        // A version alone means exactly that one.
        Some(Ok(r)) if r.starts_with(|c: char| c.is_ascii_digit()) => format!("{name} =={r}"),
        Some(Ok(r)) => format!("{name} {r}"),
        _ => name.to_string(),
    };
    let one = |k: &Yaml, v: &Yaml| -> Res<String> { Ok(entry(k.word()?, if v.map().is_ok() { v.get("version") } else { Some(v) })) };
    Ok(match &n.v {
        Val::Word(w) => vec![w.clone()],
        Val::Map(l) => l.iter().map(|(k, v)| one(k, v)).collect::<Res<_>>()?,
        Val::Empty | Val::Bool(_) | Val::Other(_) => vec![],
        Val::List(l) => {
            let mut out = Vec::new();
            for d in l {
                match (&d.v, d.get("name")) {
                    (Val::Word(w), _) => out.push(w.clone()),
                    (_, Some(name)) => out.push(entry(name.word()?, d.get("version"))),
                    _ => out.extend(d.map()?.iter().map(|(k, v)| one(k, v)).collect::<Res<Vec<_>>>()?),
                }
            }
            out
        }
    })
}

/// The files and folders under `dir` that a pattern with `*` and `**` means, sorted.
pub fn glob(dir: &Path, pattern: &str) -> Vec<String> {
    fn fits(p: &[u8], s: &[u8]) -> bool {
        match (p.first(), s.first()) {
            (None, None) => true,
            (Some(b'*'), _) => fits(&p[1..], s) || !s.is_empty() && fits(p, &s[1..]),
            (Some(a), Some(b)) => a == b && fits(&p[1..], &s[1..]),
            _ => false,
        }
    }
    fn go(at: PathBuf, shown: String, parts: &[&str], depth: u32, out: &mut Vec<String>) {
        let Some((p, rest)) = parts.split_first() else { return out.push(shown) };
        let with = |n: &str| if shown.is_empty() { n.to_string() } else { format!("{shown}/{n}") };
        if *p == ".." || !p.contains('*') {
            if at.join(p).exists() {
                go(at.join(p), with(p), rest, depth, out);
            }
            return;
        }
        if *p == "**" {
            go(at.clone(), shown.clone(), rest, depth, out);
        }
        for e in std::fs::read_dir(&at).into_iter().flatten().flatten() {
            let n = e.file_name().to_string_lossy().into_owned();
            // Links could lead in circles.
            let real_dir = e.file_type().is_ok_and(|t| t.is_dir());
            if n.starts_with('.') || depth > 20 {
                continue;
            }
            if *p == "**" {
                if real_dir {
                    go(at.join(&n), with(&n), parts, depth + 1, out);
                }
            } else if fits(p.as_bytes(), n.as_bytes()) {
                go(at.join(&n), with(&n), rest, depth + 1, out);
            }
        }
    }
    let parts: Vec<&str> = pattern.split('/').filter(|p| !p.is_empty() && *p != ".").collect();
    let mut out = Vec::new();
    go(dir.into(), String::new(), &parts, 0, &mut out);
    out.sort();
    out.dedup();
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::cabal::Env;

    #[test]
    fn converts() {
        let src = "name: demo\nversion: 1.2\ndescription: |\n  Long\n  text\ndependencies:\n- base >= 4.7 && < 5\n- name: text\n  version: 1.2\n- containers: \">=0.6\"\n_common: &c\n  ghc-options: [-Wall, -threaded]\ndefault-extensions: LambdaCase\nflags:\n  fast:\n    manual: true\n    default: false\nwhen:\n- condition: flag(fast)\n  then:\n    cpp-options: -DFAST\n  else:\n    cpp-options: -DSLOW\nlibrary:\n  source-dirs: src\nexecutables:\n  one: One.hs\n  two:\n    <<: *c\n    main: Main.hs\n    source-dirs: app\n    dependencies: {demo: }\ntests:\n  spec: {main: Spec.hs}\n";
        let (c, notes) = convert(src, Path::new("/nowhere")).unwrap();
        assert!(notes.is_empty() && c.name == "demo" && c.flags[0].manual);
        let flags = [("fast".to_string(), false)].into();
        let l = c.libs[0].component(&Env { flags: &flags }).unwrap();
        assert_eq!((l.source_dirs, l.cpp_options, l.extensions), (vec!["src".into()], vec!["-DSLOW".into()], vec!["LambdaCase".into()]));
        assert_eq!(l.deps.iter().map(|d| format!("{} {}", d.name, d.range)).collect::<Vec<_>>(), ["base >=4.7 && <5", "text ==1.2", "containers >=0.6"]);
        let two = c.exes[1].component(&Env { flags: &flags }).unwrap();
        assert_eq!((two.main.as_str(), two.ghc_options.len(), two.deps.len()), ("Main.hs", 2, 4));
        assert_eq!(c.exes[0].component(&Env { flags: &flags }).unwrap().main, "One.hs");
        assert_eq!(c.others, [("test-suite".into(), "spec".into())]);
    }

    #[test]
    fn globs() {
        let dir = crate::store::temp(&std::env::temp_dir(), "glob");
        for f in ["a/x.c", "a/y.h", "a/b/z.c", "c/p.cabal", "d/q.cabal"] {
            std::fs::create_dir_all(dir.join(f).parent().unwrap()).unwrap();
            std::fs::write(dir.join(f), "").unwrap();
        }
        assert_eq!(glob(&dir, "a/*.c"), ["a/x.c"]);
        assert_eq!(glob(&dir, "./a/**/*.c"), ["a/b/z.c", "a/x.c"]);
        assert_eq!(glob(&dir, "*/*.cabal"), ["c/p.cabal", "d/q.cabal"]);
        std::fs::remove_dir_all(&dir).unwrap();
    }
}
