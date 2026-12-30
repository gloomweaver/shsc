//! `shsc init`: a project that builds and runs at once. Around Haskell files that are
//! there already, only `shsc.toml` and `.gitignore` are new. Nothing is overwritten.
use pkg::project::{self, Bin, Manifest};
use pkg::{import, store::io, toml::{self, key, quote}};
use std::io::Write;
use std::path::{Path, PathBuf};

type Res<T> = Result<T, String>;

const MAIN: &str = "module Main (main) where\n\nmain :: IO ()\nmain = putStrLn \"Hello, world!\"\n";

/// Where programs are looked for, and modules.
const PROGRAMS: [&str; 4] = [".", "app", "exe", "src"];
const MODULES: [&str; 5] = ["src", "lib", "app", "exe", "."];

pub fn command(folder: Option<&str>) -> Res<()> {
    match folder {
        Some("") => return Err("write the name of the new project".into()),
        Some(f) if f.starts_with('-') => return Err(format!("unknown option `{f}'")),
        _ => {}
    }
    let dir = Path::new(folder.unwrap_or("."));
    // Without a needless `./' in front.
    let shown: PathBuf = dir.components().filter(|c| *c != std::path::Component::CurDir).collect();
    std::fs::create_dir_all(dir).map_err(|e| io(dir, e))?;
    let cd = match shown.to_string_lossy() {
        p if p.is_empty() => String::new(),
        p => format!("cd {} && ", front::load::quoted(&p)),
    };
    if vacant(dir)? {
        if let Some(p) = import::read(dir)? {
            return crate::import::finish(dir, &shown, p);
        }
    }
    let made = make(dir, true)?;
    made.files.iter().for_each(|f| eprintln!("Made {}", shown.join(f).display()));
    match &made.bins[..] {
        [] => eprintln!("There is no program among the files here, so add one to `bins' in {} to run it", project::FILE),
        [_] => eprintln!("Next: {cd}shsc run"),
        [(b, _), ..] => eprintln!("Next: {cd}shsc run --bin {b}"),
    }
    Ok(())
}

#[derive(Default)]
pub struct Made {
    files: Vec<&'static str>,
    /// Names and files of the programs.
    bins: Vec<(String, String)>,
}

/// Is there no `shsc.toml` yet? One of the old files has to become it first.
fn vacant(dir: &Path) -> Res<bool> {
    let none = dir.join(project::FILE).symlink_metadata().is_err();
    if let Some(f) = [pkg::old::YAML, pkg::old::MOD].iter().find(|f| none && dir.join(f).exists()) {
        return Err(format!("there is a {f} here; `shsc install' makes a {} from it", project::FILE));
    }
    Ok(none)
}

/// Writes the files of a project. Without `whole`, only `shsc.toml`.
pub fn make(dir: &Path, whole: bool) -> Res<Made> {
    let dir = &std::fs::canonicalize(dir).map_err(|e| io(dir, e))?;
    let has = |f: &str| dir.join(f).symlink_metadata().is_ok();
    if !vacant(dir)? {
        return Err(format!("{} exists already", dir.join(project::FILE).display()));
    }
    let name = package(&dir.file_name().map(|n| n.to_string_lossy().into_owned()).unwrap_or_default());
    let mut made = Made::default();
    let mut sources: Vec<&str> = Vec::new();
    for d in PROGRAMS {
        for f in haskell(&dir.join(d)).iter().filter(|f| is_program(f)) {
            let (file, stem) = (f.file_name().unwrap().to_string_lossy(), f.file_stem().unwrap().to_string_lossy());
            let first = made.bins.is_empty();
            let bin = match &*stem {
                "Main" if first => name.clone(),
                "Main" => format!("{name}-{}", if d == "." { "main" } else { d }),
                s => s.chars().map(|c| if c.is_ascii_alphanumeric() || "-_".contains(c) { c } else { '-' }).collect(),
            };
            let bin = free(dir, &made.bins, bin);
            made.bins.push((bin, if d == "." { file.into() } else { format!("{d}/{file}") }));
        }
    }
    sources.extend(MODULES.iter().filter(|d| has_modules(&dir.join(d), 0)));
    let new = whole && made.bins.is_empty() && sources.is_empty();
    if new {
        made.bins.push((free(dir, &[], name.clone()), "src/Main.hs".into()));
        std::fs::create_dir_all(dir.join("src")).map_err(|e| io(&dir.join("src"), e))?;
        write(&dir.join("src/Main.hs"), MAIN)?;
        made.files.push("src/Main.hs");
    }
    if whole && !has(".gitignore") && !made.bins.is_empty() {
        let l: String = made.bins.iter().map(|(b, _)| format!("/{b}\n")).collect();
        write(&dir.join(".gitignore"), &format!("# Programs, from `shsc build'\n{l}"))?;
        made.files.push(".gitignore");
    }
    let bins = made.bins.iter().map(|(b, f)| Bin { name: b.clone(), main: f.into(), ..Bin::default() }).collect();
    let m = Manifest { name, version: "0.1.0".into(), sources: sources.iter().map(|s| s.to_string()).collect(), bins, ..Manifest::default() };
    write(&dir.join(project::FILE), &manifest(&m))?;
    made.files.insert(0, project::FILE);
    Ok(made)
}

pub fn write(p: &Path, text: &str) -> Res<()> {
    let f = std::fs::OpenOptions::new().write(true).create_new(true).open(p);
    f.and_then(|mut f| f.write_all(text.as_bytes())).map_err(|e| io(p, e))
}

/// The name of a folder as that of a package.
fn package(folder: &str) -> String {
    let t: String = folder.chars().map(|c| if c.is_ascii_alphanumeric() { c } else { '-' }).collect();
    let mut out = String::new();
    // Words of only digits are not allowed, so they join the word before.
    for w in t.split('-').filter(|w| !w.is_empty()) {
        if w.bytes().any(|c| c.is_ascii_alphabetic()) && !out.is_empty() {
            out.push('-');
        }
        out.push_str(w);
    }
    if project::package_name(&out) { out } else { "main".into() }
}

/// `shsc build` writes a program next to `shsc.toml`, so no folder can have its name.
pub fn free(dir: &Path, bins: &[(String, String)], name: String) -> String {
    let mut n = name.trim_start_matches(['-', '_']).to_string();
    if n.is_empty() {
        n = "main".into();
    }
    while n.eq_ignore_ascii_case("src") || dir.join(&n).is_dir() || bins.iter().any(|b| b.0.eq_ignore_ascii_case(&n)) {
        n.push_str("-bin");
    }
    n
}

fn haskell(dir: &Path) -> Vec<PathBuf> {
    let files = std::fs::read_dir(dir).into_iter().flatten().flatten().map(|e| e.path());
    let mut l: Vec<PathBuf> = files.filter(|p| p.extension().is_some_and(|e| e == "hs" || e == "lhs") && p.is_file()).collect();
    // `Main.hs` gets the name of the project.
    l.sort_by_key(|p| (p.file_stem().is_none_or(|s| s != "Main"), p.clone()));
    l
}

fn is_program(p: &Path) -> bool {
    match p.file_stem().and_then(|s| s.to_str()) {
        Some("Main") => return true,
        // Of cabal.
        Some("Setup") | None => return false,
        _ => {}
    }
    let text = std::fs::read(p).unwrap_or_default();
    let text = String::from_utf8_lossy(&text);
    let mut lines = text.lines().map(|l| l.strip_prefix("> ").unwrap_or(l));
    let word = |l: &str| l.split(|c: char| !c.is_alphanumeric() && !"_'.".contains(c)).next() == Some("main");
    match lines.clone().find_map(|l| l.strip_prefix("module ")) {
        Some(m) => m.trim_start().split(|c: char| !c.is_alphanumeric() && c != '.').next() == Some("Main"),
        None => lines.any(word),
    }
}

/// Whether there are modules to import in a source folder.
fn has_modules(dir: &Path, depth: u32) -> bool {
    let upper = |p: &Path| p.file_name().is_some_and(|n| n.to_string_lossy().starts_with(char::is_uppercase));
    haskell(dir).iter().any(|f| upper(f) && f.file_stem().is_some_and(|s| s != "Setup") && !is_program(f))
        || depth < 3 && std::fs::read_dir(dir).into_iter().flatten().flatten().map(|e| e.path()).any(|p| upper(&p) && p.is_dir() && has_modules(&p, depth + 1))
}

/// Words as a list, over several lines if it is long.
fn list(name: &str, l: &[String]) -> String {
    let one = format!("{name} = [{}]\n", l.iter().map(|w| quote(w)).collect::<Vec<_>>().join(", "));
    if one.len() <= 100 {
        return one;
    }
    format!("{name} = [\n{}]\n", l.iter().map(|w| format!("  {},\n", quote(w))).collect::<String>())
}

/// The text of `shsc.toml`. What is commented out would be right without the `#`.
pub fn manifest(m: &Manifest) -> String {
    let source = match &m.sources[..] {
        [] => "source = \"src\"".into(),
        [one] => format!("source = {}", quote(one)),
        l => list("source", l).trim_end().to_string(),
    };
    let mut out = format!(
        "# All settings: https://github.com/gloomweaver/shsc/blob/main/docs/packages.md\nname = {}\nversion = {}\n{source:<28} # the folder with modules, or a list\n",
        quote(&m.name),
        quote(&m.version)
    );
    match &m.extensions[..] {
        [] => out += "# extensions = [\"LambdaCase\"] # on in every module\n",
        l => out += &list("extensions", l),
    }
    for (name, l) in [("cpp-options", &m.cpp_options), ("include-dirs", &m.include_dirs)] {
        if !l.is_empty() {
            out += &list(name, l);
        }
    }
    if !m.data_dir.is_empty() {
        out += &format!("data-dir = {}\n", quote(&m.data_dir));
    }
    out += &format!("{:<28} # the oldest shsc that will do\n", format!("# shsc-version = {}", quote(project::SHSC)));
    // Before the first table, or they would belong to that.
    if !m.newer.0.is_empty() {
        out += &format!("\n# Packages whose upper bounds do not count, or PACKAGE:DEPENDENCY\n{}", list("allow-newer", &m.newer.0));
    }
    if let Some(s) = &m.state {
        out += &format!("\nindex-state = {}     # only versions that were on Hackage then; without it, the newest\n", toml::date(&s.to_string()));
    }
    let program = |b: &Bin| format!("name = {}\nmain = {}\n", quote(&b.name), quote(&b.main.to_string_lossy()));
    let example = |name: &str, main: &str| program(&Bin { name: name.into(), main: main.into(), ..Bin::default() }).lines().map(|l| format!("# {l}\n")).collect::<String>();
    match &m.bins[..] {
        [] => out += &format!("\n# [[bins]]                   # a program\n{}", example(&m.name, "src/Main.hs")),
        l => {
            for (i, b) in l.iter().enumerate() {
                out += if i == 0 { "\n[[bins]]                     # a program; with several, `shsc run --bin NAME`\n" } else { "\n[[bins]]\n" };
                out += &program(b);
                if !b.sources.is_empty() {
                    out += &list("source", &b.sources);
                }
                if let Some(e) = &b.extensions {
                    out += &list("extensions", e);
                }
            }
            out += &format!("\n# [[bins]]\n{}", example("tool", "app/Tool.hs"));
        }
    }
    out += "\n[dependencies]               # `shsc install split` adds a package\n";
    for r in &m.requires {
        let (k, v) = r.entry();
        out += &format!("{} = {v}\n", key(&k));
    }
    if m.requires.is_empty() {
        out += "# split = \"^>=0.2.5\"\n# \"github.com/user/repo\" = \"v1.2\"\n";
    }
    if m.flags.is_empty() {
        out += "\n# [flags]                    # cabal flags of packages\n# hashable = {random-initial-seed = true}\n";
    } else {
        out += "\n[flags]                      # cabal flags of packages\n";
        for (p, fs) in &m.flags {
            let l: Vec<String> = fs.iter().map(|(f, on)| format!("{} = {on}", key(f))).collect();
            out += &format!("{} = {{{}}}\n", key(p), l.join(", "));
        }
    }
    out += "\n[c-libs]                     # `shsc link sqlite3` adds a C library\n";
    for l in &m.links {
        let (k, v) = project::library_entry(l);
        out += &format!("{} = {v}\n", key(&k));
    }
    if m.links.is_empty() {
        out += "# sqlite3 = \">=3.40\"\n";
    }
    out + "
[profiles.dev]               # quick to compile
optimize = false

[profiles.release]           # with --release; needs clang
optimize = true
"
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn names() {
        for (folder, name) in [("hello", "hello"), ("my_app", "my-app"), ("haskell-2.0", "haskell20"), ("2024", "main"), ("é", "main"), ("", "main")] {
            assert_eq!(package(folder), name);
        }
    }

    #[test]
    fn text() {
        let bin = |n: &str, f: &str| Bin { name: n.into(), main: f.into(), ..Bin::default() };
        for bins in [vec![], vec![bin("a", "a b.hs"), bin("true", "app/Main.hs")]] {
            for sources in [&[][..], &["src".to_string(), ".".into()]] {
                let t = manifest(&Manifest { name: "true".into(), version: "1.10".into(), sources: sources.to_vec(), bins: bins.clone(), ..Manifest::default() });
                let m = Manifest::parse(Path::new("/p"), t.clone()).unwrap();
                assert_eq!((m.name.as_str(), m.optimize(false), m.optimize(true)), ("true", false, true));
                assert!(m.requires.is_empty() && m.links.is_empty());
                assert_eq!(m.sources, if sources.is_empty() { vec!["src".to_string()] } else { sources.to_vec() });
                // The examples in comments are right.
                // Those start their line; what is behind a setting explains it.
                let bare = |l: &str| l.strip_prefix("# ").unwrap_or(l).to_string();
                let all: String = t.lines().skip(1).map(|l| bare(l) + "\n").collect();
                let m = Manifest::parse(Path::new("/p"), all.clone()).unwrap_or_else(|e| panic!("{e}\n{all}"));
                assert_eq!((m.requires.len(), m.links.len(), m.extensions.len(), m.flags.len()), (2, 1, 1, 1));
                assert_eq!(m.bins().unwrap().len(), bins.len() + 1);
            }
        }
    }

    /// Commands put entries where the examples are, and leave those alone.
    #[test]
    fn edits() {
        use pkg::{clib::CLib, project::Require, version::Range};
        let t = manifest(&Manifest { name: "a".into(), version: "1".into(), bins: vec![Bin { name: "a".into(), main: "src/Main.hs".into(), ..Bin::default() }], ..Manifest::default() });
        let mut m = Manifest::parse(Path::new("/p"), t.clone()).unwrap();
        let split = Require::Hackage { name: "split".into(), libs: vec![String::new()], range: Range::Any };
        m.set(&split, Some(split.clone())).unwrap();
        m.set_link("m", Some(CLib { name: "m".into(), ..CLib::default() })).unwrap();
        let dir = pkg::store::temp(&std::env::temp_dir(), "init");
        std::fs::create_dir_all(&dir).unwrap();
        let text = |m: &mut Manifest| {
            m.dir = dir.clone();
            m.save().unwrap();
            std::fs::read_to_string(dir.join(project::FILE)).unwrap()
        };
        let with = text(&mut m);
        let new: Vec<&str> = with.lines().filter(|l| !t.lines().any(|x| x == *l)).collect();
        assert_eq!((new.len(), with.lines().count()), (2, t.lines().count() + 2), "{with}");
        assert!(with.contains("adds a package\nsplit = ") && with.contains("adds a C library\nm = "), "{with}");
        m.set(&split, None).unwrap();
        m.set_link("m", None).unwrap();
        assert_eq!(text(&mut m), t);
        std::fs::remove_dir_all(&dir).unwrap();
    }
}
