//! C libraries that a project links with: `c-libs` in `shsc.yaml`, and what
//! they mean to the C compiler on this machine.
//!
//! Only the project's own file counts. A package can say which libraries it needs,
//! but its flags never reach a compiler or linker. Names and flags are arguments
//! of processes, no shell sees them, and flags that could load code into the
//! compiler or write files are refused, because an editor uses them as well.
use std::path::Path;
use std::process::Command;

#[derive(Clone, Debug, Default, PartialEq)]
pub struct CLib {
    pub name: String,
    /// Given by hand. Without either, the library is looked for.
    pub cflags: Vec<String>,
    pub libs: Vec<String>,
}

/// What the compiler and the linker need.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Found {
    pub cflags: Vec<String>,
    pub libs: Vec<String>,
    pub how: String,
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
const TAKES: [&str; 11] = ["-I", "-D", "-U", "-L", "-l", "-F", "-isystem", "-iquote", "-idirafter", "-include", "-framework"];

fn harmless(w: &str, linking: bool) -> bool {
    let starts = |l: &[&str]| l.iter().any(|p| w.starts_with(p));
    if linking {
        let file = |e: &str| w.ends_with(e) || w.contains(&format!("{e}."));
        return starts(&["-L", "-l", "-F", "-pthread", "-framework"]) || linker(w) || !w.starts_with(['-', '@']) && (w.ends_with(".a") || w.ends_with(".o") || w.ends_with(".dylib") || file(".so"));
    }
    let f = w.starts_with("-f") && !starts(&["-fplugin", "-fpass-plugin", "-fuse-ld", "-fcrash", "-fmodule", "-fprofile", "-fsave", "-foptimization-record-file", "-fdiagnostics"]);
    f || starts(&["-I", "-D", "-U", "-F", "-isystem", "-iquote", "-idirafter", "-include", "-std=", "-pthread", "-m", "-W"]) && !starts(&["-Wl,", "-Wa,", "-Wp,", "-mllvm", "-mlink"])
}

/// Settings of the linker that only say how to use the libraries.
fn linker(w: &str) -> bool {
    let Some(w) = w.strip_prefix("-Wl,") else { return false };
    let mut l = w.split(',');
    while let Some(o) = l.next() {
        let ok = match o {
            "-rpath" | "-rpath-link" | "-z" | "-framework" => l.next().is_some_and(|v| !v.starts_with('-')),
            "--as-needed" | "--no-as-needed" | "--start-group" | "--end-group" | "--whole-archive" | "--no-whole-archive" | "-Bstatic" | "-Bdynamic" | "--enable-new-dtags" | "-search_paths_first" | "-headerpad_max_install_names" => true,
            o => o.starts_with("-rpath="),
        };
        if !ok {
            return false;
        }
    }
    true
}

/// Checks flags, and joins those that go together into one word where C
/// compilers allow it.
pub fn check(flags: &[String], linking: bool) -> Result<(), String> {
    let mut it = flags.iter();
    while let Some(w) = it.next() {
        if !harmless(w, linking) {
            let what = if linking { "--libs" } else { "--cflags" };
            return Err(format!("the flag `{w}' is not accepted in {what}"));
        }
        if TAKES.contains(&w.as_str()) && it.next().is_none() {
            return Err(format!("`{w}' needs a value"));
        }
    }
    Ok(())
}

impl CLib {
    pub fn check(&self) -> Result<(), String> {
        if !valid_name(&self.name) {
            return Err(format!("`{}' cannot be the name of a C library", self.name));
        }
        check(&self.cflags, false)?;
        check(&self.libs, true)
    }
    /// Finds the library: as given, with pkg-config, or as `-lNAME`. Paths that
    /// were given are relative to the project in `dir`.
    pub fn find(&self, dir: &Path) -> Result<Found, String> {
        if !self.cflags.is_empty() || !self.libs.is_empty() {
            let f = |l: &[String]| absolute(l, dir);
            return Ok(Found { cflags: f(&self.cflags), libs: f(&self.libs), how: "flags given by hand".into() });
        }
        let name = &self.name;
        pkg_config(name).or_else(|| probe(name)).ok_or_else(|| format!("Could not find C library '{name}' via pkg-config or -l{name}"))
    }
}

fn absolute(l: &[String], dir: &Path) -> Vec<String> {
    let mut path = false;
    let one = |w: &String| {
        let join = |p: &str| dir.join(p).display().to_string();
        if std::mem::take(&mut path) || !w.starts_with('-') {
            // The word after `-framework` or `-l` is no path.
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
        let name = out.last().is_some_and(|p| ["-framework", "-l", "-D", "-U"].contains(&p.as_str()));
        out.push(if name { w.clone() } else { one(w) });
    }
    out
}

/// Flags of all libraries together, for one compiler call.
pub fn find_all(l: &[CLib], dir: &Path) -> Result<Found, String> {
    let mut all = Found::default();
    for f in l {
        let f = f.find(dir)?;
        all.cflags.extend(f.cflags);
        all.libs.extend(f.libs);
    }
    Ok(all)
}

fn pkg_config(name: &str) -> Option<Found> {
    let ask = |what: &str, linking: bool| -> Option<Vec<String>> {
        let o = Command::new("pkg-config").args([what, name]).output().ok()?;
        if !o.status.success() {
            return None;
        }
        // Leave out what has no place here, such as `-R`.
        let l = words(&String::from_utf8(o.stdout).ok()?).ok()?;
        let (mut out, mut value) = (Vec::new(), false);
        for w in l {
            if std::mem::take(&mut value) || harmless(&w, linking) {
                value = !value && TAKES.contains(&w.as_str());
                out.push(w);
            }
        }
        Some(out)
    };
    Some(Found { cflags: ask("--cflags", false)?, libs: ask("--libs", true)?, how: "pkg-config".into() })
}

/// Tries to link an empty program with the library.
fn probe(name: &str) -> Option<Found> {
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
                found = Some(Found { cflags, libs, how: l.clone() });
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
    fn flags() {
        let l = words("-I/a\\ b '-DY=\"1\"' -L /l").unwrap();
        assert_eq!(l, ["-I/a b", "-DY=\"1\"", "-L", "/l"]);
        assert_eq!(words(&join(&l)).unwrap(), l);
        assert!(words("'a").is_err());
        let ok = |s: &str, linking| check(&words(s).unwrap(), linking).is_ok();
        for good in ["-I x -DA=1 -std=c11", "-include a.h -Wno-all"] {
            assert!(ok(good, false), "{good}");
        }
        for bad in ["-fplugin=e.so", "-Xclang", "@f", "-I", "-lx", "-o y"] {
            assert!(!ok(bad, false), "{bad}");
        }
        assert!(ok("-L/l -lx -Wl,-rpath,/l -framework Cocoa /l/libx.a", true));
        for bad in ["-o y", "@f", "-Wl,-plugin,e.so", "-Wl,-Map=x", "-fuse-ld=x", "-Wl,-rpath,/l,-plugin,e.so"] {
            assert!(!ok(bad, true), "{bad}");
        }
    }
}
