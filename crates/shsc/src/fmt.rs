//! `shsc fmt`: rewrites Haskell files in the standard style.
use std::io::Read;
use std::path::{Path, PathBuf};
use syntax::{colour, fmt};

pub const USAGE: &str = "
style: shsc fmt [PATH]...               put files, or all below a folder, in the standard style
       shsc fmt --check [PATH]...       change nothing; fail and list files not in the style
       shsc fmt -                       from standard input to standard output";

type Res<T> = Result<T, String>;

pub fn command(args: &[&str]) -> Option<Res<()>> {
    match args {
        ["fmt", "-"] => Some(pipe()),
        ["fmt", rest @ ..] => {
            let check = rest.contains(&"--check");
            let paths: Vec<&str> = rest.iter().copied().filter(|a| *a != "--check").collect();
            if let Some(a) = paths.iter().find(|a| a.starts_with('-')) {
                return Some(Err(format!("unknown option `{a}'")));
            }
            Some(files(check, if paths.is_empty() { &["."] } else { &paths }))
        }
        _ => None,
    }
}

fn pipe() -> Res<()> {
    let mut src = String::new();
    std::io::stdin().read_to_string(&mut src).map_err(|e| e.to_string())?;
    print!("{}", fmt::format(&src).map_err(|e| e.render("<stdin>", &src))?);
    Ok(())
}

/// The `.hs` files at `path`. Hidden folders and build output are passed over.
pub fn sources(path: &Path, out: &mut Vec<PathBuf>) -> Res<()> {
    let bad = |e: std::io::Error| format!("{}: {e}", path.display());
    if !path.is_dir() {
        std::fs::metadata(path).map_err(bad)?;
        out.push(path.to_path_buf());
        return Ok(());
    }
    let mut l = std::fs::read_dir(path).map_err(bad)?.collect::<Result<Vec<_>, _>>().map_err(bad)?;
    l.sort_by_key(|e| e.file_name());
    for e in l {
        let (p, name) = (e.path(), e.file_name());
        let hidden = name.to_string_lossy().starts_with('.');
        // Links are not followed, so nothing outside is changed by surprise.
        let kind = e.file_type().map_err(bad)?;
        if kind.is_dir() && !hidden && name != "dist-newstyle" && name != "target" {
            sources(&p, out)?;
        } else if kind.is_file() && !hidden && p.extension().is_some_and(|x| x == "hs") {
            out.push(p);
        }
    }
    Ok(())
}

fn files(check: bool, paths: &[&str]) -> Res<()> {
    let mut all = Vec::new();
    for p in paths {
        sources(Path::new(p), &mut all)?;
    }
    let (mut changed, mut failed) = (0, 0);
    for f in &all {
        let name = f.strip_prefix("./").unwrap_or(f).display().to_string();
        match one(f, &name, check) {
            Ok(false) => {}
            Ok(true) => {
                changed += 1;
                println!("{name}");
            }
            Err(e) => {
                failed += 1;
                eprintln!("{}", if colour::wanted(&std::io::stderr()) { colour::paint_errors(&e) } else { e });
            }
        }
    }
    let count = |n: usize| format!("{n} file{}", if n == 1 { "" } else { "s" });
    match (failed, check && changed > 0) {
        (0, false) => Ok(()),
        (0, true) => Err(format!("{} not in the standard style; `shsc fmt' changes that", count(changed))),
        _ => Err(format!("{} left as they were", count(failed))),
    }
}

/// Whether the file was, or with `check` would be, changed.
fn one(f: &Path, name: &str, check: bool) -> Res<bool> {
    let io = |e: std::io::Error| format!("{name}: error: {e}");
    let src = std::fs::read_to_string(f).map_err(io)?;
    let out = fmt::format(&src).map_err(|e| match e.span.hi {
        0 => format!("{name}: error: {}", e.msg),
        _ => e.show(name, &src),
    })?;
    if out == src {
        return Ok(false);
    }
    if !check {
        write_file(f, &out).map_err(io)?;
    }
    Ok(true)
}

/// Replaces the text of a file. A full disk or a crash must not leave half of it, so the
/// new text goes next to the old one first. A linked file is written through the link.
pub fn write_file(f: &Path, text: &str) -> std::io::Result<()> {
    let real = f.canonicalize()?;
    let tmp = real.with_extension(format!("hs.{}.tmp", std::process::id()));
    let mode = std::fs::metadata(&real)?.permissions();
    let done = std::fs::write(&tmp, text).and_then(|_| std::fs::set_permissions(&tmp, mode)).and_then(|_| std::fs::rename(&tmp, &real));
    if done.is_err() {
        let _ = std::fs::remove_file(&tmp);
    }
    done
}
