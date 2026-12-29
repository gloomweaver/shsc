//! `shsc lint`: reports likely mistakes, and fixes the ones that are safe to fix.
use crate::fmt::{sources, write_file};
use std::path::{Path, PathBuf};
use syntax::colour;

pub const USAGE: &str = "
       shsc lint [PATH]...              report unused, missing and needless code; fail if there is any
       shsc lint --fix [PATH]...        also change what can be changed safely";

pub fn command(args: &[&str]) -> Option<Result<(), String>> {
    let ["lint", rest @ ..] = args else { return None };
    let fix = rest.contains(&"--fix");
    let paths: Vec<&str> = rest.iter().copied().filter(|a| *a != "--fix").collect();
    if let Some(a) = paths.iter().find(|a| a.starts_with('-')) {
        return Some(Err(format!("unknown option `{a}'")));
    }
    Some(run(fix, if paths.is_empty() { &["."] } else { &paths }))
}

fn run(fix: bool, paths: &[&str]) -> Result<(), String> {
    let mut all: Vec<PathBuf> = Vec::new();
    for p in paths {
        sources(Path::new(p), &mut all)?;
    }
    let paint = colour::wanted(&std::io::stdout());
    let show = |s: String| println!("{}", if paint { colour::paint_errors(&s) } else { s });
    let mut check = lsp::Lint::new(crate::lib_dir(), crate::packages::for_editor);
    let (mut found, mut fixed, mut failed) = (0, 0, 0);
    for f in &all {
        let name = f.strip_prefix("./").unwrap_or(f).display().to_string();
        let mut told = false;
        // A fix may uncover something else; a few rounds are enough.
        for round in 0..5 {
            let (src, list) = match check.file(f) {
                Ok(r) => r,
                Err(errors) => {
                    failed += 1;
                    errors.iter().for_each(|e| show(e.clone()));
                    told = true;
                    break;
                }
            };
            if fix && round < 4 {
                let (new, n) = front::lint::apply(&src, &list);
                // Text from the preprocessor or a literate file is not what is on disk.
                let same = std::fs::read_to_string(f).is_ok_and(|t| t == src);
                if n > 0 && same && syntax::fmt::parses(&new) {
                    write_file(f, &new).map_err(|e| format!("{name}: error: {e}"))?;
                    fixed += n;
                    continue;
                }
            }
            for l in &list {
                let s = l.diag.show(&name, &src).replacen(": error: ", ": warning: ", 1);
                let (head, tail) = s.split_once('\n').map_or((s.as_str(), String::new()), |(a, b)| (a, format!("\n{b}")));
                show(format!("{head} [{}]{tail}", l.rule));
            }
            found += list.len();
            break;
        }
        let _ = told;
    }
    let s = |n: usize| if n == 1 { "" } else { "s" };
    if fixed > 0 {
        eprintln!("Fixed {fixed} place{}", s(fixed));
    }
    match (found, failed) {
        (0, 0) => Ok(()),
        (n, 0) => Err(format!("{n} warning{}", s(n))),
        (n, k) => Err(format!("{n} warning{}; {k} file{} could not be checked", s(n), s(k))),
    }
}
