use front::{hir_dump, load, rename};
use std::path::{Path, PathBuf};
use std::process::ExitCode;
use syntax::intern::Interner;
use syntax::{layout, lexer, parser};

const USAGE: &str = "usage: hs2 dump <tokens|layout|ast|hir> FILE.hs";

fn main() -> ExitCode {
    // Passes recurse over source nesting, so give them room.
    let t = std::thread::Builder::new().stack_size(1 << 30).spawn(run).unwrap();
    t.join().unwrap_or(ExitCode::from(101))
}

fn run() -> ExitCode {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let args: Vec<&str> = args.iter().map(String::as_str).collect();
    let r = match args[..] {
        ["dump", what @ ("tokens" | "layout" | "ast"), file] => dump_file(what, file),
        ["dump", what @ "hir", file] => dump_program(what, file),
        _ => {
            eprintln!("{USAGE}");
            return ExitCode::from(2);
        }
    };
    match r {
        Ok(()) => ExitCode::SUCCESS,
        Err(e) => {
            eprintln!("{e}");
            ExitCode::FAILURE
        }
    }
}

/// The bundled library: `HS2_LIB`, or `lib` in the source tree.
fn lib_dir() -> PathBuf {
    match std::env::var_os("HS2_LIB") {
        Some(p) => p.into(),
        None => Path::new(env!("CARGO_MANIFEST_DIR")).join("../../lib"),
    }
}

fn dump_file(what: &str, file: &str) -> Result<(), String> {
    let src = std::fs::read_to_string(file).map_err(|e| format!("{file}: {e}"))?;
    let mut names = Interner::new();
    let reserved = lexer::Reserved::new(&mut names);
    let mut lexed = lexer::lex(&src, &mut names, &reserved);
    match what {
        "tokens" => print!("{}", lexed.dump(&src, &names)),
        "layout" => print!("{}", layout::dump(&layout::standalone(&lexed), &lexed, &src, &names)),
        _ => {
            let a = parser::parse(&mut lexed, &mut names).map_err(|e| e.render(file, &src))?;
            print!("{}", syntax::dump::dump(&a, &names));
        }
    }
    let errs: Vec<String> = lexed.errors.iter().map(|e| e.render(file, &src)).collect();
    if errs.is_empty() { Ok(()) } else { Err(errs.join("\n")) }
}

fn dump_program(_what: &str, file: &str) -> Result<(), String> {
    let mut names = Interner::new();
    let path = Path::new(file);
    let dir = path.parent().map(Path::to_path_buf).unwrap_or_default();
    let mut l = load::Loader::new(&mut names, vec![dir, lib_dir()]);
    l.program(path)?;
    let mods = l.mods;
    let r = rename::rename(&mods, &mut names, false);
    if !r.errors.is_empty() {
        let show = |(m, d): &(front::hir::ModId, syntax::span::Diag)| {
            let m = &r.hir.modules[m.0 as usize];
            d.render(&m.file, &m.src)
        };
        return Err(r.errors.iter().map(show).collect::<Vec<_>>().join("\n"));
    }
    let last = front::hir::ModId(mods.len() as u32 - 1);
    print!("{}", hir_dump::dump(&r.hir, &names, last));
    Ok(())
}
