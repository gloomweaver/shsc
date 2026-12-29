use front::hir::{Hir, ModId};
use front::{hir_dump, load, rename, typecheck};
use syntax::span::Diag;
use std::path::{Path, PathBuf};
use std::process::ExitCode;
use syntax::intern::Interner;
use syntax::{layout, lexer, parser};

const USAGE: &str = "usage: hs2 dump <tokens|layout|ast|hir|types|core|opt> FILE.hs";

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
        ["dump", what @ ("hir" | "types" | "core" | "opt"), file] => dump_program(what, file),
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

fn report(h: &Hir, errors: &[(ModId, Diag)]) -> Result<(), String> {
    if errors.is_empty() {
        return Ok(());
    }
    let show = |(m, d): &(ModId, Diag)| {
        let m = &h.modules[m.0 as usize];
        d.render(&m.file, &m.src)
    };
    Err(errors.iter().map(show).collect::<Vec<_>>().join("\n"))
}

fn dump_program(what: &str, file: &str) -> Result<(), String> {
    let mut names = Interner::new();
    let path = Path::new(file);
    let dir = path.parent().map(Path::to_path_buf).unwrap_or_default();
    let mut time = Timer::new();
    let mut l = load::Loader::new(&mut names, vec![dir, lib_dir()]);
    l.program(path)?;
    let mods = l.mods;
    time.lap("parse");
    let r = rename::rename(&mods, &mut names, false);
    report(&r.hir, &r.errors)?;
    time.lap("rename");
    let last = ModId(mods.len() as u32 - 1);
    if what == "hir" {
        print!("{}", hir_dump::dump(&r.hir, &names, last));
        return Ok(());
    }
    let (mut t, errors) = typecheck::check(&r.hir, &mut names, r.main);
    report(&r.hir, &errors)?;
    time.lap("typecheck");
    if what == "types" {
        print!("{}", typecheck::dump(&r.hir, &mut t, &names, last));
        return Ok(());
    }
    let main = r.main.ok_or("the program has no `main'")?;
    let mut c = mid::desugar::desugar(&r.hir, t, &mut names, main);
    time.lap("desugar");
    let mut errors = mid::lint::lint(&mut c);
    time.lap("lint");
    if what == "opt" && errors.is_empty() {
        errors = mid::optimise(&mut c, true);
        time.lap("optimise");
    }
    let all = std::env::var_os("HS2_ALL").is_some();
    print!("{}", mid::dump::dump(&c, |v| all || c.vars[v.0 as usize].own));
    if errors.is_empty() { Ok(()) } else { Err(errors.join("\n")) }
}

/// Pass timings on stderr when `HS2_TIME` is set.
struct Timer {
    on: bool,
    last: std::time::Instant,
}
impl Timer {
    fn new() -> Timer {
        Timer { on: std::env::var_os("HS2_TIME").is_some(), last: std::time::Instant::now() }
    }
    fn lap(&mut self, name: &str) {
        if self.on {
            eprintln!("{name:>10} {:7.2} ms", self.last.elapsed().as_secs_f64() * 1e3);
        }
        self.last = std::time::Instant::now();
    }
}
