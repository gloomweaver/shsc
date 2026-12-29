mod fmt;
mod lint;
mod packages;

use front::hir::{Hir, ModId};
use front::{hir_dump, load, rename, typecheck};
use syntax::span::Diag;
use std::path::{Path, PathBuf};
use std::process::ExitCode;
use std::sync::atomic::{AtomicBool, Ordering::Relaxed};
use syntax::intern::Interner;
use syntax::{layout, lexer, parser};

const USAGE: &str = "shsc, the Slop Haskell Compiler

usage: shsc build [-O] [-iDIR] FILE.hs [-o OUT]
       shsc run FILE.hs [ARGS]
       shsci [-iDIR] [FILE.hs | MODULE]    (or shsc repl)
       shsc lsp [-iDIR]
       shsc dump <tokens|layout|ast|hir|types|core|opt|stg> FILE.hs
       shsc --help | --version";

/// Files that the current build read, for the cache of builds.
type Inputs = Option<packages::Inputs>;

/// Extra places to look for modules, from `-i`.
/// Go through C and clang.
static OPTIMIZE: AtomicBool = AtomicBool::new(false);
static DIRS: std::sync::Mutex<Vec<PathBuf>> = std::sync::Mutex::new(Vec::new());

fn main() -> ExitCode {
    // Passes recurse over source nesting, so give them room.
    let t = std::thread::Builder::new().stack_size(1 << 30).spawn(run).unwrap();
    t.join().unwrap_or(ExitCode::from(101))
}

fn run() -> ExitCode {
    let mut args: Vec<String> = std::env::args().collect();
    // A link named `shsci` to this program starts the prompt.
    let name = if args.is_empty() { String::new() } else { args.remove(0) };
    if Path::new(&name).file_name().is_some_and(|n| n == "shsci") {
        args.insert(0, "repl".into());
    }
    if args.first().is_some_and(|a| a == "build") {
        args.retain(|a| match a.strip_prefix("-i") {
            Some(d) if !d.is_empty() => {
                DIRS.lock().unwrap().push(d.into());
                false
            }
            _ if a == "-O" => {
                OPTIMIZE.store(true, Relaxed);
                false
            }
            _ => true,
        });
    }
    let args: Vec<&str> = args.iter().map(String::as_str).collect();
    let r = match args[..] {
        ["dump", what @ ("tokens" | "layout" | "ast"), file] => dump_file(what, file),
        ["build", file] => build(file, &Path::new(file).with_extension("")),
        ["build", file, "-o", out] | ["build", "-o", out, file] => build(file, Path::new(out)),
        ["build"] | ["build", "-o", _] => project_main().and_then(|(main, name)| {
            build(&main, args.get(2).map_or(Path::new(&name), |o| Path::new(o)))
        }),
        ["run", file, ref rest @ ..] if is_source(file) => match run_program(file, rest) {
            Ok(code) => return code,
            Err(e) => Err(e),
        },
        ["run", ref rest @ ..] => match project_main().and_then(|(main, _)| run_program(&main, rest)) {
            Ok(code) => return code,
            Err(e) => Err(e),
        },
        ["repl" | "--interactive", ref rest @ ..] => return repl::run(lib_dir(), rest),
        // Editors add `--stdio` out of habit.
        ["lsp", ref rest @ ..] if rest.iter().all(|a| *a == "--stdio" || a.starts_with("-i")) => {
            let dirs = rest.iter().filter_map(|a| a.strip_prefix("-i")).map(PathBuf::from);
            std::env::set_var("SHSC_OFFLINE", "1");
            return lsp::main(lib_dir(), dirs.collect(), packages::for_editor);
        }
        ["dump", what @ ("hir" | "types" | "core" | "opt" | "stg"), file] => dump_program(what, file),
        ["--version"] => {
            println!("shsc {} (Slop Haskell Compiler)", env!("CARGO_PKG_VERSION"));
            Ok(())
        }
        ["--help"] => {
            println!("{USAGE}\n{}\n{}{}", packages::USAGE, fmt::USAGE, lint::USAGE);
            Ok(())
        }
        ref a => match packages::command(a).or_else(|| fmt::command(a)).or_else(|| lint::command(a)) {
            Some(r) => r,
            None => {
                eprintln!("{USAGE}\n{}\n{}{}", packages::USAGE, fmt::USAGE, lint::USAGE);
                return ExitCode::from(2);
            }
        },
    };
    match r {
        Ok(()) => ExitCode::SUCCESS,
        Err(e) => {
            let colour = syntax::colour::wanted(&std::io::stderr());
            eprintln!("{}", if colour { syntax::colour::paint_errors(&e) } else { e });
            ExitCode::FAILURE
        }
    }
}

/// The bundled library: `SHSC_LIB`, or `lib` in the source tree.
fn lib_dir() -> PathBuf {
    match std::env::var_os("SHSC_LIB") {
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
            let a = parser::parse(&mut lexed, &mut names).map_err(|e| e.show(file, &src))?;
            print!("{}", syntax::dump::dump(&a, &names));
        }
    }
    let errs: Vec<String> = lexed.errors.iter().map(|e| e.show(file, &src)).collect();
    if errs.is_empty() { Ok(()) } else { Err(errs.join("\n")) }
}

fn report(h: &Hir, errors: &[(ModId, Diag)]) -> Result<(), String> {
    if errors.is_empty() {
        return Ok(());
    }
    let show = |(m, d): &(ModId, Diag)| {
        let m = &h.modules[m.0 as usize];
        d.show(&m.file, &m.src)
    };
    Err(errors.iter().map(show).collect::<Vec<_>>().join("\n"))
}

fn dump_program(what: &str, file: &str) -> Result<(), String> {
    program(what, file, &packages::Project::around(Path::new(file))?, &None).map(|_| ())
}

fn is_source(file: &str) -> bool {
    file.ends_with(".hs") || file.ends_with(".lhs")
}

/// The main file of the project here, and the project's name.
fn project_main() -> Result<(String, String), String> {
    let p = packages::Project::around(Path::new("."))?.ok_or("name a file, or run this in a project; `shsc init' starts one")?;
    Ok((p.m.main_file()?.display().to_string(), p.m.name))
}

fn build(file: &str, out: &Path) -> Result<(), String> {
    let Some(project) = packages::Project::around(Path::new(file))? else { return compile(file, out, &None, &None) };
    let (main, extra, lib) = (Path::new(file), DIRS.lock().unwrap().clone(), lib_dir());
    if project.reuse(main, &extra, &lib, out) {
        return Ok(());
    }
    let inputs = packages::Inputs::default();
    let project = Some(project);
    compile(file, out, &project, &Some(inputs.clone()))?;
    project.unwrap().keep(main, &extra, &lib, out, &inputs);
    Ok(())
}

fn compile(file: &str, out: &Path, project: &Option<packages::Project>, inputs: &Inputs) -> Result<(), String> {
    let p = program("", file, project, inputs)?.unwrap();
    let mut time = Timer::new();
    let code = if OPTIMIZE.load(Relaxed) {
        let text = back::c::compile(&p);
        time.lap("C");
        back::link::assemble(&text, out)?
    } else {
        back::clif::compile(&p)
    };
    time.lap("codegen");
    back::link::link(&code, out)?;
    time.lap("link");
    Ok(())
}

fn run_program(file: &str, args: &[&str]) -> Result<ExitCode, String> {
    let stem = Path::new(file).file_stem().unwrap_or_default();
    let dir = std::env::temp_dir().join(format!("shsc-{}", std::process::id()));
    std::fs::create_dir_all(&dir).map_err(|e| e.to_string())?;
    let exe = dir.join(stem);
    let r = build(file, &exe).and_then(|()| {
        std::process::Command::new(&exe).args(args).status().map_err(|e| e.to_string())
    });
    let _ = std::fs::remove_dir_all(&dir);
    Ok(ExitCode::from(r?.code().unwrap_or(134) as u8))
}

/// Runs the passes up to the dump asked for, or all of them for `""`.
fn program(what: &str, file: &str, project: &Option<packages::Project>, inputs: &Inputs) -> Result<Option<back::stg::Program>, String> {
    let mut names = Interner::new();
    let path = Path::new(file);
    let dir = path.parent().map(Path::to_path_buf).unwrap_or_default();
    let mut time = Timer::new();
    let extra = DIRS.lock().unwrap().clone();
    let units = match project {
        Some(p) => p.units(path, &extra),
        None => vec![load::Unit { dirs: [vec![dir], extra].concat(), ..Default::default() }],
    };
    let mut l = load::Loader::with_units(&mut names, units, lib_dir());
    l.watch = inputs.as_ref().map(packages::watch);
    l.program(path)?;
    let mods = l.mods;
    time.lap("parse");
    let r = rename::rename(&mods, &mut names);
    report(&r.hir, &r.errors)?;
    time.lap("rename");
    let last = ModId(mods.len() as u32 - 1);
    if what == "hir" {
        print!("{}", hir_dump::dump(&r.hir, &names, last));
        return Ok(None);
    }
    let (mut t, errors) = typecheck::check(&r.hir, &mut names, r.main);
    report(&r.hir, &errors)?;
    time.lap("typecheck");
    if what == "types" {
        print!("{}", typecheck::dump(&r.hir, &mut t, &names, last));
        return Ok(None);
    }
    let main = r.main.ok_or("the program has no `main'")?;
    let mut c = mid::desugar::desugar(&r.hir, t, &mut names, main);
    time.lap("desugar");
    // Checking between passes costs time, so only while developing.
    let check = !what.is_empty() || cfg!(debug_assertions);
    let mut errors = vec![];
    if check {
        errors = mid::lint::lint(&mut c);
        time.lap("lint");
    }
    if what != "core" && errors.is_empty() {
        errors = mid::optimise(&mut c, check);
        time.lap("optimise");
    }
    let all = std::env::var_os("SHSC_ALL").is_some();
    if matches!(what, "core" | "opt") {
        print!("{}", mid::dump::dump(&c, |v| all || c.vars[v.0 as usize].own));
    }
    if !errors.is_empty() {
        return Err(errors.join("\n"));
    }
    if matches!(what, "core" | "opt") {
        return Ok(None);
    }
    let own: Vec<bool> = c.vars.iter().map(|v| v.own).collect();
    let p = back::stg::lower(&mut c);
    time.lap("lower");
    if what == "stg" {
        print!("{}", back::stg::dump(&p, |v| all || own.get(v.0 as usize) == Some(&true)));
        return Ok(None);
    }
    Ok(Some(p))
}

/// Pass timings on stderr when `SHSC_TIME` is set.
struct Timer {
    on: bool,
    last: std::time::Instant,
}
impl Timer {
    fn new() -> Timer {
        Timer { on: std::env::var_os("SHSC_TIME").is_some(), last: std::time::Instant::now() }
    }
    fn lap(&mut self, name: &str) {
        if self.on {
            eprintln!("{name:>10} {:7.2} ms", self.last.elapsed().as_secs_f64() * 1e3);
        }
        self.last = std::time::Instant::now();
    }
}
