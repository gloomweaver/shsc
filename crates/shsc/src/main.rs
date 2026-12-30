mod fmt;
mod import;
mod init;
mod lint;
mod packages;
mod parts;
mod remote;
mod single;

use cimport::CModule;
use std::sync::Arc;
use front::hir::ModId;
use front::{hir_dump, load, typecheck};
use std::path::{Path, PathBuf};
use std::process::ExitCode;
use syntax::intern::Interner;
use syntax::{layout, lexer, parser};

const USAGE: &str = "shsc, the Slop Haskell Compiler

usage: shsc build [--release] [-iDIR] FILE.hs [-o OUT]
       shsc run [--release] [-iDIR] FILE.hs [ARGS]
                                        --release, or -O: optimize with clang
       shsci [-iDIR] [FILE.hs | MODULE]    (or shsc repl)
       shsc lsp [-iDIR]
       shsc dump <tokens|layout|ast|hir|types|core|opt|stg> FILE.hs
       shsc --help | --version";

/// Files that the current build read, for the cache of builds.
type Inputs = Option<packages::Inputs>;

/// Options of `build` and `run`.
#[derive(Default)]
struct Options {
    /// Extra places to look for modules.
    dirs: Vec<PathBuf>,
    /// Use the profile `release` of the project; without a project, optimize.
    release: bool,
    locked: bool,
    bin: Option<String>,
    out: Option<PathBuf>,
}

impl Options {
    /// Takes the options out of the arguments. With `run`, those behind the first
    /// other word or `--` are for the program.
    fn take(args: &mut Vec<String>, run: bool) -> Result<Options, String> {
        let mut o = Options::default();
        let mut i = 0;
        while i < args.len() {
            let a = args[i].clone();
            let value = |args: &mut Vec<String>| if i + 1 < args.len() { Ok(args.remove(i + 1)) } else { Err(format!("`{a}' needs a value")) };
            match a.as_str() {
                "-O" | "--release" => o.release = true,
                "--locked" => o.locked = true,
                "--bin" => o.bin = Some(value(args)?),
                "-o" if !run => o.out = Some(value(args)?.into()),
                "--" if run => {
                    args.remove(i);
                    break;
                }
                _ => match (a.strip_prefix("--bin="), a.strip_prefix("-i")) {
                    (Some(b), _) => o.bin = Some(b.into()),
                    (_, Some(d)) if !d.is_empty() => o.dirs.push(d.into()),
                    _ if run => break,
                    _ => {
                        i += 1;
                        continue;
                    }
                },
            }
            args.remove(i);
        }
        Ok(o)
    }
}

/// Ends the compiler when it takes most of the machine's memory: better than
/// everything else on the machine ending with it. `SHSC_MAX_MEMORY` is another
/// limit in GB, or 0 for none. Programs that it starts are not concerned.
fn watch_memory() {
    let limit = match std::env::var("SHSC_MAX_MEMORY").ok().and_then(|v| v.parse::<f64>().ok()) {
        Some(gb) => (gb * 1e9) as u64,
        None => memory::whole().unwrap_or(0) / 4 * 3,
    };
    if limit == 0 {
        return;
    }
    let _ = std::thread::Builder::new().stack_size(1 << 16).spawn(move || loop {
        std::thread::sleep(std::time::Duration::from_millis(100));
        if memory::used().is_some_and(|n| n > limit) {
            eprintln!("error: the compiler stopped itself because it needed more than {:.1} GB of memory (SHSC_MAX_MEMORY=N allows N GB)", limit as f64 / 1e9);
            std::process::exit(1);
        }
    });
}
/// In bytes: what the machine has, and what this process takes.
#[cfg(not(target_os = "macos"))]
mod memory {
    fn read(f: &str, at: usize) -> Option<u64> {
        std::fs::read_to_string(f).ok()?.split_whitespace().nth(at)?.parse().ok()
    }
    pub fn whole() -> Option<u64> {
        // `MemTotal: 123 kB`
        Some(read("/proc/meminfo", 1)? * 1024)
    }
    pub fn used() -> Option<u64> {
        // Resident pages; they have 4 kB nearly everywhere, and more would only end it later.
        Some(read("/proc/self/statm", 1)? * 4096)
    }
}
#[cfg(target_os = "macos")]
mod memory {
    use std::ffi::{c_char, c_int, c_void};
    extern "C" {
        fn sysctlbyname(name: *const c_char, old: *mut c_void, len: *mut usize, new: *mut c_void, new_len: usize) -> c_int;
        fn proc_pid_rusage(pid: c_int, flavor: c_int, info: *mut c_void) -> c_int;
    }
    pub fn whole() -> Option<u64> {
        let (mut n, mut len) = (0u64, 8usize);
        let r = unsafe { sysctlbyname(c"hw.memsize".as_ptr(), (&raw mut n).cast(), &mut len, std::ptr::null_mut(), 0) };
        (r == 0 && len == 8).then_some(n)
    }
    pub fn used() -> Option<u64> {
        // `struct rusage_info_v0`: an identifier of 16 bytes and ten numbers. The eighth is
        // what the process takes with what the system has compressed.
        let mut info = [0u64; 12];
        let r = unsafe { proc_pid_rusage(std::process::id() as c_int, 0, info.as_mut_ptr().cast()) };
        (r == 0).then_some(info[9])
    }
}

fn main() -> ExitCode {
    watch_memory();
    // Passes recurse over source nesting, so give them room.
    let t = std::thread::Builder::new().stack_size(1 << 30).spawn(run).unwrap();
    let code = t.join().unwrap_or(ExitCode::from(101));
    front::saved::finish();
    code
}

fn run() -> ExitCode {
    let _ = cimport::CLANG.set(back::link::clang);
    let mut args: Vec<String> = std::env::args().collect();
    // A link named `shsci` to this program starts the prompt.
    let name = if args.is_empty() { String::new() } else { args.remove(0) };
    if Path::new(&name).file_name().is_some_and(|n| n == "shsci") {
        args.insert(0, "repl".into());
    }
    // An editor must not wait for a download, and a check should not need one.
    let _ = front::splice::BUILD.set(splices);
    let _ = load::GENERATE.set(pkg::generators::haskell);
    let ready = args.first().is_some_and(|a| a == "lsp" || a == "lint");
    let _ = load::REMOTE.set(if ready { remote::ready } else { remote::fetch });
    if args.first().is_some_and(|a| a == "build" || a == "run") {
        let run = args.remove(0) == "run";
        let r = Options::take(&mut args, run).and_then(|o| {
            let args: Vec<&str> = args.iter().map(String::as_str).collect();
            if run { run_command(&o, &args) } else { build_command(&o, &args).map(|()| ExitCode::SUCCESS) }
        });
        return r.unwrap_or_else(|e| failed(&e));
    }
    let args: Vec<&str> = args.iter().map(String::as_str).collect();
    let r = match args[..] {
        ["dump", what @ ("tokens" | "layout" | "ast"), file] => dump_file(what, file),
        ["repl" | "--interactive", ref rest @ ..] => return repl::run(lib_dir(), rest, packages::c_flags, single::for_prompt),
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
            println!("{USAGE}\n{}{}\n{}{}", packages::USAGE, remote::USAGE, fmt::USAGE, lint::USAGE);
            Ok(())
        }
        ref a => match packages::command(a).or_else(|| remote::command(a)).or_else(|| fmt::command(a)).or_else(|| lint::command(a)) {
            Some(r) => r,
            None => {
                eprintln!("{USAGE}\n{}{}\n{}{}", packages::USAGE, remote::USAGE, fmt::USAGE, lint::USAGE);
                return ExitCode::from(2);
            }
        },
    };
    match r {
        Ok(()) => ExitCode::SUCCESS,
        Err(e) => failed(&e),
    }
}

fn failed(e: &str) -> ExitCode {
    let colour = syntax::colour::wanted(&std::io::stderr());
    eprintln!("{}", if colour { syntax::colour::paint_errors(e) } else { e.to_string() });
    ExitCode::FAILURE
}

/// The bundled library: `SHSC_LIB`, or `lib` next to the installed program, or
/// `lib` in the source tree.
fn lib_dir() -> PathBuf {
    if let Some(p) = std::env::var_os("SHSC_LIB") {
        return p.into();
    }
    // The program may have been started through a link.
    let exe = std::env::current_exe().and_then(|e| e.canonicalize());
    let installed = exe.ok().map(|e| e.with_file_name("lib")).filter(|l| l.join("Prelude.hs").exists());
    installed.unwrap_or_else(|| Path::new(env!("CARGO_MANIFEST_DIR")).join("../../lib"))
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

fn dump_program(what: &str, file: &str) -> Result<(), String> {
    program(what, true, file, &packages::Project::of_file(Path::new(file), &[], false)?, &[], &None).map(|_| ())
}

fn is_source(file: &str) -> bool {
    file.ends_with(".hs") || file.ends_with(".lhs")
}

fn here(o: &Options) -> Result<packages::Project, String> {
    packages::Project::around(Path::new("."), o.locked)?.ok_or("name a file, or run this in a project; `shsc init' starts one".into())
}

fn no_bin(o: &Options) -> Result<(), String> {
    o.bin.as_ref().map_or(Ok(()), |_| Err("name a file or use --bin, not both".into()))
}

/// Without a file, builds the program that `--bin` names, or all of the project.
fn build_command(o: &Options, args: &[&str]) -> Result<(), String> {
    match args {
        [a, ..] if a.starts_with('-') => Err(format!("unknown option `{a}'")),
        [file] => {
            no_bin(o)?;
            let project = packages::Project::of_file(Path::new(file), &o.dirs, o.locked)?;
            build(file, o.out.as_deref().unwrap_or(&Path::new(file).with_extension("")), &project, o)
        }
        [] => {
            let project = Some(here(o)?);
            let m = &project.as_ref().unwrap().m;
            let bins = if o.bin.is_some() || o.out.is_some() { vec![m.bin(o.bin.as_deref())?] } else { m.bins()? };
            for b in bins {
                build(&b.main.display().to_string(), o.out.as_deref().unwrap_or(Path::new(&b.name)), &project, o)?;
            }
            Ok(())
        }
        _ => Err("only one file can be built at a time; the modules that it imports are found by themselves".into()),
    }
}

fn run_command(o: &Options, args: &[&str]) -> Result<ExitCode, String> {
    if let Some((file, rest)) = args.split_first().filter(|a| is_source(a.0)) {
        no_bin(o)?;
        return run_program(file, rest, &packages::Project::of_file(Path::new(file), &o.dirs, o.locked)?, o);
    }
    let project = here(o)?;
    let main = project.m.bin(o.bin.as_deref())?.main;
    run_program(&main.display().to_string(), args, &Some(project), o)
}

fn build(file: &str, out: &Path, project: &Option<packages::Project>, o: &Options) -> Result<(), String> {
    let Some(p) = project else { return compile(file, out, project, o, o.release, &None) };
    let (main, lib, optimize) = (Path::new(file), lib_dir(), p.m.optimize(o.release));
    if p.reuse(main, &o.dirs, &lib, optimize, out) {
        return Ok(());
    }
    let inputs = packages::Inputs::default();
    compile(file, out, project, o, optimize, &Some(inputs.clone()))?;
    p.keep(main, &o.dirs, &lib, optimize, out, &inputs);
    Ok(())
}

thread_local! {
    /// The project's C libraries, for programs that run splices.
    static LIBS: std::cell::RefCell<Vec<String>> = const { std::cell::RefCell::new(Vec::new()) };
}

/// Makes the program that runs the splices of a module.
fn splices(p: front::splice::Program, out: &Path, there: &mut dyn FnMut(&[u8]) -> bool) -> Result<(), String> {
    let mut c = mid::desugar::desugar(&p.hir, p.typed, p.names, p.main);
    let l: Vec<_> = c.capi.iter().map(|(m, h, t)| (p.mods[m.0 as usize].unit, h.clone(), t.clone())).collect();
    let check = cfg!(debug_assertions);
    let errors = if check { mid::lint::lint(&mut c) } else { vec![] };
    if !errors.is_empty() {
        return Err(errors.join("\n"));
    }
    let mut there = |parts: &[u8]| there(&[parts, format!("{l:?}").as_bytes()].concat());
    let Some(code) = parts::compile(c, p.units, p.mods, p.place.as_ref(), check, &mut there)? else { return Ok(()) };
    let mut libs = if l.is_empty() { vec![] } else { load::capi(p.units, &l)? };
    libs.extend(load::archives(p.units, p.mods)?);
    let mut more = Vec::new();
    for h in p.mods.iter().filter_map(|m| m.c.as_ref()) {
        more.extend(h.object(false)?);
    }
    LIBS.with(|l| libs.extend(l.borrow().iter().cloned()));
    load::remotes(p.mods).iter().for_each(|r| libs.extend(r.libs.iter().cloned()));
    parts::link(&code, out, &more, &libs)
}

fn compile(file: &str, out: &Path, project: &Option<packages::Project>, o: &Options, optimize: bool, inputs: &Inputs) -> Result<(), String> {
    let (p, headers, remotes, own) = program("", optimize, file, project, &o.dirs, inputs)?.unwrap();
    let mut time = Timer::new();
    let code = match p {
        Compiled::Whole(p) => {
            let text = back::c::compile(&p);
            // clang may need all the memory there is.
            drop(p);
            time.lap("C");
            let code = back::link::assemble(text, out)?;
            time.lap("codegen");
            parts::Objects { release: true, code, files: vec![], parts: 1, new: 1, _held: None }
        }
        Compiled::Parts(o) => o,
    };
    let mut more = Vec::new();
    for h in &headers {
        more.extend(h.object(false)?);
    }
    // The C of packages comes before the libraries that it uses.
    let mut libs = own;
    libs.extend(project.as_ref().map_or(Ok(Vec::new()), |p| p.c_libs().map(|f| f.libs.clone()))?);
    remotes.iter().for_each(|r| libs.extend(r.libs.iter().cloned()));
    parts::link(&code, out, &more, &libs).map_err(|e| missing_library(e, &headers, project))?;
    time.lap("link");
    Ok(())
}

/// Says what to do when the linker did not find C functions.
fn missing_library(mut e: String, headers: &[Arc<CModule>], project: &Option<packages::Project>) -> String {
    let lost = cimport::lost(&e);
    let mut hints = String::new();
    for h in headers {
        if let Some(n) = lost.iter().find(|n| h.declares(n)) {
            if !hints.is_empty() {
                hints.push('\n');
            }
            hints.push_str(&h.advice(n));
        }
    }
    // The linker's own words are only needed for what this does not explain.
    if !hints.is_empty() && lost.iter().all(|n| headers.iter().any(|h| h.declares(n))) {
        e = hints;
    } else if !hints.is_empty() {
        e = format!("{hints}\n{e}");
    }
    if !lost.is_empty() {
        project.iter().flat_map(|p| &p.unlinked).for_each(|u| e.push_str(&format!("\n{u}")));
    }
    e
}

fn run_program(file: &str, args: &[&str], project: &Option<packages::Project>, o: &Options) -> Result<ExitCode, String> {
    let stem = Path::new(file).file_stem().unwrap_or_default();
    let dir = cimport::private_folder("run").map_err(|e| format!("a folder for temporary files: {e}"))?;
    let exe = dir.join(stem);
    let r = build(file, &exe, project, o).and_then(|()| {
        std::process::Command::new(&exe).args(args).status().map_err(|e| e.to_string())
    });
    let _ = std::fs::remove_dir_all(&dir);
    Ok(ExitCode::from(r?.code().unwrap_or(134) as u8))
}

enum Compiled {
    Whole(back::stg::Program),
    Parts(parts::Objects),
}
/// A program, the C headers it imports, the libraries that these imports name, and
/// the C code of its packages.
type Built = (Compiled, Vec<Arc<CModule>>, Vec<Arc<load::Remote>>, Vec<String>);

/// Runs the passes up to the dump asked for, or all of them for `""`.
/// `release` is for programs that clang compiles, and for what is dumped.
fn program(what: &str, release: bool, file: &str, project: &Option<packages::Project>, dirs: &[PathBuf], inputs: &Inputs) -> Result<Option<Built>, String> {
    let path = Path::new(file);
    let dir = path.parent().map(Path::to_path_buf).unwrap_or_default();
    let mut time = Timer::new();
    let units = match project {
        Some(p) => {
            let mut us = p.units(path, dirs);
            let c = p.c_libs()?;
            us[0].cflags = c.cflags.clone();
            LIBS.with(|l| *l.borrow_mut() = c.libs.clone());
            if let Some(i) = inputs {
                let mut w = packages::watch(i);
                c.files.iter().for_each(|f| w(f, std::fs::read(f).ok().as_deref()));
            }
            us
        }
        None => vec![load::Unit { dirs: [&[dir], dirs].concat(), ..Default::default() }],
    };
    let mut saved = packages::saved(&units, what.is_empty() || inputs.is_some());
    // Programs that run splices are linked with these.
    LIBS.with(|l| saved.iter_mut().for_each(|s| s.key.push_str(&format!("\n{:?}", l.borrow()))));
    let place = saved.clone();
    let front::phases::Done { mut names, mods, out: r, checked, reads } = front::phases::Job {
        file: path,
        units: units.clone(),
        lib: lib_dir(),
        hash: (what.is_empty() || inputs.is_some()).then_some(packages::hash as fn(&[u8]) -> String),
        saved,
        lap: &mut |pass| time.lap(pass),
        only_names: what == "hir",
    }
    .run()?;
    if let Some(i) = inputs {
        i.borrow_mut().extend(reads);
    }
    let mut c_code = if what.is_empty() { load::archives(&units, &mods)? } else { vec![] };
    let headers = mods.iter().filter_map(|m| m.c.clone()).collect();
    let remotes = load::remotes(&mods);
    let last = ModId(mods.len() as u32 - 1);
    if what == "hir" {
        print!("{}", hir_dump::dump(&r.hir, &names, last));
        return Ok(None);
    }
    let mut t = checked.unwrap().t;
    if what == "types" {
        print!("{}", typecheck::dump(&r.hir, &mut t, &names, last));
        return Ok(None);
    }
    let main = r.main.ok_or("the program has no `main'")?;
    let mut c = mid::desugar::desugar(&r.hir, t, &mut names, main);
    time.lap("desugar");
    if what.is_empty() && !c.capi.is_empty() {
        let l: Vec<_> = c.capi.iter().map(|(m, h, t)| (mods[m.0 as usize].unit, h.clone(), t.clone())).collect();
        c_code.splice(0..0, load::capi(&units, &l)?);
        time.lap("capi");
    }
    // Checking between passes costs time, so only while developing.
    let check = !what.is_empty() || cfg!(debug_assertions) || std::env::var_os("SHSC_LINT").is_some();
    let mut errors = vec![];
    if check {
        errors = mid::lint::lint(&mut c);
        time.lap("lint");
    }
    if what.is_empty() && !release {
        if !errors.is_empty() {
            return Err(errors.join("\n"));
        }
        let o = parts::compile(c, &units, &mods, place.as_ref(), check, &mut |_| false)?.unwrap();
        time.lap(&format!("{} of {}", o.new, o.parts));
        return Ok(Some((Compiled::Parts(o), headers, remotes, c_code)));
    }
    if what != "core" && errors.is_empty() {
        errors = mid::optimise(&mut c, release, check);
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
    let mut p = back::stg::lower(&mut c);
    time.lap("lower");
    if what == "stg" {
        print!("{}", back::stg::dump(&p, |v| all || own.get(v.0 as usize) == Some(&true)));
        return Ok(None);
    }
    back::merge::merge(&mut p);
    time.lap("merge");
    Ok(Some((Compiled::Whole(p), headers, remotes, c_code)))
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
            // Memory in use now, where the system says it in pages.
            let mb = std::fs::read_to_string("/proc/self/statm").ok().and_then(|s| s.split(' ').nth(1)?.parse::<usize>().ok());
            let mb = mb.map_or(String::new(), |n| format!(" {:6} MB", n * 4096 >> 20));
            eprintln!("{name:>10}{mb} {:7.2} ms", self.last.elapsed().as_secs_f64() * 1e3);
        }
        self.last = std::time::Instant::now();
    }
}
