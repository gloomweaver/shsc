//! Builds the runtime once and links programs against it.
use crate::c::File;
use std::path::{Path, PathBuf};
use std::process::Command;

const RUNTIME: &str = include_str!("../rt/rt.c");
const REPL: &str = include_str!("../rt/repl.c");
const FFI: &str = include_str!("../rt/ffi.h");
const POSIX: &str = include_str!("../rt/posix.h");
const OS: &str = include_str!("../rt/os.h");
const GC: &str = include_str!("../rt/gc.h");
const UNICODE: &str = include_str!("../rt/unicode.h");

fn run(c: &mut Command) -> Result<(), String> {
    let out = c.output().map_err(|e| format!("cannot run {:?}: {e}", c.get_program()))?;
    if out.status.success() {
        return Ok(());
    }
    // Without the status, one that was killed (for memory, say) would leave an empty message.
    Err(format!("{:?} failed ({}):\n{}", c.get_program(), out.status, String::from_utf8_lossy(&out.stderr)))
}

/// Object file of the runtime, from the cache if its source has not changed.
fn runtime() -> Result<PathBuf, String> {
    cached("rt", ".o", RUNTIME, &["-c"], &[])
}
/// The program that runs code for the interactive prompt.
pub fn evaluator() -> Result<PathBuf, String> {
    let text = format!("#define SHSC_REPL\n{RUNTIME}\n{REPL}");
    cached("repl", "", &text, &["-rdynamic"], &["-lm", "-ldl"])
}
fn cached(name: &str, ext: &str, text: &str, opts: &[&str], libs: &[&str]) -> Result<PathBuf, String> {
    let hash = text.bytes().chain(OS.bytes()).chain(GC.bytes()).chain(FFI.bytes()).chain(POSIX.bytes()).chain(UNICODE.bytes()).fold(0xcbf29ce484222325u64, |h, b| (h ^ b as u64).wrapping_mul(0x100000001b3));
    let base = std::env::var_os("XDG_CACHE_HOME")
        .map(PathBuf::from)
        .or_else(|| std::env::var_os("HOME").map(|h| Path::new(&h).join(".cache")))
        .unwrap_or_else(std::env::temp_dir)
        .join("shsc");
    let obj = base.join(format!("{name}-{hash:016x}{ext}"));
    if obj.exists() {
        return Ok(obj);
    }
    std::fs::create_dir_all(&base).map_err(|e| format!("{}: {e}", base.display()))?;
    let tag = std::process::id();
    let (src, tmp) = (base.join(format!("{name}-{tag}.c")), base.join(format!("{name}-{tag}.tmp")));
    let text = text.replace("#include \"unicode.h\"", UNICODE).replace("#include \"os.h\"", OS).replace("#include \"gc.h\"", GC).replace("#include \"ffi.h\"", FFI).replace("#include \"posix.h\"", POSIX);
    std::fs::write(&src, text).map_err(|e| format!("{}: {e}", src.display()))?;
    let made = run(Command::new("cc").args(["-O2", "-std=gnu11", "-fno-omit-frame-pointer"]).args(opts).arg("-o").arg(&tmp).arg(&src).args(libs));
    let _ = std::fs::remove_file(&src);
    made?;
    std::fs::rename(&tmp, &obj).map_err(|e| format!("{}: {e}", obj.display()))?;
    Ok(obj)
}

/// Links a program. `release` is for optimised builds.
///
/// `parts` are more of its object files, `helpers` are objects with C functions of which the program may use a few,
/// `libs` are flags for its C libraries.
pub fn link(release: bool, code: &[Vec<u8>], parts: &[PathBuf], out: &Path, helpers: &[PathBuf], libs: &[String]) -> Result<(), String> {
    let rt = runtime()?;
    let objs: Vec<PathBuf> = (0..code.len()).map(|i| out.with_extension(format!("{}.{i}.o", std::process::id()))).collect();
    let mut done = Ok(());
    for (o, code) in objs.iter().zip(code) {
        done = done.and(std::fs::write(o, code).map_err(|e| format!("{}: {e}", o.display())));
    }
    let mut cc = Command::new("cc");
    cc.arg("-o").arg(out).args(&objs).args(parts).args(helpers).arg(rt).args(libs);
    if !release && cfg!(target_os = "linux") {
        // At a fixed address there is no table of all addresses in the program, which is large
        // and has to be gone through at each start.
        cc.arg("-no-pie");
    }
    if !release || !helpers.is_empty() {
        // Parts have much that the program does not use. Helpers that are not used may need libraries that are not there.
        cc.arg(if cfg!(target_os = "macos") { "-Wl,-dead_strip" } else { "-Wl,--gc-sections" });
    }
    let done = done.and_then(|()| run(cc.args(rpaths(libs)).arg("-lm")));
    for o in &objs {
        let _ = std::fs::remove_file(o);
    }
    done
}

/// A library to load that brings `helpers` and the C libraries of `libs`.
pub fn shared(out: &Path, helpers: &[PathBuf], libs: &[String]) -> Result<(), String> {
    let mut cc = Command::new("cc");
    cc.args(["-shared", "-o"]).arg(out).args(helpers);
    if cfg!(target_os = "macos") {
        cc.arg("-Wl,-undefined,dynamic_lookup");
    } else {
        cc.arg("-Wl,--no-as-needed");
    }
    // All of an archive, as nobody knows yet what will be used.
    for l in libs {
        match (l.ends_with(".a"), cfg!(target_os = "macos")) {
            (false, _) => cc.arg(l),
            (_, true) => cc.arg(format!("-Wl,-force_load,{l}")),
            _ => cc.args(["-Wl,--whole-archive", l, "-Wl,--no-whole-archive"]),
        };
    }
    run(cc.args(rpaths(libs)))
}
/// Libraries outside of the system's directories are found when it runs, too.
fn rpaths(libs: &[String]) -> impl Iterator<Item = String> + '_ {
    libs.iter().filter_map(|l| l.strip_prefix("-L")).filter(|l| !l.starts_with("/usr/lib")).map(|l| format!("-Wl,-rpath,{l}"))
}

/// clang: `$SHSC_CC`, or the newest one in `$PATH`.
pub fn clang() -> Result<PathBuf, String> {
    if let Some(c) = std::env::var_os("SHSC_CC") {
        return Ok(c.into());
    }
    let mut best: Option<(u32, PathBuf)> = None;
    for dir in std::env::split_paths(&std::env::var_os("PATH").unwrap_or_default()) {
        for e in std::fs::read_dir(&dir).into_iter().flatten().flatten() {
            // Plain `clang` comes after all that tell their version.
            let n = match e.file_name().to_str() {
                Some("clang") => Some(0),
                Some(n) => n.strip_prefix("clang-").and_then(|n| n.parse().ok()),
                None => None,
            };
            if let Some(n) = n.filter(|n| best.as_ref().is_none_or(|b| *n > b.0)) {
                best = Some((n, e.path()));
            }
        }
    }
    best.map(|b| b.1).ok_or(format!("cannot find clang; {NEED}"))
}
const NEED: &str = if cfg!(target_os = "macos") {
    "optimized builds need clang 20 or later, or Apple's of Xcode 26. Update the Command Line Tools, or `brew install llvm' and set SHSC_CC to the path of its clang"
} else {
    "optimized builds need clang 20 or later. Install it, or set SHSC_CC to its path"
};
/// Object code from C that `c::compile` made. Runs as many clangs at a time as there are
/// processors, and as the memory allows.
pub fn assemble(files: Vec<File>, out: &Path) -> Result<Vec<Vec<u8>>, String> {
    let clang = clang()?;
    let place = |i: usize| out.with_extension(format!("{}.{i}.c", std::process::id()));
    let mut waiting = Vec::new();
    let mut written = Ok(());
    for (i, f) in files.into_iter().enumerate() {
        written = written.and_then(|()| std::fs::write(place(i), f.text).map_err(|e| format!("{}: {e}", place(i).display())));
        waiting.push((i, f.memory));
    }
    crate::memory::give_back();
    let count = waiting.len();
    // The largest first, so that none of them is left for the end.
    waiting.sort_by_key(|w| w.1);
    let cores = std::thread::available_parallelism().map_or(1, |n| n.get());
    let budget = if waiting.iter().map(|w| w.1).sum::<usize>() < SLIGHT { usize::MAX } else { crate::memory::available() / 10 * 9 };
    let mut made: Vec<Vec<u8>> = vec![Vec::new(); count];
    let mut result = written;
    std::thread::scope(|s| {
        let (tell, done) = std::sync::mpsc::channel();
        let (mut running, mut taken) = (0, 0);
        loop {
            while result.is_ok() && running < cores {
                // One at least, whatever it takes.
                let Some(k) = waiting.iter().rposition(|w| running == 0 || w.1 <= budget.saturating_sub(taken)) else { break };
                let (i, memory) = waiting.remove(k);
                running += 1;
                taken += memory;
                let (tell, clang) = (tell.clone(), &clang);
                s.spawn(move || {
                    let r = std::panic::catch_unwind(|| assemble_one(clang, i, &place(i), out));
                    let _ = tell.send((i, memory, r.unwrap_or_else(|_| Err("a thread that ran clang broke off".into()))));
                });
            }
            if running == 0 {
                break;
            }
            let (i, memory, r) = done.recv().unwrap();
            running -= 1;
            taken -= memory;
            match r {
                Ok(code) => made[i] = code,
                Err(e) if result.is_ok() => result = Err(e),
                Err(_) => {}
            }
        }
    });
    if std::env::var_os("SHSC_KEEP_C").is_none() {
        (0..count).for_each(|i| drop(std::fs::remove_file(place(i))));
    }
    result.map(|()| made)
}
/// With less than this for all clangs together nobody looks at how much is free.
const SLIGHT: usize = 1 << 30;

fn assemble_one(clang: &Path, i: usize, src: &Path, out: &Path) -> Result<Vec<u8>, String> {
    let file = |ext: &str| out.with_extension(format!("{}.{i}.{ext}", std::process::id()));
    let obj = file("c.o");
    let flags = ["-O2", "-w", "-std=gnu11", "-fwrapv", "-fno-strict-aliasing", "-ffp-contract=off", "-fno-math-errno"];
    let more = ["-fbracket-depth=1000000", "-fno-omit-frame-pointer", "-mno-omit-leaf-frame-pointer", "-fno-stack-protector", "-fno-asynchronous-unwind-tables", "-fno-crash-diagnostics"];
    // Arguments without a value are fine (`ANY`). Fields of an object are often
    // read soon after they were written, by separate stores; reading two at once
    // then has to wait, on Apple's processors for longer than it ever saves.
    let args_and_pairs: &[&str] = if cfg!(target_arch = "aarch64") {
        &["-Xclang", "-no-enable-noundef-analysis", "-fno-slp-vectorize", "-mllvm", "-aarch64-enable-ldst-opt=false"]
    } else {
        &["-Xclang", "-no-enable-noundef-analysis", "-fno-slp-vectorize"]
    };
    let mut c = Command::new(clang);
    c.args(flags).args(more).args(args_and_pairs).arg(src);
    let made = if cfg!(target_arch = "aarch64") {
        let asm = file("s");
        let made = run(c.arg("-S").arg("-o").arg(&asm)).and_then(|()| {
            let text = std::fs::read_to_string(&asm).map_err(|e| format!("{}: {e}", asm.display()))?;
            std::fs::write(&asm, crate::frames::annotate(&text)).map_err(|e| format!("{}: {e}", asm.display()))?;
            run(Command::new(clang).arg("-c").arg("-o").arg(&obj).arg(&asm))
        });
        if std::env::var_os("SHSC_KEEP_C").is_none() {
            let _ = std::fs::remove_file(&asm);
        }
        made
    } else {
        run(c.arg("-c").arg("-o").arg(&obj))
    };
    // Apple's clang of Xcode 16 knows `preserve_none`, but breaks off at its tail calls.
    let old = |e: &str| e.contains("needs a newer clang") || e.contains("failed to perform tail call elimination");
    made.map_err(|e| if old(&e) { format!("{NEED}\n{}", e.lines().find(|l| old(l)).unwrap_or("")) } else { e })?;
    let code = std::fs::read(&obj).map_err(|e| format!("{}: {e}", obj.display()));
    let _ = std::fs::remove_file(&obj);
    code
}
