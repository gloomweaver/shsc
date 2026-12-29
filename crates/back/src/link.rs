//! Builds the runtime once and links programs against it.
use std::path::{Path, PathBuf};
use std::process::Command;

const RUNTIME: &str = include_str!("../rt/rt.c");
const REPL: &str = include_str!("../rt/repl.c");
const FFI: &str = include_str!("../rt/ffi.h");
const GC: &str = include_str!("../rt/gc.h");
const UNICODE: &str = include_str!("../rt/unicode.h");

fn run(c: &mut Command) -> Result<(), String> {
    let out = c.output().map_err(|e| format!("cannot run {:?}: {e}", c.get_program()))?;
    if out.status.success() {
        return Ok(());
    }
    Err(format!("{:?} failed:\n{}", c.get_program(), String::from_utf8_lossy(&out.stderr)))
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
    let hash = text.bytes().chain(GC.bytes()).chain(FFI.bytes()).chain(UNICODE.bytes()).fold(0xcbf29ce484222325u64, |h, b| (h ^ b as u64).wrapping_mul(0x100000001b3));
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
    let text = text.replace("#include \"unicode.h\"", UNICODE).replace("#include \"gc.h\"", GC).replace("#include \"ffi.h\"", FFI);
    std::fs::write(&src, text).map_err(|e| format!("{}: {e}", src.display()))?;
    let made = run(Command::new("cc").args(["-O2", "-std=gnu11"]).args(opts).arg("-o").arg(&tmp).arg(&src).args(libs));
    let _ = std::fs::remove_file(&src);
    made?;
    std::fs::rename(&tmp, &obj).map_err(|e| format!("{}: {e}", obj.display()))?;
    Ok(obj)
}

pub fn link(code: &[u8], out: &Path) -> Result<(), String> {
    let rt = runtime()?;
    let obj = out.with_extension(format!("{}.o", std::process::id()));
    std::fs::write(&obj, code).map_err(|e| format!("{}: {e}", obj.display()))?;
    let done = run(Command::new("cc").arg("-o").arg(out).arg(&obj).arg(rt).args(["-lm"]));
    let _ = std::fs::remove_file(&obj);
    done
}

/// clang: `$SHSC_CC`, or the newest one in `$PATH`.
pub fn clang() -> Result<PathBuf, String> {
    if let Some(c) = std::env::var_os("SHSC_CC") {
        return Ok(c.into());
    }
    let mut best: Option<(u32, PathBuf)> = None;
    for dir in std::env::split_paths(&std::env::var_os("PATH").unwrap_or_default()) {
        if dir.join("clang").exists() {
            return Ok(dir.join("clang"));
        }
        for e in std::fs::read_dir(&dir).into_iter().flatten().flatten() {
            let n = e.file_name().to_str().and_then(|n| n.strip_prefix("clang-")).and_then(|n| n.parse().ok());
            if let Some(n) = n.filter(|n| best.as_ref().is_none_or(|b| *n > b.0)) {
                best = Some((n, e.path()));
            }
        }
    }
    best.map(|b| b.1).ok_or("optimized builds need clang 17 or later: install it, or set SHSC_CC to its path".into())
}
/// Object code from C that `c::compile` made.
pub fn assemble(text: &str, out: &Path) -> Result<Vec<u8>, String> {
    let file = |ext: &str| out.with_extension(format!("{}.{ext}", std::process::id()));
    let (src, obj) = (file("c"), file("c.o"));
    std::fs::write(&src, text).map_err(|e| format!("{}: {e}", src.display()))?;
    let flags = ["-O2", "-w", "-std=gnu11", "-fwrapv", "-fno-strict-aliasing", "-ffp-contract=off", "-fno-math-errno"];
    let more = ["-fbracket-depth=1000000", "-fomit-frame-pointer", "-fno-stack-protector", "-fno-asynchronous-unwind-tables", "-c"];
    let made = run(Command::new(clang()?).args(flags).args(more).arg("-o").arg(&obj).arg(&src));
    if std::env::var_os("SHSC_KEEP_C").is_none() {
        let _ = std::fs::remove_file(&src);
    }
    made?;
    let code = std::fs::read(&obj).map_err(|e| format!("{}: {e}", obj.display()));
    let _ = std::fs::remove_file(&obj);
    code
}
