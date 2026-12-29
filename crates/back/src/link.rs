//! Builds the runtime once and links programs against it.
use std::path::{Path, PathBuf};
use std::process::Command;

const RUNTIME: &str = include_str!("../rt/rt.c");
const REPL: &str = include_str!("../rt/repl.c");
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
    let hash = text.bytes().chain(GC.bytes()).chain(UNICODE.bytes()).fold(0xcbf29ce484222325u64, |h, b| (h ^ b as u64).wrapping_mul(0x100000001b3));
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
    let text = text.replace("#include \"unicode.h\"", UNICODE).replace("#include \"gc.h\"", GC);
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
