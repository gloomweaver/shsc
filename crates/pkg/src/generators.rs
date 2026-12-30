//! Modules that alex and happy write from `.x`, `.y` and `.ly` files. These two are the
//! only programs from packages that run by themselves in a build. Which releases of them
//! and of what they are made of is fixed here by hashes, and shsc compiles them itself,
//! once, when a package needs them. See `docs/packages.md`, "Lexers and parsers".
use crate::project::entry;
use crate::store::{copy_all, io, temp, write_file, Home};
use crate::lock::{From, Locked};
use crate::version::Version;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};

struct Tool {
    name: &'static str,
    version: &'static str,
    archive: &'static str,
    manifest: &'static str,
    lock: &'static str,
    /// The package with the templates, and its version and hash.
    templates: (&'static str, &'static str, &'static str),
    /// What Cabal gives it when it builds with GHC, and the option for the templates.
    args: (&'static str, &'static str),
}

const ALEX: Tool = Tool {
    name: "alex",
    version: "3.5.4.0",
    archive: "a9ea70f2c4900e685312cf330d1fe955a3e8f00acd1328d463ae150481d28ade",
    manifest: include_str!("generators/alex.toml"),
    lock: include_str!("generators/alex.lock"),
    templates: ("alex", "3.5.4.0", "a9ea70f2c4900e685312cf330d1fe955a3e8f00acd1328d463ae150481d28ade"),
    args: ("-g", "--template="),
};
const HAPPY: Tool = Tool {
    name: "happy",
    version: "2.1.7",
    archive: "9e390f0ab082d11d46598f6215b2f6e8253059721860f81082409091532d7e2a",
    manifest: include_str!("generators/happy.toml"),
    lock: include_str!("generators/happy.lock"),
    templates: ("happy-lib", "2.1.7", "f625b2c4a3f2b5fafa3c560fa8757502cc8de83d9a84c2692fc943380900f269"),
    args: ("-agc", "-t"),
};

fn from_hackage(home: &Home, name: &str, version: &str, archive: &str) -> Result<PathBuf, String> {
    let from = From::Hackage { archive: archive.into(), cabal: String::new(), revision: 0 };
    let l = Locked { name: name.into(), version: Version(version.split('.').filter_map(|n| n.parse().ok()).collect()), from, flags: Default::default(), deps: Vec::new() };
    Ok(entry(home, Path::new("."), &l)?.dir)
}

impl Tool {
    /// The folder with the program and its templates, made if it is not there.
    fn ready(&self, home: &Home) -> Result<PathBuf, String> {
        let dir = home.dir.join("tools").join(format!("{}-{}-{}", self.name, self.version, &cimport::hash(&[self.manifest, self.lock])[..8]));
        if dir.join("program").is_file() {
            return Ok(dir);
        }
        let tools = home.dir.join("tools");
        std::fs::create_dir_all(&tools).map_err(|e| io(&tools, e))?;
        let t = temp(&tools, self.name);
        let r = self.make(home, &t).and_then(|()| match std::fs::rename(t.join("done"), &dir) {
            // Someone else may have been faster.
            Err(e) if !dir.join("program").is_file() => Err(io(&dir, e)),
            _ => Ok(dir),
        });
        let _ = std::fs::remove_dir_all(&t);
        r
    }

    fn make(&self, home: &Home, dir: &Path) -> Result<(), String> {
        let (n, v) = (self.name, self.version);
        let src = dir.join("src");
        copy_all(&from_hackage(home, n, v, self.archive)?, &src)?;
        write_file(&src.join(crate::manifest::FILE), self.manifest.as_bytes())?;
        write_file(&src.join("shsc.lock"), self.lock.as_bytes())?;
        let (tn, tv, ta) = self.templates;
        copy_all(&from_hackage(home, tn, tv, ta)?.join("data"), &dir.join("done/data"))?;
        eprintln!("Building {n} {v}, which writes modules of some packages");
        let exe = std::env::current_exe().map_err(|e| format!("cannot find shsc itself: {e}"))?;
        let o = Command::new(exe).args(["build", "--locked", "-o", "../done/program"]).current_dir(&src).stdin(Stdio::null()).output();
        let o = o.map_err(|e| format!("cannot start shsc: {e}"))?;
        if !o.status.success() {
            return Err(format!("cannot build {n} {v}:\n{}", String::from_utf8_lossy(&o.stderr).trim_end()));
        }
        Ok(())
    }
}

/// The Haskell file that one for alex or happy stands for. Without `make` only one that
/// is there already.
pub fn haskell(file: &Path, make: bool) -> Result<PathBuf, String> {
    let tool = if file.extension().is_some_and(|e| e == "x") { ALEX } else { HAPPY };
    let fail = |e: String| format!("{}: error: {e}", file.display());
    let src = std::fs::read(file).map_err(|e| fail(e.to_string()))?;
    let src = String::from_utf8(src).map_err(|_| fail("the file is not UTF-8".into()))?;
    let home = Home::find().map_err(fail)?;
    // The name of the file is in the output.
    let file = std::path::absolute(file).unwrap_or(file.into());
    let key = cimport::hash(&[tool.version, tool.lock, tool.args.0, &file.display().to_string(), &src]);
    let dir = home.dir.join("tools/written").join(key);
    let out = dir.join(file.with_extension("hs").file_name().unwrap());
    if out.is_file() {
        return Ok(out);
    }
    if !make {
        return Err(fail(format!("`shsc build' has to run {} on this file first", tool.name)));
    }
    let program = tool.ready(&home).map_err(fail)?;
    std::fs::create_dir_all(&dir).map_err(|e| fail(e.to_string()))?;
    let t = temp(&dir, "hs");
    let o = Command::new(program.join("program"))
        .arg(tool.args.0)
        .arg(format!("{}{}", tool.args.1, program.join("data").display()))
        .arg(&file)
        .arg("-o")
        .arg(&t)
        .stdin(Stdio::null())
        .output()
        .map_err(|e| fail(format!("cannot start {}: {e}", tool.name)))?;
    if !o.status.success() {
        let _ = std::fs::remove_file(&t);
        let text = [o.stdout, o.stderr].map(|b| String::from_utf8_lossy(&b).trim().to_string()).join("\n");
        return Err(fail(format!("{} failed: {}", tool.name, text.trim())));
    }
    std::fs::rename(&t, &out).map_err(|e| fail(e.to_string()))?;
    Ok(out)
}
