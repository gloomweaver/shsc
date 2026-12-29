//! Builds a project against packages that are already in the store, without network.
use pkg::{fetch::sha256, store};
use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

struct World {
    dir: PathBuf,
    lock: String,
}

impl World {
    fn new() -> World {
        let dir = store::temp(&std::env::temp_dir(), "packages");
        fs::create_dir_all(dir.join("p")).unwrap();
        World { dir, lock: "version: 1\ndependencies: [two]\npackages:\n".into() }
    }
    fn write(&self, file: &str, text: &str) {
        let p = self.dir.join(file);
        fs::create_dir_all(p.parent().unwrap()).unwrap();
        fs::write(p, text).unwrap();
    }
    /// Puts a package where fetching would have put it.
    fn package(&mut self, name: &str, version: &str, cabal: &str, files: &[(&str, &str)]) {
        let cabal = format!("name: {name}\nversion: {version}\n{cabal}");
        self.write("tmp/x.cabal", &cabal);
        files.iter().for_each(|(f, t)| self.write(&format!("tmp/{f}"), t));
        let tree = store::tree_hash(&self.dir.join("tmp")).unwrap();
        let entry = format!("{name}-{version}-{}", &tree[..16]);
        fs::create_dir_all(self.dir.join("home/store")).unwrap();
        fs::rename(self.dir.join("tmp"), self.dir.join("home/store").join(&entry)).unwrap();
        let (archive, hash) = (sha256(name.as_bytes()), sha256(cabal.as_bytes()));
        self.write(&format!("home/archives/{archive}"), &format!("{entry} {tree}\n"));
        self.write(&format!("home/cabal/{hash}.cabal"), &cabal);
        let deps = if name == "two" { "[one]" } else { "[]" };
        self.lock += &format!("  - name: {name}\n    version: {version}\n    source: hackage\n    checksum: {archive}\n    revision: 0\n    cabal-checksum: {hash}\n    dependencies: {deps}\n");
    }
    fn lock(&self) {
        self.write("p/shsc.lock", &self.lock);
    }
    fn shsc(&self, args: &[&str]) -> Output {
        let mut c = Command::new(env!("CARGO_BIN_EXE_shsc"));
        c.args(args).current_dir(self.dir.join("p")).env("SHSC_HOME", self.dir.join("home")).env("SHSC_OFFLINE", "1");
        c.output().unwrap()
    }
    fn run(&self) -> String {
        let o = self.shsc(&["run"]);
        String::from_utf8_lossy(&o.stdout).into_owned() + &String::from_utf8_lossy(&o.stderr)
    }
}

impl Drop for World {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.dir);
    }
}

const LIB: &str = "build-type: Simple\nlibrary\n  hs-source-dirs: src\n";

fn world() -> World {
    let mut w = World::new();
    // Both have a hidden module `Util`.
    w.package(
        "one",
        "1.2.3",
        &format!("{LIB}  exposed-modules: One\n  other-modules: Util, Paths_one\n  build-depends: base >=4\n"),
        &[
            ("src/One.hs", "module One (one, version) where\nimport Util\nimport Paths_one (version)\none :: String\none = \"one \" ++ util\n"),
            ("src/Util.hs", "module Util where\nutil :: String\nutil = \"util of one\"\n"),
        ],
    );
    w.package(
        "two",
        "2.0",
        &format!("{LIB}  exposed-modules: Two\n  other-modules: Util\n  build-depends: base, one\n  reexported-modules: One as Again\n  default-extensions: CPP\n  cpp-options: -DWORD=\"cpp\"\n"),
        &[
            ("src/Two.hs", "module Two (two) where\nimport One\nimport Util\ntwo :: [String]\ntwo = [util, one, WORD\n#if MIN_VERSION_one(1,2,3) && !MIN_VERSION_one(1,2,4) && MIN_VERSION_base(4,20,0)\n  , \"right version\"\n#endif\n  ]\n"),
            ("src/Util.hs", "module Util where\nutil :: String\nutil = \"util of two\"\n"),
        ],
    );
    w.write("p/shsc.yaml", "name: demo\ndependencies:\n  two: ==2.0\n");
    w.write("p/Main.hs", "import Two\nimport Again (version)\nimport Data.Version (showVersion)\nimport Util\nmain :: IO ()\nmain = mapM_ putStrLn (mine : showVersion version : two)\n");
    w.write("p/src/Util.hs", "module Util where\nmine :: String\nmine = \"my own\"\n");
    w.lock();
    w
}

#[test]
fn builds_with_packages_and_notices_changes() {
    let w = world();
    let want = |mine: &str| format!("{mine}\n1.2.3\nutil of two\none util of one\ncpp\nright version\n");
    assert_eq!(w.run(), want("my own"));
    let builds = || fs::read_dir(w.dir.join("home/build")).unwrap().count();
    assert_eq!(builds(), 2, "a program and the list of what went into it");
    assert_eq!(w.run(), want("my own"));
    w.write("p/src/Util.hs", "module Util where\nmine :: String\nmine = \"changed\"\n");
    assert_eq!(w.run(), want("changed"));
    // A new file that hides an old one counts as a change too.
    w.write("p/Util.hs", "module Util where\nmine :: String\nmine = \"hidden\"\n");
    assert_eq!(w.run(), want("hidden"));
    // A damaged copy of the program must not run.
    for e in fs::read_dir(w.dir.join("home/build")).unwrap() {
        let p = e.unwrap().path();
        if p.extension().unwrap() == "exe" {
            fs::write(p, "broken").unwrap();
        }
    }
    assert_eq!(w.run(), want("hidden"));
}

#[test]
fn keeps_packages_apart() {
    let w = world();
    // `one` is only a dependency of a dependency.
    w.write("p/Main.hs", "import One\nmain :: IO ()\nmain = putStrLn one\n");
    let e = w.run();
    assert!(e.contains("could not find module `One'; it is in the package `one-1.2.3'"), "{e}");
    let o = w.shsc(&["pkg", "why", "one"]);
    assert_eq!(String::from_utf8_lossy(&o.stdout), "two-2.0\n");
}

#[test]
fn refuses_wrong_files() {
    let w = world();
    // Another archive is not the one in the store, and nothing can be fetched here.
    let other = w.lock.replacen(&sha256(b"one"), &"0".repeat(64), 1);
    w.write("p/shsc.lock", &other);
    let e = w.run();
    assert!(e.contains("SHSC_OFFLINE") || e.contains("offline"), "{e}");
    w.lock();
    // Changed after it was fetched: only `verify` looks.
    assert!(w.shsc(&["pkg", "verify"]).status.success());
    let store = w.dir.join("home/store");
    let one = fs::read_dir(&store).unwrap().map(|e| e.unwrap().path()).find(|p| Path::new(p.file_name().unwrap()).to_string_lossy().starts_with("one")).unwrap();
    fs::write(one.join("src/Util.hs"), "module Util where\n").unwrap();
    assert!(!w.shsc(&["pkg", "verify"]).status.success());
}

fn text(o: &Output) -> String {
    String::from_utf8_lossy(&o.stdout).into_owned() + &String::from_utf8_lossy(&o.stderr)
}

#[test]
fn installs_what_is_locked() {
    let w = world();
    let read = |f: &str| fs::read_to_string(w.dir.join("p").join(f)).unwrap();
    let before = read("shsc.lock");
    for args in [&["install"][..], &["install", "--locked"]] {
        let o = w.shsc(args);
        assert!(o.status.success() && text(&o) == "2 packages installed\n", "{}", text(&o));
    }
    assert_eq!(read("shsc.lock"), before);
    // A range that the locked version is in needs no new lockfile.
    w.write("p/shsc.yaml", "name: demo\ndependencies:\n  two: \">=1\"\n");
    assert!(w.shsc(&["build", "--locked"]).status.success());
    // With another one it has to change.
    w.write("p/shsc.yaml", "name: demo\ndependencies:\n  two: \">=3\"\n");
    for args in [&["install", "--locked"][..], &["build", "--locked"], &["run", "--locked"]] {
        let e = text(&w.shsc(args));
        assert!(e.contains("--locked forbids: shsc.yaml asks for two >=3, but the lockfile has 2.0"), "{e}");
    }
    fs::remove_file(w.dir.join("p/shsc.lock")).unwrap();
    let e = text(&w.shsc(&["install", "--locked"]));
    assert!(e.contains("there is no shsc.lock"), "{e}");
    for (args, why) in [(&["install", "--locked", "--update"][..], "choose one"), (&["install", "--locked", "split"], "no packages can be added"), (&["install", "--lock"], "unknown option"), (&["get", "split"], "is now `shsc install'")] {
        let o = w.shsc(args);
        assert!(!o.status.success() && text(&o).contains(why), "{}", text(&o));
    }
}

#[test]
fn several_programs() {
    let w = World::new();
    w.write("p/shsc.yaml", "name: demo\nbins:\n  - name: a\n    main: app/A.hs\n  - name: b\n    main: app/B.hs\n");
    w.write("p/app/A.hs", "import Shared\nmain = greet \"a\"\n");
    w.write("p/app/B.hs", "import System.Environment\nimport Shared\nmain = getArgs >>= greet . unwords\n");
    w.write("p/src/Shared.hs", "module Shared where\ngreet :: String -> IO ()\ngreet = putStrLn\n");
    assert_eq!(text(&w.shsc(&["run", "--bin", "a"])), "a\n");
    assert_eq!(text(&w.shsc(&["run", "--bin", "b", "x", "--release"])), "x --release\n");
    assert_eq!(text(&w.shsc(&["run", "--bin", "b", "--", "--bin", "y"])), "--bin y\n");
    let e = text(&w.shsc(&["run"]));
    assert!(e.contains("several programs, choose one with --bin NAME: a, b"), "{e}");
    let e = text(&w.shsc(&["run", "--bin", "c"]));
    assert!(e.contains("no program `c' here; there are: a, b"), "{e}");
    assert!(!w.shsc(&["build", "-o", "x"]).status.success());
    // All of them.
    let o = w.shsc(&["build"]);
    assert!(o.status.success(), "{}", text(&o));
    assert!(w.dir.join("p/a").is_file() && w.dir.join("p/b").is_file());
}

/// Each profile has its own copy among the finished builds, and the project says
/// which of them are optimized.
#[test]
fn profiles() {
    let w = World::new();
    w.write("p/Main.hs", "main = print (sum [1 .. 100 :: Int])\n");
    let clang = |args: &[&str]| {
        let mut c = Command::new(env!("CARGO_BIN_EXE_shsc"));
        c.args(args).current_dir(w.dir.join("p")).env("SHSC_HOME", w.dir.join("home")).env("SHSC_CC", "/nowhere/clang");
        !c.output().unwrap().status.success()
    };
    w.write("p/shsc.yaml", "name: demo\n");
    assert_eq!((clang(&["build"]), clang(&["build", "--release"]), clang(&["build", "-O"])), (false, true, true));
    w.write("p/shsc.yaml", "name: demo\nprofiles:\n  dev: {optimize: true}\n  release: {optimize: false}\n");
    assert_eq!((clang(&["build"]), clang(&["build", "--release"])), (true, false));
}

#[test]
fn old_files_are_converted() {
    let w = world();
    fs::remove_file(w.dir.join("p/shsc.yaml")).unwrap();
    w.write("p/shsc.mod", "-- mine\nname demo\nrequire two ==2.0\n");
    let o = w.shsc(&["install"]);
    assert!(o.status.success() && text(&o).contains("you can delete that"), "{}", text(&o));
    assert_eq!(fs::read_to_string(w.dir.join("p/shsc.yaml")).unwrap(), "# mine\nname: demo\n\ndependencies:\n  two: ==2.0\n");
}
