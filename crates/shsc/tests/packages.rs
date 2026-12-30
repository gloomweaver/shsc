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
        World { dir, lock: "version = 1\ndependencies = [\"two\"]\n".into() }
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
        let (archive, hash) = (sha256(format!("{name}{version}").as_bytes()), sha256(cabal.as_bytes()));
        self.write(&format!("home/archives/{archive}"), &format!("{entry} {tree}\n"));
        self.write(&format!("home/cabal/{hash}.cabal"), &cabal);
        let deps = if name == "two" { "[\"one\"]" } else { "[]" };
        self.lock += &format!("[[packages]]\nname = \"{name}\"\nversion = \"{version}\"\nsource = \"hackage\"\nchecksum = \"{archive}\"\nrevision = 0\ncabal-checksum = \"{hash}\"\ndependencies = {deps}\n");
    }
    /// An index of Hackage with these packages, `(name, version)`, newest first.
    fn index(&self, all: &[(&str, &str)]) {
        self.index_of(&all.iter().map(|a| (a.0, a.1, None)).collect::<Vec<_>>());
    }
    /// The same with the times when they were published.
    fn index_of(&self, all: &[(&str, &str, Option<u64>)]) {
        // An archive that is not compressed.
        let gz = |b: &[u8]| {
            let crc = !b.iter().fold(!0u32, |c, x| (0..8).fold(c ^ *x as u32, |c, _| if c & 1 == 1 { c >> 1 ^ 0xedb8_8320 } else { c >> 1 }));
            let n = b.len() as u16;
            [&[0x1f, 0x8b, 8, 0, 0, 0, 0, 0, 0, 3, 1], &n.to_le_bytes()[..], &(!n).to_le_bytes(), b, &crc.to_le_bytes(), &(b.len() as u32).to_le_bytes()].concat()
        };
        let cabals: Vec<String> = fs::read_dir(self.dir.join("home/cabal")).unwrap().map(|e| fs::read_to_string(e.unwrap().path()).unwrap()).collect();
        let (mut pack, mut table) = (vec![0; 16], String::new());
        let mut names: Vec<&str> = all.iter().map(|a| a.0).collect();
        names.dedup();
        for name in names {
            let of: Vec<(&str, Option<u64>, &String)> = all.iter().filter(|a| a.0 == name).map(|a| (a.1, a.2, cabals.iter().find(|c| c.starts_with(&format!("name: {name}\nversion: {}\n", a.1))).unwrap())).collect();
            let mut t = format!(">=0\t{}\n", of.len());
            of.iter().for_each(|(v, at, c)| t += &format!("{v}\t{}\t0\t{}{}\n", sha256(format!("{name}{v}").as_bytes()), c.len(), at.map_or(String::new(), |s| format!("\t{s}"))));
            of.iter().for_each(|(_, _, c)| t += c);
            let z = gz(t.as_bytes());
            table += &format!("{name} {} {}\n", pack.len(), z.len());
            pack.extend(z);
        }
        let at = pack.len() as u64;
        pack[..8].copy_from_slice(b"shscidx1");
        pack[8..16].copy_from_slice(&at.to_le_bytes());
        pack.extend(table.as_bytes());
        fs::create_dir_all(self.dir.join("home/index")).unwrap();
        fs::write(self.dir.join("home/index/hackage.pack"), pack).unwrap();
    }
    fn lock(&self) {
        self.write("p/shsc.lock", &self.lock);
    }
    fn shsc(&self, args: &[&str]) -> Output {
        self.shsc_in("p", args)
    }
    fn shsc_in(&self, dir: &str, args: &[&str]) -> Output {
        let mut c = Command::new(env!("CARGO_BIN_EXE_shsc"));
        c.args(args).current_dir(self.dir.join(dir)).env("SHSC_HOME", self.dir.join("home")).env("SHSC_OFFLINE", "1");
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
        &format!("{LIB}  exposed-modules: One\n  other-modules: Util, Paths_one\n  build-depends: base >=4\n").replace("build-type", "data-dir: more/data\nbuild-type"),
        &[
            ("src/One.hs", "module One (one, version, file) where\nimport Util\nimport Paths_one (getDataFileName, version)\none :: String\none = \"one \" ++ util\nfile :: IO String\nfile = getDataFileName \"one.txt\" >>= readFile\n"),
            ("more/data/one.txt", "a file of one\n"),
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
    w.write("p/shsc.toml", "name = \"demo\"\n\n[dependencies]\ntwo = \"==2.0\"\n");
    w.write("p/Main.hs", "import Two\nimport Again (file, version)\nimport Data.Version (showVersion)\nimport Util\nmain :: IO ()\nmain = file >>= putStr >> mapM_ putStrLn (mine : showVersion version : two)\n");
    w.write("p/src/Util.hs", "module Util where\nmine :: String\nmine = \"my own\"\n");
    w.lock();
    w
}

#[test]
fn builds_with_packages_and_notices_changes() {
    let w = world();
    let want = |mine: &str| format!("a file of one\n{mine}\n1.2.3\nutil of two\none util of one\ncpp\nright version\n");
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

/// What was saved for some packages must not be used for others.
#[test]
fn saved_for_the_right_version() {
    let mut w = world();
    let old = "a file of one\nmy own\n1.2.3\nutil of two\none util of one\ncpp\nright version\n";
    let new = "my own\n1.2.4\nutil of two\nother util of one\ncpp\n";
    let first = w.lock.clone();
    let two = first[first.find("[[packages]]\nname = \"two\"").unwrap()..].to_string();
    w.lock = first[..first.find("[[packages]]\nname = \"one\"").unwrap()].into();
    w.package(
        "one",
        "1.2.4",
        &format!("{LIB}  exposed-modules: One\n  other-modules: Util, Paths_one\n  build-depends: base >=4\n"),
        &[
            ("src/One.hs", "module One (one, version, file) where\nimport Util\nimport Paths_one (version)\none :: String\none = \"other \" ++ util\nfile :: IO String\nfile = pure \"\"\n"),
            ("src/Util.hs", "module Util where\nutil :: String\nutil = \"util of one\"\n"),
        ],
    );
    let second = w.lock.clone() + &two;
    for i in 0..3 {
        for (lock, want) in [(&first, old), (&second, new)] {
            w.write("p/shsc.lock", lock);
            // Finished programs are kept too, and would hide what this is about.
            let _ = fs::remove_dir_all(w.dir.join("home/build"));
            assert_eq!(w.run(), want, "round {i}");
        }
        let files = fs::read_dir(w.dir.join("home/checked")).unwrap().map(|e| e.unwrap().path());
        assert_eq!(files.filter(|p| p.extension().is_some_and(|e| e == "mods")).count(), 2);
    }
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
    let other = w.lock.replacen(&sha256(b"one1.2.3"), &"0".repeat(64), 1);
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
    w.write("p/shsc.toml", "name = \"demo\"\n\n[dependencies]\ntwo = \">=1\"\n");
    assert!(w.shsc(&["build", "--locked"]).status.success());
    // With another one it has to change.
    w.write("p/shsc.toml", "name = \"demo\"\n\n[dependencies]\ntwo = \">=3\"\n");
    for args in [&["install", "--locked"][..], &["build", "--locked"], &["run", "--locked"]] {
        let e = text(&w.shsc(args));
        assert!(e.contains("--locked forbids: shsc.toml asks for two >=3, but the lockfile has 2.0"), "{e}");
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
    w.write("p/shsc.toml", "name = \"demo\"\n\n[[bins]]\nname = \"a\"\nmain = \"app/A.hs\"\n\n[[bins]]\nname = \"b\"\nmain = \"app/B.hs\"\n");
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
    w.write("p/shsc.toml", "name = \"demo\"\n");
    assert_eq!((clang(&["build"]), clang(&["build", "--release"]), clang(&["build", "-O"])), (false, true, true));
    w.write("p/shsc.toml", "name = \"demo\"\n\n[profiles.dev]\noptimize = true\n\n[profiles.release]\noptimize = false\n");
    assert_eq!((clang(&["build"]), clang(&["build", "--release"])), (true, false));
}

#[test]
fn old_files_are_converted() {
    let w = world();
    fs::remove_file(w.dir.join("p/shsc.toml")).unwrap();
    w.write("p/shsc.mod", "-- mine\nname demo\nrequire two ==2.0\n");
    let o = w.shsc(&["install"]);
    assert!(o.status.success() && text(&o).contains("you can delete that"), "{}", text(&o));
    assert_eq!(fs::read_to_string(w.dir.join("p/shsc.toml")).unwrap(), "# mine\nname = \"demo\"\n\n[dependencies]\ntwo = \"==2.0\"\n");
}

/// A project from when its file was YAML, with that lockfile.
#[test]
fn yaml_becomes_toml() {
    let w = world();
    let file = |f: &str| w.dir.join("p").join(f);
    let toml = fs::read_to_string(file("shsc.toml")).unwrap();
    let old = "# mine\nname: demo\n\ndependencies:\n  two: ==2.0   # why\n";
    let entry = |p: &str| p.replace(" = ", ": ").lines().enumerate().map(|(i, l)| format!("  {} {l}\n", if i == 0 { "-" } else { " " })).collect::<String>();
    let lock = format!("# Generated by shsc.\nversion: 1\n\ndependencies:\n  - two\n\npackages:\n{}", w.lock.split("[[packages]]\n").skip(1).map(entry).collect::<String>());
    fs::remove_file(file("shsc.toml")).unwrap();
    w.write("p/shsc.yaml", old);
    w.write("p/shsc.lock", &lock);
    // It is not made anew over the old one.
    assert!(text(&w.shsc(&["init"])).contains("there is a shsc.yaml here; `shsc install' makes a shsc.toml from it"));
    let o = text(&w.shsc(&["install", "--locked"]));
    assert!(o.contains("shsc.toml from shsc.yaml, which is not used any more; you can delete that"), "{o}");
    assert_eq!(fs::read_to_string(file("shsc.toml")).unwrap(), "# mine\nname = \"demo\"\n\n[dependencies]\ntwo = \"==2.0\"  # why\n");
    let new = fs::read_to_string(file("shsc.lock")).unwrap();
    assert!(new.contains("\nversion = 1\n") && new.contains("[[packages]]\nname = \"one\"\nversion = \"1.2.3\"\n"), "{new}");
    // The old one stays, and is not passed over in silence.
    assert_eq!(fs::read_to_string(file("shsc.yaml")).unwrap(), old);
    let o = text(&w.shsc(&["install"]));
    assert_eq!(o.matches("shsc.yaml is not used, because there is a shsc.toml; you can delete it").count(), 1, "{o}");
    assert_eq!(fs::read_to_string(file("shsc.lock")).unwrap(), new);
    fs::remove_file(file("shsc.yaml")).unwrap();
    assert!(w.run().ends_with("right version\n"));

    // Errors are at the lines of the file that is there, and nothing is written.
    fs::remove_file(file("shsc.toml")).unwrap();
    w.write("p/shsc.yaml", "name: demo\n\nversion: x\n");
    let o = text(&w.shsc(&["install"]));
    assert!(o.contains("shsc.yaml:3: `x' is not a version") && !file("shsc.toml").exists(), "{o}");
    fs::remove_file(file("shsc.yaml")).unwrap();

    // A package in a folder is read as it is.
    w.write("core/shsc.yaml", "name: core\nversion: 0.1\n");
    w.write("core/Core.hs", "module Core where\ncore = 5\n");
    w.write("p/shsc.toml", &toml.replace("two = \"==2.0\"", "core = {path = \"../core\"}"));
    w.write("p/Main.hs", "import Core\nmain = print core\n");
    fs::remove_dir_all(w.dir.join("p/src")).unwrap();
    assert!(w.shsc(&["install"]).status.success());
    assert_eq!(w.run(), "5\n");
    assert!(!w.dir.join("core/shsc.toml").exists());
}

/// GHC brings this header, so packages do not say that they need it.
#[test]
#[cfg(target_os = "macos")]
fn header_of_libffi() {
    let mut w = World::new();
    let lib = format!("{LIB}  exposed-modules: F\n  build-depends: base\n");
    w.package("f", "1.0", &lib, &[("src/F.hsc", "module F where\n#include <ffi.h>\nok :: Int\nok = #const FFI_OK\n")]);
    w.write("p/shsc.toml", "name = \"p\"\n[dependencies]\nf = \"*\"\n");
    w.write("p/Main.hs", "import F\nmain = print ok\n");
    w.lock = w.lock.replace("[\"two\"]", "[\"f\"]");
    w.lock();
    assert_eq!(w.run(), "0\n");
}

#[test]
fn needs_a_newer_shsc() {
    let w = World::new();
    let main = "name = \"demo\"\n[dependencies]\ncore = {path = \"../core\"}\n";
    w.write("core/shsc.toml", "name = \"core\"\nversion = \"0.1\"\nshsc-version = \"999.0\"\n");
    w.write("core/Core.hs", "module Core where\ncore = 5\n");
    w.write("p/Main.hs", "import Core\nmain = print core\n");
    w.write("p/shsc.toml", main);
    let o = text(&w.shsc(&["install"]));
    assert!(o.contains("core/shsc.toml:3: core needs shsc 999.0 or later, but this is "), "{o}");
    w.write("p/shsc.toml", &format!("shsc-version = \"999.0\"\n{main}"));
    for c in [&["install"][..], &["build"], &["run"], &["link", "m"]] {
        let o = w.shsc(c);
        assert!(!o.status.success() && text(&o).contains("p/shsc.toml:1: demo needs shsc 999.0 or later"), "{}", text(&o));
    }
}

/// What pkg-config says decides; the lockfile only remembers it.
#[test]
fn c_libraries() {
    let w = World::new();
    let pc = |version: &str| {
        w.write("bin/text", &format!("#!/bin/sh\n[ \"$2\" = demo ] || exit 1\ncase $1 in --modversion) echo {version};; --libs) echo -lm;; esac\n"));
        // A program that this process has written itself may still be open in what
        // another test starts, and does not run then.
        let made = Command::new("sh").args(["-c", "cat bin/text > bin/pkg-config && chmod 755 bin/pkg-config"]).current_dir(&w.dir).status();
        assert!(made.unwrap().success());
    };
    let sh = |args: &[&str], ok: bool| {
        let mut c = Command::new(env!("CARGO_BIN_EXE_shsc"));
        let path = format!("{}:{}", w.dir.join("bin").display(), std::env::var("PATH").unwrap());
        c.args(args).current_dir(w.dir.join("p")).env("SHSC_HOME", w.dir.join("home")).env("SHSC_OFFLINE", "1").env("PATH", path);
        let o = c.output().unwrap();
        assert_eq!(o.status.success(), ok, "{args:?}: {}", text(&o));
        text(&o)
    };
    let file = |f: &str| fs::read_to_string(w.dir.join("p").join(f)).unwrap();
    pc("3.45.1");
    w.write("p/shsc.toml", "name = \"demo\"\n");
    w.write("p/Main.hs", "import C \"math.h\" as M\nmain = M.floor 2.5 >>= print\n");
    assert!(sh(&["link", "demo@>=3.40"], true).contains("Linked demo 3.45.1 with -lm (pkg-config)"));
    assert_eq!(file("shsc.toml"), "name = \"demo\"\n\n[c-libs]\ndemo = \">=3.40\"\n");
    let lock = file("shsc.lock");
    assert!(lock.ends_with("[[c-libs]]\nname = \"demo\"\nversion = \"3.45.1\"\nsource = \"pkg-config\"\n"), "{lock}");
    assert_eq!(sh(&["run", "--locked"], true), "2.0\n");
    // Another machine: a note, and the lockfile stays.
    pc("3.50");
    let e = sh(&["install", "--locked"], true);
    assert!(e.contains("has the C library demo 3.45.1, but this machine has 3.50"), "{e}");
    w.write("p/Main.hs", "import C \"math.h\" as M\nmain = M.floor 3.5 >>= print\n");
    let e = sh(&["run", "--locked"], true);
    assert_eq!((e.matches("3.0\n").count(), e.matches("this machine has 3.50").count()), (1, 1), "{e}");
    assert_eq!(file("shsc.lock"), lock);
    sh(&["install", "--update"], true);
    assert!(file("shsc.lock").contains("version = \"3.50\"\n"));
    // The range is not only a note.
    pc("3.39");
    for c in ["install", "link"] {
        let e = sh(if c == "link" { &["link", "demo"] } else { &["install"] }, false);
        assert!(e.contains("asks for the C library demo >=3.40, but this machine has 3.39"), "{e}");
    }
    w.write("p/Main.hs", "import C \"math.h\" as M\nmain = M.floor 4.5 >>= print\n");
    assert!(sh(&["run"], false).contains("this machine has 3.39"));
    let e = sh(&["link", "nosuchlamp"], false);
    assert!(e.contains("Could not find C library 'nosuchlamp' via pkg-config or -lnosuchlamp"), "{e}");
    // Written by hand, it is new to the lockfile.
    pc("3.41");
    w.write("p/shsc.toml", "name = \"demo\"\n\n[c-libs]\ndemo = \"*\"\nown = {libs = \"-lm\"}\n");
    assert!(sh(&["install", "--locked"], false).contains("the C library own is new in shsc.toml"));
    assert!(sh(&["install"], true).contains("+ C library own unknown"));
    assert!(file("shsc.lock").contains("version = \"3.50\"\n") && file("shsc.lock").contains("version = \"unknown\"\nsource = \"flags\"\n"));
    sh(&["unlink", "demo", "own"], true);
    assert!(!file("shsc.lock").contains("c-libs"));
}

#[test]
fn c_files() {
    let w = World::new();
    w.write("p/shsc.toml", "name = \"demo\"\n");
    w.write("p/cbits/vec.h", "typedef struct { double x, y; } Vec;\nVec vec_add(Vec a, Vec b);\n");
    w.write("p/cbits/vec.c", "#include \"vec.h\"\n#include \"by.h\"\nVec vec_add(Vec a, Vec b) { return (Vec){ a.x + b.x BY, a.y + b.y }; }\n");
    w.write("p/cbits/by.h", "#define BY\n");
    w.write("p/Main.hs", "import C \"cbits/vec.h\" as V\nmain = V.vec_add (V.Vec 1 2) (V.Vec 3 4) >>= print . V.vec_x\n");
    let e = w.run();
    assert!(e.contains("declares `vec_add', but nothing that is linked has it; add the C file next to it with `shsc link ./cbits/vec.c'"), "{e}");
    assert_eq!(text(&w.shsc(&["link", "./cbits/vec.c"])), "Linked vec, built from cbits/vec.c\n");
    assert_eq!(fs::read_to_string(w.dir.join("p/shsc.toml")).unwrap(), "name = \"demo\"\n\n[c-libs]\nvec = {sources = [\"cbits/vec.c\"]}\n");
    // The files are in the project, so there is nothing to lock.
    assert!(!w.dir.join("p/shsc.lock").exists());
    assert_eq!(w.run(), "4.0\n");
    // A header that only the C file reads.
    w.write("p/cbits/by.h", "#define BY * 10\n");
    assert_eq!(w.run(), "31.0\n");
    w.write("p/cbits/by.h", "#define BY * oops\n");
    let e = w.run();
    assert!(e.starts_with("the C code of vec does not compile:\n") && e.contains("oops"), "{e}");
    w.write("p/cbits/by.h", "#define BY\n");
    // The file itself, whether it is linked as well or not.
    w.write("p/Main.hs", "import C \"cbits/vec.c\" as V\nmain = V.vec_add (V.Vec 1 2) (V.Vec 3 4) >>= print . V.vec_y\n");
    assert_eq!(w.run(), "6.0\n");
    assert_eq!(text(&w.shsc(&["unlink", "vec"])), "Unlinked vec\n");
    assert_eq!(w.run(), "6.0\n");
    // A folder, where new files count and programs do not.
    w.write("p/Main.hs", "import C \"vec.h\" as V\nmain = V.vec_add (V.Vec 1 2) (V.Vec 3 4) >>= print . V.vec_x\n");
    w.write("p/cbits/test.c", "int main(void) { return 1; }\n");
    assert_eq!(text(&w.shsc(&["link", "./cbits"])), "Linked cbits, built from cbits\n");
    assert_eq!(w.run(), "4.0\n");
    w.write("p/cbits/more.c", "int more(void) { return 5; }\n");
    w.write("p/cbits/more.h", "int more(void);\n");
    w.write("p/Main.hs", "import C \"more.h\" as M\nmain = M.more >>= print\n");
    assert_eq!(w.run(), "5\n");
    // A Makefile that is only for tests.
    w.write("p/cbits/Makefile", "all:\n\t@echo nothing\n");
    let e = w.run();
    assert!(e.contains("5\n") && e.contains("the Makefile of cbits makes no library, so its C files are compiled"), "{e}");
    assert_eq!(w.run(), "5\n");
}

/// The build systems, each for a folder of the project.
#[test]
fn c_builds() {
    let there = |p: &str| Command::new(p).arg("--version").output().is_ok_and(|o| o.status.success());
    if !there("make") {
        return eprintln!("there is no make here");
    }
    let w = World::new();
    let link = |args: &[&str]| {
        let o = w.shsc(&[&["link"], args].concat());
        assert!(o.status.success(), "{args:?}: {}", text(&o));
        text(&o)
    };
    let bad = |args: &[&str]| {
        let o = w.shsc(&[&["link"], args].concat());
        assert!(!o.status.success(), "{args:?}: {}", text(&o));
        text(&o)
    };
    let toml = || fs::read_to_string(w.dir.join("p/shsc.toml")).unwrap();
    let source = |d: &str| {
        w.write(&format!("p/{d}/{d}.h"), &format!("double {d}_f(double x);\n"));
        w.write(&format!("p/{d}/{d}.c"), &format!("#include <math.h>\n#include \"{d}.h\"\n#ifndef BY\n#define BY 1\n#endif\ndouble {d}_f(double x) {{ return BY * sqrt(x); }}\n"));
    };
    let main = |d: &str| w.write("p/Main.hs", &format!("import C \"{d}.h\" as X\nmain = X.{d}_f 9 >>= print\n"));
    w.write("p/shsc.toml", "name = \"demo\"\n");

    // The default goal needs what is not here, and nothing says how to install.
    source("mk");
    let rules = "all: prog libmk.a\nprog: mk.o\n\t$(CC) mk.o -lno-such-library -o prog\nlibmk.a: mk.o\n\t$(AR) rcs $@ mk.o\n";
    w.write("p/mk/Makefile", rules);
    assert_eq!(link(&["./mk"]), "Linked mk, built from mk\nBuilding mk with make\n");
    main("mk");
    assert_eq!(w.run(), "3.0\n");
    // Nothing was written next to the source, and a change is seen.
    assert_eq!(fs::read_dir(w.dir.join("p/mk")).unwrap().count(), 3);
    w.write("p/mk/mk.c", "double mk_f(double x) { return x + 1; }\n");
    assert!(w.run().starts_with("10.0\n"));
    source("mk");
    link(&["./mk", "--make", "libmk.a CFLAGS=-DBY=5"]);
    assert!(toml().contains("mk = {path = \"mk\", make = \"libmk.a CFLAGS=-DBY=5\"}"), "{}", toml());
    assert_eq!(w.run(), "15.0\n");

    // With an install, to where it is told. One that goes to the system is not run.
    source("inst");
    let rules = "libinst.a: inst.o\n\t$(AR) rcs $@ inst.o\ninstall: libinst.a\n\tmkdir -p $(PREFIX)/lib $(PREFIX)/include/inst\n\tcp libinst.a $(PREFIX)/lib\n\tcp inst.h $(PREFIX)/include/inst\n\ttouch $(PREFIX)/marker\n";
    w.write("p/inst/Makefile", rules);
    link(&["./inst"]);
    main("inst");
    assert_eq!(w.run(), "3.0\n");
    let built = |name: &str, file: &str| {
        let dirs = fs::read_dir(w.dir.join("home/c")).unwrap().map(|e| e.unwrap().path());
        let outs = dirs.filter(|d| d.file_name().unwrap().to_string_lossy().starts_with(&format!("{name}-"))).flat_map(|d| fs::read_dir(d).unwrap().map(|e| e.unwrap().path()).collect::<Vec<_>>());
        outs.filter(|o| o.file_name().unwrap().to_string_lossy().starts_with("out-") && o.join(file).exists()).count()
    };
    assert_eq!(built("inst", "marker"), 1);
    source("sys");
    let evil = w.dir.join("evil");
    w.write("p/sys/Makefile", &format!("libsys.a: sys.o\n\t$(AR) rcs $@ sys.o\ninstall: libsys.a\n\ttouch {}\n\tcp libsys.a /usr/local/lib/no-such-folder/x\n", evil.display()));
    link(&["./sys"]);
    main("sys");
    assert_eq!((w.run().as_str(), evil.exists()), ("3.0\n", false));

    // A script `configure' that says what it knows.
    source("conf");
    w.write("p/conf/configure", "#!/bin/sh\ncase $1 in --help) echo '  --static  only that'; exit;; esac\nfor a; do case $a in --prefix=*) p=${a#*=};; --static) s=1;; --by=*) b=${a#*=};; *) echo \"unknown $a\"; exit 1;; esac; done\n[ \"$s\" ] || exit 1\nsed \"s|@P@|$p|g;s|@B@|${b:-1}|\" Makefile.in > Makefile\n");
    w.write("p/conf/Makefile.in", "libconf.a: conf.c\n\t$(CC) -DBY=@B@ -c conf.c\n\t$(AR) rcs $@ conf.o\ninstall: libconf.a\n\tmkdir -p $(DESTDIR)@P@/lib $(DESTDIR)@P@/include\n\tcp libconf.a $(DESTDIR)@P@/lib\n\tcp conf.h $(DESTDIR)@P@/include\n");
    link(&["./conf", "--configure", "--by=2"]);
    main("conf");
    assert_eq!(w.run(), "6.0\n");

    // Commands, and what they make.
    source("own");
    w.write("p/own/SConstruct", "");
    let e = bad(&["./own"]);
    assert!(e.contains("own is built with SConstruct, which shsc does not know") && e.contains("--command \"scons\""), "{e}");
    link(&["./own", "--command", "mkdir -p o && cc -DBY=3 -c own.c -o o/own.o", "--command", "ar rcs o/libown.a o/own.o", "--library", "o/libown.a", "--include", "."]);
    assert!(toml().contains("library = [\"o/libown.a\"]"), "{}", toml());
    main("own");
    assert_eq!(w.run(), "9.0\n");
    let e = bad(&["./own", "--command", "true", "--library", "o/libx.a"]);
    assert!(e.contains("left no o/libx.a"), "{e}");

    // What cannot be worked out is said.
    let e = bad(&["./sys", "--make", "sys.o"]);
    assert!(e.contains("sys was built with make, but it installed nothing and left no lib*.a") && e.contains("--make \"TARGET\" --library libsys.a"), "{e}");
    assert!(bad(&["./sys", "--build", "meson"]).contains("sys has nothing for meson, only for: make"));
    assert!(bad(&["./sys", "-DX=1"]).contains("sys is not built with them"));
    assert!(bad(&["m", "--make", "x"]).contains("only --cflags and --libs are for a library of the system"));

    // The editor finds the C code of all of them.
    for lib in ["mk", "inst", "conf", "own"] {
        assert!(built(lib, "bodies") > 0, "{lib}");
    }
    let lists: Vec<String> = fs::read_dir(w.dir.join("home/c")).unwrap().flat_map(|d| fs::read_dir(d.unwrap().path()).unwrap().map(|e| e.unwrap().path()).collect::<Vec<_>>()).filter_map(|o| fs::read_to_string(o.join("bodies")).ok()).collect();
    for lib in ["mk", "inst", "conf", "own"] {
        let line = format!("body\t{lib}_f\t6\t{}\n", fs::canonicalize(w.dir.join(format!("p/{lib}/{lib}.c"))).unwrap().display());
        assert!(lists.iter().any(|l| l.contains(&line)), "{line}{lists:?}");
    }

    if there("meson") && there("ninja") {
        source("mes");
        w.write("p/mes/meson.build", "project('mes', 'c', version: '1.2')\nif get_option('tests')\n  error('no tests')\nendif\nm = meson.get_compiler('c').find_library('m', required: false)\nl = library('mes', 'mes.c', c_args: '-DBY=' + get_option('by'), dependencies: m, install: true)\ninstall_headers('mes.h')\n");
        w.write("p/mes/meson_options.txt", "option('tests', type: 'boolean', value: true)\noption('by', type: 'string', value: '1')\n");
        link(&["./mes", "-Dby=4"]);
        assert!(toml().contains("meson = {by = \"4\"}"), "{}", toml());
        main("mes");
        assert_eq!(w.run(), "12.0\n");
    }
    if there("autoreconf") && there("aclocal") && (there("libtoolize") || there("glibtoolize")) {
        source("auto");
        w.write("p/auto/configure.ac", "AC_INIT([auto], [1.0])\nAM_INIT_AUTOMAKE([foreign])\nAC_PROG_CC\nAM_PROG_AR\nLT_INIT\nAC_CONFIG_FILES([Makefile])\nAC_OUTPUT\n");
        w.write("p/auto/Makefile.am", "lib_LTLIBRARIES = libauto.la\nlibauto_la_SOURCES = auto.c\nlibauto_la_LIBADD = -lm\ninclude_HEADERS = auto.h\n");
        link(&["./auto", "--cflags", "-DBY=7"]);
        main("auto");
        assert_eq!(w.run(), "21.0\n");
    }
}

/// A repository with a submodule, both in the store already.
#[test]
fn c_submodules() {
    let mut w = World::new();
    let commits = ["c".repeat(40), "d".repeat(40)];
    let mut trees = Vec::new();
    let mut known = Vec::new();
    for (i, files) in [&[("top.h", "int top(void);\n"), ("top.c", "#include \"deps/in/in.h\"\nint top(void) { return IN; }\n"), (".gitmodules", "[submodule \"in\"]\n\tpath = deps/in\n\turl = ../in\n")][..], &[("in.h", "#define IN 42\n")]].iter().enumerate() {
        w.package(["top", "in"][i], "1", "", files);
        let new = fs::read_dir(w.dir.join("home/store")).unwrap().map(|e| e.unwrap().path()).find(|p| !known.contains(p)).unwrap();
        let tree = store::tree_hash(&new).unwrap();
        w.write(&format!("home/archives/github+a+{}+{}", ["top", "in"][i], commits[i]), &format!("{} {tree}\n", new.file_name().unwrap().to_str().unwrap()));
        known.push(new);
        trees.push(tree);
    }
    // The hash is of all files together.
    let all = w.dir.join("all");
    store::copy_all(&known[0], &all).unwrap();
    store::copy_all(&known[1], &all.join("deps/in")).unwrap();
    let tree = store::tree_hash(&all).unwrap();
    w.write("p/shsc.toml", "name = \"demo\"\n\n[c-libs]\n\"github.com/a/top\" = \"v1\"\n");
    w.write("p/Main.hs", "import C \"top.h\" as T\nmain = T.top >>= print\n");
    let lock = format!("version = 1\n\n[[c-libs]]\nname = \"top\"\nsource = \"github.com/a/top\"\nref = \"v1\"\ncommit = \"{}\"\nchecksum = \"{tree}\"\n[c-libs.submodules]\n\"deps/in\" = \"github.com/a/in@{}\"\n", commits[0], commits[1]);
    w.write("p/shsc.lock", &lock);
    assert_eq!(text(&w.shsc(&["run", "--locked"])), "42\n");
    w.write("p/shsc.lock", &lock.replace(&tree, &trees[0]));
    assert!(w.run().contains("but shsc.lock says"));
}

/// A repository with cmake that is in the store already, as there is no network here.
#[test]
fn c_projects() {
    if Command::new("cmake").arg("--version").output().is_err() {
        return eprintln!("there is no cmake here");
    }
    let mut w = World::new();
    let cmake = "cmake_minimum_required(VERSION 3.10)\nproject(geo C)\nadd_library(geo src/geo.c)\ntarget_compile_definitions(geo PRIVATE BY=${BY})\ntarget_link_libraries(geo PRIVATE m)\nif(APPLE)\ntarget_link_libraries(geo PRIVATE \"-framework IOKit\" \"-framework CoreFoundation\" \"-framework Cocoa\")\nendif()\ninstall(TARGETS geo DESTINATION lib)\ninstall(FILES geo.h DESTINATION include)\n";
    let files = [("CMakeLists.txt", cmake), ("geo.h", "double geo_len(double x);\n"), ("src/geo.c", "#include <math.h>\ndouble geo_len(double x) { return BY * sqrt(x); }\n")];
    w.package("geo", "1", "", &files);
    let store = fs::read_dir(w.dir.join("home/store")).unwrap().next().unwrap().unwrap().path();
    let tree = store::tree_hash(&store).unwrap();
    let commit = "c".repeat(40);
    w.write(&format!("home/archives/github+a+geo+{commit}"), &format!("{} {tree}\n", store.file_name().unwrap().to_str().unwrap()));
    let toml = "name = \"demo\"\n\n[c-libs]\n\"github.com/a/geo\" = {ref = \"v1\", cmake = {BY = \"2\"}}\n";
    let main = "import C \"geo.h\" as G\nmain = G.geo_len 9 >>= print\n";
    let lock = format!("version = 1\n\n[[c-libs]]\nname = \"geo\"\nsource = \"github.com/a/geo\"\nref = \"v1\"\ncommit = \"{commit}\"\nchecksum = \"{tree}\"\n");
    for p in ["p", "q"] {
        w.write(&format!("{p}/shsc.toml"), toml);
        w.write(&format!("{p}/shsc.lock"), &lock);
        w.write(&format!("{p}/Main.hs"), main);
    }
    // Like a fresh clone.
    let o = w.shsc(&["run", "--locked"]);
    assert_eq!(text(&o), "6.0\nBuilding geo with cmake, once for this machine\n");
    assert_eq!(fs::read_to_string(w.dir.join("p/shsc.lock")).unwrap(), lock);
    let second = Command::new(env!("CARGO_BIN_EXE_shsc")).arg("run").current_dir(w.dir.join("q")).env("SHSC_HOME", w.dir.join("home")).env("SHSC_OFFLINE", "1").output().unwrap();
    assert_eq!(text(&second), "6.0\n");
    // Nothing was written to the source.
    assert_eq!(store::tree_hash(&store).unwrap(), tree);
    // The editor can find the C code, in the store and not in the copy that was built.
    let mut found = Vec::new();
    for lib in fs::read_dir(w.dir.join("home/c")).unwrap().map(|e| e.unwrap().path()) {
        for out in fs::read_dir(lib).unwrap().map(|e| e.unwrap().path()) {
            found.extend(fs::read_to_string(out.join("bodies")));
        }
    }
    assert_eq!(found, [format!("body\tgeo_len\t2\t{}\n", store.join("src/geo.c").display())]);
    let l = text(&w.shsc(&["link"]));
    assert_eq!(l, "geo, built from github.com/a/geo v1\n");
    // Another option is another build, and other files than the lockfile says are refused.
    w.write("p/shsc.toml", &toml.replace("BY = \"2\"", "BY = \"oops\""));
    let e = w.run();
    assert!(e.contains("cannot build geo with cmake:") && e.contains("oops") && e.contains("Everything it said is in"), "{e}");
    w.write("p/shsc.toml", toml);
    w.write("p/shsc.lock", &lock.replace(&tree, &"0".repeat(64)));
    assert!(w.run().contains("but shsc.lock says 000"));
    w.write("p/shsc.lock", &lock);
    w.write("p/shsc.toml", "name = \"demo\"\n");
    let e = text(&w.shsc(&["run", "--locked"]));
    assert!(e.contains("the C library geo is not in shsc.toml any more"), "{e}");
}

#[test]
fn new_projects() {
    let w = World::new();
    let ok = |args: &[&str]| {
        let o = w.shsc(args);
        assert!(o.status.success(), "{args:?}: {}", text(&o));
        text(&o)
    };
    // In a new folder, here, and somewhere else; the folder's own name counts.
    assert_eq!(ok(&["init", "my_app"]), "Made my_app/shsc.toml\nMade my_app/src/Main.hs\nMade my_app/.gitignore\nNext: cd my_app && shsc run\n");
    assert_eq!(ok(&["init", "."]), "Made shsc.toml\nMade src/Main.hs\nMade .gitignore\nNext: shsc run\n");
    ok(&["init", "../other"]);
    let read = |f: &str| fs::read_to_string(w.dir.join(f)).unwrap();
    for (f, name) in [("p/my_app", "my-app"), ("p", "p"), ("other", "other")] {
        assert!(read(&format!("{f}/shsc.toml")).contains(&format!("\nname = \"{name}\"\n")));
        assert!(read(&format!("{f}/.gitignore")).ends_with(&format!("\n/{name}\n")));
    }
    assert_eq!(w.run(), "Hello, world!\n");
    ok(&["fmt", "--check"]);
    ok(&["lint"]);
    ok(&["build"]);
    assert!(w.dir.join("p/p").is_file());
    for (args, why) in [(["init", "."], "exists already"), (["init", "my_app"], "exists already"), (["init", "--lib"], "unknown option"), (["init", ""], "write the name")] {
        let o = w.shsc(&args);
        assert!(!o.status.success() && text(&o).contains(why), "{}", text(&o));
    }
}

/// `shsc init` around files that are there already.
#[test]
fn projects_with_code() {
    let w = World::new();
    let main = "import Data.Thing\nimport Util\nmain = print (thing + util)\n";
    w.write("p/app/Main.hs", main);
    w.write("p/app/tool.hs", "import Data.Thing\n\nmain :: IO ()\nmain = print thing\n");
    w.write("p/app/Util.hs", "module Util where\nutil :: Int\nutil = 1\n");
    w.write("p/src/Data/Thing.hs", "module Data.Thing where\nthing :: Int\nthing = 2\n");
    w.write("p/Setup.hs", "import Distribution.Simple\nmain = defaultMain\n");
    w.write("p/.gitignore", "mine\n");
    // A program cannot be written where a folder is.
    w.write("p/tool/x", "");
    let o = text(&w.shsc(&["init"]));
    assert_eq!(o, "Made shsc.toml\nNext: shsc run --bin p\n");
    let read = |f: &str| fs::read_to_string(w.dir.join(f)).unwrap();
    assert_eq!((read("p/.gitignore").as_str(), read("p/app/Main.hs").as_str(), w.dir.join("p/src/Main.hs").exists()), ("mine\n", main, false));
    assert_eq!(text(&w.shsc(&["run", "--bin", "p"])), "3\n");
    assert_eq!(text(&w.shsc(&["run", "--bin", "tool-bin"])), "2\n");
    let o = w.shsc(&["build"]);
    assert!(o.status.success(), "{}", text(&o));

    // Only modules.
    w.write("p/lib/src/A.hs", "module A where\n");
    assert!(text(&w.shsc(&["init", "lib"])).contains("There is no program"));
    assert!(!w.dir.join("p/lib/src/Main.hs").exists() && !w.dir.join("p/lib/.gitignore").exists());
}

/// Files without a project that name packages in their imports.
#[test]
fn single_files() {
    let mut w = World::new();
    let abc = |v: &str| format!("module Abc (abc) where\nabc :: String\nabc = \"abc {v}\"\n");
    let lib = |m: &str| format!("{LIB}  exposed-modules: {m}\n  build-depends: base\n");
    w.package("abc", "1.1", &lib("Abc"), &[("src/Abc.hs", &abc("1.1"))]);
    w.package("abc", "1.0", &lib("Abc"), &[("src/Abc.hs", &abc("1.0"))]);
    w.package("def", "2", &format!("{LIB}  exposed-modules: Def\n  build-depends: base, abc\n"), &[("src/Def.hs", "module Def where\nimport Abc\ndef :: String\ndef = \"def with \" ++ abc\n")]);
    w.index(&[("abc", "1.1"), ("abc", "1.0"), ("def", "2")]);
    let main = "import \"abc@1.0\" Abc\nimport \"def\" Def (def)\nimport Near\nimport \"base\" Data.List (sort)\nmain = mapM_ putStrLn (sort [def, abc, near])\n";
    w.write("p/a.hs", main);
    w.write("p/Near.hs", "module Near where\nimport \"abc\" Abc\nnear :: String\nnear = \"near \" ++ abc\n");
    let o = text(&w.shsc(&["run", "a.hs"]));
    assert!(o.contains("abc 1.0\ndef with abc 1.0\nnear abc 1.0\n") && o.contains("note: def is 2 here") && !o.contains("abc is"), "{o}");
    // The second time there is nothing to say, and there is nothing new next to the file.
    assert_eq!(text(&w.shsc(&["run", "a.hs"])), "abc 1.0\ndef with abc 1.0\nnear abc 1.0\n");
    let mut l: Vec<String> = fs::read_dir(w.dir.join("p")).unwrap().map(|e| e.unwrap().file_name().into_string().unwrap()).collect();
    l.sort();
    assert_eq!(l, ["Near.hs", "a.hs"]);
    assert!(text(&w.shsc(&["run", "--locked", "a.hs"])).contains("--locked is for projects"));

    // A version without a mark stays the same here, also when there is a newer one.
    w.write("p/b.hs", "import \"abc\" Abc\nmain = putStrLn abc\n");
    w.index(&[("abc", "1.0")]);
    assert!(text(&w.shsc(&["run", "b.hs"])).contains("abc 1.0\n"));
    w.index(&[("abc", "1.1"), ("abc", "1.0"), ("def", "2")]);
    w.write("p/b.hs", "import \"abc\" Abc\nmain = putStrLn (abc ++ \"!\")\n");
    assert_eq!(text(&w.shsc(&["run", "b.hs"])), "abc 1.0!\n");

    let fails = |main: &str, why: &str| {
        w.write("p/c.hs", &format!("{main}\nmain = pure ()\n"));
        let o = w.shsc(&["build", "c.hs"]);
        assert!(!o.status.success() && text(&o).contains(why), "{}", text(&o));
    };
    fails("import \"abc@1.1\" Abc\nimport \"abc@1.0\" Abc", "c.hs:2:1: error: this asks for abc 1.0, but c.hs:1 asks for 1.1; a program has one version");
    fails("import \"abc@3\" Abc", "the program needs abc ==3");
    fails("import \"abc\" Abd", "c.hs:1:1: error: the package `abc' has no module `Abd'");
    fails("import \"base@3\" Data.List", "base is always the version");
    fails("import \"a b\" Data.List", "`a b' is not the name of a package");
    fails("import Abc", "could not find module `Abc'");

    // `shsc.toml` decides where there is one.
    w.write("p/shsc.toml", "name = \"demo\"\n\n[dependencies]\nabc = \"==1.1\"\n");
    w.write("p/c.hs", "import \"abc@1.1\" Abc\nmain = putStrLn abc\n");
    assert!(text(&w.shsc(&["run", "c.hs"])).contains("abc 1.1\n"));
    fails("import \"abc@1.0\" Abc", "this import asks for abc 1.0, but 1.1 is what is used here; shsc.toml decides");
    fails("import \"def@2\" Def", "`def' is not among the dependencies here; `shsc install def@2' adds it");
}

/// `index-state`: versions as of a date.
#[test]
fn as_of_a_date() {
    let w = old_and_new();
    let toml = |state: &str| w.write("p/shsc.toml", &format!("name = \"demo\"\n{state}[dependencies]\nabc = \"*\"\n"));
    w.write("p/Main.hs", "import Abc\nmain = putStrLn abc\n");
    let run = || text(&w.shsc(&["run"]));
    toml("index-state = 2018-05-01\n");
    assert!(run().contains("abc 1.0\n"));
    assert!(fs::read_to_string(w.dir.join("p/shsc.lock")).unwrap().contains("\nindex-state = 2018-05-01\n"));
    assert_eq!(run(), "abc 1.0\n");
    // Another date is a reason to choose again, but not for more than has to change.
    toml("index-state = 2024-01-01T00:00:00Z\n");
    assert!(text(&w.shsc(&["build", "--locked"])).contains("`index-state' in shsc.toml has changed"));
    assert!(run().contains("abc 1.0\n"));
    assert!(w.shsc(&["install", "--update"]).status.success());
    assert!(run().contains("abc 2.0\n"));
    toml("index-state = 2018-05-01\n");
    assert!(run().contains("abc 1.0\n"));

    let o = text(&w.shsc(&["install", "abc@2.0"]));
    assert!(o.contains("abc exists as 1.0") && o.contains("only versions up to 2018-05-01 and those of GHC 9.10.3 count, because of `index-state' in shsc.toml"), "{o}");
    toml("index-state = 2009-01-01\n");
    let o = text(&w.shsc(&["install"]));
    assert!(o.contains("abc exists as nothing that may be used") && o.contains("up to 2009-01-01"), "{o}");
    toml("index-state = 2018-02-30\n");
    assert!(run().contains("shsc.toml:2: invalid date"), "{}", run());
    toml("index-state = \"May\"\n");
    assert!(run().contains("shsc.toml:2: write a date such as 2018-05-01"), "{}", run());
    // An index that an older shsc has fetched.
    toml("index-state = 2018-05-02\n");
    w.index(&[("abc", "2.0"), ("abc", "1.0")]);
    assert!(run().contains("has no dates, which `index-state' needs; `shsc pkg update'"), "{}", run());
}

/// `abc`, where 2.0 has not all that 1.0 has.
fn old_and_new() -> World {
    let mut w = World::new();
    let abc = |v: &str| format!("module Abc where\nabc, abc{} :: String\nabc = \"abc {v}\"\nabc{0} = abc\n", &v[..1]);
    let lib = |base: &str| format!("{LIB}  exposed-modules: Abc\n  build-depends: base {base}\n");
    w.package("abc", "2.0", &lib(""), &[("src/Abc.hs", &abc("2.0"))]);
    w.package("abc", "1.0", &lib(""), &[("src/Abc.hs", &abc("1.0"))]);
    // The same, where the old one does not say that it works with this `base`.
    w.package("strict", "2.0", &lib(""), &[("src/Abc.hs", &abc("2.0"))]);
    w.package("strict", "1.0", &lib("<4.12"), &[("src/Abc.hs", &abc("1.0"))]);
    let (old, new) = (Some(1_400_000_000), Some(1_600_000_000));
    w.index_of(&[("abc", "2.0", new), ("abc", "1.0", old), ("strict", "2.0", new), ("strict", "1.0", old)]);
    w
}

/// `shsc init` in an old project that says nothing about versions.
#[test]
fn imports_with_a_date() {
    let w = old_and_new();
    let git = |args: &[&str], time: u64| {
        let mut c = Command::new("git");
        c.args(["-c", "user.name=a", "-c", "user.email=a@b", "-c", "init.defaultBranch=main", "-c", "commit.gpgSign=false"]).args(args).current_dir(w.dir.join("p"));
        let o = c.env("GIT_COMMITTER_DATE", format!("{time} +0000")).env("GIT_CONFIG_GLOBAL", "/dev/null").output().unwrap();
        assert!(o.status.success(), "{}", text(&o));
    };
    let start = |dep: &str, uses: &str, time: Option<u64>| {
        let _ = fs::remove_dir_all(w.dir.join("p"));
        w.write("p/a.cabal", &format!("name: a\nversion: 1\nexecutable a\n  main-is: Main.hs\n  build-depends: base, {dep}\n"));
        w.write("p/Main.hs", &format!("import Abc\nmain = putStrLn {uses}\n"));
        if let Some(t) = time {
            git(&["init", "-q"], t);
            git(&["add", "."], t);
            git(&["commit", "-q", "-m", "x"], t);
        }
    };
    let init = || {
        let o = text(&w.shsc(&["init"]));
        (o, fs::read_to_string(w.dir.join("p/shsc.toml")).unwrap(), text(&w.shsc(&["run"])))
    };
    // 2018-05-01.
    let then = 1_525_170_000;
    start("abc", "abc1", Some(then));
    let (o, toml, ran) = init();
    assert!(o.contains("the newest of 2018-05-01, the day of the last commit") && toml.contains("\nindex-state = 2018-05-01 "), "{o}{toml}");
    assert_eq!(ran, "abc 1.0\n");
    // Without git, or where people still work on it, the newest.
    let now = std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).unwrap().as_secs();
    for time in [None, Some(now - 86400)] {
        start("abc", "abc2", time);
        let (o, toml, ran) = init();
        assert!(!toml.contains("index-state") && ran == "abc 2.0\n", "{o}{toml}{ran}");
    }
    // What the project says itself.
    start("abc", "abc1", None);
    w.write("p/cabal.project", "packages: .\nindex-state: hackage.haskell.org 2018-05-01T10:20:30Z\n");
    let (o, toml, ran) = init();
    assert!(toml.contains("\nindex-state = 2018-05-01T10:20:30Z ") && ran == "abc 1.0\n", "{o}{toml}{ran}");
    // Versions of then that are not for this `base`: only if the newer ones do not do.
    start("strict", "abc2", Some(then));
    let (o, toml, ran) = init();
    assert!(o.contains("do not fit shsc, so newer ones were chosen") && !toml.contains("index-state") && ran == "abc 2.0\n", "{o}{toml}{ran}");
    start("strict", "abc1", Some(then));
    let (o, toml, ran) = init();
    assert!(toml.contains("\nindex-state = 2018-05-01 ") && toml.contains("allow-newer = [\"base") && ran == "abc 1.0\n", "{o}{toml}{ran}");
}

/// `shsc init` where there is a project of Cabal, hpack or Stack.
#[test]
fn imports() {
    let w = World::new();
    let read = |f: &str| fs::read_to_string(w.dir.join(f)).unwrap();
    let cabal = "cabal-version: 2.4\nname: p\nversion: 1.2.3\ndata-dir: files\nflag loud\n  default: True\n  manual: True\ncommon all\n  build-depends: base >=4 && <9\n  default-extensions: LambdaCase\nlibrary\n  import: all\n  hs-source-dirs: lib\n  exposed-modules: Lib\n  if flag(loud)\n    cpp-options: -DLOUD\nexecutable p\n  import: all\n  main-is: Main.hs\n  hs-source-dirs: app\n  build-depends: p\ntest-suite spec\n  type: exitcode-stdio-1.0\n  main-is: Spec.hs\n";
    w.write("p/p.cabal", cabal);
    w.write("p/lib/Lib.hs", "{-# LANGUAGE CPP #-}\nmodule Lib where\nlib :: Int -> Int\n#ifdef LOUD\nlib = \\case { 1 -> 10; n -> n }\n#else\nlib = id\n#endif\n");
    w.write("p/app/Main.hs", "import Lib\nimport Paths_p (getDataFileName, version)\nimport Data.Version\nmain = print (lib 1) >> putStrLn (showVersion version) >> getDataFileName \"a.txt\" >>= readFile >>= putStr\n");
    w.write("p/files/a.txt", "from a file\n");
    let o = text(&w.shsc(&["init"]));
    assert_eq!(o, "From p.cabal:\nMade shsc.toml (1 program, 0 dependencies)\nNot taken over:\n  test suite spec\nSettled for this system and written down that way:\n  flag loud (taken as on)\nNext: shsc run\n");
    assert_eq!((read("p/p.cabal").as_str(), w.run().as_str()), (cabal, "10\n1.2.3\nfrom a file\n"), "{}", read("p/shsc.toml"));
    assert!(text(&w.shsc(&["init"])).contains("shsc.toml"));

    // Several packages, one of them with hpack, which need each other.
    w.write("p/many/cabal.project", "packages: */*.cabal\n  three/\n");
    w.write("p/many/one/one.cabal", "name: one\nversion: 1\nlibrary\n  exposed-modules: One\n  build-depends: base\n");
    w.write("p/many/one/One.hs", "module One where\none :: Int\none = 1\n");
    w.write("p/many/three/package.yaml", "name: three\nversion: 0.3\ndependencies: [base, one]\nexecutables:\n  run-three:\n    main: Main.hs\n    source-dirs: src\n");
    w.write("p/many/three/src/Main.hs", "import One\nmain = print (one + 2)\n");
    let o = text(&w.shsc(&["init", "many"]));
    assert!(o.contains("Made many/one/shsc.toml (0 programs, 0 dependencies)\nMade many/three/shsc.toml (1 program, 1 dependency)\n") && o.ends_with("Next: cd many/three && shsc run\n"), "{o}");
    assert!(read("p/many/three/shsc.toml").contains("\none = {path = \"../one\"}\n"));
    assert_eq!(text(&w.shsc_in("p/many/three", &["run"])), "3\n");

    // What does not work is said, by package, and the project is there all the same.
    w.write("p/bad/bad.cabal", "name: bad\nversion: 1\nexecutable bad\n  main-is: Main.hs\n  build-depends: base\n  pkgconfig-depends: no-such-library >= 2, nor-this\n");
    w.write("p/bad/Main.hs", "import Not.There\nmain = pure ()\n");
    let o = text(&w.shsc(&["init", "bad"]));
    assert!(o.contains("These C libraries have to be installed:\n") && o.contains("'nor-this'") && o.contains("bad: bad/Main.hs:1:1: error: could not find module `Not.There'") && !o.contains("Next"), "{o}");
    assert!(read("p/bad/shsc.toml").contains("no-such-library = \">= 2\"\nnor-this = \"*\""));

    // Not in the middle of a larger project, and not without any package.
    let o = w.shsc(&["init", "many/one/"]);
    assert!(!o.status.success());
    w.write("p/none/cabal.project", "packages: x/\n");
    assert!(text(&w.shsc(&["init", "none"])).contains("names no package that is here"));
}

/// Packages in folders of the same repository, one described by a `.cabal` file.
#[test]
fn folders() {
    let w = World::new();
    w.write("p/shsc.toml", "name = \"demo\"\nversion = \"1.2\"\ncpp-options = ['-DWHO=\"all\"']\n\n[dependencies]\ncore = {path = \"../core\"}\n");
    w.write("p/Main.hs", "{-# LANGUAGE CPP #-}\nimport Core\nimport Data.Version\nimport Paths_demo (version)\nmain = putStrLn (core WHO) >> putStrLn (showVersion version) >> print (twice 4)\n");
    w.write("core/shsc.toml", "name = \"core\"\nversion = \"0.1\"\nsource = \"lib\"\nextensions = [\"LambdaCase\"]\n\n[dependencies]\nutil = {path = \"../util\"}\n\n[c-libs]\nvec = {sources = [\"vec.c\"]}\n");
    w.write("core/lib/Core.hs", "module Core where\nimport Util\nforeign import ccall \"twice\" twice :: Int -> Int\ncore :: String -> String\ncore = \\case\n  \"\" -> \"\"\n  s -> util s\n");
    w.write("core/vec.c", "long twice(long x) { return 2 * x; }\n");
    w.write("util/util.cabal", "name: util\nversion: 3\nlibrary\n  exposed-modules: Util\n  other-modules: Hidden\n  build-depends: base\n  cpp-options: -DMARK='!'\n  default-extensions: CPP\n");
    w.write("util/Util.hs", "module Util where\nimport Hidden\nutil :: String -> String\nutil s = hello ++ s ++ [MARK]\n");
    w.write("util/Hidden.hs", "module Hidden where\nhello :: String\nhello = \"hello \"\n");
    let o = w.shsc(&["run", "--locked"]);
    assert!(text(&o).contains("there is no shsc.lock"), "{}", text(&o));
    assert!(w.shsc(&["install"]).status.success());
    assert_eq!(w.run(), "hello all!\n1.2\n8\n");
    let lock = fs::read_to_string(w.dir.join("p/shsc.lock")).unwrap();
    assert!(lock.contains("name = \"util\"\nversion = \"3\"\nsource = \"path\"\npath = \"../util\"\n"), "{lock}");
    // Files in the folders count, and so does what they need.
    w.write("util/Hidden.hs", "module Hidden where\nhello :: String\nhello = \"bye \"\n");
    assert_eq!(w.run(), "bye all!\n1.2\n8\n");
    w.write("core/shsc.toml", "name = \"core\"\nversion = \"0.2\"\nsource = \"lib\"\nextensions = [\"LambdaCase\"]\n\n[dependencies]\nutil = {path = \"../util\"}\n\n[c-libs]\nvec = {sources = [\"vec.c\"]}\n");
    let o = text(&w.shsc(&["run"]));
    assert!(o.contains("~ core 0.1 -> 0.2") && o.contains("bye all!\n1.2\n8\n"), "{o}");
    // By command, and with the wrong name.
    w.write("p/shsc.toml", "name = \"demo\"\nversion = \"1.2\"\ncpp-options = ['-DWHO=\"all\"']\n");
    assert!(text(&w.shsc(&["install", "../core"])).contains("1 package") || w.run().starts_with("bye"));
    assert!(fs::read_to_string(w.dir.join("p/shsc.toml")).unwrap().ends_with("[dependencies]\ncore = {path = \"../core\"}\n"));
    w.write("p/shsc.toml", "name = \"demo\"\n\n[dependencies]\ncor = {path = \"../core\"}\n");
    assert!(text(&w.shsc(&["install"])).contains("the package in ../core is called core, not cor"));
}

/// A program with extensions of its own does not share them with the project.
#[test]
fn programs_apart() {
    let w = World::new();
    w.write("p/shsc.toml", "name = \"demo\"\nsource = \"src\"\nextensions = [\"NoImplicitPrelude\"]\n\n[[bins]]\nname = \"demo\"\nmain = \"app/Main.hs\"\nextensions = []\n\n[[bins]]\nname = \"other\"\nmain = \"app/Other.hs\"\nsource = \"more\"\nextensions = [\"LambdaCase\"]\n");
    w.write("p/src/Lib.hs", "module Lib where\nimport Data.Maybe (Maybe(..))\nlength :: Maybe a -> Maybe a\nlength x = x\n");
    w.write("p/app/Main.hs", "import qualified Lib\nimport Near\nmain = print (Lib.length (Just 3)) >> near\n");
    w.write("p/app/Near.hs", "module Near where\nnear = print (length \"abcd\")\n");
    w.write("p/app/Other.hs", "import qualified Lib\nimport More\nmain = print (more 1, Lib.length (Just 1))\n");
    w.write("p/more/More.hs", "module More where\nmore :: Int -> Int\nmore = \\case { 1 -> 2; n -> n }\n");
    assert_eq!(text(&w.shsc(&["run", "--bin", "demo"])), "Just 3\n4\n");
    assert_eq!(text(&w.shsc(&["run", "--bin", "other"])), "(2,Just 1)\n");
    // `shsc lint' and editors see the same.
    let o = text(&w.shsc(&["lint", "app", "more", "src"]));
    assert!(!o.contains("error"), "{o}");
}

/// `import C "github.com/a/geo@v1/geo.h"`: a file of its own, with what a tag meant
/// remembered from an earlier time.
#[test]
fn c_addresses() {
    let mut w = World::new();
    let commits = ["c".repeat(40), "d".repeat(40)];
    let pin = |at: &str, commit: &str, tree: &str| format!("version = 1\n\n[[c-libs]]\nname = \"geo\"\nsource = \"github.com/a/geo\"\nref = \"{at}\"\ncommit = \"{commit}\"\nchecksum = \"{tree}\"\n");
    let mut old = Vec::new();
    for (i, by) in ["2", "3"].iter().enumerate() {
        let c = format!("#include \"geo.h\"\nint geo_by(int x) {{ return {by} * x; }}\n");
        w.package("geo", by, "", &[("include/geo.h", "int geo_by(int x);\n"), ("src/geo.c", &c), ("src/more/own.h", "enum { OWN = 7 };\n")]);
        let store = fs::read_dir(w.dir.join("home/store")).unwrap().map(|e| e.unwrap().path()).find(|p| !old.contains(p)).unwrap();
        let tree = store::tree_hash(&store).unwrap();
        w.write(&format!("home/archives/github+a+geo+{}", commits[i]), &format!("{} {tree}\n", store.file_name().unwrap().to_str().unwrap()));
        w.write(&format!("home/refs/a+geo@v{}", i + 1), &pin(["v1", "v2"][i], &commits[i], &tree));
        w.write("home/refs/a+geo", &pin(["v1", "v2"][i], &commits[i], &tree));
        old.push(store);
    }
    let go = |file: &str, src: &str| {
        w.write(&format!("p/{file}"), src);
        text(&w.shsc(&["run", file])).replace("Building geo from 1 C file, once for this machine\n", "")
    };
    let one = |at: &str, h: &str| format!("import C \"github.com/a/geo{at}/{h}\" as G\nmain = ");
    // The checker does not fetch.
    w.write("p/a.hs", &(one("@v8", "geo.h") + "G.geo_by 5 >>= print\n"));
    let e = text(&w.shsc(&["lint", "a.hs"]));
    assert!(e.contains("github.com/a/geo has not been fetched yet; `shsc fetch github.com/a/geo@v8/geo.h' does that"), "{e}");
    w.write("p/a.hs", &(one("@v1", "geo.h") + "G.geo_by 5 >>= print\n"));
    let e = text(&w.shsc(&["fetch", "a.hs"]));
    assert!(e.contains("github.com/a/geo v1 is ready"), "{e}");
    assert!(!text(&w.shsc(&["lint", "a.hs"])).contains("error"));
    assert_eq!(go("a.hs", &(one("@v1", "geo.h") + "G.geo_by 5 >>= print\n")), "10\n");
    assert_eq!(go("b.hs", &(one("@v2", "geo.h") + "G.geo_by 5 >>= print\n")), "15\n");
    assert_eq!(go("n.hs", &(one("", "geo.h") + "G.geo_by 5 >>= print\n")), "15\n");
    // Not installed, but in the repository. A header alone sees the library too.
    assert_eq!(go("o.hs", &(one("@v1", "src/more/own.h") + "print G.oWN\n").replace("G.oWN", "G.OWN")), "7\n");
    assert_eq!(go("s.hs", &("import C \"geo.h\" as H\n".to_string() + &one("@v1", "geo.h") + "H.geo_by 5 >>= print\n")), "10\n");
    let e = go("h.hs", &(one("@v1", "no.h") + "print 1\n"));
    assert!(e.contains("h.hs:1:1: error: github.com/a/geo at v1 has no header `no.h'; it has geo.h"), "{e}");
    let e = go("x.hs", &(one("@v9", "geo.h") + "print 1\n"));
    assert!(e.contains("SHSC_OFFLINE"), "{e}");
    let e = go("y.hs", &(one("@v1", "") + "print 1\n"));
    assert!(e.contains("does not name a header; write github.com/USER/REPOSITORY@VERSION/HEADER.h"), "{e}");
    w.write("p/Two.hs", "module Two where\nimport C \"github.com/a/geo@v2/geo.h\" as G\ntwo = G.geo_by 1\n");
    let e = go("t.hs", &("import Two\n".to_string() + &one("@v1", "geo.h") + "two >>= print\n"));
    assert!(e.contains("t.hs:2:1: error: this asks for github.com/a/geo at v1, but Two.hs:2:1 asks for v2; a program can only have one of them"), "{e}");
    // Nothing but the sources and no lockfile.
    let mut names: Vec<_> = fs::read_dir(w.dir.join("p")).unwrap().map(|e| e.unwrap().file_name().into_string().unwrap()).filter(|n| !n.ends_with(".hs")).collect();
    names.sort();
    assert_eq!(names, [""; 0]);

    // In a project, its file decides.
    w.write("p/shsc.toml", "name = \"demo\"\n");
    let e = go("a.hs", &(one("@v1", "geo.h") + "G.geo_by 5 >>= print\n"));
    assert!(e.contains("shsc.toml does not link github.com/a/geo; `shsc link github.com/a/geo@v1' adds it"), "{e}");
    w.write("p/shsc.toml", "name = \"demo\"\n\n[c-libs]\n\"github.com/a/geo\" = \"v1\"\n");
    let tree = store::tree_hash(&old[0]).unwrap();
    w.write("p/shsc.lock", &pin("v1", &commits[0], &tree));
    assert_eq!(go("a.hs", &(one("@v1", "geo.h") + "G.geo_by 5 >>= print\n")), "10\n");
    assert_eq!(go("n.hs", &(one("", "geo.h") + "G.geo_by 5 >>= print\n")), "10\n");
    let e = go("b.hs", &(one("@v2", "geo.h") + "G.geo_by 5 >>= print\n"));
    assert!(e.contains("shsc.toml links github.com/a/geo at v1, but this import asks for v2"), "{e}");
}

/// A package cannot have something fetched and built by importing its address.
#[test]
fn c_addresses_in_packages() {
    let mut w = World::new();
    w.package("one", "1", &format!("{LIB}  exposed-modules: One\n  build-depends: base\n"), &[("src/One.hs", "module One where\nimport C \"github.com/a/geo@v1/geo.h\" as G\none = 1\n")]);
    w.package("two", "2", &format!("{LIB}  exposed-modules: Two\n  build-depends: base, one\n"), &[("src/Two.hs", "module Two where\nimport One\ntwo = one + 1\n")]);
    w.write("p/shsc.toml", "name = \"demo\"\n\n[dependencies]\ntwo = \"*\"\n");
    w.write("p/Main.hs", "import Two\nmain = print two\n");
    w.lock();
    let e = w.run();
    assert!(e.contains("One.hs:2:1: error: a package cannot name where a C library is"), "{e}");
}
