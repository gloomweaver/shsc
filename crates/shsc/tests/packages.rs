//! Builds a project against packages that are already in the store, without network.
use pkg::project::{Lock, Manifest};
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
        World { dir, lock: "shsc-lock 1\n".into() }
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
        self.lock += &format!("hackage {name} {version} archive={archive} cabal={hash} revision=0 tree={tree}\n");
    }
    fn lock(&self) {
        let p = self.dir.join("p");
        let mut l = Lock::parse(&self.lock).unwrap();
        l.set_key(&Manifest::read(&p).unwrap());
        l.save(&p).unwrap();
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
    w.write("p/shsc.mod", "name demo\nrequire two ==2.0\n");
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
    let lock = w.dir.join("p/shsc.lock");
    let text = fs::read_to_string(&lock).unwrap();
    let at = text.find("tree=").unwrap() + 5;
    let bad = format!("{}{}{}", &text[..at], "0".repeat(64), &text[at + 64..]);
    fs::write(&lock, bad).unwrap();
    assert!(w.run().contains("shsc.lock says 000"), "{}", w.run());
    // Changed after it was fetched: only `verify` looks.
    fs::write(&lock, text).unwrap();
    assert!(w.shsc(&["pkg", "verify"]).status.success());
    let store = w.dir.join("home/store");
    let one = fs::read_dir(&store).unwrap().map(|e| e.unwrap().path()).find(|p| Path::new(p.file_name().unwrap()).to_string_lossy().starts_with("one")).unwrap();
    fs::write(one.join("src/Util.hs"), "module Util where\n").unwrap();
    assert!(!w.shsc(&["pkg", "verify"]).status.success());
}
