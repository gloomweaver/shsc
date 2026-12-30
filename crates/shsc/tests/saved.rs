//! What is kept between builds must never show: every build here is compared with one
//! that does without.
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

struct World {
    dir: PathBuf,
    exe: PathBuf,
}

fn copy(from: &Path, to: &Path) {
    std::fs::create_dir_all(to).unwrap();
    for e in std::fs::read_dir(from).unwrap().flatten() {
        let t = to.join(e.file_name());
        if e.path().is_dir() { copy(&e.path(), &t) } else { std::fs::copy(e.path(), t).map(|_| ()).unwrap() }
    }
}

impl World {
    /// With a library of its own, so that it can be changed.
    fn new(name: &str) -> World {
        let dir = std::env::temp_dir().join(format!("shsc-saved-{name}-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        copy(&Path::new(env!("CARGO_MANIFEST_DIR")).join("../../lib"), &dir.join("lib"));
        // The name of a program is part of it on macOS, so both have the same.
        ["with", "without"].iter().for_each(|d| std::fs::create_dir_all(dir.join(d)).unwrap());
        // Files that changed a moment ago are not trusted.
        std::thread::sleep(std::time::Duration::from_millis(120));
        World { dir, exe: env!("CARGO_BIN_EXE_shsc").into() }
    }
    fn write(&self, file: &str, text: &str) {
        let p = self.dir.join(file);
        std::fs::create_dir_all(p.parent().unwrap()).unwrap();
        std::fs::write(p, text).unwrap();
    }
    fn shsc(&self, saved: bool, out: &str) -> Output {
        let mut c = Command::new(&self.exe);
        c.args(["build", "Main.hs", "-o", out]).current_dir(&self.dir);
        c.env("SHSC_HOME", self.dir.join("home")).env("SHSC_LIB", self.dir.join("lib")).env("SHSC_TIME", "1");
        if saved { c.env_remove("SHSC_SAVED") } else { c.env("SHSC_SAVED", "0") };
        loop {
            match c.output() {
                // Another thread started a program while this one was being copied.
                Err(e) if e.kind() == std::io::ErrorKind::ExecutableFileBusy => std::thread::sleep(std::time::Duration::from_millis(20)),
                r => return r.unwrap(),
            }
        }
    }
    /// Builds both ways, and says whether saved results were used, and what the program
    /// prints or what is wrong with it.
    fn build(&self) -> (bool, String) {
        let (a, b) = (self.shsc(true, "with/program"), self.shsc(false, "without/program"));
        let text = |o: &Output| {
            let e = String::from_utf8_lossy(&o.stderr).into_owned();
            e.lines().filter(|l| !l.ends_with(" ms")).collect::<Vec<_>>().join("\n")
        };
        assert_eq!(text(&a), text(&b));
        assert_eq!(a.status.success(), b.status.success());
        let used = String::from_utf8_lossy(&a.stderr).lines().any(|l| l.trim_start().starts_with("load "));
        if !a.status.success() {
            return (used, text(&a));
        }
        let (x, y) = (std::fs::read(self.dir.join("with/program")).unwrap(), std::fs::read(self.dir.join("without/program")).unwrap());
        assert!(x == y, "the program differs from that of a clean build");
        (used, String::from_utf8(Command::new(self.dir.join("with/program")).output().unwrap().stdout).unwrap())
    }
    fn all_files(&self) -> Vec<PathBuf> {
        std::fs::read_dir(self.dir.join("home/checked")).into_iter().flatten().flatten().map(|e| e.path()).collect()
    }
    fn of_kind(&self, kind: &str) -> Vec<PathBuf> {
        self.all_files().into_iter().filter(|p| p.extension().is_some_and(|e| e == kind)).collect()
    }
    /// Without the parts of programs.
    fn files(&self) -> Vec<PathBuf> {
        self.all_files().into_iter().filter(|p| p.extension().is_none_or(|e| e != "part" && e != "o")).collect()
    }
    /// How many parts were made and how many there are, and what the program prints. Without
    /// saved results, the same program has to come out.
    fn parts(&self) -> (usize, usize, String) {
        let o = self.shsc(true, "with/program");
        let e = String::from_utf8_lossy(&o.stderr).to_string();
        assert!(o.status.success(), "{e}");
        let l = e.lines().find(|l| l.contains(" of ")).expect("times of passes");
        let n: Vec<usize> = l.split_whitespace().filter_map(|w| w.parse().ok()).collect();
        assert!(self.shsc(false, "without/program").status.success());
        let bytes = |f: &str| std::fs::read(self.dir.join(f)).unwrap();
        assert!(bytes("with/program") == bytes("without/program"), "not what a clean build gives");
        let r = Command::new(self.dir.join("with/program")).output().unwrap();
        (n[0], n[1], String::from_utf8(r.stdout).unwrap())
    }
}
impl Drop for World {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.dir);
    }
}

const MAIN: &str = "module Main where\nimport A\nimport qualified Data.Map as M\nmain :: IO ()\nmain = print (M.toList (M.fromList [(a, 'x')]))\n";

#[test]
fn own_modules() {
    let w = World::new("own");
    w.write("Main.hs", MAIN);
    w.write("A.hs", "module A where\na :: Int\na = 1\n");
    assert_eq!(w.build(), (false, "[(1,'x')]\n".into()));
    assert_eq!(w.build(), (true, "[(1,'x')]\n".into()));
    w.write("A.hs", "module A where\na :: Int\na = 2\n");
    assert_eq!(w.build(), (true, "[(2,'x')]\n".into()));
    // Another type, which only shows in the module that imports it.
    w.write("A.hs", "module A where\na :: Bool\na = True\n");
    assert_eq!(w.build(), (true, "[(True,'x')]\n".into()));
    w.write("A.hs", "module A where\na :: Int -> Int\na = id\n");
    let (used, e) = w.build();
    assert!(used && e.contains("no instance for"), "{e}");
    // An instance for a type and class of the library.
    w.write("A.hs", "module A where\nimport Data.Monoid\ninstance Show (a -> b) where show _ = \"fun\"\na :: Sum Int\na = Sum 1\n");
    w.write("Main.hs", "module Main where\nimport A\nmain :: IO ()\nmain = print (a, not)\n");
    assert_eq!(w.build().1, "(Sum {getSum = 1},fun)\n");
    assert_eq!(w.build(), (true, "(Sum {getSum = 1},fun)\n".into()));
}

#[test]
fn errors_are_the_same() {
    let w = World::new("errors");
    for text in [
        "module Main where\nmain = putStrLn (\n",
        "module Main where\nimport Data.Nowhere\nmain = print 1\n",
        "module Main where\nimport Data.Map (nothing)\nmain = print 1\n",
        "module Main where\nmain = print (x + 1)\n",
        "module Main where\nmain = putStrLn 'c'\n",
        "module Main where\nx = 1\n",
        "module Main where\ninstance Show Int where show _ = \"\"\nmain = print 1\n",
        "{-# LANGUAGE TypeFamilies #-}\nmodule Main where\nimport GHC.Exts\ntype instance Item [a] = Int\nmain = print 1\n",
        "module Main where\nimport Main2\nmain = print 1\n",
    ] {
        w.write("Main.hs", text);
        let first = w.build().1;
        assert!(!first.is_empty());
        assert_eq!(w.build().1, first);
    }
}

/// Changes that make no difference to what the splices run, and some that do.
#[test]
fn what_splices_use() {
    let w = World::new("used");
    w.write("shsc.toml", "name = \"p\"\n");
    let gen = "{-# LANGUAGE TemplateHaskell #-}\nmodule Gen where\nimport Language.Haskell.TH\nimport Deep\ngen :: Q Exp\ngen = stringE (show (total (P 1 2)) ++ show C)\n";
    let deep = |more: &str, p: &str, total: &str, shown: &str| {
        format!("module Deep where\n{more}\ndata P = P {p}\ndata C = B | C\ninstance Show C where show _ = {shown}\ntotal :: P -> Int\ntotal (P x y) = {total}\n")
    };
    w.write("Gen.hs", gen);
    w.write("Main.hs", "{-# LANGUAGE TemplateHaskell #-}\nmodule Main where\nimport Gen\n-- escaping\nmain :: IO ()\nmain = putStrLn $(gen)\n");
    let kept = || w.files().iter().filter(|f| f.extension().is_some_and(|e| e == "prog")).count();
    let mut n = 0;
    let mut check = |deep: String, out: &str, new: usize| {
        w.write("Deep.hs", &deep);
        assert_eq!(w.build().1, format!("{out}\n"));
        n += new;
        assert_eq!(kept(), n, "{deep}");
    };
    check(deep("", "Int Int", "x + y", "\"c\""), "3c", 1);
    check(deep("unused :: Int\nunused = 1", "Int Int", "x + y", "\"c\""), "3c", 0);
    check(deep("data U = U Int deriving Show\n\n", "Int Int", "x + y", "\"c\""), "3c", 0);
    check(deep("", "Int Int", "x - y", "\"c\""), "-1c", 1);
    check(deep("", "Int Int", "x + y", "\"d\""), "3d", 1);
    check(deep("", "!Int Int", "x + y", "\"c\""), "3c", 1);
    check(deep("helper :: Int -> Int\nhelper = (+ 1)", "Int Int", "helper x + y", "\"c\""), "4c", 1);
    check(deep("helper :: Int -> Int\nhelper = (+ 2)", "Int Int", "helper x + y", "\"c\""), "5c", 1);
    check(deep("", "Int Int", "x + y", "\"c\""), "3c", 0);
}

/// Which modules a program needs is found out once, not in each build.
#[test]
fn wrong_guesses_are_remembered() {
    let w = World::new("guess");
    let main = |cond: &str, n: u32| {
        w.write("Main.hs", &format!("{{-# LANGUAGE CPP #-}}\nmodule Main where\n#if {cond}\nimport Data.Map (size, fromList)\n#endif\nimport Data.List\n#if {cond}\nmain = print (size (fromList [(1, 2)]))\n#else\nmain = print (sort [{n}, 1])\n#endif\n"));
    };
    let passes = || {
        let o = w.shsc(true, "with/program");
        assert!(o.status.success());
        String::from_utf8_lossy(&o.stderr).lines().filter(|l| l.trim_start().starts_with("parse ")).count()
    };
    main("0", 2);
    assert_eq!(w.build().1, "[1,2]\n");
    main("0", 3);
    assert_eq!(passes(), 1);
    main("0", 4);
    assert_eq!(w.build(), (true, "[1,4]\n".into()));
    // The same guess, but now it was right.
    main("1", 5);
    assert_eq!(w.build().1, "1\n");
    main("1", 6);
    assert_eq!(passes(), 1);
    main("0", 7);
    assert_eq!(w.build().1, "[1,7]\n");
    // Damaged files are as good as none.
    for f in w.files().iter().filter(|f| f.extension().is_some_and(|e| e == "set")) {
        std::fs::write(f, "12345678 no").unwrap();
    }
    main("0", 8);
    assert_eq!(w.build().1, "[1,8]\n");
}

/// A module takes the copy of an overloaded function that a module it imports has made.
#[test]
fn copies_are_shared() {
    let w = World::new("copies");
    let text = "copied for each type";
    w.write("F.hs", &format!("module F where\n{{-# NOINLINE f #-}}\nf :: Show a => a -> Int -> [String]\nf x 0 = [{text:?}, show x]\nf x n = show (x, n) : f x (n - 1)\n"));
    w.write("B.hs", "module B where\nimport F\nb :: Int -> [String]\nb n = f n n\n");
    // Knows `B` only by what `C` does with it.
    w.write("C.hs", "module C where\nimport B\nc :: [String]\nc = b 1\n");
    w.write("Main.hs", "module Main where\nimport C\nimport F\nmain :: IO ()\nmain = mapM_ putStrLn (c ++ f (2 :: Int) 1)\n");
    assert_eq!(w.build(), (false, format!("(1,1)\n{text}\n1\n(2,1)\n{text}\n2\n")));
    let with = || w.of_kind("o").iter().filter(|f| std::fs::read(f).unwrap().windows(text.len()).any(|b| b == text.as_bytes())).count();
    // The one for all types, in `F`, and the one for `Int`, in `B`.
    assert_eq!(with(), 2);
}

/// What the program does not use is in the object files, but not in the program.
#[test]
#[cfg(any(target_os = "macos", target_arch = "aarch64"))]
fn unused_code_is_left_out() {
    let w = World::new("unused");
    let f = |n: &str| format!("{{-# NOINLINE {n} #-}}\n{n} :: Int -> IO ()\n{n} x = putStrLn (\"text of {n}\" ++ show x)\n");
    w.write("A.hs", &format!("module A where\n{}{}", f("used"), f("unused")));
    // `main` could use both, but the way to one of them goes away when it is optimised.
    w.write("Main.hs", "module Main where\nimport A\nmain :: IO ()\nmain = if length [1 :: Int, 2] == 2 then used 1 else other\n{-# NOINLINE other #-}\nother :: IO ()\nother = unused 2\n");
    assert_eq!(w.build().1, "text of used1\n");
    let has = |b: &[u8], t: &str| b.windows(t.len()).any(|x| x == t.as_bytes());
    assert!(w.of_kind("o").iter().any(|f| has(&std::fs::read(f).unwrap(), "text of unused")));
    let program = std::fs::read(w.dir.join("with/program")).unwrap();
    assert!(has(&program, "text of used") && !has(&program, "text of unused"));
}

/// The limit is for what was not used lately: a program may need more than that to be linked.
#[test]
fn more_than_the_limit() {
    let w = World::new("limit");
    w.write("A.hs", "module A where\na :: Int\na = 1\n");
    w.write("Main.hs", MAIN);
    // They take no room on the disk.
    let file = |name: &str, hours: u64| {
        let p = w.dir.join("home/checked").join(name);
        std::fs::create_dir_all(p.parent().unwrap()).unwrap();
        let f = std::fs::File::create(&p).unwrap();
        f.set_len(500 << 20).unwrap();
        f.set_modified(std::time::SystemTime::now() - std::time::Duration::from_secs(hours * 3600)).unwrap();
        p
    };
    let (used, old) = (file("used.o", 0), file("old.o", 2));
    // Only object files are linked.
    let many: Vec<_> = (0..4).map(|i| file(&format!("{i}.mods"), 0)).collect();
    let (new, all, _) = w.parts();
    assert!(new == all && used.exists() && !old.exists());
    assert!(many.iter().filter(|p| p.exists()).count() <= 2);
    assert_eq!(w.of_kind("o").len(), all + 1);
}

/// Splices run again if a file that they read is another one, and always if they look at
/// anything else.
#[test]
fn what_splices_read() {
    let w = World::new("read");
    w.write("shsc.toml", "name = \"p\"\n");
    let gen = |io: &str| {
        let head = "{-# LANGUAGE TemplateHaskell, ForeignFunctionInterface #-}\nmodule Gen where\nimport Control.Exception\nimport Language.Haskell.TH\nimport System.CPUTime\nimport System.Environment\nimport System.IO\nforeign import ccall \"getppid\" parent :: IO Int\n";
        w.write("Gen.hs", &format!("{head}gen :: Q Exp\ngen = runIO ({io}) >>= stringE\n"));
    };
    w.write("Main.hs", "{-# LANGUAGE TemplateHaskell #-}\nmodule Main where\nimport Gen\nmain :: IO ()\nmain = putStrLn $(gen)\n");
    let kept = || w.of_kind("text").len();
    let wait = || std::thread::sleep(std::time::Duration::from_millis(120));
    w.write("data.txt", "one");
    gen("readFile \"data.txt\"");
    wait();
    assert_eq!((w.build().1.as_str(), kept()), ("one\n", 1));
    assert_eq!((w.build().1.as_str(), kept()), ("one\n", 1));
    w.write("data.txt", "two");
    assert_eq!(w.build().1, "two\n");
    wait();
    assert_eq!(w.build().1, "two\n");
    std::fs::remove_file(w.dir.join("data.txt")).unwrap();
    gen("either (\\e -> const \"none\" (e :: IOException)) id <$> try (readFile \"data.txt\")");
    let n = kept();
    assert_eq!((w.build().1.as_str(), kept()), ("none\n", n + 1));
    assert_eq!(w.build().1, "none\n");
    w.write("data.txt", "three");
    assert_eq!(w.build().1, "three\n");
    // Nothing of this is kept.
    wait();
    let n = kept();
    for io in [
        "show . (>= 0) <$> getCPUTime",
        "maybe \"no\" (const \"yes\") <$> lookupEnv \"PATH\"",
        "show . (> 0) <$> parent",
        "\"written\" <$ writeFile \"new.txt\" \"x\"",
        "\"said\" <$ putStrLn \"hello\"",
        "\"said\" <$ hPutStrLn stderr \"hello\"",
        "show <$> hIsTerminalDevice stdin",
        "show . null <$> readFile \"/proc/self/stat\"",
    ] {
        gen(io);
        w.shsc(true, "with/program");
        w.shsc(true, "with/program");
        assert_eq!(kept(), n, "{io}");
    }
    gen("pure (show (sum [1 .. 10 :: Int]))");
    assert_eq!((w.build().1.as_str(), kept()), ("55\n", n + 1));
}

/// Splices see the instances of modules that theirs imports, and of no others.
#[test]
fn instances_that_splices_see() {
    let w = World::new("near");
    w.write("shsc.toml", "name = \"p\"\n");
    w.write("C.hs", "module C where\nclass C a where c :: a -> Int\ninstance C Int where c = id\n");
    let far = |n: &str| w.write("Far.hs", &format!("module Far where\nimport C\ninstance C {n} where c _ = 1\n"));
    far("Bool");
    w.write("Use.hs", "{-# LANGUAGE TemplateHaskell #-}\nmodule Use where\nimport C\nimport Language.Haskell.TH\nuse :: Int\nuse = $(do { ClassI _ l <- reify ''C; m <- reifyInstances ''C [VarT (mkName \"a\")]; litE (integerL (fromIntegral (10 * length l + length m))) })\n");
    w.write("Main.hs", "module Main where\nimport Far\nimport Use\nimport C\nmain :: IO ()\nmain = print (use, c True)\n");
    std::thread::sleep(std::time::Duration::from_millis(120));
    assert_eq!(w.build().1, "(11,1)\n");
    let n = w.of_kind("text").len();
    w.write("Far.hs", "module Far where\nimport C\ninstance C Bool where c _ = 2\ninstance C Char where c _ = 1\n");
    assert_eq!(w.build().1, "(11,2)\n");
    assert_eq!(w.of_kind("text").len(), n);
}

/// The programs that run splices are made again only if something went into them that
/// is not as it was.
#[test]
fn splices_of_a_file_without_a_project() {
    let w = World::new("alone");
    w.write("Main.hs", "{-# LANGUAGE TemplateHaskell #-}\nmodule Main where\nmain :: IO ()\nmain = print $([| 1 + 2 |])\n");
    let kept = || w.files().iter().filter(|f| f.extension().is_some_and(|e| e == "prog")).count();
    assert_eq!(w.build(), (false, "3\n".into()));
    assert_eq!(kept(), 1);
    assert_eq!(w.build(), (true, "3\n".into()));
    assert_eq!(kept(), 1);
}

#[test]
fn programs_for_splices() {
    let w = World::new("splices");
    w.write("shsc.toml", "name = \"p\"\n");
    let th = |n: u32| format!("{{-# LANGUAGE TemplateHaskell #-}}\nmodule Gen where\nimport Language.Haskell.TH\nimport Deep\ntyped :: (Show a, Bounded a) => Code Q a -> Code Q String\ntyped x = [|| show (maxBound `asTypeOf` $$x) ||]\ngen :: Q Exp\ngen = litE (integerL (deep + {n}))\n");
    w.write("Deep.hs", "module Deep where\ndeep :: Integer\ndeep = 100\n");
    w.write("Gen.hs", &th(1));
    w.write("Other.hs", "module Other where\nother :: Int\nother = 1\n");
    w.write("Use.hs", "{-# LANGUAGE TemplateHaskell #-}\nmodule Use where\nimport Gen\nuse :: Int\nuse = $(gen) + length $$(typed [|| True ||]) - 4\n");
    w.write("Main.hs", "module Main where\nimport Use\nimport Other\nmain :: IO ()\nmain = print (use, other)\n");
    let kept = || w.files().iter().filter(|f| f.extension().is_some_and(|e| e == "prog")).count();
    assert_eq!(w.build().1, "(101,1)\n");
    let first = kept();
    assert!(first > 0);
    // Not something that the splice can reach.
    w.write("Other.hs", "module Other where\nother :: Int\nother = 2\n");
    assert_eq!(w.build().1, "(101,2)\n");
    assert_eq!(kept(), first);
    w.write("Gen.hs", &th(2));
    assert_eq!(w.build().1, "(102,2)\n");
    assert_eq!(kept(), first + 1);
    w.write("Deep.hs", "module Deep where\ndeep :: Integer\ndeep = 200\n");
    assert_eq!(w.build().1, "(202,2)\n");
    // As before, so what was kept is used again.
    let now = kept();
    w.write("Deep.hs", "module Deep where\ndeep :: Integer\ndeep = 100\n");
    w.write("Gen.hs", &th(1));
    assert_eq!(w.build().1, "(101,2)\n");
    assert_eq!(kept(), now);
    // The library may change too.
    let list = std::fs::read_to_string(w.dir.join("lib/Data/List.hs")).unwrap();
    w.write("lib/Data/List.hs", &format!("{list}\nunusedHere :: Int\nunusedHere = 1\n"));
    std::thread::sleep(std::time::Duration::from_millis(120));
    w.write("Other.hs", "module Other where\nother :: Int\nother = 3\n");
    assert_eq!(w.build().1, "(101,3)\n");
    // Damaged programs do not run.
    for f in w.files().iter().filter(|f| f.extension().is_some_and(|e| e == "prog")) {
        std::fs::write(f, "12345678 no").unwrap();
    }
    w.write("Other.hs", "module Other where\nother :: Int\nother = 4\n");
    assert_eq!(w.build().1, "(101,4)\n");
}

#[test]
fn imports_that_are_not_what_they_seem() {
    let w = World::new("imports");
    let mut seen = Vec::new();
    for text in [
        "{-# LANGUAGE CPP #-}\nmodule Main where\n#if 0\nimport Data.Map\nimport Data.Set\n#endif\nimport Data.List\nmain = print (sort [2, 1])\n",
        "module Main where\n{-\nimport Data.Map\n-}\nimport Data.List\nmain = print (sort [2, 1])\n",
        "module Main where\nimport\n  Data.List\nimport qualified\n  Data.Char as C\nmain = print (sort [2, 1], C.ord 'a')\n",
        "module Main where {\nimport Data.List; import Data.Char;\nmain = print (sort [2, 1], ord 'a') }\n",
        "{-# LANGUAGE OverloadedLists #-}\nmodule Main where\nimport Data.Set (Set)\nmain = print ([2, 1] :: Set Int)\n",
        "{-# LANGUAGE NoImplicitPrelude #-}\nmodule Main where\nimport System.IO (print)\nmain = print 'a'\n",
        "{-# LANGUAGE TypeFamilies #-}\nmodule Main where\nclass C a where { type T a; type T a = Int; f :: a -> T a }\ninstance C Bool where f _ = 3\nmain = print (f True)\n",
    ] {
        w.write("Main.hs", text);
        let first = w.build().1;
        assert_eq!(w.build(), (true, first.clone()), "{text}");
        seen.push(first);
    }
    assert_eq!(seen[..3], ["[1,2]\n", "[1,2]\n", "([1,2],97)\n"], "{seen:?}");
}

/// A module that only seems to be imported must not lend its instances. Both builds guess
/// the same, so this looks at what they say.
#[test]
fn a_comment_brings_no_instances() {
    let w = World::new("comment");
    w.write("lib/Data/Orphan.hs", "module Data.Orphan where\ninstance Show (a -> b) where show _ = \"fun\"\n");
    std::thread::sleep(std::time::Duration::from_millis(120));
    let with = "module Main where\nimport Data.Orphan\nmain = print not\n";
    let without = "module Main where\n{-\nimport Data.Orphan\n-}\nmain = print not\n";
    for _ in 0..2 {
        w.write("Main.hs", with);
        assert_eq!(w.build().1, "fun\n");
        w.write("Main.hs", without);
        let e = w.build().1;
        assert!(e.contains("no instance for"), "{e}");
    }
}

#[test]
fn changes_of_the_library() {
    let w = World::new("lib");
    w.write("lib/Data/Mine.hs", "module Data.Mine where\nmine :: Int\nmine = 111\n");
    w.write("Main.hs", "module Main where\nimport Data.Mine\nmain = print mine\n");
    std::thread::sleep(std::time::Duration::from_millis(120));
    assert_eq!(w.build(), (false, "111\n".into()));
    assert_eq!(w.build(), (true, "111\n".into()));
    // As long as before, and with the old time.
    let p = w.dir.join("lib/Data/Mine.hs");
    let time = std::fs::metadata(&p).unwrap().modified().unwrap();
    w.write("lib/Data/Mine.hs", "module Data.Mine where\nmine :: Int\nmine = 222\n");
    std::fs::File::options().append(true).open(&p).unwrap().set_modified(time).unwrap();
    assert_eq!(w.build(), (false, "222\n".into()));
    // Also when another file takes its place.
    w.write("lib/Data/New.hs", "module Data.Mine where\nmine :: Int\nmine = 333\n");
    std::fs::File::options().append(true).open(w.dir.join("lib/Data/New.hs")).unwrap().set_modified(time).unwrap();
    std::fs::rename(w.dir.join("lib/Data/New.hs"), &p).unwrap();
    assert_eq!(w.build().1, "333\n");
    std::fs::remove_file(&p).unwrap();
    assert!(w.build().1.contains("could not find module"));
    w.write("lib/Data/Mine.lhs", "> module Data.Mine where\n> mine :: Int\n> mine = 444\n");
    assert_eq!(w.build().1, "444\n");
    std::thread::sleep(std::time::Duration::from_millis(120));
    assert_eq!(w.build().1, "444\n");
    // The other ending comes first, and it was missing before.
    w.write("lib/Data/Mine.hs", "module Data.Mine where\nmine :: Int\nmine = 555\n");
    assert_eq!(w.build().1, "555\n");
}

#[test]
fn a_file_that_just_changed_is_not_trusted() {
    let w = World::new("fresh");
    w.write("Main.hs", "module Main where\nmain = print 1\n");
    let p = w.dir.join("lib/Prelude.hs");
    let text = std::fs::read_to_string(&p).unwrap();
    std::fs::File::options().append(true).open(&p).unwrap().set_modified(std::time::SystemTime::now() + std::time::Duration::from_secs(60)).unwrap();
    assert_eq!(std::fs::read_to_string(&p).unwrap(), text);
    assert_eq!(w.build(), (false, "1\n".into()));
    assert_eq!(w.build(), (false, "1\n".into()));
}

#[test]
fn damaged_files() {
    let w = World::new("damaged");
    w.write("Main.hs", "module Main where\nmain = print 1\n");
    assert_eq!(w.build(), (false, "1\n".into()));
    let [file] = &w.files()[..] else { panic!("{:?}", w.files()) };
    let good = std::fs::read(file).unwrap();
    for at in [0, 9, 87, 88, 5000, good.len() / 2, good.len() - 1] {
        let mut bad = good.clone();
        bad[at] ^= 4;
        std::fs::write(file, bad).unwrap();
        assert_eq!(w.build(), (false, "1\n".into()), "byte {at}");
        assert_eq!(w.build(), (true, "1\n".into()), "after byte {at}");
    }
    for len in [0, 50, 88, 5000, good.len() - 1] {
        std::fs::write(file, &good[..len]).unwrap();
        assert_eq!(w.build(), (false, "1\n".into()), "{len} bytes");
    }
}

/// An edit only makes the parts again that can see it.
#[test]
fn parts_of_programs() {
    let w = World::new("parts");
    let a = |n: u32, more: &str| {
        let big = (0..60).map(|i| format!("  putStrLn (s ++ show (n + {i}))\n")).collect::<String>();
        w.write("A.hs", &format!("module A where\nsmall :: Int -> Int\nsmall x = x + {n}\nbig :: String -> Int -> IO ()\nbig s n = do\n{big}{more}"));
    };
    a(1, "");
    w.write("B.hs", "module B where\nimport A\nb :: Int -> Int\nb x = small x * 2\n");
    w.write("Main.hs", "module Main where\nimport A\nimport B\nmain :: IO ()\nmain = big \"x\" (b 3)\n");
    let (new, all, out) = w.parts();
    assert!(new == all && out.starts_with("x8\n"), "{new} of {all}: {out}");
    assert_eq!((w.parts().0, w.of_kind("o").len(), w.of_kind("part").len()), (0, all, all));
    // Inside of a large function: nobody else can see it.
    a(1, "  putStrLn \"end\"\n");
    let (new, _, out) = w.parts();
    assert!(new == 1 && out.ends_with("end\n"), "{new}: {out}");
    // The body of a small one is copied to where it is used.
    a(2, "  putStrLn \"end\"\n");
    let (new, _, out) = w.parts();
    assert!((2..=3).contains(&new) && out.starts_with("x10\n"), "{new}: {out}");
    // As before.
    a(1, "");
    assert_eq!(w.parts().0, 0);
    // What is not used is not in the program.
    a(1, "\nunused :: Int\nunused = 5\n");
    assert_eq!(w.parts().0, 0);
    // Modules that import each other's types only by way of others stay apart; a comment
    // that moves everything changes nothing.
    w.write("B.hs", "module B where\n-- moved\n\nimport A\nb :: Int -> Int\nb x = small x * 2\n");
    assert_eq!(w.parts().0, 0);
}

#[test]
fn damaged_parts() {
    let w = World::new("part");
    w.write("Main.hs", "module Main where\nmain = print 1\n");
    let (_, all, _) = w.parts();
    for kind in ["part", "o"] {
        for (i, f) in w.of_kind(kind).iter().enumerate() {
            let good = std::fs::read(f).unwrap();
            let mut bad = good.clone();
            bad[good.len() * i / all] ^= 4;
            std::fs::write(f, bad).unwrap();
            assert_eq!(w.parts(), (1, all, "1\n".into()), "{f:?}");
            assert!(std::fs::read(f).unwrap() == good);
            std::fs::write(f, &good[..good.len() / 2]).unwrap();
            assert_eq!(w.parts(), (1, all, "1\n".into()), "{f:?}");
            std::fs::remove_file(f).unwrap();
            assert_eq!(w.parts(), (1, all, "1\n".into()), "{f:?}");
        }
    }
    assert_eq!(w.all_files().len(), 2 * all + w.files().len());
}

#[test]
fn another_compiler() {
    let mut w = World::new("compiler");
    w.write("Main.hs", "module Main where\nmain = print 1\n");
    std::fs::copy(env!("CARGO_BIN_EXE_shsc"), w.dir.join("shsc")).unwrap();
    w.exe = w.dir.join("shsc");
    assert_eq!(w.build(), (false, "1\n".into()));
    assert_eq!(w.build(), (true, "1\n".into()));
    // The same program under the same name, but installed again.
    std::fs::copy(env!("CARGO_BIN_EXE_shsc"), w.dir.join("next")).unwrap();
    std::fs::rename(w.dir.join("next"), &w.exe).unwrap();
    assert_eq!(w.build(), (false, "1\n".into()));
}

#[test]
fn several_at_once() {
    let w = World::new("several");
    w.write("Main.hs", "module Main where\nimport Data.List\nmain = print (sort [2, 1])\n");
    std::thread::scope(|s| {
        for i in 0..4 {
            let w = &w;
            s.spawn(move || assert!(w.shsc(true, &format!("out{i}")).status.success()));
        }
    });
    assert_eq!(w.files().len(), 1, "{:?}", w.files());
    assert_eq!(w.build(), (true, "[1,2]\n".into()));
}

#[test]
fn nowhere_to_write() {
    let w = World::new("nowhere");
    w.write("Main.hs", "module Main where\nmain = print 1\n");
    w.write("home", "a file");
    assert_eq!(w.build(), (false, "1\n".into()));
}

/// The threads that wait for a part must not wait for ever if the compiler crashes there.
#[test]
fn a_crash_ends_the_build() {
    let w = World::new("crash");
    w.write("A.hs", "{-# LANGUAGE TemplateHaskell #-}\nmodule A where\nimport Language.Haskell.TH\na :: Int -> Int\na x = x * 2\n{-# NOINLINE a #-}\ne :: Q Exp\ne = [| 1 |]\n");
    for main in ["module Main where\nimport A\nmain = print (a 3)\n", "{-# LANGUAGE TemplateHaskell #-}\nmodule Main where\nimport A\nmain = print $(e)\n"] {
        w.write("Main.hs", main);
        let mut c = Command::new(&w.exe);
        c.args(["build", "Main.hs", "-o", "program"]).current_dir(&w.dir).env("SHSC_CRASH", "A").env("SHSC_SAVED", "0");
        c.env("SHSC_HOME", w.dir.join("home")).env("SHSC_LIB", w.dir.join("lib")).stderr(std::process::Stdio::piped());
        let mut p = c.spawn().unwrap();
        let start = std::time::Instant::now();
        while p.try_wait().unwrap().is_none() {
            if start.elapsed().as_secs() > 120 {
                p.kill().unwrap();
                panic!("the build hangs");
            }
            std::thread::sleep(std::time::Duration::from_millis(20));
        }
        let o = p.wait_with_output().unwrap();
        let e = String::from_utf8_lossy(&o.stderr);
        assert!(!o.status.success() && e.contains("the compiler crashed while it worked on A"), "{e}");
    }
}
