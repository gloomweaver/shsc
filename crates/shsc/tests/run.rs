//! Compiles and runs `tests/run/*.hs`; the expected output comes from GHC.
//! Those that begin with `-- Also with -O.` run as an optimized build as well.
use std::path::Path;
use std::process::Command;

#[test]
fn programs_behave_like_ghc() {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/run");
    let mut files: Vec<_> = std::fs::read_dir(&dir)
        .unwrap()
        .map(|e| e.unwrap().path())
        .filter(|p| p.extension().is_some_and(|e| e == "hs"))
        .collect();
    files.sort();
    assert!(!files.is_empty());
    // Not all at once, that takes many GB.
    let next = std::sync::atomic::AtomicUsize::new(0);
    let some = || {
        let mine = std::iter::from_fn(|| files.get(next.fetch_add(1, std::sync::atomic::Ordering::Relaxed)));
        mine.filter_map(|f| check(f)).collect::<Vec<_>>()
    };
    let bad: Vec<String> = std::thread::scope(|s| {
        let cores = std::thread::available_parallelism().map_or(4, |n| n.get());
        let hs: Vec<_> = (0..cores).map(|_| s.spawn(some)).collect();
        hs.into_iter().flat_map(|h| h.join().unwrap()).collect()
    });
    assert!(bad.is_empty(), "{}", bad.join("\n"));
}

fn check(f: &Path) -> Option<String> {
    let want = std::fs::read_to_string(f.with_extension("out")).unwrap();
    assert!(!want.is_empty(), "{} has no expected output", f.display());
    let optimized = std::fs::read_to_string(f).unwrap().starts_with("-- Also with -O.");
    for flags in [&[][..], &["-O"]].iter().take(1 + optimized as usize) {
        let mut c = Command::new("timeout");
        let out = c.arg("60").arg(env!("CARGO_BIN_EXE_shsc")).arg("run").args(*flags).arg(f).output().unwrap();
        let got = String::from_utf8_lossy(&out.stdout);
        if got != want {
            let line = got.lines().zip(want.lines()).position(|(a, b)| a != b);
            let err = String::from_utf8_lossy(&out.stderr);
            return Some(format!("{} {flags:?}: differs at line {line:?}\n{err}", f.display()));
        }
    }
    None
}

/// An array that no machine has room for ends the program, in both kinds of build.
#[test]
fn arrays_without_room() {
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join("room");
    std::fs::create_dir_all(&dir).unwrap();
    let boxed = "import Data.Array\nmain :: IO ()\nmain = print (listArray (0, 2 ^ 50) [1, 2, 3 :: Int] ! 1)\n";
    let unboxed = "import Data.Array.Unboxed\nmain :: IO ()\nmain = print ((listArray (0, 2 ^ 50) [1, 2, 3] :: UArray Int Int) ! 1)\n";
    for (name, text) in [("boxed.hs", boxed), ("unboxed.hs", unboxed)] {
        std::fs::write(dir.join(name), text).unwrap();
        for flags in [&[][..], &["-O"]] {
            let out = Command::new("timeout").arg("60").arg(env!("CARGO_BIN_EXE_shsc")).arg("run").args(flags).arg(dir.join(name)).output().unwrap();
            assert_eq!(out.status.code(), Some(251), "{name} {flags:?}: {out:?}");
            assert!(out.stdout.is_empty() && String::from_utf8_lossy(&out.stderr).contains("heap exhausted"), "{name} {flags:?}: {out:?}");
        }
    }
}
