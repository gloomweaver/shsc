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
    let bad: Vec<String> = std::thread::scope(|s| {
        let hs: Vec<_> = files.iter().map(|f| s.spawn(move || check(f))).collect();
        hs.into_iter().filter_map(|h| h.join().unwrap()).collect()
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
