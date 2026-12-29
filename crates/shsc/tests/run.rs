//! Compiles and runs `tests/run/*.hs`; the expected output comes from GHC.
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
    let out = Command::new("timeout").arg("60").arg(env!("CARGO_BIN_EXE_shsc")).arg("run").arg(f).output().unwrap();
    let got = String::from_utf8_lossy(&out.stdout);
    if got == want {
        return None;
    }
    let line = got.lines().zip(want.lines()).position(|(a, b)| a != b);
    Some(format!("{}: differs at line {line:?}\n{}", f.display(), String::from_utf8_lossy(&out.stderr)))
}
