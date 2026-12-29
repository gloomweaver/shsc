//! Types `tests/repl/*.in` at the prompt. The expected transcripts were
//! compared with those of ghci 9.10.3; only the wording of errors differs.
use std::path::Path;
use std::process::{Command, Stdio};

#[test]
fn transcripts() {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/repl");
    let mut bad = Vec::new();
    let mut count = 0;
    for e in std::fs::read_dir(&dir).unwrap() {
        let f = e.unwrap().path();
        if f.extension().is_none_or(|e| e != "in") {
            continue;
        }
        count += 1;
        // One pipe for both streams keeps them in order.
        let line = format!("exec timeout 60 '{}' repl -v0 < '{}' 2>&1", env!("CARGO_BIN_EXE_shsc"), f.display());
        let out = Command::new("sh").arg("-c").arg(line).current_dir(&dir).stdin(Stdio::null()).output().unwrap();
        let got = String::from_utf8_lossy(&out.stdout);
        let want = f.with_extension("out");
        if std::env::var_os("SHSC_BLESS").is_some() {
            std::fs::write(&want, got.as_bytes()).unwrap();
            continue;
        }
        let want = std::fs::read_to_string(want).unwrap();
        if got != want {
            let i = got.lines().zip(want.lines()).position(|(a, b)| a != b);
            let at = |s: &str| i.and_then(|i| s.lines().nth(i)).unwrap_or("<end>").to_string();
            bad.push(format!("{}: line {i:?}\n  got  {}\n  want {}", f.display(), at(&got), at(&want)));
        }
    }
    assert!(count > 0);
    assert!(bad.is_empty(), "{}", bad.join("\n"));
}
