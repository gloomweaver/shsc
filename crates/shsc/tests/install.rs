//! An installed `shsc` takes the library next to it, also through a link.
use std::process::Command;

#[test]
fn library_next_to_the_program() {
    let dir = std::env::temp_dir().join(format!("shsc-install-{}", std::process::id()));
    std::fs::create_dir_all(dir.join("libexec/lib/Shsc")).unwrap();
    std::fs::create_dir_all(dir.join("bin")).unwrap();
    std::fs::copy(env!("CARGO_BIN_EXE_shsc"), dir.join("libexec/shsc")).unwrap();
    // Not Haskell, so that an error tells which file was read.
    std::fs::write(dir.join("libexec/lib/Shsc/Base.hs"), "module 1").unwrap();
    std::fs::write(dir.join("libexec/lib/Prelude.hs"), "").unwrap();
    std::fs::write(dir.join("a.hs"), "main = print 1\n").unwrap();
    std::os::unix::fs::symlink("../libexec/shsc", dir.join("bin/shsc")).unwrap();
    let out = Command::new(dir.join("bin/shsc")).args(["dump", "hir"]).arg(dir.join("a.hs")).env_remove("SHSC_LIB").output().unwrap();
    let e = String::from_utf8_lossy(&out.stderr).into_owned();
    std::fs::remove_dir_all(&dir).unwrap();
    assert!(!out.status.success() && e.contains("libexec/lib/Shsc/Base.hs"), "{e}");
}
