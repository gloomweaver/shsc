//! The `fmt` command on a folder.
use std::path::Path;
use std::process::{Command, Output};

#[test]
fn folder() {
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join("fmt");
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(dir.join("src/.hidden")).unwrap();
    let put = |f: &str, t: &str| std::fs::write(dir.join(f), t).unwrap();
    let get = |f: &str| std::fs::read_to_string(dir.join(f)).unwrap();
    let fmt = |args: &[&str]| -> Output {
        Command::new(env!("CARGO_BIN_EXE_shsc")).arg("fmt").args(args).current_dir(&dir).output().unwrap()
    };
    put("Good.hs", "x = 1\n");
    put("src/Loose.hs", "x=1\n");
    put("src/.hidden/No.hs", "x=1\n");
    let r = fmt(&["--check"]);
    assert!(!r.status.success());
    assert_eq!(String::from_utf8_lossy(&r.stdout), "src/Loose.hs\n");
    assert_eq!(get("src/Loose.hs"), "x=1\n");
    let r = fmt(&[]);
    assert!(r.status.success());
    assert_eq!(get("src/Loose.hs"), "x = 1\n");
    assert_eq!(get("src/.hidden/No.hs"), "x=1\n");
    assert!(fmt(&["--check"]).status.success());
    // One bad file is reported; the others are done.
    put("Bad.hs", "x=(1\n");
    put("src/Loose.hs", "x=1\n");
    let r = fmt(&["."]);
    assert!(!r.status.success());
    assert!(String::from_utf8_lossy(&r.stderr).contains("Bad.hs:"), "{r:?}");
    assert_eq!((get("Bad.hs").as_str(), get("src/Loose.hs").as_str()), ("x=(1\n", "x = 1\n"));
    assert_eq!(std::fs::read_dir(dir.join("src")).unwrap().count(), 2);
}
