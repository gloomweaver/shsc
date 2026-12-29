//! `NAME.hs` formats to `NAME.out`; all Haskell code in the repository can be formatted.
use std::path::{Path, PathBuf};
use syntax::fmt::format;

fn sources(dir: &Path, out: &mut Vec<PathBuf>) {
    for e in std::fs::read_dir(dir).unwrap() {
        let p = e.unwrap().path();
        if p.is_dir() {
            sources(&p, out);
        } else if p.extension().is_some_and(|e| e == "hs") {
            out.push(p);
        }
    }
}

#[test]
fn examples() {
    let mut files = Vec::new();
    sources(&Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fmt"), &mut files);
    assert!(!files.is_empty());
    for f in files {
        let got = format(&std::fs::read_to_string(&f).unwrap()).unwrap_or_else(|e| panic!("{}: {}", f.display(), e.msg));
        let out = f.with_extension("out");
        if std::env::var_os("UPDATE_GOLDEN").is_some() {
            std::fs::write(&out, got).unwrap();
        } else {
            assert_eq!(got, std::fs::read_to_string(&out).unwrap_or_default(), "{}", f.display());
        }
    }
}

#[test]
fn library() {
    let (root, mut files) = (Path::new(env!("CARGO_MANIFEST_DIR")).join("../.."), Vec::new());
    sources(&root.join("lib"), &mut files);
    sources(&root.join("tests"), &mut files);
    assert!(files.len() > 100);
    for f in files {
        let src = std::fs::read_to_string(&f).unwrap();
        // `format` compares the result with the source itself.
        if let Err(e) = format(&src) {
            // Tests may use syntax that the formatter does not have yet; it then changes nothing.
            let new = f.components().any(|c| c.as_os_str() == "run") && e.msg.contains("does not know");
            assert!(new || e.msg.starts_with("files that use"), "{}", e.render(&f.display().to_string(), &src));
        }
    }
}

#[test]
fn refused() {
    assert!(format("{-# LANGUAGE CPP #-}\nx = 1\n").unwrap_err().msg.contains("CPP"));
    assert!(format("x = (\n").is_err());
    assert_eq!(format("").unwrap(), "");
    assert_eq!(format("-- only this  ").unwrap(), "-- only this\n");
    assert_eq!(format("x\t=\t1\r\ny = 2").unwrap(), "x = 1\n\ny = 2\n");
    assert!(format("{-# LANGUAGE NegativeLiterals #-}\nx = f -1\n").unwrap_err().msg.contains("NegativeLiterals"));
    assert!(format("{-# LANGUAGE TemplateHaskell #-}\nx = f $(f 1)\n").unwrap_err().msg.contains("splices"));
    assert!(format("{-# LANGUAGE TemplateHaskell #-}\nx = f $ g 1\n").is_ok());
}
