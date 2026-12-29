//! The parser for editors: the same as the usual one on correct files, and
//! useful on broken ones.
use std::path::{Path, PathBuf};
use syntax::intern::Interner;
use syntax::{dump, lexer, parser};

fn files(dir: &Path, out: &mut Vec<PathBuf>) {
    for e in std::fs::read_dir(dir).unwrap() {
        let p = e.unwrap().path();
        if p.is_dir() {
            files(&p, out);
        } else if p.extension().is_some_and(|e| e == "hs") {
            out.push(p);
        }
    }
}

#[test]
fn correct_files_parse_the_same() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut all = Vec::new();
    for d in ["../../lib", "../../tests/run", "tests/golden"] {
        files(&root.join(d), &mut all);
    }
    assert!(all.len() > 50);
    let mut same = 0;
    for f in all {
        let src = std::fs::read_to_string(&f).unwrap();
        let mut names = Interner::new();
        let reserved = lexer::Reserved::new(&mut names);
        let mut lexed = lexer::lex(&src, &mut names, &reserved);
        let Ok(a) = parser::parse(&mut lexed, &mut names) else { continue };
        let want = dump::dump(&a, &names);
        let mut lexed = lexer::lex(&src, &mut names, &reserved);
        let (b, errors) = parser::parse_recover(&mut lexed, &mut names);
        assert!(errors.is_empty(), "{}: {}", f.display(), errors[0].msg);
        assert!(dump::dump(&b, &names) == want, "{} parses differently", f.display());
        same += 1;
    }
    assert!(same > 50);
}

/// `NAME.hs` in `tests/broken`, next to the tree and the errors.
#[test]
fn broken_files() {
    let mut all = Vec::new();
    files(&Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/broken"), &mut all);
    assert!(!all.is_empty());
    for f in all {
        let src = std::fs::read_to_string(&f).unwrap();
        let mut names = Interner::new();
        let reserved = lexer::Reserved::new(&mut names);
        let mut lexed = lexer::lex(&src, &mut names, &reserved);
        let (a, errors) = parser::parse_recover(&mut lexed, &mut names);
        let mut got = dump::dump(&a, &names);
        for e in lexed.errors.iter().chain(&errors) {
            got += &(e.render("error", &src) + "\n");
        }
        let want = f.with_extension("ast");
        if std::env::var_os("UPDATE_GOLDEN").is_some() {
            std::fs::write(want, got).unwrap();
        } else {
            assert!(std::fs::read_to_string(want).unwrap() == got, "{} differs:\n{got}", f.display());
        }
    }
}
