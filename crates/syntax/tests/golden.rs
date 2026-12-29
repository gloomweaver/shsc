//! Golden snapshots: `NAME.hs` next to `NAME.<stage>` for each stage.
use std::path::Path;
use syntax::intern::Interner;
use syntax::{dump, layout, lexer, parser};

fn check(path: &Path, stage: &str, got: &str) -> Result<(), String> {
    let file = path.with_extension(stage);
    if std::env::var_os("UPDATE_GOLDEN").is_some() {
        std::fs::write(&file, got).unwrap();
        return Ok(());
    }
    let want = std::fs::read_to_string(&file).unwrap_or_default();
    if want == got {
        return Ok(());
    }
    let at = want.lines().zip(got.lines()).take_while(|(a, b)| a == b).count();
    Err(format!(
        "{} differs at line {}:\n  want {:?}\n  got  {:?}",
        file.display(),
        at + 1,
        want.lines().nth(at),
        got.lines().nth(at)
    ))
}

#[test]
fn snapshots() {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/golden");
    let mut files: Vec<_> = std::fs::read_dir(dir)
        .unwrap()
        .map(|e| e.unwrap().path())
        .filter(|p| p.extension().is_some_and(|e| e == "hs"))
        .collect();
    files.sort();
    assert!(!files.is_empty());
    let mut bad = Vec::new();
    for f in files {
        let src = std::fs::read_to_string(&f).unwrap();
        let mut names = Interner::new();
        let reserved = lexer::Reserved::new(&mut names);
        let mut lexed = lexer::lex(&src, &mut names, &reserved);
        let mut tokens = lexed.dump(&src, &names);
        for e in &lexed.errors {
            tokens += &(e.render("error", &src) + "\n");
        }
        bad.extend(check(&f, "tokens", &tokens).err());
        let l = layout::dump(&layout::standalone(&lexed), &lexed, &src, &names);
        bad.extend(check(&f, "layout", &l).err());
        let ast = match parser::parse(&mut lexed, &mut names) {
            Ok(a) => dump::dump(&a, &names),
            Err(e) => e.render("error", &src) + "\n",
        };
        bad.extend(check(&f, "ast", &ast).err());
    }
    assert!(bad.is_empty(), "{}", bad.join("\n"));
}
