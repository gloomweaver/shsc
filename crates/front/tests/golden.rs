//! Golden snapshots of renamed programs, or of their errors.
use front::hir::{Hir, ModId};
use front::{hir_dump, load, rename, typecheck};
use std::path::Path;
use syntax::intern::Interner;
use syntax::span::Diag;

fn render(h: &Hir, errors: &[(ModId, Diag)]) -> String {
    let one = |(m, d): &(ModId, Diag)| d.render(&h.modules[m.0 as usize].file, &h.modules[m.0 as usize].src) + "\n";
    errors.iter().map(one).collect()
}

/// The renamed program and the types of its variables, or errors.
fn passes(file: &Path) -> (String, String) {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut names = Interner::new();
    let dirs = vec![root.join("tests/golden/mods"), root.join("../../lib")];
    let mut l = load::Loader::new(&mut names, dirs);
    if let Err(e) = l.program(file) {
        return (e + "\n", String::new());
    }
    let mods = l.mods;
    let r = rename::rename(&mods, &mut names, false);
    if !r.errors.is_empty() {
        return (render(&r.hir, &r.errors), String::new());
    }
    let last = ModId(mods.len() as u32 - 1);
    let hir = hir_dump::dump(&r.hir, &names, last);
    let (mut t, errors) = typecheck::check(&r.hir, &mut names, r.main);
    let types =
        if errors.is_empty() { typecheck::dump(&r.hir, &mut t, &names, last) } else { render(&r.hir, &errors) };
    (hir, types)
}

#[test]
fn snapshots() {
    let root = env!("CARGO_MANIFEST_DIR");
    let dir = Path::new(root).join("tests/golden");
    let mut bad = Vec::new();
    let mut files: Vec<_> = std::fs::read_dir(&dir).unwrap().map(|e| e.unwrap().path()).collect();
    files.sort();
    for f in files.iter().filter(|p| p.extension().is_some_and(|e| e == "hs")) {
        let (hir, types) = passes(f);
        for (ext, got) in [("hir", hir), ("types", types)] {
            if got.is_empty() {
                continue;
            }
            // Keep machine paths out of the snapshots.
            let got = got.replace(&format!("{}/", dir.display()), "");
            let want_file = f.with_extension(ext);
            if std::env::var_os("UPDATE_GOLDEN").is_some() {
                std::fs::write(&want_file, &got).unwrap();
            } else if std::fs::read_to_string(&want_file).unwrap_or_default() != got {
                bad.push(want_file.display().to_string());
            }
        }
    }
    assert!(bad.is_empty(), "snapshots differ: {bad:#?}");
}
