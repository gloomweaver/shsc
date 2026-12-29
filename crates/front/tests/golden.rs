//! Golden snapshots of renamed programs, or of their errors.
use front::{hir_dump, load, rename};
use std::path::Path;
use syntax::intern::Interner;

fn renamed(file: &Path) -> String {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut names = Interner::new();
    let dirs = vec![root.join("tests/golden/mods"), root.join("../../lib")];
    let mut l = load::Loader::new(&mut names, dirs);
    if let Err(e) = l.program(file) {
        return e + "\n";
    }
    let mods = l.mods;
    let r = rename::rename(&mods, &mut names, false);
    if r.errors.is_empty() {
        return hir_dump::dump(&r.hir, &names, front::hir::ModId(mods.len() as u32 - 1));
    }
    r.errors
        .iter()
        .map(|(m, d)| d.render(&r.hir.modules[m.0 as usize].file, &r.hir.modules[m.0 as usize].src) + "\n")
        .collect()
}

#[test]
fn snapshots() {
    let root = env!("CARGO_MANIFEST_DIR");
    let dir = Path::new(root).join("tests/golden");
    let mut bad = Vec::new();
    let mut files: Vec<_> = std::fs::read_dir(&dir).unwrap().map(|e| e.unwrap().path()).collect();
    files.sort();
    for f in files.iter().filter(|p| p.extension().is_some_and(|e| e == "hs")) {
        // Keep machine paths out of the snapshots.
        let got = renamed(f).replace(&format!("{}/", dir.display()), "");
        let want_file = f.with_extension("hir");
        if std::env::var_os("UPDATE_GOLDEN").is_some() {
            std::fs::write(&want_file, &got).unwrap();
        } else if std::fs::read_to_string(&want_file).unwrap_or_default() != got {
            bad.push(want_file.display().to_string());
        }
    }
    assert!(bad.is_empty(), "snapshots differ: {bad:#?}");
}
