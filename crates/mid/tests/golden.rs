//! Golden snapshots of Core, with the Core checker run after every pass.
use front::{hir::ModId, load, rename, typecheck};
use std::path::Path;
use syntax::intern::Interner;

/// Core as desugared and as optimised.
fn core_of(file: &Path) -> [String; 2] {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut names = Interner::new();
    let mut l = load::Loader::new(&mut names, vec![root.join("../../lib")]);
    l.program(file).unwrap();
    let mods = l.mods;
    let r = rename::rename(&mods, &mut names);
    let show = |e: &[(ModId, syntax::span::Diag)]| {
        e.iter().map(|(m, d)| d.render(&r.hir.modules[m.0 as usize].file, &r.hir.modules[m.0 as usize].src)).collect::<Vec<_>>()
    };
    assert!(r.errors.is_empty(), "{:#?}", show(&r.errors));
    let (t, errors) = typecheck::check(&r.hir, &mut names, r.main);
    assert!(errors.is_empty(), "{:#?}", show(&errors));
    let mut c = mid::desugar::desugar(&r.hir, t, &mut names, r.main.unwrap());
    let errors = mid::lint::lint(&mut c);
    assert!(errors.is_empty(), "{errors:#?}");
    let plain = mid::dump::dump(&c, |v| c.vars[v.0 as usize].own);
    let errors = mid::optimise(&mut c, true, true);
    assert!(errors.is_empty(), "{}: {errors:#?}", file.display());
    [plain, mid::dump::dump(&c, |v| c.vars[v.0 as usize].own)]
}

#[test]
fn snapshots() {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/golden");
    let mut bad = Vec::new();
    for f in std::fs::read_dir(&dir).unwrap().map(|e| e.unwrap().path()) {
        if f.extension().is_none_or(|e| e != "hs") {
            continue;
        }
        let [plain, opt] = core_of(&f);
        // Optimised code of the larger examples changes too often to read.
        let small = f.file_stem().is_some_and(|n| n == "strict" || n == "loops");
        for (ext, got) in [("core", plain), ("opt", opt)] {
            if ext == "opt" && !small {
                continue;
            }
            let want = f.with_extension(ext);
            if std::env::var_os("UPDATE_GOLDEN").is_some() {
                std::fs::write(&want, &got).unwrap();
            } else if std::fs::read_to_string(&want).unwrap_or_default() != got {
                bad.push(want.display().to_string());
            }
        }
    }
    assert!(bad.is_empty(), "snapshots differ: {bad:#?}");
}

/// The checker has to notice broken Core, or its silence means nothing.
#[test]
fn lint_finds_errors() {
    use mid::core::*;
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut names = Interner::new();
    let mut l = load::Loader::new(&mut names, vec![root.join("../../lib")]);
    l.program(&root.join("tests/golden/patterns.hs")).unwrap();
    let mods = l.mods;
    let r = rename::rename(&mods, &mut names);
    let (t, _) = typecheck::check(&r.hir, &mut names, r.main);
    let mut c = mid::desugar::desugar(&r.hir, t, &mut names, r.main.unwrap());
    let int = c.tys.con(r.hir.known.int_h, &[]);
    let list = c.tys.con(r.hir.known.char, &[]);
    let x = c.fresh("x", int);
    let xe = c.var(x);
    c.tops.push((x, xe));
    let y = c.fresh("y", list);
    let one = c.int(1, int);
    // Wrong type.
    c.tops.push((y, one));
    let z = c.fresh("z", int);
    let unbound = c.fresh("unbound", int);
    let ue = c.var(unbound);
    c.tops.push((z, ue));
    let errors = mid::lint::lint(&mut c);
    assert_eq!(errors.len(), 2, "{errors:#?}");
}
