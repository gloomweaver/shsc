//! Damaged programs: whatever is typed, the server has to answer.
use crate::analysis::Engine;
use crate::{features, text};
use std::path::{Path, PathBuf};
use syntax::span::Span;

/// A small generator; the same numbers every time.
struct Rng(u64);
impl Rng {
    fn below(&mut self, n: usize) -> usize {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        (self.0 % n.max(1) as u64) as usize
    }
}

const BITS: &[&str] = &[
    "(", ")", "[", "]", "{", "}", ",", ";", "=", "->", "<-", "|", "\\", "::", "\"", "'", "`", "let ", "where\n", "do\n",
    "case ", " of ", "if ", "then ", "else ", "in ", "data ", "class ", "instance ", "import ", "x", "X", "M.", "0", "\n",
    "\n  ", "{-", "-- ", "..", "@", "~", "!", "é", "𝔸", "=>", "type ", "infixl 9 ", "_", "forall a. ",
];

fn damage(src: &str, r: &mut Rng) -> String {
    let place = |s: &str, r: &mut Rng| {
        let mut i = r.below(s.len() + 1);
        while !s.is_char_boundary(i) {
            i -= 1;
        }
        i
    };
    let mut s = src.to_string();
    for _ in 0..1 + r.below(3) {
        let i = place(&s, r);
        match r.below(4) {
            0 => s.truncate(i),
            1 => s.insert_str(i, BITS[r.below(BITS.len())]),
            2 => {
                let mut j = (i + 1 + r.below(20)).min(s.len());
                while !s.is_char_boundary(j) {
                    j += 1;
                }
                s.replace_range(i..j, "");
            }
            _ => {
                let end = s[i..].find('\n').map_or(s.len(), |n| i + n);
                s.replace_range(i..end, "");
            }
        }
    }
    s
}

/// What an engine that keeps the library says has to be what one says that does not.
fn compare(e: &mut Engine, f: &Path, src: &str) {
    let mut all = Engine::new(e.lib.clone(), Vec::new());
    all.forgets = true;
    e.open.insert(f.into(), src.into());
    // Damaged files from before are still open, and this one may import them.
    all.open = e.open.clone();
    // Unknown types have numbers, which do not matter.
    let plain = |m: &str| m.split('?').map(|p| p.trim_start_matches(|c: char| c.is_ascii_digit())).collect::<Vec<_>>().join("?");
    let say = |e: &mut Engine| {
        let a = e.analyse(f, None).unwrap();
        let errors: Vec<_> = a.errors.iter().map(|(f, d)| format!("{f} {:?} {}", d.span, plain(&d.msg))).collect();
        let lint: Vec<_> = a.lint.iter().map(|l| format!("{:?} {}", l.diag.span, l.diag.msg)).collect();
        // `shsc lint` only looks at names.
        let alone = e.lint(f).map(|(_, l)| l.iter().map(|l| format!("{:?} {}", l.diag.span, l.diag.msg)).collect::<Vec<_>>());
        (errors, lint, alone)
    };
    assert_eq!(say(e), say(&mut all), "{}\n{src}", f.display());
}

fn ask(e: &mut Engine, f: &Path, src: &str, r: &mut Rng) {
    e.open.insert(f.into(), src.into());
    let mut a = e.analyse(f, None).unwrap();
    // As the server does: positions are lines and columns, and with CPP the text is another one.
    let file = src;
    let src = &a.src().to_string()[..];
    let whole = Span::new(0, src.len() as u32);
    for (at, _) in features::hints(&mut a, e, whole) {
        assert!(src.is_char_boundary(at as usize));
    }
    features::missing_signatures(&mut a, e);
    if let Some(ast) = a.ast() {
        features::symbols(ast, src, &a.words, &e.names);
    }
    for _ in 0..20 {
        let at = text::offset(src, &text::position(src, r.below(src.len() + 1) as u32, text::Units::Utf16), text::Units::Utf16);
        features::hover(&mut a, e, at as u32);
        features::signature(&mut a, e, at as u32);
        if let Some((_, x)) = a.name_near(at as u32) {
            e.def(&a.f.out, x);
        }
    }
    let place = text::position(file, r.below(file.len() + 1) as u32, text::Units::Utf8);
    let at = text::offset(file, &place, text::Units::Utf8);
    let mut a = e.analyse(f, Some(at as u32)).unwrap();
    let at = text::offset(a.src(), &place, text::Units::Utf8);
    features::complete(&mut a, e, &Default::default(), at);
}

/// `FUZZ_FILE=x.hs`: one kept file again.
#[test]
fn one_file() {
    let Some(f) = std::env::var_os("FUZZ_FILE") else { return };
    let lib = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../lib").canonicalize().unwrap();
    let src = std::fs::read_to_string(&f).unwrap();
    let go = move || ask(&mut Engine::new(lib, Vec::new()), Path::new(&f), &src, &mut Rng(1));
    std::thread::Builder::new().stack_size(256 << 20).spawn(go).unwrap().join().unwrap();
}

/// The first file that a server sees, while it is being typed.
#[test]
fn unfinished_files_get_answers() {
    let lib = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../lib").canonicalize().unwrap();
    for src in [
        "import Data.Kind (Type)\nimport No.Such\n",
        "import Data.Coerce\nnewtype Age = Age\nf :: Age -> Int\nf = coerce\n",
    ] {
        let lib = lib.clone();
        let go = move || ask(&mut Engine::new(lib, Vec::new()), Path::new("/tmp/New.hs"), src, &mut Rng(1));
        std::thread::Builder::new().stack_size(256 << 20).spawn(go).unwrap().join().unwrap();
    }
}

#[test]
fn damaged_programs_get_answers() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..").canonicalize().unwrap();
    let mut files: Vec<PathBuf> = features::haskell_files(&root.join("tests/run"));
    files.extend(features::haskell_files(&root.join("crates/syntax/tests")));
    let rounds: u64 = std::env::var("FUZZ_ROUNDS").ok().and_then(|s| s.parse().ok()).unwrap_or(6);
    let bad: Vec<String> = std::thread::scope(|s| {
        let all: Vec<_> = (0..8)
            .map(|t| {
                let (files, root) = (&files, &root);
                let go = move || {
                    let mut e = Engine::new(root.join("lib"), Vec::new());
                    let mut bad = Vec::new();
                    for (n, f) in files.iter().enumerate().filter(|(n, _)| n % 8 == t) {
                        let src = std::fs::read_to_string(f).unwrap();
                        for i in 0..rounds {
                            let mut r = Rng(0x9e37_79b9_7f4a_7c15 ^ ((n as u64) << 32) ^ (i + 1));
                            r.below(1);
                            let s = damage(&src, &mut r);
                            if std::env::var_os("FUZZ_TRACE").is_some() {
                                let out = std::env::temp_dir().join(format!("shsc-fuzz-now-{t}.hs"));
                                std::fs::write(out, &s).unwrap();
                            }
                            let run = std::panic::AssertUnwindSafe(|| {
                                compare(&mut e, f, &s);
                                ask(&mut e, f, &s, &mut r)
                            });
                            if std::panic::catch_unwind(run).is_err() {
                                let out = std::env::temp_dir().join(format!("shsc-fuzz-{n}-{i}.hs"));
                                std::fs::write(&out, &s).unwrap();
                                bad.push(format!("{} round {i}, kept as {}", f.display(), out.display()));
                                e = Engine::new(root.join("lib"), Vec::new());
                            }
                        }
                    }
                    bad
                };
                std::thread::Builder::new().stack_size(256 << 20).spawn_scoped(s, go).unwrap()
            })
            .collect();
        all.into_iter().flat_map(|h| h.join().unwrap()).collect()
    });
    assert!(bad.is_empty(), "{}", bad.join("\n"));
}

/// Whatever a module of the library mentions is found where it is defined, and the file
/// has its name there.
#[test]
fn places_in_the_library() {
    let lib = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../lib").canonicalize().unwrap();
    let files = features::haskell_files(&lib);
    let part = |k: usize| {
        let (lib, files) = (lib.clone(), files.clone());
        move || {
            let mut e = Engine::new(lib, Vec::new());
            let (mut n, mut bad) = (0, Vec::new());
            for f in files.iter().skip(k).step_by(4) {
                for (name, d) in e.places(f) {
                    let text = std::fs::read_to_string(&d.file).unwrap();
                    n += 1;
                    if text.get(d.span.lo as usize..d.span.hi as usize) != Some(&name[..]) {
                        bad.push(format!("{}: `{name}' in {} at {:?}", f.display(), d.file, d.span));
                    }
                }
            }
            (n, bad)
        }
    };
    let all: Vec<_> = (0..4).map(|k| std::thread::Builder::new().stack_size(256 << 20).spawn(part(k)).unwrap()).collect();
    let (mut n, mut bad) = (0, Vec::new());
    for t in all {
        let (m, b) = t.join().unwrap();
        n += m;
        bad.extend(b);
    }
    bad.sort();
    assert!(bad.is_empty(), "{} of {n}\n{}", bad.len(), bad[..bad.len().min(40)].join("\n"));
    assert!(n > 10_000, "{n}");
}
