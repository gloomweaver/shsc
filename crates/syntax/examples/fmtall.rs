//! Formats every file under the given paths in memory and counts the outcomes.
use std::path::{Path, PathBuf};
fn walk(p: &Path, out: &mut Vec<PathBuf>) {
    if p.is_dir() {
        let mut l: Vec<_> = std::fs::read_dir(p).unwrap().map(|e| e.unwrap().path()).collect();
        l.sort();
        l.iter().for_each(|p| walk(p, out));
    } else if p.extension().is_some_and(|e| e == "hs") {
        out.push(p.to_path_buf());
    }
}
fn main() {
    std::thread::Builder::new().stack_size(1 << 30).spawn(run).unwrap().join().unwrap();
}
fn run() {
    let mut files = Vec::new();
    std::env::args().skip(1).for_each(|a| walk(Path::new(&a), &mut files));
    let (mut ok, mut same, mut unread, mut bad) = (0, 0, 0, 0);
    for f in files {
        let Ok(src) = std::fs::read_to_string(&f) else { unread += 1; continue };
        let Ok(r) = std::panic::catch_unwind(|| syntax::fmt::format(&src)) else {
            println!("{}: panic", f.display());
            bad += 1;
            continue;
        };
        match r {
            Ok(t) => { ok += 1; same += (t == src) as u32 }
            Err(e) if e.msg.starts_with("formatting") || e.msg.starts_with("the formatted") => {
                bad += 1;
                println!("{}: {}", f.display(), e.msg);
            }
            Err(_) => unread += 1,
        }
    }
    println!("{ok} formatted ({same} already in style), {bad} refused, {unread} not readable by the parser");
}
