//! Reads every `.cabal` file on Hackage and counts what cannot be understood.
use pkg::{index::Index, store::Home, cabal::Env};
use std::collections::HashMap;
fn main() {
    let t = std::time::Instant::now();
    let ix = Index::open(&Home::find().unwrap()).unwrap();
    println!("open {:?}", t.elapsed());
    let latest = std::env::args().any(|a| a == "latest");
    let mut names: Vec<String> = ix.names().map(String::from).collect();
    names.sort();
    let (mut ok, mut libs, mut why): (u32, u32, HashMap<String, Vec<String>>) = Default::default();
    for n in &names {
        for r in ix.package(n).unwrap().unwrap().releases.iter().take(if latest { 1 } else { 99999 }) {
            let go = || -> Result<u32, String> {
                let c = r.parse()?;
                let flags = c.flags.iter().map(|f| (f.name.clone(), f.default)).collect();
                for l in &c.libs { l.component(&Env { flags: &flags })?; }
                Ok(c.libs.len() as u32)
            };
            match go() {
                Ok(l) => { ok += 1; libs += l }
                Err(e) => why.entry(e.split('`').next().unwrap().trim_start_matches(|c: char| !c.is_ascii_digit()).trim_start_matches(|c: char| c.is_ascii_digit()).to_string() + &e[..e.len().min(0)]).or_default().push(format!("{n}-{}: {e}", r.version)),
            }
        }
    }
    println!("{} packages, {ok} files read, {libs} libraries, {:?}", names.len(), t.elapsed());
    let mut why: Vec<_> = why.into_iter().collect();
    why.sort_by_key(|w| std::cmp::Reverse(w.1.len()));
    for (_, v) in why.iter().take(25) { println!("{:5} {}", v.len(), v[v.len() / 2].replace('\n', " ").chars().take(200).collect::<String>()); }
}
