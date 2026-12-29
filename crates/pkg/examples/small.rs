//! Lists packages whose newest release needs only the packages named.
use pkg::{cabal::Env, index::Index, store::Home};
fn main() {
    let ok: Vec<String> = std::env::args().skip(1).collect();
    let ix = Index::open(&Home::find().unwrap()).unwrap();
    let mut names: Vec<String> = ix.names().map(String::from).collect();
    names.sort();
    for n in names {
        let p = ix.package(&n).unwrap().unwrap();
        let Some(Ok(c)) = p.releases.first().map(|r| r.parse()) else { continue };
        let flags = c.flags.iter().map(|f| (f.name.clone(), f.default)).collect();
        let Some(Ok(k)) = c.lib("").map(|l| l.component(&Env { flags: &flags })) else { continue };
        let base = pkg::project::builtin("base").unwrap();
        let fits = k.deps.iter().all(|d| ok.contains(&d.name) && (d.name != "base" || d.range.has(&base)));
        if fits && k.buildable && !k.exposed.is_empty() && k.c_sources.is_empty() && k.tools.is_empty() {
            println!("{n}");
        }
    }
}
