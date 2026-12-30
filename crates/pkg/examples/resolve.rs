//! Resolves each package named on its own and prints `name: a-1 b-2 ...`.
use pkg::{project::{choose, Manifest, Update}, store::Home, version::Version};
fn main() {
    let home = Home::find().unwrap();
    // `ASSUME="deepseq-1.5.0.0 ..."`, to compare with a GHC that comes with them.
    let assume = std::env::var("ASSUME").unwrap_or_default();
    let assume: Vec<_> = assume.split_whitespace().filter_map(|w| w.rsplit_once('-')).map(|(n, v)| (n.to_string(), Version::parse(v).unwrap())).collect();
    for n in std::env::args().skip(1) {
        let mut m = Manifest::parse(std::path::Path::new("."), format!("name = \"main\"\n[dependencies]\n{n} = \"*\"\n")).unwrap();
        m.assume = assume.clone();
        let t = std::time::Instant::now();
        let r = match choose(&home, &m, None, Update::Keep) {
            Ok((p, _)) => p.iter().map(|(n, p)| {
                let flags: String = p.flags.iter().map(|(k, v)| format!("{}{k}", if *v { '+' } else { '-' })).collect::<Vec<_>>().join(",");
                format!("{n}-{}[{flags}]", p.version)
            }).collect::<Vec<_>>().join(" "),
            Err(e) => format!("ERROR {}", e.replace('\n', " | ")),
        };
        println!("{n} {}: {r}", t.elapsed().as_millis());
    }
}
