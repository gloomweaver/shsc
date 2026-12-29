fn main() {
    let a: Vec<String> = std::env::args().skip(1).collect();
    cimport::CLANG.set(|| Ok("/usr/bin/clang".into())).unwrap();
    let t = std::time::Instant::now();
    match cimport::module(&a[0], &a[1..], &[".".into()]) {
        Ok(m) => { eprintln!("{:?} {} items, {} files, skipped {:?}", t.elapsed(), m.items.len(), m.files.len(), m.skipped); println!("{}", m.text);
          let t = std::time::Instant::now(); eprintln!("{:?} {:?}", m.object(false), t.elapsed()); }
        Err(cimport::Error::Missing) => println!("missing"),
        Err(cimport::Error::Other(e)) => println!("{e}"),
    }
}
