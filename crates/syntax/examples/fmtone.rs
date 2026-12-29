fn main() {
    for a in std::env::args().skip(1) {
        match syntax::fmt::format(&std::fs::read_to_string(&a).unwrap()) {
            Ok(t) => print!("{t}"),
            Err(e) => println!("{a}: {}", e.msg),
        }
    }
}
