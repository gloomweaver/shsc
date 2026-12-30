//! Temporary: turns the YAML on stdin into TOML, a manifest or a lockfile.
fn main() {
    let t = std::io::read_to_string(std::io::stdin()).unwrap();
    match std::env::args().nth(1).as_deref() {
        Some("lock") => print!("{}", pkg::project::Lock::parse(&t).unwrap().text()),
        _ => print!("{}", pkg::old::yaml(&t).unwrap()),
    }
}
