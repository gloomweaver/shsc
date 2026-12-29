use std::process::ExitCode;
use syntax::intern::Interner;
use syntax::{layout, lexer, parser};

const USAGE: &str = "usage: hs2 dump <tokens|layout|ast> FILE.hs";

fn main() -> ExitCode {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let args: Vec<&str> = args.iter().map(String::as_str).collect();
    match args[..] {
        ["dump", what, file] => dump(what, file),
        _ => {
            eprintln!("{USAGE}");
            ExitCode::from(2)
        }
    }
}

fn dump(what: &str, file: &str) -> ExitCode {
    let src = match std::fs::read_to_string(file) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("{file}: {e}");
            return ExitCode::FAILURE;
        }
    };
    let mut names = Interner::new();
    let reserved = lexer::Reserved::new(&mut names);
    let mut lexed = lexer::lex(&src, &mut names, &reserved);
    for e in &lexed.errors {
        eprintln!("{}", e.render(file, &src));
    }
    match what {
        "tokens" => print!("{}", lexed.dump(&src, &names)),
        "layout" => print!("{}", layout::dump(&layout::standalone(&lexed), &lexed, &src, &names)),
        "ast" => match parser::parse(&mut lexed, &mut names) {
            Ok(a) => print!("{}", syntax::dump::dump(&a, &names)),
            Err(e) => {
                eprintln!("{}", e.render(file, &src));
                return ExitCode::FAILURE;
            }
        },
        _ => {
            eprintln!("{USAGE}");
            return ExitCode::from(2);
        }
    }
    if lexed.errors.is_empty() { ExitCode::SUCCESS } else { ExitCode::FAILURE }
}
