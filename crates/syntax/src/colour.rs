//! Colours for the terminal. Text is always made without them and painted
//! when it is printed. Only the basic colours are used, which every terminal
//! theme adapts to its background.
use std::io::IsTerminal;

/// Whether to colour what goes to `out`.
pub fn wanted(out: &impl IsTerminal) -> bool {
    let set = |v: &str| std::env::var_os(v).is_some_and(|v| !v.is_empty());
    out.is_terminal() && !set("NO_COLOR") && std::env::var_os("TERM").is_none_or(|t| t != "dumb")
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Style {
    Plain,
    Bold,
    Keyword,
    /// Reserved operators such as `->`.
    Sign,
    /// Constructors, types, classes and modules.
    Name,
    Number,
    Text,
    Comment,
    Error,
    Good,
    Prompt,
}
use Style::*;

const RESET: &str = "\x1b[0m";
impl Style {
    fn code(self) -> &'static str {
        match self {
            Plain => RESET,
            Bold => "\x1b[1m",
            Keyword => "\x1b[1;34m",
            Sign => "\x1b[34m",
            Name => "\x1b[36m",
            Number => "\x1b[35m",
            Text => "\x1b[32m",
            // Bright black is the background in some themes.
            Comment => "\x1b[2m",
            Error => "\x1b[1;31m",
            Good => "\x1b[1;32m",
            Prompt => "\x1b[1;35m",
        }
    }
    pub fn paint(self, s: &str) -> String {
        if s.is_empty() { String::new() } else { format!("{}{s}{RESET}", self.code()) }
    }
}

/// `text` with a style for each character.
pub fn paint_with(text: &[char], styles: &[Style]) -> String {
    let mut out = String::new();
    let mut now = Plain;
    for (c, s) in text.iter().zip(styles) {
        if *s != now {
            if now != Plain {
                out += RESET;
            }
            if *s != Plain {
                out += s.code();
            }
            now = *s;
        }
        out.push(*c);
    }
    if now != Plain {
        out += RESET;
    }
    out
}

const KEYWORDS: &[&str] = &[
    "case", "class", "data", "default", "deriving", "do", "else", "forall", "foreign", "if", "import", "in", "infix",
    "infixl", "infixr", "instance", "let", "module", "newtype", "of", "then", "type", "where",
];
const SIGNS: &[&str] = &["..", "::", "=", "\\", "|", "<-", "->", "@", "~", "=>"];

/// Styles for Haskell source, which may be incomplete or wrong.
pub fn code(t: &[char]) -> Vec<Style> {
    let mut out = vec![Plain; t.len()];
    let word = |c: char| c.is_alphanumeric() || c == '_' || c == '\'';
    let op = |c: char| "!#$%&*+./<=>?@\\^|-~:".contains(c) || (!c.is_ascii() && !c.is_alphanumeric() && !c.is_whitespace() && !"‘’“”".contains(c));
    let run = |from: usize, f: &dyn Fn(char) -> bool| t[from..].iter().position(|c| !f(*c)).map_or(t.len(), |n| from + n);
    let mut i = 0;
    while i < t.len() {
        let c = t[i];
        let (end, style) = if c == '"' {
            let mut j = i + 1;
            while j < t.len() && t[j] != '"' && t[j] != '\n' {
                j += if t[j] == '\\' { 2 } else { 1 };
            }
            ((j + 1).min(t.len()), Text)
        } else if c == '\'' && t.get(i + 1) == Some(&'\\') {
            // The escaped character may be a quote itself.
            let j = (i + 3).min(t.len());
            (t[j..].iter().position(|c| *c == '\'').map_or(t.len(), |n| j + n + 1), Text)
        } else if c == '\'' && t.get(i + 2) == Some(&'\'') {
            (i + 3, Text)
        } else if c == '{' && t.get(i + 1) == Some(&'-') {
            let mut depth = 0;
            let mut j = i;
            loop {
                match (t.get(j), t.get(j + 1)) {
                    (Some('{'), Some('-')) => (depth, j) = (depth + 1, j + 2),
                    (Some('-'), Some('}')) => (depth, j) = (depth - 1, j + 2),
                    (None, _) => break,
                    _ => j += 1,
                }
                if depth == 0 {
                    break;
                }
            }
            (j.min(t.len()), Comment)
        } else if c.is_ascii_digit() {
            let mut j = run(i, &|c| c.is_ascii_alphanumeric() || c == '_');
            if t.get(j) == Some(&'.') && t.get(j + 1).is_some_and(char::is_ascii_digit) {
                j = run(j + 1, &|c| c.is_ascii_alphanumeric() || c == '_');
            }
            if t[j - 1] == 'e' && t.get(j) == Some(&'-') {
                j = run(j + 1, &|c| c.is_ascii_digit());
            }
            (j, Number)
        } else if word(c) {
            let j = run(i, &word);
            let w: String = t[i..j].iter().collect();
            let s = if c.is_uppercase() {
                Name
            } else if KEYWORDS.contains(&&w[..]) {
                Keyword
            } else {
                Plain
            };
            (j, s)
        } else if op(c) {
            let j = run(i, &op);
            let w: String = t[i..j].iter().collect();
            if w.len() >= 2 && w.chars().all(|c| c == '-') {
                (run(i, &|c| c != '\n'), Comment)
            } else {
                (j, if SIGNS.contains(&&w[..]) { Sign } else { Plain })
            }
        } else {
            (i + 1, Plain)
        };
        out[i..end].fill(style);
        i = end;
    }
    out
}

/// Paints Haskell source.
pub fn paint_code(s: &str) -> String {
    let t: Vec<char> = s.chars().collect();
    paint_with(&t, &code(&t))
}

/// Paints messages: `file:1:2: error: text`, and source lines under them.
pub fn paint_errors(s: &str) -> String {
    let line = |l: &str| {
        if let Some((at, msg)) = l.split_once(": error: ") {
            return format!("{} {} {}", Bold.paint(&format!("{at}:")), Error.paint("error:"), msg);
        }
        if let Some((n, rest)) = l.split_once(" |") {
            if n.chars().all(|c| c == ' ' || c.is_ascii_digit()) {
                let marks = !rest.is_empty() && rest.chars().all(|c| c == ' ' || c == '^');
                return Sign.paint(&format!("{n} |")) + &if marks { Error.paint(rest) } else { paint_code(rest) };
            }
        }
        l.to_string()
    };
    s.split('\n').map(line).collect::<Vec<_>>().join("\n")
}

#[test]
fn painting_only_adds_codes() {
    for s in [
        "", "'", "'\\", "'\\''", "\"a\\", "\"a\\\"b\" 'c' x' 1.5e-3 1..2", "{- a {- b -} c", "f :: Maybe a -> [b] -- é ‘M’",
        "0x", "1.", "--", "-->", "data X = X {a :: Int}\n  \t-- Defined",
    ] {
        let p = paint_code(s);
        let mut plain = String::new();
        let mut it = p.chars();
        while let Some(c) = it.next() {
            if c == '\x1b' { while it.next().is_some_and(|c| c != 'm') {} } else { plain.push(c) }
        }
        assert_eq!(plain, s);
    }
    let t: Vec<char> = "'\\'' 'x' x' 1.5".chars().collect();
    let s = code(&t);
    assert_eq!((s[0], s[3], s[5], s[7], s[9], s[10], s[12], s[14]), (Text, Text, Text, Text, Plain, Plain, Number, Number));
}
