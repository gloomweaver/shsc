//! Positions of the protocol, file names and tokens.
use crate::json::Json;
use crate::obj;
use std::path::{Path, PathBuf};
use syntax::intern::{Interner, Sym};
use syntax::lexer::{Lexed, Tok};
use syntax::span::Span;

/// Columns count UTF-16 units unless the editor agreed to bytes.
#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Units {
    Utf16,
    Utf8,
}

fn line_start(src: &str, line: usize) -> usize {
    if line == 0 {
        return 0;
    }
    src.bytes().enumerate().filter(|(_, b)| *b == b'\n').nth(line - 1).map_or(src.len(), |(i, _)| i + 1)
}

pub fn offset(src: &str, pos: &Json, u: Units) -> usize {
    let lo = line_start(src, pos["line"].num().unwrap_or(0));
    let mut left = pos["character"].num().unwrap_or(0);
    let mut at = lo;
    for c in src[lo..].chars() {
        let n = if u == Units::Utf8 { c.len_utf8() } else { c.len_utf16() };
        if c == '\n' || left < n {
            break;
        }
        left -= n;
        at += c.len_utf8();
    }
    at
}

pub fn position(src: &str, at: u32, u: Units) -> Json {
    let mut at = (at as usize).min(src.len());
    while !src.is_char_boundary(at) {
        at -= 1;
    }
    let line = src.as_bytes()[..at].iter().filter(|b| **b == b'\n').count();
    let lo = src[..at].rfind('\n').map_or(0, |i| i + 1);
    let col = if u == Units::Utf8 { at - lo } else { src[lo..at].encode_utf16().count() };
    obj! { "line": line, "character": col }
}
pub fn range(src: &str, s: Span, u: Units) -> Json {
    obj! { "start": position(src, s.lo, u), "end": position(src, s.hi, u) }
}

/// Finds places of the text that the compiler sees in the file on disk. The two differ
/// after the preprocessor and in literate files, which mostly keep each line in its place.
pub struct Disk<'a> {
    src: &'a str,
    raw: &'a str,
    /// Where the lines start in both.
    lines: Vec<(usize, &'a str)>,
    raw_lines: Vec<(usize, &'a str)>,
}

fn lines_of(s: &str) -> Vec<(usize, &str)> {
    let mut at = 0;
    let line = |l: &'_ str| {
        at += l.len();
        at - l.len()
    };
    s.split_inclusive('\n').map(line).collect::<Vec<_>>().into_iter().zip(s.lines()).collect()
}
/// Where `word` stands on its own in a line.
fn alone<'a>(line: &'a str, word: &'a str) -> impl Iterator<Item = usize> + 'a {
    let part = |a: Option<char>, b: Option<char>| a.zip(b).is_some_and(|(a, b)| is_word(a) == is_word(b) && !a.is_whitespace() && !"()[]{},;`\"".contains(a) && !"()[]{},;`\"".contains(b));
    let whole = move |i: &usize| !part(line[..*i].chars().next_back(), word.chars().next()) && !part(word.chars().next_back(), line[i + word.len()..].chars().next());
    line.match_indices(word).map(|m| m.0).filter(whole).take(if word.is_empty() { 0 } else { usize::MAX })
}

impl<'a> Disk<'a> {
    pub fn new(src: &'a str, raw: &'a str) -> Disk<'a> {
        let same = src == raw;
        let of = |s| if same { Vec::new() } else { lines_of(s) };
        Disk { src, raw, lines: of(src), raw_lines: of(raw) }
    }
    pub fn same(&self) -> bool {
        self.lines.is_empty() && self.raw_lines.is_empty()
    }
    /// How many lines an `#include` has brought in.
    pub fn more(&self) -> usize {
        self.lines.len().saturating_sub(self.raw_lines.len())
    }
    fn line(&self, at: u32) -> usize {
        self.lines.partition_point(|l| l.0 <= at as usize).saturating_sub(1)
    }

    /// The name at `s`. Where it only comes from a macro, the line of that.
    pub fn find(&self, s: Span) -> Span {
        if self.same() {
            return s;
        }
        let n = self.line(s.lo);
        let Some((start, line)) = self.lines.get(n) else { return Span::default() };
        let lo = (s.lo as usize - start).min(line.len());
        let word = &line[lo..(s.hi as usize - start).clamp(lo, line.len())];
        let near = || (n.saturating_sub(self.more())..=n).rev().filter_map(|k| self.raw_lines.get(k));
        let span = |at: usize, len: usize| Span::new(at as u32, (at + len) as u32);
        if let Some((at, _)) = near().find(|l| l.1 == *line || l.1.strip_prefix('>').is_some_and(|r| line.strip_prefix(' ') == Some(r))) {
            return span(at + lo, word.len());
        }
        let k = alone(line, word).position(|i| i == lo).unwrap_or(0);
        // Among the lines of an included file the same name may be another.
        for (at, l) in near().filter(|_| self.more() == 0) {
            let all: Vec<usize> = alone(l, word).collect();
            if let Some(i) = all.get(k).or(all.first()) {
                return span(at + i, word.len());
            }
        }
        match self.raw_lines.get(n).filter(|_| self.more() == 0) {
            Some((at, l)) => span(at + l.len() - l.trim_start().len(), 0),
            None => Span::default(),
        }
    }

    /// Can `s` be replaced in the file? Not if the compiler sees other lines there.
    pub fn editable(&self, s: Span) -> bool {
        if self.same() {
            return true;
        }
        let (a, b) = (self.line(s.lo), self.line(s.hi));
        let fresh = s.lo == s.hi && (s.lo as usize == self.src.len() || self.lines.get(a).is_some_and(|l| l.0 == s.lo as usize));
        self.lines.len() == self.raw_lines.len() && (fresh || (a..=b).all(|k| self.lines[k].1 == self.raw_lines[k].1))
    }

    /// Does `word` stand in a line that the compiler does not see?
    pub fn hides(&self, word: &str) -> bool {
        let seen = |k: usize| self.more() == 0 && self.lines.get(k).is_some_and(|l| !l.1.trim().is_empty());
        self.src != self.raw && self.raw_lines.iter().enumerate().any(|(k, l)| !seen(k) && alone(l.1, word).next().is_some())
    }
}

pub fn from_uri(uri: &str) -> Option<PathBuf> {
    let p = uri.strip_prefix("file://")?;
    let p = &p[p.find('/')?..];
    let mut out = Vec::new();
    let b = p.as_bytes();
    let mut i = 0;
    while i < b.len() {
        let hex = (b[i] == b'%').then(|| p.get(i + 1..i + 3).and_then(|h| u8::from_str_radix(h, 16).ok())).flatten();
        out.push(hex.unwrap_or(b[i]));
        i += if hex.is_some() { 3 } else { 1 };
    }
    Some(String::from_utf8(out).ok()?.into())
}
pub fn to_uri(p: &Path) -> String {
    let mut s = String::from("file://");
    for b in p.to_string_lossy().bytes() {
        if b.is_ascii_alphanumeric() || b"/-_.~".contains(&b) {
            s.push(b as char);
        } else {
            s += &format!("%{b:02X}");
        }
    }
    s
}

/// A token that names something.
#[derive(Clone, Copy, Debug)]
pub struct Word {
    /// Without the qualifier.
    pub span: Span,
    pub name: Sym,
    /// Start of the qualifier, or of the name.
    pub start: u32,
    pub kind: Tok,
}

pub fn words(l: &Lexed, names: &Interner) -> Vec<Word> {
    let mut out = Vec::new();
    for t in &l.toks {
        let (name, qualified) = match t.kind {
            Tok::VarId | Tok::ConId | Tok::VarSym | Tok::ConSym => (Sym(t.val), false),
            Tok::QVarId | Tok::QConId | Tok::QVarSym | Tok::QConSym => {
                (l.quals[t.val as usize].1, true)
            }
            _ => continue,
        };
        let mut span = t.span;
        if qualified {
            span.lo = span.hi - names.str(name).len() as u32;
        }
        out.push(Word { span, name, start: t.span.lo, kind: t.kind });
    }
    out
}

/// The first word inside `s` that spells `name`.
pub fn narrow(ws: &[Word], s: Span, name: Sym) -> Option<Span> {
    let i = ws.partition_point(|w| w.start < s.lo);
    ws[i..].iter().take_while(|w| w.span.hi <= s.hi).find(|w| w.name == name).map(|w| w.span)
}

pub fn is_op(s: &str) -> bool {
    !s.starts_with(|c: char| c.is_alphanumeric() || matches!(c, '_' | '(' | '['))
}
pub fn is_word(c: char) -> bool {
    c.is_alphanumeric() || c == '_' || c == '\''
}

#[test]
fn places_on_disk() {
    let raw = "#if X\nold = 1\n#else\nab = F(ab) + ab\n#endif\nz a' a = a\n";
    let src = "\n\n\nab = (1+ab) + ab\n\nz a' a = a\n";
    let d = Disk::new(src, raw);
    let at = |i: usize, n: usize| d.find(Span::new(i as u32, (i + n) as u32));
    let text = |s: Span| (s.lo as usize, &raw[s.lo as usize..s.hi as usize]);
    assert_eq!(text(at(3, 2)), (20, "ab"));
    assert_eq!(text(at(11, 2)), (27, "ab"));
    assert_eq!(text(at(17, 2)), (33, "ab"));
    let z = src.rfind('a').unwrap();
    assert_eq!(text(at(z, 1)), (raw.rfind('a').unwrap(), "a"));
    assert!(d.editable(Span::new(z as u32, z as u32 + 1)) && !d.editable(Span::new(3, 5)) && d.editable(Span::new(3, 3)) && !d.editable(Span::new(2, z as u32)));
    assert!(d.hides("old") && !d.hides("a"));
    // An included file brings lines in.
    let d = Disk::new("\n\nx = 1\n\n\ny = x\n", "\n#include \"x\"\ny = x\n");
    assert_eq!(d.find(Span::new(10, 11)), Span::new(14, 15));
    assert_eq!(d.find(Span::new(2, 3)), Span::default());
    assert!(!d.editable(Span::new(10, 11)));
}
#[test]
fn positions() {
    let s = "a\n😀b\n";
    let p = position(s, 6, Units::Utf16);
    assert_eq!(p, obj! { "line": 1, "character": 2 });
    assert_eq!(offset(s, &p, Units::Utf16), 6);
    assert_eq!(offset(s, &obj! { "line": 1, "character": 99 }, Units::Utf16), 7);
    assert_eq!(offset(s, &obj! { "line": 9, "character": 0 }, Units::Utf16), 8);
    assert_eq!(from_uri("file:///a%20b/c.hs"), Some("/a b/c.hs".into()));
    assert_eq!(to_uri(Path::new("/a b/é.hs")), "file:///a%20b/%C3%A9.hs");
}
