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
