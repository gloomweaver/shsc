//! YAML as `shsc.yaml` and `shsc.lock` use it: maps, lists and words.
//!
//! The parser is the `saphyr-parser` crate. Every word stays the text that it is in
//! the file, so `version: 1.10` is not a number and `no` is not `false`; whoever reads
//! a field says what it accepts. Edits change the text of one entry and nothing else.
use std::collections::HashMap;
use saphyr_parser::{Event, Marker, Parser, ScalarStyle};

#[derive(Clone, Debug, PartialEq)]
pub enum Val {
    /// Nothing behind the colon.
    Empty,
    Word(String),
    List(Vec<Node>),
    Map(Vec<(Node, Node)>),
}

#[derive(Clone, Debug, PartialEq)]
pub struct Node {
    pub v: Val,
    /// 1-based.
    pub line: usize,
    /// Bytes in the text; for lists and maps, from the first entry to the last.
    lo: usize,
    hi: usize,
    /// Written with `[]` or `{}`.
    flow: bool,
}

type Res<T> = Result<T, String>;

/// An error at a line of the file, to put behind its name.
pub fn at<T>(line: usize, e: impl std::fmt::Display) -> Res<T> {
    Err(format!("{line}: {e}"))
}

struct Reader<'a> {
    p: Parser<'a, saphyr_parser::StrInput<'a>>,
    src: &'a str,
    /// Byte of each character, if they differ.
    bytes: Vec<usize>,
    /// Where the last event ended, in bytes.
    end: usize,
    /// For files of other programs: what anchors stand for, and how many nodes were
    /// copied, which has a limit.
    anchors: Option<HashMap<usize, Node>>,
    copied: usize,
}

pub fn parse(src: &str) -> Res<Node> {
    read(src, None)
}
/// Reads YAML of other programs, with anchors, `<<` and text over several lines. It
/// cannot be changed with the functions below.
pub fn parse_any(src: &str) -> Res<Node> {
    read(src, Some(HashMap::new()))
}
fn read(src: &str, anchors: Option<HashMap<usize, Node>>) -> Res<Node> {
    let bytes = if src.is_ascii() { vec![] } else { src.char_indices().map(|c| c.0).chain([src.len()]).collect() };
    let mut r = Reader { p: Parser::new_from_str(src), src, bytes, end: 0, anchors, copied: 0 };
    let mut root = None;
    loop {
        let (e, m, _) = r.next()?;
        match e {
            Event::StreamEnd => break,
            Event::DocumentStart(_) if root.is_some() => return at(m.line(), "the file has a second document"),
            Event::StreamStart | Event::DocumentStart(_) | Event::DocumentEnd | Event::Nothing => {}
            e => root = Some(r.node(e, m, 0)?),
        }
    }
    Ok(root.unwrap_or(Node { v: Val::Empty, line: 1, lo: src.len(), hi: src.len(), flow: false }))
}

impl<'a> Reader<'a> {
    fn next(&mut self) -> Res<(Event<'a>, Marker, Marker)> {
        match self.p.next() {
            Some(Ok((e, s))) => {
                self.end = self.byte(s.end);
                Ok((e, s.start, s.end))
            }
            Some(Err(e)) => {
                let l = e.marker().line();
                // The parser often notices on the line after.
                let odd = |l: usize| {
                    let t = self.src.lines().nth(l.checked_sub(1)?)?;
                    let v = t.split_once(": ").map_or(t, |x| x.1).trim_start_matches([' ', '-']).trim();
                    v.starts_with(['>', '|', '*', '&', '!', '%', '@', '`']).then(|| (l, v.to_string()))
                };
                match odd(l).or_else(|| odd(l.saturating_sub(1))) {
                    Some((l, v)) => at(l, format!("write quotes around it: \"{v}\"")),
                    None if e.info().contains('\t') || self.src.lines().nth(l.saturating_sub(1)).is_some_and(|t| t.trim_start_matches(' ').starts_with('\t')) => at(l, "YAML is indented with spaces, not tabs"),
                    None => at(l, e.info()),
                }
            }
            None => Err("1: the file ends too early".into()),
        }
    }
    fn byte(&self, m: Marker) -> usize {
        if self.bytes.is_empty() { m.index().min(self.src.len()) } else { self.bytes[m.index().min(self.bytes.len() - 1)] }
    }

    fn node(&mut self, e: Event<'a>, m: Marker, depth: u32) -> Res<Node> {
        let (line, lo) = (m.line(), self.byte(m));
        if depth > 50 {
            return at(line, "too many levels");
        }
        let any = self.anchors.is_some();
        let plain = |anchor: usize, tag: bool| if !any && (anchor > 0 || tag) { at(line, "anchors (`&') and tags (`!') are not supported; write quotes around text that begins with one") } else { Ok(()) };
        let name = match &e {
            Event::Scalar(_, _, a, _) | Event::SequenceStart(a, _) | Event::MappingStart(a, _) => *a,
            _ => 0,
        };
        let mut n = Node { v: Val::Empty, line, lo, hi: lo, flow: self.src[lo..].starts_with(['[', '{']) };
        match e {
            Event::Scalar(s, style, anchor, tag) => {
                plain(anchor, tag.is_some())?;
                n.flow = false;
                n.hi = if any || style == ScalarStyle::Plain { self.end } else { quoted_end(self.src, lo) };
                if !any && matches!(style, ScalarStyle::Literal | ScalarStyle::Folded) {
                    return at(line, "`|' and `>' begin text over several lines; write quotes around the value");
                }
                if style != ScalarStyle::Plain || !s.is_empty() {
                    n.v = Val::Word(s.into_owned());
                }
            }
            Event::SequenceStart(anchor, tag) => {
                plain(anchor, tag.is_some())?;
                let mut l = Vec::new();
                loop {
                    match self.next()? {
                        (Event::SequenceEnd, _, end) => break n.hi = self.byte(end),
                        (e, m, _) => l.push(self.node(e, m, depth + 1)?),
                    }
                }
                n.v = Val::List(l);
            }
            Event::MappingStart(anchor, tag) => {
                plain(anchor, tag.is_some())?;
                let mut l: Vec<(Node, Node)> = Vec::new();
                loop {
                    let (e, m, end) = self.next()?;
                    if e == Event::MappingEnd {
                        n.hi = self.byte(end);
                        break;
                    }
                    let k = self.node(e, m, depth + 1)?;
                    let name = k.word()?;
                    if !(any && name == "<<") && l.iter().any(|x| x.0.word() == Ok(name)) {
                        return at(k.line, format!("`{name}' is there twice"));
                    }
                    let (e, m, _) = self.next()?;
                    let v = self.node(e, m, depth + 1)?;
                    l.push((k, v));
                }
                if any {
                    l = merged(l);
                }
                n.v = Val::Map(l);
            }
            Event::Alias(a) if any => {
                let Some(x) = self.anchors.as_ref().unwrap().get(&a) else { return at(line, "this name stands for nothing") };
                self.copied += x.size();
                if self.copied > 100_000 {
                    return at(line, "too much is repeated");
                }
                return Ok(Node { line, ..x.clone() });
            }
            Event::Alias(_) => return at(line, "write quotes around text that begins with `*'"),
            _ => return at(line, "cannot understand this"),
        }
        if let (false, Some(last)) = (n.flow, match &n.v {
            Val::List(l) => l.last().map(|x| x.hi),
            Val::Map(l) => l.last().map(|x| x.1.hi.max(x.0.hi)),
            _ => None,
        }) {
            n.hi = last;
        }
        if let Some(a) = self.anchors.as_mut().filter(|_| name > 0) {
            a.insert(name, n.clone());
        }
        Ok(n)
    }
}

/// Puts the entries of maps under `<<` where there is no other for the key.
fn merged(l: Vec<(Node, Node)>) -> Vec<(Node, Node)> {
    let (more, mut out): (Vec<_>, Vec<_>) = l.into_iter().partition(|x| x.0.word() == Ok("<<"));
    for (_, v) in more {
        let maps = match v.v {
            Val::List(l) => l,
            _ => vec![v],
        };
        for m in maps {
            let Val::Map(l) = m.v else { continue };
            for e in l {
                if !out.iter().any(|x| x.0.word() == e.0.word()) {
                    out.push(e);
                }
            }
        }
    }
    out
}

impl Node {
    fn size(&self) -> usize {
        1 + match &self.v {
            Val::List(l) => l.iter().map(Node::size).sum(),
            Val::Map(l) => l.iter().map(|x| 1 + x.1.size()).sum(),
            _ => 0,
        }
    }
    pub fn word(&self) -> Res<&str> {
        match &self.v {
            Val::Word(s) => Ok(s),
            Val::Empty => at(self.line, "a value is missing"),
            Val::List(_) => at(self.line, "one value is expected here, not a list"),
            Val::Map(_) => at(self.line, "one value is expected here, not a map"),
        }
    }
    pub fn yes(&self) -> Res<bool> {
        match self.word()? {
            "true" => Ok(true),
            "false" => Ok(false),
            w => at(self.line, format!("write `true' or `false', not `{w}'")),
        }
    }
    pub fn map(&self) -> Res<&[(Node, Node)]> {
        match &self.v {
            Val::Map(l) => Ok(l),
            Val::Empty => Ok(&[]),
            _ => at(self.line, "`name: value' is expected here"),
        }
    }
    pub fn list(&self) -> Res<&[Node]> {
        match &self.v {
            Val::List(l) => Ok(l),
            Val::Empty => Ok(&[]),
            _ => at(self.line, "a list is expected here, `[a, b]' or lines that begin with `- '"),
        }
    }
    /// A list of words; one word alone will do.
    pub fn words(&self) -> Res<Vec<&str>> {
        match &self.v {
            Val::Word(s) => Ok(vec![s]),
            _ => self.list()?.iter().map(Node::word).collect(),
        }
    }
    pub fn get(&self, key: &str) -> Option<&Node> {
        let Val::Map(l) = &self.v else { return None };
        l.iter().find(|x| x.0.word() == Ok(key)).map(|x| &x.1)
    }
    /// The entries of a map that may only have these keys.
    pub fn only(&self, keys: &[&str]) -> Res<&[(Node, Node)]> {
        let l = self.map()?;
        match l.iter().find(|x| !keys.contains(&x.0.word().unwrap())) {
            Some((k, _)) => at(k.line, format!("unknown key `{}'; there are {}", k.word()?, keys.join(", "))),
            None => Ok(l),
        }
    }
}

/// A word as YAML, with quotes where this or another reader could take it for
/// something else.
pub fn quote(s: &str) -> String {
    let odd = s.is_empty()
        || s.starts_with(|c: char| "-?:,[]{}#&*!|>'\"%@`~".contains(c) || c.is_whitespace())
        || s.ends_with([':', ' '])
        || [": ", " #", ", "].iter().any(|x| s.contains(x))
        || s.contains(|c: char| c.is_control())
        || s.parse::<f64>().is_ok()
        || s.starts_with("0x") || s.starts_with("0o")
        || ["true", "false", "null", "yes", "no", "on", "off", "y", "n"].contains(&s.to_ascii_lowercase().as_str());
    if odd { format!("\"{}\"", s.replace('\\', "\\\\").replace('"', "\\\"")) } else { s.into() }
}

// ----- edits -----

/// Changes one entry of the list or map under `key`, given by its place in it.
/// `None` as the new text removes it. For a map, `new` is the value; for a list, the
/// whole entry.
pub fn change(src: &str, key: &str, i: usize, new: Option<&str>) -> Res<String> {
    let root = parse(src)?;
    let n = root.get(key).ok_or_else(|| format!("1: there is no `{key}'"))?;
    let (all, value): (Vec<(usize, usize)>, (usize, usize)) = match &n.v {
        Val::List(l) => (l.iter().map(|x| (x.lo, x.hi)).collect(), (l[i].lo, l[i].hi)),
        Val::Map(l) => (l.iter().map(|x| (x.0.lo, x.1.hi.max(x.0.hi))).collect(), (l[i].1.lo, l[i].1.hi)),
        _ => return at(n.line, "nothing to change"),
    };
    let (lo, hi) = match new {
        Some(_) => value,
        None if !n.flow => (line_start(src, all[i].0), line_end(src, all[i].1)),
        None if i + 1 < all.len() => (all[i].0, all[i + 1].0),
        None if i > 0 => (all[i - 1].1, all[i].1),
        None => all[i],
    };
    Ok(format!("{}{}{}", &src[..lo], new.unwrap_or(""), &src[hi..]))
}

/// Adds an entry at the end of the list or map under `key`: `name: value` or, for a
/// list, only the value. Makes the key if need be.
pub fn add(src: &str, key: &str, entry: &str, list: bool) -> Res<String> {
    let root = parse(src)?;
    let line = |ind: usize| format!("{}{}{entry}\n", " ".repeat(ind), if list { "- " } else { "" });
    let after = |at: usize, new: String| {
        let nl = if src[..at].ends_with('\n') { "" } else { "\n" };
        format!("{}{nl}{new}{}", &src[..at], &src[at..])
    };
    let Some((k, n)) = root.map()?.iter().find(|x| x.0.word() == Ok(key)) else {
        let gap = if src.is_empty() || src.ends_with("\n\n") { "" } else { "\n" };
        return Ok(after(src.len(), format!("{gap}{key}:\n{}", line(2))));
    };
    let last = match &n.v {
        Val::List(l) => l.last().map(|x| (l[0].lo, x.hi)),
        Val::Map(l) => l.last().map(|x| (l[0].0.lo, x.1.hi.max(x.0.hi))),
        Val::Empty => return Ok(after(line_end(src, k.hi), line(2))),
        Val::Word(_) => return at(n.line, format!("`{key}' should have entries")),
    };
    Ok(match last {
        Some((_, hi)) if n.flow => format!("{}, {entry}{}", &src[..hi], &src[hi..]),
        None => format!("{}{entry}{}", &src[..n.lo + 1], &src[n.lo + 1..]),
        Some((first, hi)) => {
            let ind = src[line_start(src, first)..].chars().take_while(|c| *c == ' ').count();
            after(line_end(src, hi), line(ind))
        }
    })
}

/// Behind the closing quote. The parser's own end can include a comment after it.
fn quoted_end(s: &str, lo: usize) -> usize {
    let b = s.as_bytes();
    let (q, mut i) = (b[lo], lo + 1);
    while i < b.len() {
        match b[i] {
            b'\\' if q == b'"' => i += 1,
            c if c == q && q == b'\'' && b.get(i + 1) == Some(&q) => i += 1,
            c if c == q => return i + 1,
            _ => {}
        }
        i += 1;
    }
    s.len()
}
fn line_start(s: &str, at: usize) -> usize {
    s[..at].rfind('\n').map_or(0, |n| n + 1)
}
/// Behind the line break.
fn line_end(s: &str, at: usize) -> usize {
    s[at..].find('\n').map_or(s.len(), |n| at + n + 1)
}

#[cfg(test)]
mod tests {
    use super::*;

    const DOC: &str = "# top\nname: é\nversion: 1.10 # not a number\nd:\n  # about a\n  a: ^>=1   # why\n\n  b: \">=2\"\nl: [x, y]\nf: {p: 1, q: 2}\nlast:\n- one\n- name: two\n  libs: -l2\n";

    #[test]
    fn keeps_comments_behind_quotes() {
        for (old, new) in [("\"a \\\" #\"", "b"), ("'it''s'", "\"c\"")] {
            let src = format!("d:\n  a: {old} # it's \"why\"\n  b: 1\n");
            assert_eq!(change(&src, "d", 0, Some(new)).unwrap(), src.replace(old, new));
        }
    }

    #[test]
    fn reads() {
        let n = parse(DOC).unwrap();
        assert_eq!(n.get("version").unwrap().word(), Ok("1.10"));
        assert_eq!(n.get("d").unwrap().get("b").unwrap().word(), Ok(">=2"));
        assert_eq!(n.get("last").unwrap().list().unwrap()[1].get("libs").unwrap().line, 14);
        for (bad, why) in [
            ("a: 1\nb: 2\na: 3", "3: `a' is there twice"),
            ("a:\n  b: >=1\n  c: 2", "2: write quotes around it: \">=1\""),
            ("a: *", "1: write quotes around it: \"*\""),
            ("a: &x 1", "1: anchors"),
            ("a: |\n  text", "1: `|'"),
            ("a: 1\n---\nb: 2", "2: the file has a second"),
            ("a:\n\tb: 1", "2: "),
            ("a: [1", ""),
        ] {
            let e = parse(bad).unwrap_err();
            assert!(e.starts_with(why), "{bad}: {e}");
        }
        assert!(parse(&"[".repeat(5000)).is_err() && parse(&"[".repeat(60)).is_err());
    }

    #[test]
    fn of_others() {
        let n = parse_any("a: &x\n  p: 1\n  q: [2]\nb:\n  <<: *x\n  p: 3\nc:\n- *x\nd: |\n  two\n  lines\ne: 1\n").unwrap();
        let b = n.get("b").unwrap();
        assert_eq!((b.get("p").unwrap().word(), b.get("q").unwrap().words()), (Ok("3"), Ok(vec!["2"])));
        assert_eq!((n.get("c").unwrap().list().unwrap()[0].get("p").unwrap().word(), n.get("d").unwrap().word()), (Ok("1"), Ok("two\nlines\n")));
        let laughs: String = (1..30).map(|i| format!("a{i}: &a{i} [*a{0}, *a{0}, *a{0}]\n", i - 1)).collect();
        assert!(parse_any(&format!("a0: &a0 ha\n{laughs}")).unwrap_err().contains("too much"));
    }

    #[test]
    fn edits() {
        let is = |r: Res<String>, from: &str, to: &str| assert_eq!(r.unwrap(), DOC.replacen(from, to, 1));
        is(change(DOC, "d", 0, Some("==3")), "^>=1", "==3");
        is(change(DOC, "d", 1, Some("==3")), "\">=2\"", "==3");
        is(change(DOC, "d", 0, None), "  a: ^>=1   # why\n", "");
        is(change(DOC, "l", 0, None), "x, ", "");
        is(change(DOC, "l", 1, None), ", y", "");
        is(change(DOC, "f", 1, None), ", q: 2", "");
        is(change(DOC, "last", 1, None), "- name: two\n  libs: -l2\n", "");
        is(add(DOC, "d", "c: 1", false), "\">=2\"\n", "\">=2\"\n  c: 1\n");
        is(add(DOC, "f", "r: 3", false), "q: 2", "q: 2, r: 3");
        is(add(DOC, "last", "three", true), "-l2\n", "-l2\n- three\n");
        is(add(DOC, "new", "three", true), "-l2\n", "-l2\n\nnew:\n  - three\n");
        assert_eq!(add("a:\nb: 1", "a", "x: 1", false).unwrap(), "a:\n  x: 1\nb: 1");
        assert_eq!(add("b: 1\na: {}", "a", "x: 1", false).unwrap(), "b: 1\na: {x: 1}");
        assert_eq!(add("a:\n  b: 1", "a", "x: 1", false).unwrap(), "a:\n  b: 1\n  x: 1\n");
    }

    #[test]
    fn quotes() {
        for s in ["^>=0.2", ">=1 && <2", "1.10", "1.2.3", "no", "", "*", "a:{b,c}", "x: y", "say \"hi\" \\", "-lz", "git#1", "a #b", "1e5"] {
            let t = format!("k: {}\n{}: 1\n", quote(s), quote(s));
            let n = parse(&t).unwrap();
            assert_eq!(n.get("k").unwrap().word().unwrap_or(""), s, "{t}");
            assert_eq!(n.map().unwrap()[1].0.word().unwrap_or(""), s, "{t}");
        }
        assert_eq!((quote("^>=0.2"), quote("1.2.3"), quote("1.10")), ("^>=0.2".into(), "1.2.3".into(), "\"1.10\"".into()));
    }
}
