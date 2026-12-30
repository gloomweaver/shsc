//! YAML, for the files of Stack and hpack, and for `shsc.yaml` and the lockfile from when
//! shsc had those in YAML.
//!
//! The parser is the `saphyr-parser` crate. Every word stays the text that it is in
//! the file, so `version: 1.10` is not a number and `no` is not `false`; whoever reads
//! a field says what it accepts.
pub use crate::node::{at, Node, Res, Val};
use std::collections::HashMap;
use saphyr_parser::{Event, Marker, Parser, ScalarStyle};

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
/// Reads YAML of other programs, with anchors, `<<` and text over several lines.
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
    Ok(root.unwrap_or(Node { v: Val::Empty, line: 1, hi: src.len() }))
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
        let mut n = Node { v: Val::Empty, line, hi: lo };
        let flow = self.src[lo..].starts_with(['[', '{']);
        match e {
            Event::Scalar(s, style, anchor, tag) => {
                plain(anchor, tag.is_some())?;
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
        let last = match &n.v {
            Val::List(l) => l.last().map(|x| x.hi),
            Val::Map(l) => l.last().map(|x| x.1.hi.max(x.0.hi)),
            _ => None,
        };
        if flow && matches!(n.v, Val::List(_) | Val::Map(_)) {
            n.hi = flow_end(self.src, last.unwrap_or(lo + 1));
        } else if let Some(last) = last {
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

/// Behind the closing bracket, from the end of the last entry. The parser's own end can
/// include a comment after it.
fn flow_end(s: &str, from: usize) -> usize {
    let mut comment = false;
    for (i, c) in s[from..].char_indices() {
        match c {
            '#' => comment = true,
            '\n' => comment = false,
            ']' | '}' if !comment => return from + i + 1,
            _ => {}
        }
    }
    s.len()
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
#[cfg(test)]
mod tests {
    use super::*;

    const DOC: &str = "# top\nname: é\nversion: 1.10 # not a number\nd:\n  # about a\n  a: ^>=1   # why\n\n  b: \">=2\"\nl: [x, y]\nf: {p: 1, q: 2}\nlast:\n- one\n- name: two\n  libs: -l2\n";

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
}
