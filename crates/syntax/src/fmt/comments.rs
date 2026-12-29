//! Comments, and which part of the code each one belongs to.
//!
//! The rules are Ormolu's: look for the innermost element around a comment, then for
//! the gap between its parts that the comment is in. A comment on the line where the
//! part before it ends goes after that part; else it goes before the next part; and
//! after the last part when there is no next one. Lines of comment that follow each
//! other stay together.
use super::Lines;
use crate::span::Span;
use std::collections::BTreeMap;

#[derive(Clone)]
pub struct Comment {
    pub sp: Span,
    /// Without indentation that is common to all of them.
    pub text: Vec<String>,
    pub block: bool,
    /// There is code before it on its line.
    pub after_code: bool,
    /// Part of a `-- |` comment.
    pub doc: bool,
    /// Needs a blank line before it.
    pub apart: bool,
}

impl Comment {
    pub fn new(src: &str, sp: Span) -> Comment {
        let raw = &src[sp.lo as usize..sp.hi as usize];
        let start = src[..sp.lo as usize].rfind('\n').map_or(0, |n| n + 1);
        let before = src[start..sp.lo as usize].trim_start();
        let col = src[start..sp.lo as usize].chars().count();
        let lines: Vec<&str> = raw.lines().map(str::trim_end).collect();
        let lead = |l: &str| l.chars().take_while(|c| c.is_whitespace()).count();
        let cut = lines[1..].iter().filter(|l| !l.is_empty()).map(|l| lead(l)).min().unwrap_or(col).min(col);
        let mut text = vec![lines[0].to_string()];
        text.extend(lines[1..].iter().map(|l| if l.is_empty() { String::new() } else { l.chars().skip(cut).collect() }));
        let block = raw.starts_with("{-");
        if !block && text[0].len() > 2 && !text[0][2..].starts_with([' ', '-']) {
            text[0].insert(2, ' ');
        }
        if let Some(p) = text[0].strip_prefix("{-#") {
            let at = 3 + p.len() - p.trim_start().len();
            let end = at + text[0][at..].find(|c: char| !(c.is_ascii_alphanumeric() || c == '_')).unwrap_or(0);
            text[0][at..end].make_ascii_uppercase();
        }
        // One space between words, unless some are in quotes.
        if text.len() == 1 && text[0].starts_with("{-#") && !text[0].contains('"') {
            let inner = text[0][3..].trim_end_matches("#-}").split_whitespace().collect::<Vec<_>>().join(" ");
            text[0] = format!("{{-# {inner} #-}}");
        }
        let after_code = !(before.is_empty() || before.starts_with("--") || before.starts_with("{-") && !before.starts_with("{-#"));
        let doc = text[0][2..].trim_start().starts_with('|');
        Comment { sp, text, block, after_code, doc, apart: false }
    }
    pub fn pragma(&self) -> bool {
        self.text[0].starts_with("{-#")
    }
    /// `-- ^`, about what stands before it.
    fn backward(&self) -> bool {
        self.text[0][2..].trim_start().starts_with('^')
    }
    /// `-- * Heading` in an export list.
    pub fn heading(&self) -> bool {
        self.text[0][2..].trim_start().starts_with('*') && !self.block
    }
}

pub type Key = (u32, u32);
pub fn key(s: Span) -> Key {
    (s.lo, s.hi)
}

#[derive(Default)]
pub struct Anchors {
    pub before: BTreeMap<Key, Vec<Comment>>,
    pub after: BTreeMap<Key, Vec<Comment>>,
    /// Those that belong to the module.
    pub rest: Vec<Comment>,
}

#[derive(Clone, Copy)]
enum Anchor {
    Before(Span),
    After(Span),
    Module,
}

struct Elem {
    sp: Span,
    parts: Vec<Elem>,
}

fn forest(mut l: Vec<Span>) -> Vec<Elem> {
    l.sort_by_key(|s| (s.lo, std::cmp::Reverse(s.hi)));
    l.dedup_by_key(|s| key(*s));
    let mut open: Vec<Elem> = vec![Elem { sp: Span::new(0, u32::MAX), parts: vec![] }];
    let close = |open: &mut Vec<Elem>| {
        let e = open.pop().unwrap();
        open.last_mut().unwrap().parts.push(e);
    };
    for sp in l {
        while open.len() > 1 && open.last().unwrap().sp.hi < sp.hi {
            close(&mut open);
        }
        open.push(Elem { sp, parts: vec![] });
    }
    while open.len() > 1 {
        close(&mut open);
    }
    open.pop().unwrap().parts
}

/// Gives each comment, in order, to one of the elements.
pub fn attach(comments: &[Comment], spans: &[Span], lines: &Lines) -> Anchors {
    let top = forest(spans.to_vec());
    let mut starts: Vec<u32> = spans.iter().map(|s| s.lo).collect();
    starts.sort();
    let mut out = Anchors::default();
    let mut last: Option<(Span, Anchor)> = None;
    for c in comments {
        let mut a = anchor(&top, c, lines);
        if let Some((p, pa)) = last.filter(|_| !c.pragma()) {
            let i = starts.partition_point(|s| *s < p.hi);
            let between = starts.get(i).is_some_and(|s| *s <= c.sp.lo);
            if !c.after_code && lines.of(p.hi) + 1 == lines.of(c.sp.lo) && !between {
                a = pa;
            }
        }
        last = Some((c.sp, a)).filter(|_| !c.pragma());
        match a {
            Anchor::Before(s) => out.before.entry(key(s)).or_default().push(c.clone()),
            Anchor::After(s) => out.after.entry(key(s)).or_default().push(c.clone()),
            Anchor::Module => out.rest.push(c.clone()),
        }
    }
    out
}

fn anchor(top: &[Elem], c: &Comment, lines: &Lines) -> Anchor {
    let trails = |s: Span| lines.of(s.hi) == lines.of(c.sp.lo) && c.after_code;
    fn innermost(e: &Elem, trails: &dyn Fn(Span) -> bool) -> Span {
        e.parts.iter().rfind(|p| trails(p.sp)).map_or(e.sp, |p| innermost(p, trails))
    }
    let (mut parts, mut inside, mut outer) = (top, None, None);
    loop {
        // The parts are in order and do not overlap.
        let i = parts.partition_point(|e| e.sp.hi <= c.sp.lo);
        let before = i.checked_sub(1).map(|i| &parts[i]);
        let here = before.filter(|e| trails(e.sp));
        if let Some(e) = parts.get(i).filter(|e| e.sp.lo <= c.sp.lo && c.sp.hi <= e.sp.hi) {
            outer = if e.parts.len() == 1 { here.or(outer) } else { None };
            (inside, parts) = (Some(e.sp), &e.parts);
            continue;
        }
        let after = parts[i..].iter().find(|e| e.sp.lo >= c.sp.hi);
        let next_here = after.filter(|e| lines.of(e.sp.lo) == lines.of(c.sp.hi));
        if let (true, Some(n)) = (c.pragma(), next_here) {
            return Anchor::Before(n.sp);
        }
        if let Some(p) = here {
            return Anchor::After(innermost(p, &trails));
        }
        if let Some(n) = next_here {
            return Anchor::Before(n.sp);
        }
        if let (false, true, Some(p)) = (c.block, before.is_none(), outer) {
            return Anchor::After(innermost(p, &trails));
        }
        return match (before, after) {
            (Some(p), Some(_)) if c.backward() => Anchor::After(p.sp),
            (_, Some(n)) => Anchor::Before(n.sp),
            (Some(p), None) if inside.is_some() => Anchor::After(p.sp),
            (Some(p), None) if c.backward() => Anchor::After(p.sp),
            (Some(_), None) => Anchor::Module,
            (None, None) => inside.map_or(Anchor::Module, Anchor::After),
        };
    }
}
