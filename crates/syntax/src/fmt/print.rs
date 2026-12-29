//! Output: indentation, line breaks, and comments at the elements they belong to.
//!
//! An element that is on one line in the source is printed on one line; one that is
//! broken anywhere has all its parts on lines of their own. `at` sets that for each
//! element, and `soft` is a space or a line break accordingly.
use super::comments::{key, Anchors, Comment};
use super::ops::Fix;
use super::tree::{Tk, N};
use super::Lines;
use crate::span::Span;
use std::collections::HashMap;

#[derive(Clone, Copy, PartialEq)]
enum Asked {
    Nothing,
    Space,
    /// A blank line.
    Newline,
    AfterNewline,
    Beginning,
}

#[derive(Clone, Copy, PartialEq)]
enum Text {
    Simple,
    /// The main text of an element.
    Atom,
    Comment,
}

/// What a comment or statement has to be compared with to keep a blank line.
#[derive(Clone, Copy, PartialEq)]
enum Last {
    Code,
    Comment(Span, bool),
    Statement(Span),
}

pub struct Printer<'a> {
    pub src: &'a str,
    pub lines: &'a Lines,
    pub toks: &'a [Tk],
    pub fix: HashMap<String, Fix>,
    pub notes: Anchors,
    /// `(#` is a bracket.
    pub unboxed: bool,
    /// Every element that was printed.
    pub seen: Vec<Span>,
    pub out: String,
    col: u32,
    /// Indentation of the current line.
    line_ind: u32,
    asked: Asked,
    last: Last,
    /// The elements with text on this line.
    line_spans: Vec<Span>,
    /// Lines of comment for the next line break; `true` if on the same line.
    pending: Vec<(bool, String)>,
    // The surroundings, restored on the way out.
    ind: u32,
    pub multi: bool,
    pub braces: bool,
    pub around: Vec<Span>,
}

pub type W<'x, 'a> = &'x mut Printer<'a>;

impl<'a> Printer<'a> {
    pub fn new(src: &'a str, lines: &'a Lines, toks: &'a [Tk], fix: HashMap<String, Fix>, notes: Anchors) -> Printer<'a> {
        Printer {
            src, lines, toks, fix, notes, unboxed: false, seen: Vec::new(), out: String::new(), col: 0, line_ind: 0, asked: Asked::Beginning,
            last: Last::Code, line_spans: Vec::new(), pending: Vec::new(), ind: 0, multi: true, braces: false, around: Vec::new(),
        }
    }

    // ----- text -----

    fn spit(&mut self, kind: Text, s: &str) {
        if s.is_empty() {
            return;
        }
        let asked = self.asked;
        if asked == Asked::Newline {
            self.asked = Asked::Nothing;
            if kind == Text::Comment { self.newline_raw() } else { self.newline() }
        }
        let n = if self.col == 0 { self.ind } else { (asked == Asked::Space) as u32 };
        if self.col == 0 {
            self.line_ind = self.ind;
        }
        self.out.extend(std::iter::repeat_n(' ', n as usize));
        self.out.push_str(s);
        self.col += n + s.chars().count() as u32;
        if let (Text::Atom, Some(a)) = (kind, self.around.last()) {
            self.line_spans.push(*a);
        }
        self.asked = Asked::Nothing;
        if kind != Text::Comment && self.pending.is_empty() {
            self.last = Last::Code;
        }
    }
    pub fn txt(&mut self, s: &str) {
        self.spit(Text::Simple, s);
    }
    pub fn atom(&mut self, s: &str) {
        self.spit(Text::Atom, s);
    }
    pub fn space(&mut self) {
        if self.asked == Asked::Nothing {
            self.asked = Asked::Space;
        }
    }
    pub fn newline(&mut self) {
        let ind = self.line_ind.max(self.ind);
        if self.pending.is_empty() {
            return self.newline_raw();
        }
        if self.pending[0].0 { self.space() } else { self.newline_raw() }
        let old = std::mem::replace(&mut self.ind, ind);
        for i in 0..self.pending.len() {
            let s = std::mem::take(&mut self.pending[i].1);
            self.spit(Text::Comment, &s);
            self.newline_raw();
        }
        self.ind = old;
        self.pending.clear();
    }
    fn newline_raw(&mut self) {
        match self.asked {
            Asked::AfterNewline => self.asked = Asked::Newline,
            Asked::Newline | Asked::Beginning => {}
            _ => {
                self.out.push('\n');
                self.asked = Asked::AfterNewline;
            }
        }
        (self.col, self.line_ind) = (0, 0);
        self.line_spans.clear();
    }

    // ----- layout -----

    pub fn soft(&mut self) {
        if self.multi { self.newline() } else { self.space() }
    }
    pub fn inci(&mut self, f: impl FnOnce(&mut Self)) {
        self.ind += 2;
        f(self);
        self.ind -= 2;
    }
    pub fn inci_if(&mut self, yes: bool, f: impl FnOnce(&mut Self)) {
        if yes { self.inci(f) } else { f(self) }
    }
    /// Indents what follows to the current column.
    pub fn here(&mut self, f: impl FnOnce(&mut Self)) {
        let old = self.ind;
        self.ind = old.max(self.col + (self.asked == Asked::Space) as u32);
        f(self);
        self.ind = old;
    }
    pub fn in_layout(&mut self, multi: bool, f: impl FnOnce(&mut Self)) {
        let old = std::mem::replace(&mut self.multi, multi);
        f(self);
        self.multi = old;
    }
    /// One line or many, by what these elements take together in the source.
    pub fn across(&mut self, spans: &[Span], f: impl FnOnce(&mut Self)) {
        let all = spans.iter().copied().reduce(Span::to);
        self.in_layout(all.is_some_and(|s| !self.one_line(s)), f);
    }
    pub fn with_braces(&mut self, on: bool, f: impl FnOnce(&mut Self)) {
        let old = std::mem::replace(&mut self.braces, on);
        f(self);
        self.braces = old;
    }
    pub fn one_line(&self, s: Span) -> bool {
        self.lines.of(s.lo) == self.lines.of(s.hi)
    }
    /// `a` ends on the line where `b` starts.
    pub fn same_line(&self, a: Span, b: Span) -> bool {
        self.lines.of(a.hi) == self.lines.of(b.lo)
    }

    pub fn sep<T>(&mut self, l: &[T], s: impl Fn(&mut Self), f: impl Fn(&mut Self, &T)) {
        for (i, x) in l.iter().enumerate() {
            if i > 0 {
                s(self);
            }
            f(self, x);
        }
    }
    pub fn comma(&mut self) {
        self.txt(",");
        self.soft();
    }
    /// Items of a block: on lines of their own, or between semicolons.
    pub fn block<T>(&mut self, l: &[T], f: impl Fn(&mut Self, &T)) {
        if self.multi {
            return self.sep(l, |p| p.newline(), |p, x| p.with_braces(false, |p| f(p, x)));
        }
        let semi = |p: &mut Self| {
            p.txt(";");
            p.space();
        };
        // A block inside an item that is not the last one needs its end marked. (Ormolu
        // leaves it out, sees that the meaning changed, and refuses the file.)
        let items: Vec<(bool, &T)> = l.iter().enumerate().map(|(i, x)| (i + 1 < l.len(), x)).collect();
        match (self.braces, l.is_empty()) {
            (true, true) => self.txt("{}"),
            (true, false) => {
                self.txt("{");
                self.space();
                self.sep(&items, semi, |p, (more, x)| p.with_braces(*more, |p| f(p, x)));
                self.space();
                self.txt("}");
            }
            _ => self.sep(&items, semi, |p, (more, x)| p.with_braces(*more, |p| f(p, x))),
        }
    }
    /// Brackets; `far` moves the closing one in, as blocks need it.
    pub fn enclosed(&mut self, open: &str, close: &str, far: bool, f: impl FnOnce(&mut Self)) {
        self.here(|p| {
            p.txt(open);
            if !p.multi {
                f(p);
                return p.txt(close);
            }
            p.space();
            p.here(f);
            p.newline();
            p.inci_if(far, |p| p.txt(close));
        });
    }
    /// `(# a, b #)`: on several lines the brackets stand alone.
    pub fn hashes(&mut self, far: bool, f: impl FnOnce(&mut Self)) {
        self.here(|p| {
            p.txt("(#");
            p.soft();
            if p.multi { p.inci(f) } else { f(p) }
            p.soft();
            p.inci_if(far && p.multi, |p| p.txt("#)"));
        });
    }
    /// `(# | a #)`
    pub fn sum(&mut self, l: &[N], f: impl Fn(&mut Self, &N)) {
        self.txt("(#");
        for (i, x) in l.iter().enumerate() {
            if i > 0 {
                self.space();
                self.txt("|");
            }
            if x.k != super::tree::K::Hole {
                self.space();
                f(self, x);
            }
        }
        self.space();
        self.txt("#)");
    }
    /// What follows stays on the line, or goes further in on the next.
    pub fn place(&mut self, hang: bool, f: impl FnOnce(&mut Self)) {
        if hang {
            self.space();
            f(self);
        } else {
            self.soft();
            self.inci(f);
        }
    }

    // ----- elements and comments -----

    pub fn at(&mut self, sp: Span, f: impl FnOnce(&mut Self)) {
        self.seen.push(sp);
        if let Some(l) = self.notes.before.remove(&key(sp)) {
            l.iter().for_each(|c| self.comment_before(sp, c));
            if self.last != Last::Code && !matches!(self.last, Last::Comment(_, true)) && self.gap_before(sp, self.last) {
                self.newline();
            }
        }
        self.around.push(sp);
        let multi = !self.one_line(sp);
        self.in_layout(multi, f);
        self.around.pop();
        for c in self.notes.after.remove(&key(sp)).unwrap_or_default() {
            self.comment_after(sp, &c);
        }
    }
    pub fn node(&mut self, n: &N, f: impl FnOnce(&mut Self, &N)) {
        self.at(n.sp, |p| f(p, n));
    }

    fn gap_before(&self, s: Span, last: Last) -> bool {
        match last {
            Last::Code => false,
            Last::Comment(l, _) | Last::Statement(l) => self.lines.of(s.lo) > self.lines.of(l.hi) + 1,
        }
    }
    pub fn comment_now(&mut self, c: &Comment) {
        self.here(|p| {
            for (i, l) in c.text.iter().enumerate() {
                if i > 0 {
                    p.newline();
                }
                p.txt(l);
            }
        });
        self.last = Last::Comment(c.sp, c.doc);
    }
    fn comment_before(&mut self, e: Span, c: &Comment) {
        let other_line = self.line_spans.last().is_some_and(|s| self.lines.of(s.hi) != self.lines.of(c.sp.lo));
        let after_note = c.doc && !c.block && self.asked == Asked::AfterNewline && matches!(self.last, Last::Comment(..));
        if other_line || after_note || c.apart || self.gap_before(c.sp, self.last) {
            self.newline();
        }
        self.comment_now(c);
        if self.lines.of(c.sp.hi) == self.lines.of(e.lo) {
            self.space();
        } else {
            self.newline();
        }
    }
    fn comment_after(&mut self, e: Span, c: &Comment) {
        let same = self.lines.of(c.sp.lo) == self.lines.of(e.hi);
        if same && c.block {
            self.space();
            return self.comment_now(c);
        }
        if !same {
            let last = if self.last == Last::Code { Last::Comment(e, false) } else { self.last };
            if self.gap_before(c.sp, last) {
                self.pending.push((false, String::new()));
            }
        }
        self.pending.extend(c.text.iter().map(|l| (same, l.clone())));
        self.last = Last::Comment(c.sp, c.doc);
    }
    /// Comments that belong to no element, at the end.
    pub fn remaining(&mut self) {
        self.newline();
        let mut l = std::mem::take(&mut self.notes.rest);
        l.extend(std::mem::take(&mut self.notes.before).into_values().flatten());
        l.extend(std::mem::take(&mut self.notes.after).into_values().flatten());
        l.sort_by_key(|c| c.sp.lo);
        for c in l {
            if self.gap_before(c.sp, self.last) {
                self.newline();
            }
            self.comment_now(&c);
            self.newline();
        }
    }
    /// Comments that will be printed right before an element.
    pub fn has_before(&self, e: Span) -> bool {
        self.notes.before.contains_key(&key(e))
    }
    /// In an export list, headings and what follows them get blank lines.
    pub fn set_headings_apart(&mut self, e: Span) {
        let Some(l) = self.notes.before.get_mut(&key(e)) else { return };
        for i in 1..l.len() {
            l[i].apart = l[i].heading() || l[i - 1].heading() && l[i].doc;
        }
    }
    /// The space of the comments still to be printed inside `region`.
    pub fn comments_in(&self, region: Span) -> Vec<Span> {
        let l = self.notes.before.values().chain(self.notes.after.values()).flatten();
        l.map(|c| c.sp).filter(|s| region.lo <= s.lo && s.hi <= region.hi).collect()
    }

    /// An item of a block, with the blank line before it that the source has.
    pub fn spaced(&mut self, n: &N, f: impl FnOnce(&mut Self, &N)) {
        self.at(n.sp, |p| {
            if p.last != Last::Code && !matches!(p.last, Last::Comment(_, true)) && p.gap_before(n.sp, p.last) {
                p.newline();
            }
            f(p, n);
            if !matches!(p.last, Last::Comment(..)) {
                p.last = Last::Statement(n.sp);
            }
        });
    }
}
