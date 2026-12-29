//! `shsc fmt`: one standard style without options.
//!
//! Line breaks stay where the author put them; indentation, spaces and blank
//! lines are set from the syntax tree. The tokens and comments are never touched
//! and `format` checks its own result: same tokens, same tree, same comments, and
//! nothing left to change. When that fails, the caller gets an error and no text.
use crate::ast::*;
use crate::dump::dump;
use crate::intern::Interner;
use crate::lexer::{lex, Reserved, Tok, Token};
use crate::parser::parse_traced;
use crate::span::{Diag, Span};

/// Columns by which nested code moves in.
const STEP: u32 = 2;

/// Whether the text is a complete module.
pub fn parses(src: &str) -> bool {
    Source::read(src).is_ok()
}

/// The text in standard style.
pub fn format(src: &str) -> Result<String, Box<Diag>> {
    let whole = |m: &str| Box::new(Diag::new(Span::default(), m));
    let refuse = |e: &str| Err(whole(&format!("files that use {e} cannot be formatted")));
    // Extensions with text in it that is not made of Haskell tokens.
    let a = match Source::read(src) {
        Err(_) if src.lines().any(|l| l.starts_with("{-# LANGUAGE") && l.contains("CPP")) => return refuse("CPP"),
        a => a?,
    };
    if let Some(e) = ["CPP", "QuasiQuotes", "Arrows", "MultilineStrings"].iter().find(|e| a.on(e)) {
        return refuse(e);
    }
    let out = Printer::new(&a).run();
    let b = Source::read(&out).map_err(|e| whole(&format!("the formatted text would not parse ({})", e.msg)))?;
    if !a.same_tokens(&b) || a.tree != b.tree {
        return Err(whole("formatting would change the meaning"));
    }
    if a.remarks() != b.remarks() {
        return Err(whole("formatting would change a comment"));
    }
    if Printer::new(&b).run() != out {
        return Err(whole("formatting twice would give another result"));
    }
    Ok(out)
}

struct Comment<'a> {
    text: &'a str,
    /// Line breaks before it, up to the token or comment before.
    breaks: u32,
    col: u32,
    line: bool,
}

struct Source<'a> {
    src: &'a str,
    exts: Vec<String>,
    toks: Vec<Token>,
    ast: Ast,
    tree: String,
    trace: Vec<(u32, Tok)>,
    /// Comments before each token.
    notes: Vec<Vec<Comment<'a>>>,
    /// Line breaks right before each token.
    breaks: Vec<u32>,
}

impl<'a> Source<'a> {
    fn read(src: &'a str) -> Result<Source<'a>, Box<Diag>> {
        let mut names = Interner::new();
        let reserved = Reserved::new(&mut names);
        let mut lexed = lex(src, &mut names, &reserved);
        if let Some(e) = lexed.errors.first() {
            return Err(Box::new(e.clone()));
        }
        let (ast, trace) = parse_traced(&mut lexed, &mut names)?;
        let exts = ast.exts.iter().map(|e| names.str(*e).to_string()).collect();
        let tree = dump(&ast, &names);
        let toks = lexed.toks;
        let mut s = Source { src, exts, toks, ast, tree, trace, notes: Vec::new(), breaks: Vec::new() };
        let mut at = if src.starts_with('\u{feff}') { 3 } else { 0 };
        if src[at..].starts_with("#!") {
            at += src[at..].find('\n').unwrap_or(src.len() - at);
        }
        for i in 0..s.toks.len() {
            let sp = s.toks[i].span;
            let (notes, breaks) = comments(src, at, sp.lo as usize);
            s.notes.push(notes);
            s.breaks.push(breaks);
            at = sp.hi as usize;
        }
        Ok(s)
    }
    fn text(&self, i: usize) -> &'a str {
        &self.src[self.toks[i].span.lo as usize..self.toks[i].span.hi as usize]
    }
    fn on(&self, ext: &str) -> bool {
        self.exts.iter().any(|e| e == ext)
    }
    fn same_tokens(&self, o: &Source) -> bool {
        self.toks.len() == o.toks.len() && (0..self.toks.len()).all(|i| self.text(i) == o.text(i))
    }
    /// Comments with their places; white space around lines does not count.
    fn remarks(&self) -> Vec<(usize, Vec<&'a str>)> {
        let lines = |c: &Comment<'a>| c.text.lines().map(str::trim).collect();
        self.notes.iter().enumerate().flat_map(|(i, l)| l.iter().map(move |c| (i, lines(c)))).collect()
    }
}

/// The comments in `src[lo..hi]`, which holds nothing else, and the line breaks after them.
fn comments(src: &str, lo: usize, hi: usize) -> (Vec<Comment<'_>>, u32) {
    let b = src.as_bytes();
    let (mut out, mut i, mut breaks) = (Vec::new(), lo, 0);
    while i < hi {
        let from = i;
        if b[i..].starts_with(b"--") {
            while i < hi && b[i] != b'\n' {
                i += 1;
            }
        } else if b[i..].starts_with(b"{-") {
            let mut depth = 0;
            loop {
                match (b[i], b.get(i + 1)) {
                    (b'{', Some(b'-')) => (depth, i) = (depth + 1, i + 2),
                    (b'-', Some(b'}')) => (depth, i) = (depth - 1, i + 2),
                    _ => i += 1,
                }
                if depth == 0 || i >= hi {
                    break;
                }
            }
        } else {
            breaks += (b[i] == b'\n') as u32;
            i += 1;
            continue;
        }
        let line = b[from] == b'-';
        let start = src[..from].rfind('\n').map_or(0, |n| n + 1);
        let col = width(0, &src[start..from]);
        out.push(Comment { text: src[from..i].trim_end(), breaks, col, line });
        breaks = 0;
    }
    (out, breaks)
}

/// Column after `text`, 0-based and with tab stops as in the lexer.
fn width(mut col: u32, text: &str) -> u32 {
    for c in text.chars() {
        col = match c {
            '\n' => 0,
            '\t' => col / 8 * 8 + 8,
            _ => col + 1,
        };
    }
    col
}

const NO: u32 = u32::MAX;

#[derive(Clone, Copy, PartialEq)]
enum Kind {
    Other,
    If,
    Let,
    Ops,
}

struct Node {
    lo: u32,
    hi: u32,
    kind: Kind,
}

/// An open implicit block.
struct Block {
    /// Column of its items; `NO` until the first one is printed.
    col: u32,
    /// The same in the source.
    old: u32,
    /// Its first token, and the token that it ends before.
    first: usize,
    end: usize,
}

/// An open bracket or explicit block.
struct Bracket {
    open: usize,
    /// Column for closing brackets and commas at the start of a line.
    edge: u32,
    /// Column of elements at the start of a line.
    inner: u32,
}

struct Printer<'s, 'a> {
    s: &'s Source<'a>,
    out: String,
    col: u32,
    /// Column of each printed token.
    at: Vec<u32>,
    /// What code that hangs from a token is indented against: the start of its
    /// line, block item or bracket.
    anchor: Vec<u32>,
    cur_anchor: u32,
    /// Syntax nodes by their first token, outer ones first.
    nodes: Vec<Node>,
    /// `|` and the token that it is lined up with.
    bars: Vec<u32>,
    /// Closing for each opening bracket and the reverse.
    pair: Vec<u32>,
    /// `.` that ends the binders of a `forall`.
    forall_dot: Vec<bool>,
    unboxed: bool,
    /// Extensions that give a meaning to missing spaces around signs.
    tight: bool,
}

impl<'s, 'a> Printer<'s, 'a> {
    fn new(s: &'s Source<'a>) -> Self {
        let n = s.toks.len();
        let mut p = Printer {
            s,
            out: String::with_capacity(s.src.len() + 64),
            col: 0,
            at: vec![0; n],
            anchor: vec![0; n],
            cur_anchor: 0,
            nodes: Vec::new(),
            bars: vec![NO; n],
            pair: vec![NO; n],
            forall_dot: vec![false; n],
            tight: ["TemplateHaskell", "TemplateHaskellQuotes", "QualifiedDo", "OverloadedRecordDot", "OverloadedLabels",
                "ExtendedLiterals", "NegativeLiterals", "LexicalNegation", "LinearTypes", "ImplicitParams"].iter().any(|e| s.on(e)),
            unboxed: s.exts.iter().any(|e| e.starts_with("Unboxed")),
        };
        p.pairs();
        p.collect();
        p
    }

    fn kind(&self, i: usize) -> Tok {
        self.s.toks[i].kind
    }

    fn pairs(&mut self) {
        let mut open: Vec<usize> = Vec::new();
        for i in 0..self.s.toks.len() {
            match self.kind(i) {
                Tok::LParen | Tok::LBracket | Tok::LBrace => open.push(i),
                Tok::RParen | Tok::RBracket | Tok::RBrace => {
                    if let Some(o) = open.pop() {
                        (self.pair[o], self.pair[i]) = (i as u32, o as u32);
                    }
                }
                Tok::VarId if self.s.text(i) == "forall" => {
                    let (mut j, mut depth) = (i + 1, 0);
                    loop {
                        match self.kind(j) {
                            Tok::LParen => depth += 1,
                            Tok::RParen if depth > 0 => depth -= 1,
                            Tok::VarId => {}
                            Tok::VarSym if depth == 0 && self.s.text(j) == "." => {
                                self.forall_dot[j] = j > i + 1;
                                break;
                            }
                            _ if depth > 0 && self.kind(j) != Tok::Eof => {}
                            _ => break,
                        }
                        j += 1;
                    }
                }
                _ => {}
            }
        }
    }

    // ----- syntax -----

    /// First and last token of a span.
    fn range(&self, sp: Span) -> Option<(u32, u32)> {
        let t = &self.s.toks;
        let lo = t.partition_point(|t| t.span.lo < sp.lo);
        let hi = t.partition_point(|t| t.span.hi <= sp.hi);
        (lo < hi && sp.lo < sp.hi).then(|| (lo as u32, hi as u32 - 1))
    }
    fn node(&mut self, sp: Span, kind: Kind) {
        if let Some((lo, hi)) = self.range(sp).filter(|(lo, hi)| lo < hi) {
            self.nodes.push(Node { lo, hi, kind });
        }
    }

    fn collect(&mut self) {
        let a = &self.s.ast;
        for (e, sp) in a.expr.nodes.iter().zip(&a.expr.spans) {
            let kind = match e {
                Expr::If(..) => Kind::If,
                Expr::Let(..) => Kind::Let,
                Expr::Ops(..) => Kind::Ops,
                _ => Kind::Other,
            };
            self.node(*sp, kind);
        }
        // The parts of `a -> b -> c` and the type of a signature hang from what
        // is around them, or each arrow would be one step further in.
        let mut flat = vec![false; a.ty.nodes.len()];
        let mut tail = |t: &TypeId| flat[t.0 as usize] = true;
        for t in &a.ty.nodes {
            if let Type::Fun(_, r) | Type::Forall(_, r) | Type::Qual(_, r) = t {
                tail(r);
            }
        }
        for d in &a.decl.nodes {
            match d {
                Decl::Sig(_, t) | Decl::Foreign(_, _, t) | Decl::Export(_, _, t) | Decl::TypeSyn(_, _, t) | Decl::Deriving(_, t) => tail(t),
                _ => {}
            }
        }
        for i in &a.inst {
            tail(&i.head);
        }
        for (i, sp) in a.ty.spans.iter().enumerate() {
            if !(flat[i] && matches!(a.ty.nodes[i], Type::Fun(..) | Type::Forall(..) | Type::Qual(..))) {
                self.node(*sp, Kind::Other);
            }
        }
        for spans in [&a.pat.spans, &a.decl.spans, &a.stmt.spans, &a.alt.spans, &a.field.spans, &a.con.spans] {
            for sp in spans {
                self.node(*sp, Kind::Other);
            }
        }
        for i in &a.imports {
            self.node(i.span, Kind::Other);
        }
        for r in &a.rhs.nodes {
            let mut first = None;
            for (g, body) in a.guards(*r) {
                let Some(s) = a.list(g).next() else { continue };
                let Some((lo, _)) = self.range(a.stmt_span(s)) else { continue };
                let bar = (0..lo).rev().find(|i| self.kind(*i as usize) == Tok::Bar);
                let Some(bar) = bar else { continue };
                if let Some(f) = first {
                    self.bars[bar as usize] = f;
                }
                first = first.or(Some(bar));
                let sp = Span::new(self.s.toks[bar as usize].span.lo, a.expr_span(body).hi);
                self.node(sp, Kind::Other);
            }
        }
        for d in &a.data {
            let mut from = None;
            for c in a.list(d.cons) {
                let Some((lo, _)) = self.range(a.con_span(c)) else { continue };
                let Some(b) = (0..lo as usize).rev().find(|i| matches!(self.kind(*i), Tok::Bar | Tok::Equals | Tok::Where))
                else {
                    continue;
                };
                match (self.kind(b), from) {
                    (Tok::Equals, _) => from = Some(b as u32),
                    (Tok::Bar, Some(f)) if !self.ends_line(f as usize) => self.bars[b] = f,
                    // `=` at the end of a line: line up with the first `|`.
                    (Tok::Bar, Some(_)) => from = Some(b as u32),
                    _ => {}
                }
            }
        }
        self.nodes.sort_by_key(|n| (n.lo, std::cmp::Reverse(n.hi)));
    }

    fn ends_line(&self, i: usize) -> bool {
        self.s.breaks[i + 1] > 0 || self.s.notes[i + 1].iter().any(|c| c.breaks > 0 || c.line)
    }

    // ----- output -----

    fn put(&mut self, text: &str) {
        self.out.push_str(text);
        self.col = width(self.col, text);
    }
    fn newline(&mut self, breaks: u32, col: u32) {
        if self.out.is_empty() {
            return;
        }
        self.out.push_str(if breaks > 1 { "\n\n" } else { "\n" });
        self.out.extend(std::iter::repeat_n(' ', col as usize));
        self.col = col;
    }

    /// The lines of a block comment move along with its first one.
    fn put_comment(&mut self, c: &Comment) {
        if c.line || !c.text.contains('\n') {
            return self.put(c.text);
        }
        let shift = self.col as i64 - c.col as i64;
        let lines: Vec<&str> = c.text.split('\n').map(str::trim_end).collect();
        let lead = |l: &str| l.len() - l.trim_start_matches(' ').len();
        let fits = lines[1..].iter().all(|l| l.is_empty() || !l.trim_start_matches(' ').starts_with('\t') && lead(l) as i64 + shift >= 0);
        let mut text = lines[0].to_string();
        for l in &lines[1..] {
            text.push('\n');
            if l.is_empty() {
                continue;
            }
            let n = if fits { (lead(l) as i64 + shift) as usize } else { lead(l) };
            text.extend(std::iter::repeat_n(' ', n));
            text += &l[lead(l)..];
        }
        self.put(&text);
    }

    fn run(mut self) -> String {
        let n = self.s.toks.len();
        let mark = if self.s.src.starts_with('\u{feff}') { "\u{feff}" } else { "" };
        let start = mark.len();
        if self.s.src[start..].starts_with("#!") {
            self.out += self.s.src[start..].lines().next().unwrap_or_default().trim_end();
        }
        // Where each block ends, by the place of its start in the trace.
        let trace = &self.s.trace;
        let mut ends = vec![n - 1; trace.len()];
        let mut open = Vec::new();
        for (k, (i, t)) in trace.iter().enumerate() {
            match t {
                Tok::VLBrace => open.push(k),
                Tok::VRBrace => {
                    if let Some(o) = open.pop() {
                        ends[o] = *i as usize;
                    }
                }
                _ => {}
            }
        }
        let (mut k, mut next_node) = (0, 0);
        let mut blocks: Vec<Block> = Vec::new();
        let mut brackets: Vec<Bracket> = Vec::new();
        let mut nodes: Vec<usize> = Vec::new();
        for i in 0..n {
            let kind = self.kind(i);
            // Blocks that end here stay around for the comments before the token.
            let mut closed: Vec<(u32, u32)> = Vec::new();
            let (mut item, mut opened) = (false, false);
            while k < trace.len() && trace[k].0 as usize == i {
                match trace[k].1 {
                    Tok::VLBrace => {
                        blocks.push(Block { col: NO, old: self.s.toks[i].col, first: i, end: ends[k] });
                        (item, opened) = (true, true);
                    }
                    Tok::VRBrace => {
                        if let Some(b) = blocks.pop() {
                            if b.first == i && i > 0 {
                                // An empty block, which may hold comments.
                                let around = blocks.last().map_or(0, |b| b.old);
                                closed.push((around, self.anchor[i - 1] + STEP));
                            } else if b.col != NO {
                                closed.push((b.old - 1, b.col));
                                self.cur_anchor = self.anchor[b.first.saturating_sub(1)];
                            }
                        }
                        (item, opened) = (false, false);
                    }
                    _ => (item, opened) = (true, false),
                }
                k += 1;
            }
            while nodes.last().is_some_and(|x| (self.nodes[*x].hi as usize) < i) {
                nodes.pop();
            }
            // Only nodes that started before this token are on the stack.
            let top = blocks.len() == 1 && item;
            let min = blocks.last().map_or(0, |b| if b.col == NO { 0 } else { b.col + 1 });
            let closer = matches!(kind, Tok::RParen | Tok::RBracket | Tok::RBrace);
            // `else` in the column of its `if` in `do`: the layout rule allows it, the style does not.
            if item && !opened && matches!(kind, Tok::Then | Tok::Else) {
                item = false;
            }
            let mut col = if item {
                let b = blocks.last().unwrap();
                if opened { self.block_col(i, blocks.len(), b) } else { b.col }
            } else if kind == Tok::Eof || kind == Tok::Module {
                0
            } else {
                self.hanging(i, nodes.last().copied(), brackets.last()).max(self.min_col(min, &brackets))
            };
            if !item && !ends_block(kind) {
                // Code after a block must not look like another item of it.
                if let Some((_, c)) = closed.iter().find(|c| c.1 <= col && c.1 > min) {
                    col = c - 1;
                }
            }

            // Comments, then the token.
            let mut fresh = false;
            for (j, c) in self.s.notes[i].iter().enumerate() {
                if c.breaks > 0 || self.out.is_empty() {
                    let inner = closed.iter().find(|b| c.col >= b.0).map(|b| b.1);
                    // Below the last item of an outer block that goes on.
                    let to = if closer && inner.is_none() { brackets.last().map_or(col, |b| b.inner) } else { inner.unwrap_or(col) };
                    self.newline(c.breaks, to);
                    fresh = true;
                } else {
                    let tight = j == 0 && i > 0 && opens(self.kind(i - 1)) && !c.line && self.s.toks[i - 1].span.hi == self.offset(c);
                    if !tight {
                        self.put(" ");
                    }
                }
                if opened && c.breaks == 0 && c.text.starts_with("{-#") {
                    // For GHC, a pragma after `let` is the first item.
                    col = self.col;
                }
                self.put_comment(c);
            }
            let after_line = self.s.notes[i].last().is_some_and(|c| c.line);
            let broken = self.s.breaks[i] > 0 || after_line;
            // A token after a comment that starts the line counts as the first of
            // the line, so its column matters.
            let split = !broken && self.s.toks[i].bol && !self.s.notes[i].is_empty() && (item && fresh || self.col + 1 < min.max(1));
            let first = broken || split || top && !self.out.is_empty() || self.out.is_empty();
            if kind == Tok::Eof {
                break;
            }
            if first {
                self.newline(self.s.breaks[i], col);
                self.cur_anchor = self.col;
            } else {
                let gap = if self.s.notes[i].is_empty() { self.gap(i) } else { !matches!(kind, Tok::RParen | Tok::RBracket | Tok::Comma) };
                if gap && !self.out.ends_with([' ', '\n']) {
                    self.put(" ");
                }
            }
            self.at[i] = self.col;
            if item {
                self.cur_anchor = self.col;
                let b = blocks.last_mut().unwrap();
                if b.col == NO {
                    b.col = self.col;
                }
            }
            if closer && brackets.last().is_some_and(|b| self.pair[i] == b.open as u32) {
                let b = brackets.pop().unwrap();
                self.cur_anchor = self.anchor[b.open];
            } else if let Some(b) = brackets.last_mut().filter(|b| b.open + 1 == i && !first) {
                // Contents next to the bracket: commas line up with the bracket.
                (b.edge, b.inner) = (self.at[b.open], self.col);
                let open = b.open;
                if self.cur_anchor == self.at[open] || self.broken_list(open) {
                    self.cur_anchor = self.col;
                }
            } else if i > 0 && self.kind(i - 1) == Tok::Comma && self.cur_anchor == self.at[i - 1] && !first {
                self.cur_anchor = self.col;
            }
            self.anchor[i] = self.cur_anchor;
            if opens(kind) {
                let ends = self.ends_line(i);
                // A bracket at the end of a line closes below the start of that
                // line, as far as the block around allows it.
                let low = blocks.last().map_or(0, |b| b.col + 1);
                let edge = if !ends || first || self.cur_anchor == self.col {
                    self.col
                } else if self.cur_anchor < low {
                    self.cur_anchor + STEP
                } else {
                    self.cur_anchor
                };
                brackets.push(Bracket { open: i, edge, inner: edge + STEP });
            }
            self.put(self.s.text(i));
            while self.nodes.get(next_node).is_some_and(|x| x.lo as usize <= i) {
                nodes.push(next_node);
                next_node += 1;
            }
        }
        let end = self.out.trim_end().len();
        self.out.truncate(end);
        if !self.out.is_empty() {
            self.out.push('\n');
        }
        mark.to_string() + &self.out
    }

    fn offset(&self, c: &Comment) -> u32 {
        (c.text.as_ptr() as usize - self.s.src.as_ptr() as usize) as u32
    }
    /// Lines in explicit braces are free of the layout rule.
    fn min_col(&self, min: u32, brackets: &[Bracket]) -> u32 {
        if brackets.last().is_some_and(|b| self.kind(b.open) == Tok::LBrace && (b.open == 0 || self.kind(b.open - 1) == Tok::Where)) { 0 } else { min }
    }

    /// Column for the items of a block that starts on a line of its own.
    fn block_col(&self, i: usize, depth: usize, b: &Block) -> u32 {
        if depth == 1 {
            return 0;
        }
        let base = self.anchor[i - 1] + STEP;
        // `do` with an operator below it needs room for the operator.
        let e = b.end;
        let goes_on = !ends_block(self.kind(e))
            && (self.s.breaks[e] > 0 || self.s.notes[e].iter().any(|c| c.breaks > 0))
            && !self.s.trace.iter().any(|t| t.0 as usize == e && t.1 == Tok::VSemi);
        if goes_on { base + STEP } else { base }
    }

    /// Column of a token that goes on with the item of the line above.
    fn hanging(&self, i: usize, node: Option<usize>, bracket: Option<&Bracket>) -> u32 {
        let kind = self.kind(i);
        if self.bars[i] != NO {
            return self.at[self.bars[i] as usize];
        }
        let node = node.map(|n| &self.nodes[n]);
        if let Some(b) = bracket.filter(|b| node.is_none_or(|n| n.lo as usize <= b.open)) {
            return match kind {
                Tok::RParen | Tok::RBracket | Tok::RBrace | Tok::Comma | Tok::Semi | Tok::Bar => b.edge,
                _ => b.inner,
            };
        }
        let Some(n) = node else { return self.cur_anchor.min(STEP) + if self.cur_anchor < STEP { STEP } else { 0 } };
        let lo = n.lo as usize;
        match (n.kind, kind) {
            (Kind::If, Tok::Then | Tok::Else) => {
                // `else if` goes on with the outer one.
                if lo > 0 && self.kind(lo - 1) == Tok::Else && self.at[lo] > self.at[lo - 1] {
                    self.at[lo - 1]
                } else {
                    self.at[lo] + STEP
                }
            }
            (Kind::Let, Tok::In) => self.at[lo],
            // `(a` over `&& b)`: line up inside the bracket.
            (Kind::Ops, _) if lo > 0 && self.kind(lo - 1) == Tok::LParen && !self.ends_line(lo - 1) => self.at[lo],
            _ => self.anchor[lo] + STEP,
        }
    }

    /// Whether a space belongs between token `i` and the one before on its line.
    fn gap(&self, i: usize) -> bool {
        use Tok::*;
        let (a, b) = (self.kind(i - 1), self.kind(i));
        let was = self.s.toks[i - 1].span.hi < self.s.toks[i].span.lo;
        let (ta, tb) = (self.s.text(i - 1), self.s.text(i));
        let symbol = |t: &str| t.starts_with(|c: char| "!#$%&*+./<=>?@\\^|-~:".contains(c) || !c.is_ascii() && !c.is_alphanumeric());
        // `(#` and `#)` would be brackets of their own in GHC.
        if self.unboxed && (a == LParen && tb.starts_with('#') || b == RParen && ta.ends_with('#')) {
            return was;
        }
        match (a, b) {
            (LBrace, RBrace) | (LBrace, DotDot) => return false,
            (DotDot, RBrace) => return false,
            (LBrace, _) | (_, RBrace) => return true,
            (_, Comma | Semi) => return false,
            (Comma, RParen) => return false,
            (Comma | Semi, _) => return true,
            (LParen | LBracket, _) => return self.leading_commas(i - 1),
            (_, RParen | RBracket) => return false,
            (Backslash, _) => return symbol(tb),
            _ => {}
        }
        // Backquotes: spaces outside only.
        if a == Backquote || b == Backquote {
            let opening = |j: usize| {
                let mut k = j;
                let mut n = 0;
                while k > 0 && matches!(self.kind(k - 1), Backquote | VarId | ConId | QVarId | QConId) && j - k < 3 {
                    k -= 1;
                    n += (self.kind(k) == Backquote) as u32;
                }
                n == 0 || self.kind(j - 1) == Backquote || !(j >= 2 && self.kind(j - 2) == Backquote)
            };
            return if a == Backquote { !opening(i - 1) } else { opening(i) };
        }
        if self.forall_dot[i] {
            return false;
        }
        if self.forall_dot[i - 1] {
            return true;
        }
        if a == At || b == At {
            return was && !(a == At && self.s.toks[i - 1].span.lo == self.s.toks[i.max(2) - 2].span.hi);
        }
        let op = |k: Tok| matches!(k, VarSym | ConSym | QVarSym | QConSym | Tilde);
        let operand_end = |j: usize| {
            matches!(self.kind(j), VarId | ConId | QVarId | QConId | Int | Frac | Char | Str | IntHash | WordHash
                | DoubleHash | FloatHash | CharHash | StrHash | Underscore | RParen | RBracket | RBrace | Backquote)
        };
        // Signs without spaces that some extension could give another meaning, even
        // one that is switched on outside this file: `a.b`, `$x`, `#x`.
        if !was {
            let sign = |t: &str, k: Tok| symbol(t) && (op(k) || k == Bar || k == DotDot);
            if self.tight && (sign(ta, a) || sign(tb, b) || matches!(a, IntHash | WordHash) || matches!(b, IntHash | WordHash)) {
                return false;
            }
            let after = self.s.toks[i].span.hi == self.s.toks[i + 1].span.lo;
            if tb == "." && after || ta == "." && i >= 2 && self.s.toks[i - 2].span.hi == self.s.toks[i - 1].span.lo {
                return false;
            }
            if matches!(ta, "$" | "$$" | "#" | "?" | "%") && i >= 2 && self.s.toks[i - 2].span.hi < self.s.toks[i - 1].span.lo {
                return false;
            }
        }
        // `!x`, `~x` and other signs that belong to what follows.
        if op(a) && matches!(ta, "!" | "~" | "-" | "$" | "$$" | "?" | "%" | "#") && !was {
            let before = i >= 2 && operand_end(i - 2);
            let loose = i < 2 || self.s.toks[i - 2].span.hi < self.s.toks[i - 1].span.lo;
            match ta {
                "-" => return before,
                "!" | "~" => return before && !loose,
                _ => {}
            }
        }
        if ta == "-" && a == VarSym && !(i >= 2 && operand_end(i - 2)) {
            return was;
        }
        true
    }

    /// The bracket has a comma or bar of its own next to a line break.
    fn broken_list(&self, open: usize) -> bool {
        let close = self.pair[open];
        let mut i = open + 1;
        while close != NO && i < close as usize {
            match self.kind(i) {
                Tok::LParen | Tok::LBracket | Tok::LBrace if self.pair[i] != NO => i = self.pair[i] as usize,
                Tok::Comma | Tok::Bar if self.ends_line(i - 1) || self.ends_line(i) => return true,
                _ => {}
            }
            i += 1;
        }
        false
    }

    /// A list over several lines with its commas in front: `[ a` over `, b`.
    fn leading_commas(&self, open: usize) -> bool {
        let close = self.pair[open];
        if close == NO {
            return false;
        }
        let mut i = open + 1;
        while i < close as usize {
            match self.kind(i) {
                Tok::LParen | Tok::LBracket | Tok::LBrace if self.pair[i] != NO => i = self.pair[i] as usize,
                Tok::Comma if self.ends_line(i - 1) => return true,
                _ => {}
            }
            i += 1;
        }
        self.ends_line(close as usize - 1) && self.starts_line(open)
    }
    fn starts_line(&self, i: usize) -> bool {
        self.s.toks[i].bol && self.s.notes[i].last().is_none_or(|c| c.line || self.s.breaks[i] > 0)
    }
}

fn opens(k: Tok) -> bool {
    matches!(k, Tok::LParen | Tok::LBracket | Tok::LBrace)
}

/// Tokens that end a block wherever they stand.
fn ends_block(k: Tok) -> bool {
    matches!(k, Tok::Where | Tok::Then | Tok::Else | Tok::Of | Tok::In | Tok::RParen | Tok::RBracket | Tok::Comma
        | Tok::Eof | Tok::RBrace)
}
