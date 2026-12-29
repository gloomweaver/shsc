//! `shsc fmt`: one standard style without options, the one of Ormolu.
//!
//! What the author has on one line stays on one line; what is broken anywhere gets
//! one part per line. The layout rules are written after those of Ormolu 0.9
//! (https://github.com/tweag/ormolu, BSD licence); `docs/fmt.md` lists what differs.
//!
//! `format` checks its own result: the same program, the same comments, and nothing
//! left to change. When that fails, the caller gets an error and no text.
mod code;
mod comments;
mod header;
mod ops;
mod print;
mod tree;

use crate::ast::Ast;
use crate::dump::dump;
use crate::intern::Interner;
use crate::lexer::{lex, Reserved, Tok, Token};
use crate::parser::parse_traced;
use crate::span::{Diag, Span};
use comments::{attach, Anchors, Comment};
use print::Printer;
use tree::{Exts, Tk, Tree, K, N};

/// Whether the text is a complete module.
pub fn parses(src: &str) -> bool {
    Source::read(src).is_ok()
}

/// The text in standard style.
pub fn format(src: &str) -> Result<String, Box<Diag>> {
    run(src, 3)
}

fn run(src: &str, runs: u32) -> Result<String, Box<Diag>> {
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
    // Here it matters where there is space, and the parser does not tell.
    if let Some(e) = ["OverloadedRecordDot", "OverloadedRecordUpdate", "OverloadedLabels", "QualifiedDo", "NegativeLiterals", "LexicalNegation",
        "ExtendedLiterals", "HexFloatLiterals", "NondecreasingIndentation", "RecursiveDo", "ImplicitParams"].iter().find(|e| a.on(e)) {
        return refuse(e);
    }
    if a.on("LinearTypes") && src.contains('⊸') {
        return refuse("LinearTypes");
    }
    if (a.on("TemplateHaskell") || a.on("TemplateHaskellQuotes")) && a.splices() {
        return refuse("splices");
    }
    let unknown = || whole("formatting stopped at a construct that it does not know");
    let out = a.print().ok_or_else(unknown)?;
    let b = Source::read(&out).map_err(|e| whole(&format!("the formatted text would not parse ({})", e.msg)))?;
    if a.program() != b.program() || a.tree != b.tree {
        return Err(whole("formatting would change the meaning"));
    }
    if a.remarks() != b.remarks() {
        return Err(whole("formatting would change a comment"));
    }
    // A comment that is laid out anew can change what counts as one line. Ormolu then
    // needs several runs; here they are one.
    let again = b.print().ok_or_else(unknown)?;
    match again == out {
        true => Ok(out),
        false if runs > 0 => run(&out, runs - 1),
        false => Err(whole("formatting twice would give another result")),
    }
}

/// Where lines start.
pub struct Lines(Vec<u32>);
impl Lines {
    fn new(src: &str) -> Lines {
        Lines(std::iter::once(0).chain(src.match_indices('\n').map(|(i, _)| i as u32 + 1)).collect())
    }
    pub fn of(&self, at: u32) -> usize {
        self.0.partition_point(|l| *l <= at)
    }
}

/// Column after `text`, 0-based and with tab stops as in the lexer.
fn width(mut col: u32, text: &str) -> u32 {
    for c in text.chars() {
        col = if c == '\t' { col / 8 * 8 + 8 } else { col + 1 };
    }
    col
}

struct Source<'a> {
    src: &'a str,
    /// Byte order mark and `#!` line.
    start: &'a str,
    exts: Vec<String>,
    /// Without what layout added.
    toks: Vec<Token>,
    trace: Vec<(u32, Tok)>,
    /// The program, except for its imports.
    tree: String,
    comments: Vec<Comment>,
    /// Where the pragmas for the compiler end.
    header: u32,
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
        let tree = dump(&Ast { imports: vec![], exts: vec![], ..ast }, &names);
        let mut at = if src.starts_with('\u{feff}') { 3 } else { 0 };
        if src[at..].starts_with("#!") {
            at += src[at..].find('\n').unwrap_or(src.len() - at);
        }
        // A line for the program `stack` has to stay where it is.
        let rest = &src[at..];
        let line = rest.len() - rest.trim_start_matches('\n').len();
        if rest[line..].starts_with("-- stack ") {
            at += line + rest[line..].find('\n').unwrap_or(rest.len() - line);
        }
        let start = &src[..at];
        let toks = lexed.toks;
        let mut found = Vec::new();
        for t in &toks {
            spans(src, at, t.span.lo as usize, &mut found);
            at = t.span.hi as usize;
        }
        let comments = found.into_iter().map(|s| Comment::new(src, s)).collect();
        let header = toks[0].span.lo;
        Ok(Source { src, start, exts, toks, trace, tree, comments, header })
    }
    fn on(&self, ext: &str) -> bool {
        self.exts.iter().any(|e| e == ext)
    }

    /// The tokens with those of layout, and with pragmas that are declarations.
    fn stream(&self) -> (Vec<Tk>, Vec<Comment>) {
        let mut out: Vec<Tk> = Vec::with_capacity(self.toks.len() * 5 / 4);
        let mut rest = Vec::new();
        // Columns of the open blocks; none for one in braces.
        let mut open: Vec<Option<u32>> = Vec::new();
        let (mut k, mut c) = (0, 0);
        for (i, t) in self.toks.iter().enumerate() {
            let mut prags: Vec<Span> = Vec::new();
            while let Some(m) = self.comments.get(c).filter(|m| m.sp.lo < t.span.lo) {
                // `{-# SCC "a" #-} e` is an expression.
                let of_code = self.src[m.sp.lo as usize + 3..].trim_start().starts_with("SCC") && !self.src[m.sp.hi as usize..t.span.lo as usize].contains('\n');
                if m.sp.lo >= self.header && is_decl(m) && !m.after_code && !of_code { prags.push(m.sp) } else { rest.push(m.clone()) }
                c += 1;
            }
            let col = |s: Span| {
                let from = self.src[..s.lo as usize].rfind('\n').map_or(0, |n| n + 1);
                width(0, &self.src[from..s.lo as usize]) + 1
            };
            let zero = Span::new(t.span.lo, t.span.lo);
            // Before each step, the pragmas that are items of the block open then.
            // `inside` is for a block with nothing else in it: what is further in than
            // the block around it.
            let mut take = |open: &Vec<Option<u32>>, out: &mut Vec<Tk>, inside: bool| {
                let Some(Some(at)) = open.last() else { return };
                prags.retain(|p| {
                    if if inside { col(*p) <= *at } else { col(*p) != *at } {
                        return true;
                    }
                    out.extend([Tk { k: Some(Tok::VSemi), sp: Span::new(p.lo, p.lo) }, Tk { k: None, sp: *p }, Tk { k: Some(Tok::VSemi), sp: zero }]);
                    false
                });
            };
            while k < self.trace.len() && self.trace[k].0 as usize == i {
                let v = self.trace[k].1;
                let empty = v == Tok::VLBrace && self.trace.get(k + 1) == Some(&(i as u32, Tok::VRBrace));
                if empty {
                    out.push(Tk { k: Some(v), sp: zero });
                    take(&open, &mut out, true);
                    out.push(Tk { k: Some(Tok::VRBrace), sp: zero });
                    k += 2;
                    continue;
                }
                if v != Tok::VLBrace {
                    take(&open, &mut out, false);
                }
                match v {
                    Tok::VLBrace => open.push(Some(t.col)),
                    Tok::VRBrace => {
                        open.pop();
                    }
                    _ => {}
                }
                out.push(Tk { k: Some(v), sp: zero });
                k += 1;
            }
            if out.last().is_some_and(|l| l.k == Some(Tok::VLBrace)) {
                take(&open, &mut out, false);
            }
            rest.extend(prags.into_iter().map(|s| Comment::new(self.src, s)));
            match t.kind {
                Tok::LBrace => open.push(None),
                Tok::RBrace => {
                    open.pop();
                }
                _ => {}
            }
            out.push(Tk { k: Some(t.kind), sp: t.span });
        }
        rest.sort_by_key(|c| c.sp.lo);
        (out, rest)
    }

    fn print(&self) -> Option<String> {
        let (toks, comments) = self.stream();
        let (tree, toks) = Tree::read(self.src, toks, self.reading());
        let tree = tree?;
        let lines = Lines::new(self.src);
        let (pragmas, comments) = header::pragmas(comments, self.header, &lines);
        let [name, exports, imports, decls] = &tree.c[..] else { return None };
        let from: Vec<String> = imports.c.iter().map(|i| self.src[i.c[2].sp.lo as usize..i.c[2].sp.hi as usize].to_string()).collect();
        let fix = ops::known(&from, self.implicit());
        let imports = header::sorted(self.src, &toks, &imports.c, self.implicit());
        // The first time only shows where the elements are.
        let run = |notes: Anchors| {
            let mut p = Printer::new(self.src, &lines, &toks, fix.clone(), notes);
            p.unboxed = self.on("UnboxedTuples") || self.on("UnboxedSums");
            p.in_layout(true, |p| {
                p.pragmas(&pragmas);
                p.newline();
                if name.k != K::None {
                    p.across(&[exports.sp], |p| p.header(name, exports));
                }
                p.newline();
                let post = self.post(&imports);
                for i in &imports {
                    p.import(i, post);
                    p.newline();
                }
                p.newline();
                p.decls(&decls.c, false);
                p.newline();
                p.remaining();
            });
            p
        };
        let spans = run(Anchors::default()).seen;
        let mut out = run(attach(&comments, &spans, &lines)).out;
        out.truncate(out.trim_end().len());
        if !out.is_empty() {
            out.push('\n');
        }
        let first = self.start.trim_end();
        Some(if first.trim_start_matches('\u{feff}').is_empty() { first.to_string() + &out } else { format!("{first}\n{}{out}", if out.is_empty() { "" } else { "\n" }) })
    }
    fn reading(&self) -> Exts {
        Exts { no_star: self.on("NoStarIsType"), synonyms: self.on("PatternSynonyms") }
    }
    fn implicit(&self) -> bool {
        !self.on("NoImplicitPrelude") && !self.on("RebindableSyntax")
    }
    /// `import M qualified` instead of `import qualified M`.
    fn post(&self, imports: &[N]) -> bool {
        ["ImportQualifiedPost", "GHC2021", "GHC2024"].iter().any(|e| self.on(e)) || imports.iter().any(|i| i.c[3].k != K::None)
    }

    /// What has to stay: all tokens but punctuation that the tree shows, the
    /// extensions, and the imports in the order that `fmt` gives them.
    fn program(&self) -> (Vec<&'a str>, Vec<String>, Vec<String>) {
        let (toks, _) = self.stream();
        let (tree, toks) = Tree::read(self.src, toks, self.reading());
        let raw = tree.map_or(vec![], |mut t| std::mem::take(&mut t.c[2].c));
        let imports = header::sorted(self.src, &toks, &raw, self.implicit());
        let skip = |t: &Token| {
            let i = raw.partition_point(|s| s.sp.hi <= t.span.lo);
            raw.get(i).is_some_and(|s| s.sp.lo <= t.span.lo)
        };
        let mut comma = false;
        let mut words = Vec::new();
        for (i, t) in self.toks.iter().enumerate().filter(|(_, t)| !skip(t)) {
            use Tok::*;
            let w = &self.src[t.span.lo as usize..t.span.hi as usize];
            // Not needed in classes and instances; the tree tells whether it was.
            if (w == "family" || w == "instance") && i > 0 && matches!(self.toks[i - 1].kind, Type | Data | Newtype) {
                continue;
            }
            if matches!(t.kind, Comma) {
                comma = true;
                continue;
            }
            // One at the end of a list does not count.
            if std::mem::take(&mut comma) && t.kind != RParen {
                words.push(",");
            }
            if !matches!(t.kind, LBrace | RBrace | Semi | LParen | RParen | Where) {
                words.push(match t.kind {
                    // Gaps in strings change; what the string is, the tree says.
                    Str if w.contains('\\') => "\"",
                    DColon => "::",
                    DArrow => "=>",
                    RArrow => "->",
                    LArrow => "<-",
                    VarId if w == "∀" => "forall",
                    _ => w,
                });
            }
        }
        let mut exts = self.exts.clone();
        exts.sort();
        exts.dedup();
        (words, exts, imports.iter().map(|i| header::describe(self.src, &toks, i)).collect())
    }
    /// The words of all comments. Those of the module's head and imports may move.
    /// `$x`, `$(x)` and `$$x`.
    fn splices(&self) -> bool {
        self.toks.windows(2).any(|t| {
            let w = &self.src[t[0].span.lo as usize..t[0].span.hi as usize];
            let before = self.src[..t[0].span.lo as usize].chars().next_back();
            (w == "$" || w == "$$") && t[0].span.hi == t[1].span.lo
                && t[1].kind != Tok::RParen && before.is_none_or(|c| c.is_whitespace() || "([,;{".contains(c))
        })
    }
    fn remarks(&self) -> Vec<Vec<&str>> {
        let mut l: Vec<Vec<&str>> = self.comments.iter().filter(|c| header::extensions(c).is_none())
            .map(|c| c.text.iter().flat_map(|l| l.trim_end_matches("#-}").split_whitespace()).collect()).collect();
        l.sort();
        l
    }
}

/// A pragma that stands as a declaration.
fn is_decl(c: &Comment) -> bool {
    let Some(s) = c.text[0].strip_prefix("{-#") else { return false };
    let word: String = s.trim_start().chars().take_while(|c| c.is_alphanumeric() || *c == '_').collect::<String>().to_uppercase();
    ["INLINE", "NOINLINE", "NOTINLINE", "INLINABLE", "INLINEABLE", "OPAQUE", "SPECIALIZE", "SPECIALISE", "SCC", "MINIMAL", "COMPLETE",
        "RULES", "WARNING", "DEPRECATED", "ANN"].contains(&word.as_str())
}

/// Finds the comments in `src[lo..hi]`, which holds nothing else.
fn spans(src: &str, lo: usize, hi: usize, out: &mut Vec<Span>) {
    let b = src.as_bytes();
    let mut i = lo;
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
            i += 1;
            continue;
        }
        let end = from + src[from..i].trim_end().len();
        out.push(Span::new(from as u32, end as u32));
    }
}
