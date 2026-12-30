//! Lexer: source text to a flat token array (Haskell 2010 report, chapter 2).
//! Layout is not handled here; tokens only carry the column facts it needs.
use crate::ast::Quote;
use crate::intern::{FxMap, Interner, Sym};
use crate::span::{Diag, Span};

#[derive(Clone, Copy, PartialEq, Eq, Debug, Hash)]
#[repr(u8)]
pub enum Tok {
    VarId, ConId, QVarId, QConId, VarSym, ConSym, QVarSym, QConSym,
    Int, Frac, Char, Str,
    // Unboxed literals, only with MagicHash.
    IntHash, WordHash, DoubleHash, FloatHash, CharHash, StrHash,
    Case, Class, Data, Default, Deriving, Do, Else, Foreign, If, Import, In,
    Infix, Infixl, Infixr, Instance, Let, Module, Newtype, Of, Then, Type,
    Where, Underscore,
    DotDot, DColon, Equals, Backslash, Bar, LArrow, RArrow, At, Tilde, DArrow,
    LParen, RParen, LBracket, RBracket, Comma, Semi, Backquote, LBrace, RBrace,
    /// `'` before a promoted constructor or a quoted name.
    Tick,
    /// The word after the backslash in `\\cases`.
    Cases,
    /// `(#` and `#)`, only with UnboxedTuples or UnboxedSums.
    LUnboxed, RUnboxed,
    // Only with TemplateHaskell, TemplateHaskellQuotes or QuasiQuotes.
    /// `[|`, `[e|`, `[||`, `[p|`, `[t|`, `[d|`; the value is a `Quote`.
    Open,
    /// `|]` and `||]`.
    Close,
    /// `$` and `$$` right before a name or parenthesis; 1 for the second.
    Splice,
    /// `[name|text|]`; the value is an index into `Lexed::quasi`.
    Quasi,
    /// `.x`, only with OverloadedRecordDot; the name is a string in `lits`.
    Proj,
    /// `#x`, only with OverloadedLabels, in the same way.
    Label,
    /// `?x`, with its name as a literal.
    IParam,
    // Inserted by layout.
    VLBrace, VRBrace, VSemi,
    Eof,
}

#[derive(Clone, Copy, Debug)]
pub struct Token {
    pub kind: Tok,
    /// True when this is the first token on its line.
    pub bol: bool,
    /// 1-based column, tab stops every 8.
    pub col: u32,
    pub span: Span,
    /// `Sym` for names, index into `Lexed::quals` for qualified names, index
    /// into `Lexed::lits` for literals, otherwise 0.
    pub val: u32,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Lit {
    Int(u64),
    /// Integer over 64 bits, as lowercase hex digits without a prefix.
    BigInt(Sym),
    /// Source text without underscores.
    Frac(Sym),
    Char(u32),
    /// Code points. Not a `String`: Haskell allows lone surrogates.
    Str(Box<[u32]>),
    /// Unboxed literal; the token kind says which sort.
    Prim(Tok, Box<Lit>),
}

#[derive(Default)]
pub struct Lexed {
    pub toks: Vec<Token>,
    pub quals: Vec<(Sym, Sym)>,
    pub lits: Vec<Lit>,
    /// Quoter and text, a string in `lits`.
    pub quasi: Vec<(Sym, Sym, u32)>,
    /// Names from LANGUAGE pragmas, in order.
    pub exts: Vec<Sym>,
    /// Names from INLINE pragmas, and where each pragma is.
    pub inline: Vec<(Sym, u32)>,
    /// What follows each UNPACK pragma starts here.
    pub unpack: Vec<u32>,
    pub errors: Vec<Diag>,
}

const KEYWORDS: &[(&str, Tok)] = &[
    ("case", Tok::Case), ("class", Tok::Class), ("data", Tok::Data),
    ("default", Tok::Default), ("deriving", Tok::Deriving), ("do", Tok::Do),
    ("else", Tok::Else), ("foreign", Tok::Foreign), ("if", Tok::If),
    ("import", Tok::Import), ("in", Tok::In), ("infix", Tok::Infix),
    ("infixl", Tok::Infixl), ("infixr", Tok::Infixr),
    ("instance", Tok::Instance), ("let", Tok::Let), ("module", Tok::Module),
    ("newtype", Tok::Newtype), ("of", Tok::Of), ("then", Tok::Then),
    ("type", Tok::Type), ("where", Tok::Where), ("_", Tok::Underscore),
];

const RESERVED_OPS: &[(&str, Tok)] = &[
    ("..", Tok::DotDot), ("::", Tok::DColon), ("=", Tok::Equals),
    ("\\", Tok::Backslash), ("|", Tok::Bar), ("<-", Tok::LArrow),
    ("->", Tok::RArrow), ("@", Tok::At), ("~", Tok::Tilde), ("=>", Tok::DArrow),
    ("∷", Tok::DColon), ("⇒", Tok::DArrow), ("→", Tok::RArrow), ("←", Tok::LArrow),
];

const ASCII_ESC: &[(&str, u32)] = &[
    ("NUL", 0), ("SOH", 1), ("STX", 2), ("ETX", 3), ("EOT", 4), ("ENQ", 5),
    ("ACK", 6), ("BEL", 7), ("BS", 8), ("HT", 9), ("LF", 10), ("VT", 11),
    ("FF", 12), ("CR", 13), ("SO", 14), ("SI", 15), ("DLE", 16), ("DC1", 17),
    ("DC2", 18), ("DC3", 19), ("DC4", 20), ("NAK", 21), ("SYN", 22),
    ("ETB", 23), ("CAN", 24), ("EM", 25), ("SUB", 26), ("ESC", 27), ("FS", 28),
    ("GS", 29), ("RS", 30), ("US", 31), ("SP", 32), ("DEL", 127),
];

/// Built once per compilation and shared by every file.
pub struct Reserved {
    words: FxMap<Sym, Tok>,
    ops: FxMap<Sym, Tok>,
}

impl Reserved {
    pub fn new(names: &mut Interner) -> Reserved {
        let mut table = |l: &[(&str, Tok)]| l.iter().map(|(s, t)| (names.intern(s), *t)).collect();
        Reserved { words: table(KEYWORDS), ops: table(RESERVED_OPS) }
    }
}

struct Lexer<'a> {
    src: &'a str,
    b: &'a [u8],
    pos: usize,
    line_start: usize,
    /// Correction from byte offset to column on this line (tabs, multibyte).
    adj: isize,
    bol: bool,
    magic_hash: bool,
    decimals: bool,
    hex_floats: bool,
    multiline: bool,
    qualified_do: bool,
    recursive: bool,
    arrows: bool,
    record_dot: bool,
    labels: bool,
    implicit: bool,
    /// `1#Word8`
    sized: bool,
    /// `⊸` is an arrow; linearity is not checked.
    linear: bool,
    /// Column of an SCC pragma, and whether it begins a line: the token after it
    /// stands there for the layout.
    scc: Option<(u32, bool)>,
    unboxed: bool,
    lambda_case: bool,
    /// The settings outside of a splice's text.
    around: Option<[bool; 10]>,
    quotes: bool,
    quasi: bool,
    forall: Sym,
    names: &'a mut Interner,
    reserved: &'a Reserved,
    out: Lexed,
}

fn is_ascii_symbol(c: u8) -> bool {
    matches!(c, b'!' | b'#' | b'$' | b'%' | b'&' | b'*' | b'+' | b'.' | b'/' | b'<' | b'='
        | b'>' | b'?' | b'@' | b'\\' | b'^' | b'|' | b'-' | b'~' | b':')
}

fn is_symbol(c: char) -> bool {
    if c.is_ascii() {
        return is_ascii_symbol(c as u8);
    }
    // Unicode symbols and punctuation: the blocks that Haskell sources use.
    matches!(c as u32, 0xa1..=0xa9 | 0xab..=0xac | 0xae..=0xb1 | 0xb4 | 0xb6..=0xb8 | 0xbb | 0xbf
        | 0xd7 | 0xf7 | 0x2010..=0x2027 | 0x2030..=0x205e | 0x20a0..=0x20cf | 0x2100..=0x2101
        | 0x2c2..=0x2c5 | 0x2d2..=0x2df | 0x2e5..=0x2eb | 0x2ed | 0x2ef..=0x2ff | 0x375 | 0x37e | 0x384..=0x385 | 0x387 | 0x1f000..=0x1faff
        | 0x2190..=0x2bff | 0x2e00..=0x2e5d | 0x3001..=0x3003 | 0x3008..=0x3020)
        && !c.is_alphanumeric()
}

fn is_ident_start(c: char) -> bool {
    c == '_' || c.is_alphabetic()
}

fn is_ident_char(c: char) -> bool {
    c == '_' || c == '\'' || c.is_alphanumeric()
}

pub fn lex(src: &str, names: &mut Interner, reserved: &Reserved) -> Lexed {
    lex_with(src, names, reserved, &[])
}

/// With extensions that are on without a pragma.
pub fn lex_with(src: &str, names: &mut Interner, reserved: &Reserved, exts: &[String]) -> Lexed {
    let mut l = Lexer {
        src,
        b: src.as_bytes(),
        pos: 0,
        line_start: 0,
        adj: 0,
        bol: true,
        magic_hash: false,
        decimals: false,
        hex_floats: false,
        multiline: false,
        qualified_do: false,
        recursive: false,
        arrows: false,
        record_dot: false,
        labels: false,
        implicit: false,
        sized: false,
        linear: false,
        scc: None,
        unboxed: false,
        lambda_case: false,
        around: None,
        quotes: false,
        quasi: false,
        forall: names.intern("forall"),
        names,
        reserved,
        out: Lexed::default(),
    };
    l.out.toks.reserve(src.len() / 4 + 1);
    exts.iter().for_each(|e| l.extension(e));
    if l.b.starts_with(b"\xef\xbb\xbf") {
        l.pos = 3;
        l.line_start = 3;
    }
    if l.b[l.pos..].starts_with(b"#!") {
        while l.pos < l.b.len() && l.b[l.pos] != b'\n' {
            l.pos += 1;
        }
    }
    l.run();
    l.out
}

/// `\&` or a gap, which end the indentation of a line.
const NOTHING: u32 = u32::MAX;

/// The text of a string in `"""`: without what its lines are indented by, and without the
/// line breaks right after the opening and before the closing quotes.
fn unindent(text: &[u32], escaped: &[bool]) -> Vec<u32> {
    let all: Vec<(u32, bool)> = text.iter().copied().zip(escaped.iter().copied()).collect();
    // Of each line: how far it is indented, and what follows.
    let mut lines: Vec<(usize, &[(u32, bool)])> = Vec::new();
    for (i, l) in all.split(|c| *c == (10, false)).enumerate() {
        let n = if i == 0 { 0 } else { l.iter().take_while(|c| !c.1).count() };
        let width = l[..n].iter().fold(0, |w, c| if c.0 == 9 { w / 8 * 8 + 8 } else { w + 1 });
        lines.push((width, &l[n..]));
    }
    let common = lines.iter().skip(1).filter(|l| !l.1.is_empty()).map(|l| l.0).min().unwrap_or(0);
    let mut out = Vec::new();
    for (i, (width, rest)) in lines.iter().enumerate() {
        if i > 0 {
            out.push(10);
        }
        if !rest.is_empty() {
            let cut = if i > 0 { common } else { 0 };
            out.extend(std::iter::repeat_n(32, width - cut));
            out.extend(rest.iter().map(|c| c.0).filter(|c| *c != NOTHING));
        }
    }
    let blank = |l: Option<&(usize, &[(u32, bool)])>| lines.len() > 1 && l.is_some_and(|l| l.1.is_empty());
    if blank(lines.last()) {
        out.pop();
    }
    if blank(lines.first()) && !out.is_empty() {
        out.remove(0);
    }
    out
}

impl<'a> Lexer<'a> {
    #[inline]
    fn at(&self, i: usize) -> u8 {
        self.b.get(self.pos + i).copied().unwrap_or(0)
    }
    fn ch(&self) -> Option<char> {
        self.src[self.pos..].chars().next()
    }
    /// Step over one character, keeping line and column facts right.
    fn bump(&mut self) {
        match self.b[self.pos] {
            b'\n' => {
                self.pos += 1;
                self.line_start = self.pos;
                self.adj = 0;
                self.bol = true;
            }
            b'\t' => {
                let col0 = self.col() as isize - 1;
                self.adj += 7 - col0 % 8;
                self.pos += 1;
            }
            c if c < 0x80 => self.pos += 1,
            _ => {
                let n = self.ch().unwrap().len_utf8();
                self.adj -= n as isize - 1;
                self.pos += n;
            }
        }
    }
    #[inline]
    fn col(&self) -> u32 {
        ((self.pos - self.line_start) as isize + self.adj + 1) as u32
    }
    fn err(&mut self, lo: usize, msg: impl Into<String>) {
        let sp = Span::new(lo as u32, self.pos as u32);
        self.out.errors.push(Diag::new(sp, msg));
    }
    #[inline]
    fn push(&mut self, kind: Tok, lo: usize, col: u32, val: u32) {
        let span = Span::new(lo as u32, self.pos as u32);
        let (col, bol) = self.scc.take().map_or((col, self.bol), |(c, b)| (c, self.bol || b));
        self.out.toks.push(Token { kind, bol, col, span, val });
        self.bol = false;
    }
    fn push_lit(&mut self, kind: Tok, lo: usize, col: u32, lit: Lit) {
        let val = self.out.lits.len() as u32;
        let boxed = matches!(kind, Tok::Int | Tok::Frac | Tok::Char | Tok::Str);
        let lit = if boxed { lit } else { Lit::Prim(kind, Box::new(lit)) };
        self.out.lits.push(lit);
        self.push(kind, lo, col, val);
    }

    fn run(&mut self) {
        while self.pos < self.b.len() {
            let lo = self.pos;
            let c = self.b[lo];
            match c {
                b' ' | b'\r' | 0x0c | 0x0b => self.pos += 1,
                b'\n' | b'\t' => self.bump(),
                b'a'..=b'z' | b'A'..=b'Z' | b'_' => self.name(),
                b'0'..=b'9' => self.number(),
                b'"' => self.string(),
                b'\'' => self.char_lit(),
                b'{' if self.at(1) == b'-' => self.block_comment(),
                b'-' if self.line_comment() => {}
                b'-' if self.negative_prim() => {}
                b'(' if self.unboxed && self.at(1) == b'#' && (self.at(2) == b'#' || !is_ascii_symbol(self.at(2)) && self.at(2) != b')') => {
                    self.special(Tok::LUnboxed);
                    self.pos += 1;
                    self.out.toks.last_mut().unwrap().span.hi += 1;
                }
                b'#' if self.unboxed && self.at(1) == b')' => {
                    self.special(Tok::RUnboxed);
                    self.pos += 1;
                    self.out.toks.last_mut().unwrap().span.hi += 1;
                }
                b'.' if self.record_dot && self.named(Tok::Proj) => {}
                b'#' if self.labels && (!self.glued() || self.out.toks.last().is_some_and(|t| t.kind == Tok::Label && t.span.hi as usize == lo)) && self.named(Tok::Label) => {}
                b'?' if self.implicit && self.named(Tok::IParam) => {}
                b'(' => self.special(Tok::LParen),
                b')' => self.special(Tok::RParen),
                b'[' if (self.quotes || self.quasi) && self.open_quote() => {}
                b'|' if self.quotes && self.close_quote() => {}
                b'$' if self.quotes && self.splice() => {}
                b'[' => self.special(Tok::LBracket),
                b']' => self.special(Tok::RBracket),
                b'{' => self.special(Tok::LBrace),
                b'}' => self.special(Tok::RBrace),
                b',' => self.special(Tok::Comma),
                b';' => self.special(Tok::Semi),
                b'`' => self.special(Tok::Backquote),
                c if is_ascii_symbol(c) => self.operator(None, lo, self.col()),
                _ => {
                    let c = self.ch().unwrap();
                    if is_ident_start(c) {
                        self.name()
                    } else if is_symbol(c) {
                        self.operator(None, lo, self.col())
                    } else if c.is_whitespace() {
                        self.bump()
                    } else {
                        self.bump();
                        self.err(lo, format!("lexical error at character {c:?}"));
                    }
                }
            }
        }
        // End of file sits at column 0, which closes every implicit block.
        self.bol = true;
        self.push(Tok::Eof, self.pos, 0, 0);
    }

    /// Whether something ends just before.
    fn glued(&self) -> bool {
        self.pos > 0 && (self.b[self.pos - 1].is_ascii_alphanumeric() || self.b[self.pos - 1] >= 0x80 || b"_')]}\"".contains(&self.b[self.pos - 1]))
    }
    /// `.name` or `#name` as one token. An operator in front makes it part of that.
    fn named(&mut self, t: Tok) -> bool {
        let (lo, col) = (self.pos, self.col());
        let first = self.src[lo + 1..].chars().next();
        let label = t == Tok::Label;
        if lo > 0 && is_ascii_symbol(self.b[lo - 1]) {
            return false;
        }
        if label && first == Some('"') {
            self.pos += 1;
            let hash = std::mem::take(&mut self.magic_hash);
            self.string();
            self.magic_hash = hash;
            let s = self.out.toks.last_mut().unwrap();
            (s.kind, s.span.lo, s.col) = (Tok::Label, lo as u32, col);
            return true;
        }
        let starts = |c: char| is_ident_start(c) && (label || !c.is_uppercase()) || label && (c.is_ascii_digit() || c == '\'');
        if !first.is_some_and(starts) {
            return false;
        }
        let hash = self.magic_hash;
        self.magic_hash &= !label;
        let end = self.ident_end(lo + 1);
        self.magic_hash = hash;
        self.seek(end);
        let lit = Lit::Str(self.src[lo + 1..end].chars().map(|c| c as u32).collect());
        let val = self.out.lits.len() as u32;
        self.out.lits.push(lit);
        self.push(t, lo, col, val);
        true
    }

    fn special(&mut self, t: Tok) {
        let (lo, col) = (self.pos, self.col());
        self.pos += 1;
        self.push(t, lo, col, 0);
    }

    fn open_quote(&mut self) -> bool {
        let (lo, col, bol) = (self.pos, self.col(), self.bol);
        let end = self.src[lo + 1..].find(|c: char| !is_ident_char(c) && c != '.').map_or(lo + 1, |i| lo + 1 + i);
        if self.b.get(end) != Some(&b'|') {
            return false;
        }
        let name = &self.src[lo + 1..end];
        if self.quotes {
            let twice = self.b.get(end + 1) == Some(&b'|') && self.b.get(end + 2) != Some(&b']');
            let q = match name {
                "" | "e" if twice => Quote::Typed,
                "" | "e" => Quote::Exp,
                "p" => Quote::Pat,
                "t" => Quote::Type,
                "d" => Quote::Decls,
                _ => return self.quasi && self.quasi_quote(lo, col, bol, end),
            };
            self.pos = end + if q == Quote::Typed { 2 } else { 1 };
            self.push(Tok::Open, lo, col, q as u32);
            return true;
        }
        self.quasi && self.quasi_quote(lo, col, bol, end)
    }
    fn quasi_quote(&mut self, lo: usize, col: u32, bol: bool, end: usize) -> bool {
        let name = &self.src[lo + 1..end];
        let last = name.rfind('.').map_or(0, |i| i + 1);
        if !name[last..].starts_with(|c: char| c == '_' || c.is_lowercase()) {
            return false;
        }
        let Some(len) = self.src[end + 1..].find("|]") else {
            self.err(lo, "unterminated quasi-quotation");
            return false;
        };
        let q = self.names.intern(&name[..last.saturating_sub(1)]);
        let n = self.names.intern(&name[last..]);
        let text = &self.src[end + 1..end + 1 + len];
        self.out.lits.push(Lit::Str(text.chars().filter(|c| *c != '\r').map(|c| c as u32).collect()));
        self.out.quasi.push((q, n, self.out.lits.len() as u32 - 1));
        while self.pos < end + len + 3 {
            self.bump();
        }
        self.bol = bol;
        self.push(Tok::Quasi, lo, col, self.out.quasi.len() as u32 - 1);
        true
    }
    fn close_quote(&mut self) -> bool {
        let n = match (self.at(1), self.at(2)) {
            (b']', _) => 2,
            (b'|', b']') => 3,
            _ => return false,
        };
        let (lo, col) = (self.pos, self.col());
        self.pos += n;
        self.push(Tok::Close, lo, col, (n == 3) as u32);
        true
    }
    fn splice(&mut self) -> bool {
        let (lo, col) = (self.pos, self.col());
        let n = 1 + (self.at(1) == b'$') as usize;
        let before = self.src[..lo].chars().next_back().unwrap_or(' ');
        let tight = is_ident_char(before) || is_symbol(before) || matches!(before, ')' | ']' | '}' | '"');
        let next = self.src[lo + n..].chars().next().unwrap_or(' ');
        let opened = self.out.toks.last().is_some_and(|t| t.kind == Tok::Open && t.span.hi as usize == lo);
        if tight && !opened || !(next == '(' || next == '_' || next.is_alphabetic()) {
            return false;
        }
        self.pos += n;
        self.push(Tok::Splice, lo, col, n as u32 - 1);
        true
    }

    /// Consumes `--` comments; false when the dashes start an operator.
    fn line_comment(&mut self) -> bool {
        let mut i = self.pos;
        while self.b.get(i) == Some(&b'-') {
            i += 1;
        }
        if i - self.pos < 2 || self.src[i..].chars().next().is_some_and(is_symbol) {
            return false;
        }
        while i < self.b.len() && self.b[i] != b'\n' {
            i += 1;
        }
        self.pos = i;
        true
    }

    fn block_comment(&mut self) {
        let lo = self.pos;
        if self.b[lo..].starts_with(b"{-#SPLICE") {
            return self.splice_mark();
        }
        if self.b[lo..].starts_with(b"{-#") {
            self.pragma();
            if self.scc.is_none() && self.src[lo + 3..].trim_start().get(..4).is_some_and(|w| w.eq_ignore_ascii_case("scc ")) {
                self.scc = Some((self.col(), self.bol));
            }
        }
        let (bol, col) = (self.bol, self.col());
        let mut depth = 0;
        while self.pos < self.b.len() {
            match (self.at(0), self.at(1)) {
                (b'{', b'-') => {
                    depth += 1;
                    self.pos += 2;
                }
                (b'-', b'}') => {
                    depth -= 1;
                    self.pos += 2;
                    if depth == 0 {
                        // A token after a comment on the same line is still the
                        // first token of that line.
                        self.bol |= bol;
                        // `{-# NOINLINE x #-}; x = ..` begins a declaration with the pragma.
                        if bol && self.b[lo..].starts_with(b"{-#") && self.src[self.pos..].trim_start_matches(' ').starts_with(';') {
                            self.scc = Some((col, true));
                        }
                        return;
                    }
                }
                _ => self.bump(),
            }
        }
        self.err(lo, "unterminated `{-'");
    }

    /// The compiler puts the text of a splice between `{-#SPLICE#-}` and `{-#SPLICED n#-}`.
    /// That text may use all syntax, and behind it things have the columns that they had.
    fn splice_mark(&mut self) {
        let text = &self.src[self.pos..];
        let len = text.find("#-}").map_or(text.len(), |i| i + 3);
        let column = text[..len].strip_prefix("{-#SPLICED ").and_then(|t| t.trim_end_matches("#-}").trim().parse::<isize>().ok());
        match column {
            None => {
                self.around = Some([self.magic_hash, self.unboxed, self.lambda_case, self.recursive, self.quotes, self.quasi, self.record_dot, self.labels, self.decimals, self.qualified_do]);
                self.qualified_do = true;
                (self.magic_hash, self.unboxed, self.lambda_case, self.recursive) = (true, true, true, true);
                (self.quotes, self.quasi, self.record_dot, self.labels, self.decimals) = (false, false, false, false, false);
                let col = self.col();
                self.pos += len;
                self.adj -= (self.col() - col) as isize;
            }
            Some(c) => {
                if let Some(a) = self.around.take() {
                    [self.magic_hash, self.unboxed, self.lambda_case, self.recursive, self.quotes, self.quasi, self.record_dot, self.labels, self.decimals, self.qualified_do] = a;
                }
                self.pos += len;
                self.line_start = self.pos;
                self.adj = c - 1;
            }
        }
    }

    /// Records names from LANGUAGE and INLINE. The text is then skipped as a comment.
    fn pragma(&mut self) {
        let body = &self.src[self.pos + 3..];
        let Some(end) = body.find("#-}") else { return };
        let after = &body[end + 3..];
        let body = body[..end].trim();
        let split = body.find(char::is_whitespace).unwrap_or(body.len());
        if body[..split].eq_ignore_ascii_case("language") {
            for e in body[split..].split(',').map(str::trim).filter(|e| !e.is_empty()) {
                self.extension(e);
            }
        } else if body[..split].to_ascii_lowercase().starts_with("options") {
            body[split..].split_whitespace().filter_map(|w| w.strip_prefix("-X")).for_each(|e| self.extension(e));
        } else if body.eq_ignore_ascii_case("unpack") {
            self.out.unpack.push((self.src.len() - after.trim_start().len()) as u32);
        } else if body[..split].eq_ignore_ascii_case("inline") {
            // `INLINE CONLIKE [~1] f`
            let mut rest = body[split..].trim_start();
            rest = rest.strip_prefix("CONLIKE").unwrap_or(rest).trim_start();
            if rest.starts_with('[') {
                rest = rest.find(']').map_or("", |i| &rest[i + 1..]);
            }
            for f in rest.split(',') {
                let f = f.trim().trim_start_matches('(').trim_end_matches(')').trim();
                if !f.is_empty() {
                    let s = self.names.intern(f);
                    self.out.inline.push((s, self.pos as u32));
                }
            }
        }
    }
    fn extension(&mut self, e: &str) {
        match e {
            "MagicHash" => self.magic_hash = true,
            "UnboxedTuples" | "UnboxedSums" => self.unboxed = true,
            "TemplateHaskell" | "TemplateHaskellQuotes" => self.quotes = true,
            "QuasiQuotes" => self.quasi = true,
            "OverloadedRecordDot" => self.record_dot = true,
            "OverloadedLabels" => self.labels = true,
            "ImplicitParams" => self.implicit = true,
            "ExtendedLiterals" => (self.magic_hash, self.sized) = (true, true),
            "RecursiveDo" | "DoRec" => self.recursive = true,
            "Arrows" => self.arrows = true,
            "LinearTypes" => self.linear = true,
            "NumDecimals" => self.decimals = true,
            "HexFloatLiterals" => self.hex_floats = true,
            "MultilineStrings" => self.multiline = true,
            "QualifiedDo" => self.qualified_do = true,
            "LambdaCase" | "GHC2024" => self.lambda_case = true,
            _ => {}
        }
        let s = self.names.intern(e);
        self.out.exts.push(s);
    }

    /// End offset of the identifier that starts at `i`.
    fn ident_end(&self, mut i: usize) -> usize {
        loop {
            match self.b.get(i) {
                Some(c) if c.is_ascii_alphanumeric() || *c == b'_' || *c == b'\'' => i += 1,
                Some(c) if *c >= 0x80 => {
                    let c = self.src[i..].chars().next().unwrap();
                    if !is_ident_char(c) {
                        break;
                    }
                    i += c.len_utf8();
                }
                _ => break,
            }
        }
        if self.magic_hash {
            while self.b.get(i) == Some(&b'#') {
                i += 1;
            }
        }
        i
    }
    fn seek(&mut self, end: usize) {
        while self.pos < end {
            if self.b[self.pos] < 0x80 {
                self.pos += 1;
            } else {
                self.bump();
            }
        }
    }

    fn name(&mut self) {
        let (lo, col) = (self.pos, self.col());
        let mut start = lo;
        loop {
            let end = self.ident_end(start);
            let text = &self.src[start..end];
            let upper = text.chars().next().unwrap().is_uppercase();
            if !upper {
                let sym = self.names.intern(text);
                let word = self.reserved.words.get(&sym).copied();
                if start == lo {
                    if self.lambda_case && text == "cases" && lo > 0 && self.b[lo - 1] == b'\\' && self.out.toks.last().is_some_and(|t| t.kind == Tok::Backslash) {
                        self.seek(end);
                        return self.push(Tok::Cases, lo, col, 0);
                    }
                    self.seek(end);
                    // `mdo` and `rec` are kinds of `do`.
                    let sort = if text == "mdo" { 1 } else { u32::from(text == "rec") * 2 };
                    if self.recursive && sort > 0 || self.arrows && sort == 2 {
                        return self.push(Tok::Do, lo, col, sort);
                    }
                    return match word {
                        Some(k) => self.push(k, lo, col, 0),
                        None => self.push(Tok::VarId, lo, col, sym.0),
                    };
                }
                if self.qualified_do && (text == "do" || text == "mdo" && self.recursive) {
                    let q = self.names.intern(&self.src[lo..start - 1]);
                    self.seek(end);
                    self.out.quals.push((q, sym));
                    return self.push(Tok::Do, lo, col, (self.out.quals.len() as u32) << 2 | u32::from(text == "mdo"));
                }
                if word.is_some() {
                    // `M.where` is the constructor `M`, then `.`, then `where`.
                    return self.finish_con(lo, col, start - 1);
                }
                return self.finish_qual(Tok::QVarId, lo, col, start, end);
            }
            if self.b.get(end) != Some(&b'.') {
                return self.finish_con(lo, col, end);
            }
            match self.src[end + 1..].chars().next() {
                Some(c) if is_ident_start(c) => start = end + 1,
                Some(c) if is_symbol(c) => {
                    self.seek(end + 1);
                    let q = self.names.intern(&self.src[lo..end]);
                    return self.operator(Some((q, end)), lo, col);
                }
                _ => return self.finish_con(lo, col, end),
            }
        }
    }
    fn finish_con(&mut self, lo: usize, col: u32, end: usize) {
        match self.src[lo..end].rfind('.') {
            None => {
                self.seek(end);
                let s = self.names.intern(&self.src[lo..end]);
                self.push(Tok::ConId, lo, col, s.0);
            }
            Some(d) => self.finish_qual(Tok::QConId, lo, col, lo + d + 1, end),
        }
    }
    fn finish_qual(&mut self, k: Tok, lo: usize, col: u32, start: usize, end: usize) {
        self.seek(end);
        let q = self.names.intern(&self.src[lo..start - 1]);
        let n = self.names.intern(&self.src[start..end]);
        self.out.quals.push((q, n));
        self.push(k, lo, col, self.out.quals.len() as u32 - 1);
    }

    /// `qual` holds the module name and the offset of the dot after it.
    fn operator(&mut self, qual: Option<(Sym, usize)>, lo: usize, col: u32) {
        let start = self.pos;
        while let Some(c) = self.ch() {
            if !is_symbol(c) {
                break;
            }
            self.bump();
        }
        let text = &self.src[start..self.pos];
        if text == "∀" && qual.is_none() {
            return self.push(Tok::VarId, lo, col, self.forall.0);
        }
        let sym = self.names.intern(if text == "⊸" && self.linear { "->" } else { text });
        let word = self.reserved.ops.get(&sym).copied();
        let con = text.starts_with(':');
        match (qual, word) {
            (None, Some(k)) => self.push(k, lo, col, 0),
            (None, None) => {
                self.push(if con { Tok::ConSym } else { Tok::VarSym }, lo, col, sym.0)
            }
            // An operator in most ways, also for `import M (type (~))`.
            (Some((q, _)), Some(Tok::Tilde)) => {
                self.out.quals.push((q, sym));
                self.push(Tok::QVarSym, lo, col, self.out.quals.len() as u32 - 1);
            }
            (Some((_, dot)), Some(_)) => {
                // `M...`-style text that is not a qualified name.
                self.pos = dot;
                self.finish_con(lo, col, dot);
                self.operator(None, dot, col + (dot - lo) as u32);
            }
            (Some((q, _)), None) => {
                self.out.quals.push((q, sym));
                let k = if con { Tok::QConSym } else { Tok::QVarSym };
                self.push(k, lo, col, self.out.quals.len() as u32 - 1);
            }
        }
    }

    /// With MagicHash, `-1#` is one literal.
    fn negative_prim(&mut self) -> bool {
        let (lo, col, bol) = (self.pos, self.col(), self.bol);
        let glued = lo > 0 && (self.b[lo - 1].is_ascii_alphanumeric() || b"_')]}\"#".contains(&self.b[lo - 1]));
        let op = lo > 0 && is_ascii_symbol(self.b[lo - 1]) && self.b[lo - 1] != b'#';
        if !self.magic_hash || glued || op || !self.at(1).is_ascii_digit() {
            return false;
        }
        self.pos += 1;
        self.number();
        let t = self.out.toks.pop().unwrap();
        let lit = self.out.lits.pop().unwrap();
        let Lit::Prim(k, inner) = lit else {
            (self.pos, self.bol) = (lo, bol);
            return false;
        };
        let inner = match *inner {
            Lit::Int(n) => Lit::Int(n.wrapping_neg()),
            Lit::Frac(s) => {
                let s = format!("-{}", self.names.str(s));
                Lit::Frac(self.names.intern(&s))
            }
            other => other,
        };
        self.bol = bol;
        self.push_lit(t.kind, lo, col, inner);
        debug_assert_eq!(k, t.kind);
        true
    }

    fn digits(&mut self, radix: u32) {
        while (self.at(0) as char).is_digit(radix) || self.at(0) == b'_' {
            self.pos += 1;
        }
    }
    fn number(&mut self) {
        let (lo, col) = (self.pos, self.col());
        let radix = match (self.at(0), self.at(1) | 0x20) {
            (b'0', b'x') => 16,
            (b'0', b'o') => 8,
            (b'0', b'b') => 2,
            _ => 10,
        };
        let gap = (2..).take_while(|i| self.at(*i) == b'_').count();
        if radix != 10 && (self.at(2 + gap) as char).is_digit(radix) {
            self.pos += 2;
            self.digits(radix);
            if self.hex_floats && radix == 16 {
                if let Some(text) = self.hex_float(lo + 2) {
                    let s = self.names.intern(&text);
                    return self.finish_frac(lo, col, s);
                }
            }
            let lit = self.int_lit(&self.src[lo + 2..self.pos].replace('_', ""), radix);
            return self.finish_int(lo, col, lit);
        }
        self.digits(10);
        let mut frac = false;
        if self.at(0) == b'.' && self.at(1).is_ascii_digit() {
            frac = true;
            self.pos += 1;
            self.digits(10);
        }
        if self.at(0) | 0x20 == b'e' {
            let sign = matches!(self.at(1), b'+' | b'-') as usize;
            if self.at(1 + sign).is_ascii_digit() {
                frac = true;
                self.pos += 1 + sign;
                self.digits(10);
            }
        }
        let text = self.src[lo..self.pos].replace('_', "");
        if !frac {
            let lit = self.int_lit(&text, 10);
            return self.finish_int(lo, col, lit);
        }
        // `1e3` is an integer with `NumDecimals`.
        if self.decimals {
            let (m, e) = text.split_once(['e', 'E']).unwrap_or((&text, "0"));
            let (a, b) = m.split_once('.').unwrap_or((m, ""));
            let b = b.trim_end_matches('0');
            let e: i64 = e.trim_start_matches('+').parse().unwrap_or(i64::MAX);
            if e >= b.len() as i64 && e < 100_000 {
                let lit = self.int_lit(&format!("{a}{b}{}", "0".repeat(e as usize - b.len())), 10);
                return self.finish_int(lo, col, lit);
            }
        }
        let s = self.names.intern(&text);
        self.finish_frac(lo, col, s);
    }
    fn finish_frac(&mut self, lo: usize, col: u32, s: Sym) {
        let mut kind = Tok::Frac;
        if self.magic_hash && self.at(0) == b'#' {
            kind = if self.at(1) == b'#' { Tok::DoubleHash } else { Tok::FloatHash };
            self.pos += if self.at(1) == b'#' { 2 } else { 1 };
        }
        self.push_lit(kind, lo, col, Lit::Frac(s));
    }
    /// The rest of `0x1.8p-3` after its first digits, in decimal notation.
    fn hex_float(&mut self, lo: usize) -> Option<String> {
        let whole = self.src[lo..self.pos].to_string();
        let (start, mut part) = (self.pos, String::new());
        if self.at(0) == b'.' && self.at(1).is_ascii_hexdigit() {
            self.pos += 1;
            self.digits(16);
            part = self.src[start + 1..self.pos].replace('_', "");
        }
        let mut exp = 0i64;
        let mut e = 0;
        while self.at(e) == b'_' {
            e += 1;
        }
        let sign = matches!(self.at(e + 1), b'+' | b'-') as usize;
        if self.at(e) | 0x20 == b'p' && self.at(e + 1 + sign).is_ascii_digit() {
            let minus = self.at(e + 1) == b'-';
            self.pos += e + 1 + sign;
            let from = self.pos;
            self.digits(10);
            exp = self.src[from..self.pos].replace('_', "").parse().unwrap_or(i64::MAX);
            exp = if minus { -exp } else { exp };
        } else if part.is_empty() {
            self.pos = start;
            return None;
        }
        let exp = exp.saturating_sub(4 * part.len() as i64);
        if exp.abs() > 20_000 {
            self.err(lo, "the exponent of this number is too large");
            return Some("0.0".into());
        }
        // Decimal digits, the last one first. A half is five tenths.
        let mut d: Vec<u8> = vec![0];
        let mut step = |by: u32, add: u32| {
            let mut carry = add;
            for x in d.iter_mut() {
                let v = *x as u32 * by + carry;
                (*x, carry) = ((v % 10) as u8, v / 10);
            }
            while carry > 0 {
                d.push((carry % 10) as u8);
                carry /= 10;
            }
        };
        whole.chars().chain(part.chars()).filter_map(|c| c.to_digit(16)).for_each(|c| step(16, c));
        (0..exp.abs()).for_each(|_| step(if exp < 0 { 5 } else { 2 }, 0));
        let digits: String = d.iter().rev().map(|x| (b'0' + x) as char).collect();
        Some(format!("{digits}.0e{}", exp.min(0)))
    }
    fn finish_int(&mut self, lo: usize, col: u32, lit: Lit) {
        let mut kind = Tok::Int;
        let sized = if self.sized && self.at(0) == b'#' { sized(&self.src[self.pos + 1..]) } else { None };
        if let Some((k, n)) = sized {
            // These types are all held in 64 bits.
            (kind, self.pos) = (k, self.pos + 1 + n);
        } else if self.magic_hash && self.at(0) == b'#' {
            kind = if self.at(1) == b'#' { Tok::WordHash } else { Tok::IntHash };
            self.pos += if self.at(1) == b'#' { 2 } else { 1 };
        }
        self.push_lit(kind, lo, col, lit);
    }
    fn int_lit(&mut self, digits: &str, radix: u32) -> Lit {
        if let Ok(n) = u64::from_str_radix(digits, radix) {
            return Lit::Int(n);
        }
        // Little-endian base 2^32 limbs.
        let mut limbs: Vec<u32> = Vec::new();
        for d in digits.chars() {
            let mut carry = d.to_digit(radix).unwrap() as u64;
            for l in limbs.iter_mut() {
                let v = *l as u64 * radix as u64 + carry;
                *l = v as u32;
                carry = v >> 32;
            }
            if carry > 0 {
                limbs.push(carry as u32);
            }
        }
        let mut hex = String::new();
        for (i, l) in limbs.iter().rev().enumerate() {
            hex += &if i == 0 { format!("{l:x}") } else { format!("{l:08x}") };
        }
        Lit::BigInt(self.names.intern(&hex))
    }

    fn char_lit(&mut self) {
        let (lo, col) = (self.pos, self.col());
        self.pos += 1;
        // Not a character: `'X`, `'[a, b]`, `''T`, `a ': b`.
        let next = self.ch().unwrap_or(' ');
        let closed = self.src[self.pos + next.len_utf8().min(self.b.len() - self.pos)..].starts_with('\'');
        let second = next.is_whitespace() && self.out.toks.last().is_some_and(|t| t.kind == Tok::Tick && t.span.hi as usize == lo);
        if !closed && (second || is_ident_start(next) || matches!(next, '[' | '(' | ':' | '\'' | '`')) {
            return self.push(Tok::Tick, lo, col, 0);
        }
        let c = match self.at(0) {
            b'\\' => self.escape(),
            b'\'' | b'\n' | 0 => None,
            _ => {
                let c = self.ch().unwrap() as u32;
                self.bump();
                Some(c)
            }
        };
        let Some(c) = c.filter(|_| self.at(0) == b'\'') else {
            self.err(lo, "lexical error in character literal");
            return self.push_lit(Tok::Char, lo, col, Lit::Char(0));
        };
        self.pos += 1;
        let mut kind = Tok::Char;
        if self.magic_hash && self.at(0) == b'#' {
            kind = Tok::CharHash;
            self.pos += 1;
        }
        self.push_lit(kind, lo, col, Lit::Char(c));
    }

    fn string(&mut self) {
        let (lo, col, bol) = (self.pos, self.col(), self.bol);
        let long = self.multiline && self.b[lo..].starts_with(b"\"\"\"");
        self.pos += if long { 3 } else { 1 };
        let mut out = Vec::new();
        // Which characters come from escapes, in a string of several lines.
        let mut escaped = Vec::new();
        loop {
            escaped.resize(out.len(), true);
            match self.at(0) {
                b'"' if long && !self.b[self.pos..].starts_with(b"\"\"\"") => {
                    out.push(b'"' as u32);
                    self.pos += 1;
                }
                b'"' => break,
                b'\n' if long => {
                    out.push(10);
                    escaped.push(false);
                    self.bump();
                }
                b' ' | b'\t' if long => {
                    out.push(self.at(0) as u32);
                    escaped.push(false);
                    self.bump();
                }
                b'\r' if long => self.pos += 1,
                b'\n' | 0 => {
                    self.err(lo, "unterminated string literal");
                    self.bol = bol;
                    return self.push_lit(Tok::Str, lo, col, Lit::Str(out.into()));
                }
                b'\\' if self.at(1) == b'&' => {
                    self.pos += 2;
                    if long {
                        out.push(NOTHING);
                    }
                }
                b'\\' if self.at(1).is_ascii_whitespace() => {
                    self.pos += 1;
                    while self.at(0).is_ascii_whitespace() {
                        self.bump();
                    }
                    if self.at(0) != b'\\' {
                        return self.err(lo, "lexical error in string gap");
                    }
                    self.pos += 1;
                    if long {
                        out.push(NOTHING);
                    }
                }
                b'\\' => {
                    let after = self.pos + 1;
                    match self.escape() {
                        Some(c) => out.push(c),
                        None => {
                            self.err(self.pos, "lexical error in string escape");
                            if self.pos == after && !matches!(self.at(0), b'\n' | 0) {
                                self.bump();
                            }
                        }
                    }
                }
                _ => {
                    out.push(self.ch().unwrap() as u32);
                    self.bump();
                }
            }
        }
        self.pos += if long { 3 } else { 1 };
        if long {
            out = unindent(&out, &escaped);
        }
        // A gap may have crossed lines; the token still starts where it did.
        self.bol = bol;
        let mut kind = Tok::Str;
        if self.magic_hash && self.at(0) == b'#' {
            kind = Tok::StrHash;
            self.pos += 1;
        }
        self.push_lit(kind, lo, col, Lit::Str(out.into()));
    }

    /// At a backslash. Consumes the escape and returns its code point.
    fn escape(&mut self) -> Option<u32> {
        self.pos += 1;
        let c = self.at(0);
        let simple = match c {
            b'a' => 7,
            b'b' => 8,
            b'f' => 12,
            b'n' => 10,
            b'r' => 13,
            b't' => 9,
            b'v' => 11,
            b'\\' | b'"' | b'\'' => c as u32,
            _ => u32::MAX,
        };
        if simple != u32::MAX {
            self.pos += 1;
            return Some(simple);
        }
        if c == b'^' {
            let d = self.at(1);
            self.pos += 1;
            return (b'@'..=b'_').contains(&d).then(|| {
                self.pos += 1;
                (d - b'@') as u32
            });
        }
        let radix = match c {
            b'0'..=b'9' => 10,
            b'o' | b'O' => 8,
            b'x' | b'X' => 16,
            _ => 0,
        };
        if radix > 0 {
            if radix != 10 {
                self.pos += 1;
            }
            let start = self.pos;
            let mut n: u32 = 0;
            while let Some(d) = (self.at(0) as char).to_digit(radix) {
                n = n.saturating_mul(radix).saturating_add(d);
                self.pos += 1;
            }
            return (self.pos > start && n <= 0x10_ffff).then_some(n);
        }
        // Longest match, so that SOH wins over SO.
        let rest = &self.b[self.pos..];
        let best = ASCII_ESC
            .iter()
            .filter(|(s, _)| rest.starts_with(s.as_bytes()))
            .max_by_key(|(s, _)| s.len())?;
        self.pos += best.0.len();
        Some(best.1)
    }
}

impl Lexed {
    pub fn text(&self, t: &Token, names: &Interner) -> String {
        use Tok::*;
        match t.kind {
            VarId | ConId | VarSym | ConSym => names.str(Sym(t.val)).to_string(),
            QVarId | QConId | QVarSym | QConSym => {
                let (q, n) = self.quals[t.val as usize];
                format!("{}.{}", names.str(q), names.str(n))
            }
            Int | Frac | Char | Str | IntHash | WordHash | DoubleHash | FloatHash | CharHash
            | StrHash => crate::dump::lit_text(&self.lits[t.val as usize], names),
            _ => String::new(),
        }
    }

    /// One token per line: `line:col Kind text`.
    pub fn dump(&self, src: &str, names: &Interner) -> String {
        let mut out = String::new();
        let (mut line, mut at) = (1, 0);
        for t in &self.toks {
            let lo = t.span.lo as usize;
            line += src.as_bytes()[at..lo].iter().filter(|b| **b == b'\n').count();
            at = lo;
            let mark = if t.bol { '>' } else { ' ' };
            let row = format!("{mark}{line}:{} {:?} {}", t.col, t.kind, self.text(t, names));
            out += row.trim_end();
            out.push('\n');
        }
        out
    }
}

crate::save_enum! { Lit { 0 Int(a), 1 BigInt(a), 2 Frac(a), 3 Char(a), 4 Str(a), 5 Prim(a, b) } }

/// The type after `#` in a literal such as `1#Word8`, and its length.
fn sized(src: &str) -> Option<(Tok, usize)> {
    let word: usize = src.bytes().take_while(|b| b.is_ascii_alphanumeric()).count();
    let (kind, bits) = match src[..word].strip_prefix("Word") {
        Some(r) => (Tok::WordHash, r),
        None => (Tok::IntHash, src[..word].strip_prefix("Int")?),
    };
    ["", "8", "16", "32", "64"].contains(&bits).then_some((kind, word))
}
