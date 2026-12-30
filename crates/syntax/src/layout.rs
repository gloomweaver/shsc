//! Layout algorithm (Haskell 2010 report, section 10.3).
//!
//! `Layout` hands out tokens one at a time and inserts virtual braces and
//! semicolons from indentation alone. The report's `parse-error(t)` rule needs
//! to know what the grammar allows, so the consumer calls `close_implicit` when
//! the current token cannot continue an implicit block. The parser does that
//! from its block rule. `standalone` does it by matching brackets and keywords,
//! which lets this pass be dumped and tested without a parser.
use crate::intern::Interner;
use crate::lexer::{Lexed, Tok, Token};
use crate::span::Span;

#[derive(Clone)]
pub struct Layout<'a> {
    toks: &'a [Token],
    /// Index of the raw token after `cur`.
    next: usize,
    pub cur: Token,
    /// Indentation of each open block; 0 is an explicit one.
    ctx: Vec<u32>,
    /// The last token opened a block, so the next one sets its indentation.
    open: bool,
    /// An empty block was opened and has to be closed at once.
    close: bool,
    /// Indentation of `toks[next]` still has to be compared.
    fresh: bool,
    /// With `NondecreasingIndentation` a `do` block may start in the column of the
    /// block around it.
    pub loose: bool,
    /// When wanted: each virtual token with the raw token it came before.
    pub trace: Option<Vec<(u32, Tok)>>,
}

impl<'a> Layout<'a> {
    pub fn new(toks: &'a [Token]) -> Layout<'a> {
        let first = toks[0].kind;
        let dummy = Token { kind: Tok::Eof, bol: false, col: 0, span: Span::default(), val: 0 };
        let mut l = Layout {
            toks,
            next: 0,
            cur: dummy,
            ctx: Vec::new(),
            open: !matches!(first, Tok::Module | Tok::LBrace),
            close: false,
            fresh: true,
            loose: false,
            trace: None,
        };
        l.fill();
        l
    }

    fn top(&self) -> u32 {
        self.ctx.last().copied().unwrap_or(0)
    }
    pub fn in_implicit(&self) -> bool {
        self.top() > 0
    }

    fn virt(&mut self, kind: Tok) {
        let t = self.toks[self.next];
        let span = Span::new(t.span.lo, t.span.lo);
        self.cur = Token { kind, bol: false, col: t.col, span, val: 0 };
        if let Some(t) = &mut self.trace {
            t.push((self.next as u32, kind));
        }
    }

    /// Move past `cur`. Its effect on the block stack happens here and not when
    /// it was first seen, so `close_implicit` can still act before it.
    pub fn advance(&mut self) {
        match self.cur.kind {
            Tok::LBrace => self.ctx.push(0),
            Tok::RBrace => {
                self.ctx.pop();
            }
            Tok::Open if self.cur.val == crate::ast::Quote::Decls as u32 => self.open = true,
            Tok::Let | Tok::Where | Tok::Do | Tok::Of | Tok::Cases => self.open = true,
            // `\case` opens a block of alternatives.
            Tok::Case if self.next >= 2 => {
                self.open = self.toks[self.next - 2].kind == Tok::Backslash
            }
            _ => {}
        }
        self.fill();
    }

    fn fill(&mut self) {
        let t = self.toks[self.next];
        if self.open {
            self.open = false;
            if t.kind != Tok::LBrace {
                self.virt(Tok::VLBrace);
                let same = self.loose && t.col == self.top() && self.next > 0 && self.toks[self.next - 1].kind == Tok::Do;
                if t.col > self.top() || same {
                    self.ctx.push(t.col);
                    self.fresh = false;
                } else {
                    self.close = true;
                }
                return;
            }
        }
        if self.close {
            self.close = false;
            self.fresh = true;
            return self.virt(Tok::VRBrace);
        }
        if self.fresh && self.in_implicit() {
            if t.col < self.top() {
                self.ctx.pop();
                return self.virt(Tok::VRBrace);
            }
            if t.col == self.top() {
                self.fresh = false;
                return self.virt(Tok::VSemi);
            }
        }
        self.cur = t;
        if t.kind != Tok::Eof {
            self.next += 1;
            self.fresh = self.toks[self.next].bol;
        }
    }

    /// The `parse-error(t)` rule: end the innermost block before `cur`.
    /// Returns false when that block is explicit or there is none.
    pub fn close_implicit(&mut self) -> bool {
        let ok = self.in_implicit();
        if ok {
            self.ctx.pop();
            let real = !matches!(self.cur.kind, Tok::VLBrace | Tok::VRBrace | Tok::VSemi);
            if let Some(t) = &mut self.trace {
                t.push(((self.next - real as usize) as u32, Tok::VRBrace));
            }
        }
        ok
    }

    /// Index of the raw token after `cur`.
    pub fn position(&self) -> usize {
        self.next
    }
    /// Number of open blocks and explicit braces.
    pub fn depth(&self) -> usize {
        self.ctx.len()
    }

    /// Error recovery: forgets what was opened beyond `depth` and skips to the
    /// next item, or the end, of the implicit block that is innermost then.
    pub fn resync(&mut self, depth: usize) {
        self.ctx.truncate(depth);
        (self.open, self.close) = (false, false);
        let top = self.top();
        loop {
            let t = self.toks[self.next];
            if t.kind == Tok::Eof || t.bol && t.col <= top {
                break;
            }
            self.next += 1;
        }
        self.fresh = true;
        self.fill();
    }

    /// Error recovery after a broken module header: continues with the block
    /// after its `where`, or at the next line that starts in the first column.
    pub fn restart(&mut self) {
        self.ctx.clear();
        self.close = false;
        loop {
            let t = self.toks[self.next];
            if t.kind == Tok::Eof || t.bol && t.col == 1 {
                break;
            }
            self.next += 1;
            if t.kind == Tok::Where {
                break;
            }
        }
        self.open = true;
        self.fresh = true;
        self.fill();
    }

    /// The real token after `cur`, ignoring layout.
    pub fn peek_raw(&self) -> Token {
        self.toks[self.next]
    }
    /// Further raw lookahead: `peek_at(0)` is `peek_raw()`.
    pub fn peek_at(&self, n: usize) -> Token {
        self.toks[(self.next + n).min(self.toks.len() - 1)]
    }
}

#[derive(Clone, Copy, PartialEq)]
enum Open {
    Block,
    /// A `let` block, which `in` may close.
    LetBlock,
    Bracket,
    If,
    Case,
    /// From `|` to `=` or `->`: commas here separate guards.
    Guard,
}

/// Layout without a parser. Every closer finds its opener on a stack and closes
/// the implicit blocks in between.
pub fn standalone(lexed: &Lexed) -> Vec<Token> {
    let mut l = Layout::new(&lexed.toks);
    let mut out: Vec<Token> = Vec::with_capacity(lexed.toks.len() * 5 / 4);
    let mut st: Vec<Open> = Vec::new();
    loop {
        let t = l.cur;
        let is_block = |o: &Open| matches!(o, Open::Block | Open::LetBlock);
        let target = match t.kind {
            Tok::RParen | Tok::RBracket | Tok::RBrace => st.iter().rposition(|o| *o == Open::Bracket),
            Tok::Comma => st
                .iter()
                .rposition(|o| matches!(o, Open::Bracket | Open::Guard))
                .filter(|i| st[*i] == Open::Bracket),
            Tok::Then => st.iter().rposition(|o| *o == Open::If),
            Tok::Of => st.iter().rposition(|o| *o == Open::Case),
            Tok::In => st.iter().rposition(|o| *o == Open::LetBlock),
            _ => None,
        };
        if let Some(i) = target {
            // `in` closes its own block; the others stop just above the opener.
            let keep = if t.kind == Tok::In { i } else { i + 1 };
            while st.len() > keep {
                if is_block(&st.pop().unwrap()) && l.close_implicit() {
                    out.push(Token { kind: Tok::VRBrace, val: 0, ..t });
                }
            }
            if matches!(t.kind, Tok::RParen | Tok::RBracket | Tok::RBrace | Tok::Then | Tok::Of) {
                st.pop();
            }
        }
        let prev = out.last().map(|t| t.kind);
        out.push(t);
        match t.kind {
            Tok::Eof => return out,
            Tok::VLBrace => st.push(if prev == Some(Tok::Let) { Open::LetBlock } else { Open::Block }),
            Tok::VRBrace => {
                while st.pop().is_some_and(|o| !is_block(&o)) {}
            }
            Tok::VSemi | Tok::Semi => {
                while st.last() == Some(&Open::Guard) {
                    st.pop();
                }
            }
            Tok::LParen | Tok::LBracket | Tok::LBrace => st.push(Open::Bracket),
            Tok::If => st.push(Open::If),
            Tok::Case if prev != Some(Tok::Backslash) => st.push(Open::Case),
            Tok::Bar => st.push(Open::Guard),
            Tok::Equals | Tok::RArrow if st.last() == Some(&Open::Guard) => {
                st.pop();
            }
            _ => {}
        }
        l.advance();
    }
}

/// Source with the inserted tokens made visible: `{`, `;` and `}` from layout
/// print as `‹{›`, `‹;›` and `‹}›`.
pub fn dump(toks: &[Token], lexed: &Lexed, src: &str, names: &Interner) -> String {
    let mut out = String::new();
    let mut line_open = false;
    let mut pending = String::new();
    for t in toks {
        let s = match t.kind {
            Tok::VLBrace => "‹{›".to_string(),
            Tok::VRBrace => "‹}›".to_string(),
            Tok::VSemi => "‹;›".to_string(),
            Tok::Eof => String::new(),
            _ => {
                let s = lexed.text(t, names);
                let raw = &src[t.span.lo as usize..t.span.hi as usize];
                if s.is_empty() { raw.to_string() } else { s }
            }
        };
        let virt = matches!(t.kind, Tok::VLBrace | Tok::VRBrace | Tok::VSemi);
        if virt {
            pending = if pending.is_empty() { s } else { pending + " " + &s };
            continue;
        }
        if t.bol {
            if line_open {
                out.push('\n');
            }
            out += &" ".repeat(t.col.saturating_sub(1) as usize);
        } else if line_open {
            out.push(' ');
        }
        if !pending.is_empty() {
            out += &std::mem::take(&mut pending);
            out.push(' ');
        }
        out += &s;
        line_open = true;
    }
    let mut out: String = out.lines().map(|l| l.trim_end().to_owned() + "\n").collect();
    if out.ends_with("\n\n") {
        out.pop();
    }
    out
}
