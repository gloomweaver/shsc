//! Recursive-descent parser over the layout stream, producing the flat AST.
//!
//! Patterns and function heads are first parsed as expressions and converted
//! when `<-`, `=` or `|` shows what they are, so there is no backtracking.
//! Operator precedence is left to the renamer, which knows the fixities.
use crate::ast::*;
use crate::intern::{Interner, Sym};
use crate::layout::Layout;
use crate::lexer::{Lexed, Lit, Tok, Token};
use crate::span::{Diag, Span};

#[path = "arrows.rs"]
mod arrows;
#[path = "applicative.rs"]
mod applicative;

type P<T> = Result<T, Box<Diag>>;

/// Names with a special meaning only in some places.
struct Known {
    minus: Sym,
    bang: Sym,
    dot: Sym,
    star: Sym,
    as_: Sym,
    qualified: Sym,
    hiding: Sym,
    forall: Sym,
    family: Sym,
    stock: Sym,
    anyclass: Sym,
    via: Sym,
    foreign_words: [Sym; 8],
    pattern: Sym,
    role: Sym,
    percent: Sym,
    heq: Sym,
    tilde: Sym,
    /// With MonadComprehensions.
    monads: bool,
    /// With LexicalNegation (true) or NegativeLiterals.
    negative: Option<bool>,
    /// `*` is an operator.
    no_star: bool,
    synonyms: bool,
    /// Types may be arguments: RequiredTypeArguments.
    required: bool,
    quotes: bool,
    export: Sym,
    c: Sym,
    /// `proc`, `-<` and `-<<`; those two with `tail` as a qualifier are commands, as
    /// is `rec`.
    arrows: bool,
    applicative: bool,
    proc: Sym,
    tail: Sym,
    tail2: Sym,
    rec: Sym,
}

pub struct Parser<'a> {
    l: Layout<'a>,
    lexed: &'a Lexed,
    names: &'a mut Interner,
    known: Known,
    a: Ast,
    prev_end: u32,
    /// Where the expressions of the right side of the last `p <- e` start.
    rhs_from: usize,
    /// Shared stack for lists under construction.
    scratch: Vec<u32>,
    /// Go on after errors, which are collected in `errors`.
    recover: bool,
    errors: Vec<Diag>,
    /// Open brackets in expressions; only kept for recovery.
    brackets: u32,
    /// Inside of `[d| .. |]`.
    in_quote: bool,
    /// The implicit parameters that a `let` binds, with their variables.
    params: Vec<(Sym, Token)>,
    /// Inside `proc`.
    in_proc: bool,
    /// The last `forall` ended with `->`.
    arrow: bool,
    /// The module in front of the `do` that is being read.
    do_from: Sym,
    /// The qualifier in the last head of a declaration.
    head_qual: Sym,
}

fn put<T>(in_quote: bool, own: &mut Vec<T>, quoted: &mut Vec<T>, x: T) -> u32 {
    let (v, base) = if in_quote { (quoted, QUOTED) } else { (own, 0) };
    v.push(x);
    base + v.len() as u32 - 1
}

/// Parses a whole module. The first syntax error ends the parse.
pub fn parse(lexed: &mut Lexed, names: &mut Interner) -> Result<Ast, Box<Diag>> {
    run(lexed, names, false, false).map(|r| r.0)
}

/// Like `parse`, and also tells where layout put braces and semicolons: each with
/// the index of the token it came before.
pub fn parse_traced(lexed: &mut Lexed, names: &mut Interner) -> Result<(Ast, Vec<(u32, Tok)>), Box<Diag>> {
    run(lexed, names, false, true).map(|r| (r.0, r.2))
}

/// Parses as much as it can of a module with errors, for editors. Missing
/// expressions become `Expr::Bad`; a broken declaration, statement or
/// alternative is left out and the ones around it are kept.
pub fn parse_recover(lexed: &mut Lexed, names: &mut Interner) -> (Ast, Vec<Diag>) {
    match run(lexed, names, true, false) {
        Ok(r) => (r.0, r.1),
        Err(e) => (Ast::default(), vec![*e]),
    }
}

fn run(lexed: &mut Lexed, names: &mut Interner, recover: bool, trace: bool) -> P<(Ast, Vec<Diag>, Vec<(u32, Tok)>)> {
    let mut i = |s: &str| names.intern(s);
    let known = Known {
        minus: i("-"),
        bang: i("!"),
        dot: i("."),
        star: i("*"),
        as_: i("as"),
        qualified: i("qualified"),
        hiding: i("hiding"),
        forall: i("forall"),
        family: i("family"),
        stock: i("stock"),
        anyclass: i("anyclass"),
        via: i("via"),
        foreign_words: ["ccall", "prim", "capi", "safe", "unsafe", "interruptible", "stdcall", "javascript"].map(&mut i),
        pattern: i("pattern"),
        role: i("role"),
        percent: i("%"),
        heq: i("~~"),
        tilde: i("~"),
        monads: false,
        negative: None,
        no_star: false,
        synonyms: false,
        required: false,
        quotes: false,
        export: i("export"),
        c: i("C"),
        arrows: false,
        applicative: false,
        proc: i("proc"),
        tail: i("-<"),
        tail2: i("-<<"),
        rec: i("rec"),
    };
    let mut known = known;
    for e in &lexed.exts {
        known.monads |= names.str(*e) == "MonadComprehensions";
        known.arrows |= names.str(*e) == "Arrows";
        known.applicative |= names.str(*e) == "ApplicativeDo";
        match names.str(*e) {
            "LexicalNegation" => known.negative = Some(true),
            "NegativeLiterals" if known.negative.is_none() => known.negative = Some(false),
            _ => {}
        }
        known.no_star |= names.str(*e) == "NoStarIsType";
        known.required |= names.str(*e) == "RequiredTypeArguments";
        known.synonyms |= names.str(*e) == "PatternSynonyms";
        known.quotes |= matches!(names.str(*e), "TemplateHaskell" | "TemplateHaskellQuotes" | "QuasiQuotes");
    }
    let mut l = Layout::new(&lexed.toks);
    l.loose = lexed.exts.iter().any(|e| names.str(*e) == "NondecreasingIndentation");
    let mut p = Parser {
        l,
        lexed,
        names,
        known,
        a: Ast::default(),
        prev_end: 0,
        rhs_from: 0,
        scratch: Vec::new(),
        recover,
        errors: Vec::new(),
        brackets: 0,
        in_quote: false,
        params: Vec::new(),
        in_proc: false,
        arrow: false,
        do_from: Sym(0),
        head_qual: Sym(0),
    };
    if trace {
        // The first token may have opened the module's block already.
        let first = (p.l.cur.kind == Tok::VLBrace).then_some((0, Tok::VLBrace));
        p.l.trace = Some(first.into_iter().collect());
    }
    if let Err(e) = p.module() {
        if !recover {
            return Err(e);
        }
        p.report(e);
    }
    let trace = p.l.trace.take().unwrap_or_default();
    let (mut a, errors) = (p.a, p.errors);
    a.lits = std::mem::take(&mut lexed.lits);
    a.exts = std::mem::take(&mut lexed.exts);
    a.inline = std::mem::take(&mut lexed.inline);
    a.unpack = std::mem::take(&mut lexed.unpack);
    Ok((a, errors, trace))
}

macro_rules! push_node {
    ($($f:ident $field:ident $node:ident $id:ident;)*) => {
        impl Parser<'_> {$(
            fn $f(&mut self, n: $node, span: Span) -> $id {
                self.a.$field.nodes.push(n);
                self.a.$field.spans.push(span);
                $id(self.a.$field.nodes.len() as u32 - 1)
            }
        )*}
    };
}
push_node! {
    expr expr Expr ExprId;
    pat pat Pat PatId;
    mkty ty Type TypeId;
    decl decl Decl DeclId;
    stmt stmt Stmt StmtId;
    alt alt Alt AltId;
    rhs_node rhs Rhs RhsId;
    field field Field FieldId;
    con con Con ConId;
}

/// What an operand-position token starts, for "can this block item begin here".
fn ends_block(t: Tok) -> bool {
    matches!(t, Tok::Where | Tok::Then | Tok::Else | Tok::Of | Tok::In | Tok::RParen
        | Tok::RBracket | Tok::Comma | Tok::Eof | Tok::RBrace | Tok::RUnboxed | Tok::Close)
}

impl<'a> Parser<'a> {
    // ----- tokens -----

    #[inline]
    fn cur(&self) -> Token {
        self.l.cur
    }
    #[inline]
    fn at(&self, k: Tok) -> bool {
        self.l.cur.kind == k
    }
    fn at_sym(&self, k: Tok, s: Sym) -> bool {
        self.l.cur.kind == k && self.l.cur.val == s.0
    }
    fn at_word(&self, s: Sym) -> bool {
        self.at_sym(Tok::VarId, s)
    }
    fn next(&mut self) -> Token {
        let t = self.l.cur;
        if !matches!(t.kind, Tok::VLBrace | Tok::VRBrace | Tok::VSemi) {
            self.prev_end = t.span.hi;
        }
        self.l.advance();
        t
    }
    fn eat(&mut self, k: Tok) -> bool {
        let yes = self.at(k);
        if yes {
            self.next();
        }
        yes
    }
    fn expect(&mut self, k: Tok, what: &str) -> P<Token> {
        if self.at(k) {
            Ok(self.next())
        } else {
            let e = self.unexpected(what);
            // Words and closing brackets that the text around makes obvious.
            let obvious = matches!(k, Tok::RParen | Tok::RBracket | Tok::RBrace | Tok::Then | Tok::Else | Tok::Of);
            if let (true, true, Err(e)) = (self.recover, obvious, &e) {
                self.report(e.clone());
                return Ok(self.cur());
            }
            e
        }
    }
    /// Notes an error and goes on. Of several at one place the first counts.
    fn report(&mut self, e: Box<Diag>) {
        if self.errors.last().is_none_or(|l| l.span.lo != e.span.lo) {
            self.errors.push(*e);
        }
    }
    fn bad_expr(&mut self) -> ExprId {
        // Covers the gap, so that a cursor in it is inside the expression.
        let span = Span::new(self.prev_end, self.lo().max(self.prev_end));
        self.expr(Expr::Bad, span)
    }
    fn unexpected<T>(&self, want: &str) -> P<T> {
        let t = self.cur();
        let got = match t.kind {
            Tok::Eof => "end of file".to_string(),
            Tok::VSemi | Tok::VRBrace => "end of a block item (possibly wrong indentation)".into(),
            Tok::VLBrace => "start of a block".into(),
            _ => format!("{:?}", t.kind),
        };
        let mut span = t.span;
        if self.recover && matches!(t.kind, Tok::Eof | Tok::VSemi | Tok::VRBrace) {
            // Where something is missing, not where the next item starts.
            span = Span::new(self.prev_end, self.prev_end);
        }
        self.fail(span, format!("parse error: unexpected {got}, expected {want}"))
    }
    fn fail<T>(&self, span: Span, msg: impl Into<String>) -> P<T> {
        Err(Box::new(Diag::new(span, msg)))
    }
    fn since(&self, lo: u32) -> Span {
        Span::new(lo, self.prev_end.max(lo))
    }
    fn lo(&self) -> u32 {
        self.l.cur.span.lo
    }
    /// The current token touches the text before it.
    fn tight_before(&self) -> bool {
        self.prev_end == self.l.cur.span.lo
    }
    fn tight_after(&self) -> bool {
        self.l.peek_raw().span.lo == self.l.cur.span.hi
    }
    /// ` !x`: space before and none after.
    fn prefix_occurrence(&self) -> bool {
        let closed = matches!(self.l.peek_raw().kind, Tok::RParen | Tok::Comma | Tok::RBracket | Tok::RUnboxed | Tok::Close);
        !closed && self.tight_after() && (!self.tight_before() || self.after_open_bracket())
    }
    fn after_open_bracket(&self) -> bool {
        let n = self.l.cur.span.lo;
        // The raw token before `cur`; `peek_at` cannot go back, so search.
        let i = self.lexed.toks.partition_point(|t| t.span.lo < n);
        i > 0 && matches!(self.lexed.toks[i - 1].kind,
            Tok::LParen | Tok::LUnboxed | Tok::LBracket | Tok::Open | Tok::Comma | Tok::Semi | Tok::LBrace | Tok::Backslash)
    }

    fn save<T: Into<u32>>(&mut self, t: T) {
        self.scratch.push(t.into());
    }
    fn mark(&self) -> usize {
        self.scratch.len()
    }
    /// Moves everything pushed since `mark` into `extra`.
    fn list<T>(&mut self, mark: usize) -> List<T> {
        let start = self.a.extra.len() as u32;
        self.a.extra.extend(self.scratch.drain(mark..));
        List::new(start, self.a.extra.len() as u32 - start)
    }
    fn one<T>(&mut self, x: impl Into<u32>) -> List<T> {
        self.a.extra.push(x.into());
        List::new(self.a.extra.len() as u32 - 1, 1)
    }

    /// `{ item ; ... }` with explicit or virtual braces. `item` pushes its nodes
    /// on the scratch stack.
    fn block(&mut self, mut item: impl FnMut(&mut Self) -> P<()>) -> P<()> {
        let explicit = match self.cur().kind {
            Tok::LBrace => true,
            Tok::VLBrace => false,
            _ => return self.unexpected("a block"),
        };
        self.next();
        let depth = self.l.depth();
        let brackets = self.brackets;
        loop {
            while matches!(self.cur().kind, Tok::Semi | Tok::VSemi) {
                self.next();
            }
            let k = self.cur().kind;
            if k == Tok::RBrace && explicit || k == Tok::VRBrace && !explicit {
                self.next();
                return Ok(());
            }
            // Nothing starts with `|`: it goes on with what is outside.
            if !explicit && (ends_block(k) || k == Tok::Bar || self.goes_on(k)) && self.may_close(k, depth) && self.l.close_implicit() {
                return Ok(());
            }
            let (mark, errs, first) = (self.mark(), self.errors.len(), self.l.position());
            let start = (k, self.prev_end, self.l.depth());
            let e = match item(self) {
                Ok(()) => match self.cur().kind {
                    Tok::Semi | Tok::VSemi => continue,
                    Tok::RBrace if explicit => continue,
                    Tok::VRBrace if !explicit => continue,
                    // parse-error(t)
                    k if !explicit && self.may_close(k, depth) && self.l.close_implicit() => return Ok(()),
                    _ => self.unexpected("`;' or the end of the block"),
                },
                Err(e) => {
                    self.scratch.truncate(mark);
                    Err(e)
                }
            };
            if !self.recover || explicit {
                return e;
            }
            // More errors in the same item mostly follow from the first.
            if let (true, Err(e)) = (self.errors.len() == errs, e) {
                self.report(e);
            }
            self.brackets = brackets;
            if self.l.depth() >= depth {
                self.l.resync(depth);
            }
            if start == (self.cur().kind, self.prev_end, self.l.depth()) && first == self.l.position() {
                // Nothing here can be made sense of.
                if k == Tok::Eof {
                    return Ok(());
                }
                self.next();
            }
            for t in &self.lexed.toks[first - 1..self.l.position()] {
                if matches!(t.kind, Tok::VarId | Tok::ConId | Tok::VarSym | Tok::ConSym) {
                    self.a.lost.push(Sym(t.val));
                }
            }
        }
    }
    /// `k` cannot start an item of a block: an operator that has the whole block on
    /// its left, or the `deriving` after constructors.
    fn goes_on(&self, k: Tok) -> bool {
        match k {
            Tok::Backquote | Tok::ConSym | Tok::QVarSym | Tok::QConSym => true,
            Tok::VarSym => self.cur().val != self.known.minus.0 && !self.prefix_occurrence(),
            // Not `deriving instance` in `[d| .. |]`.
            // The next item may be an instance: `deriving Eq instance ..` is two of them.
            Tok::Deriving => {
                let first = self.l.peek_at(0);
                let how = first.kind == Tok::Newtype || first.kind == Tok::VarId;
                let via = first.kind == Tok::VarId && Sym(first.val) == self.known.via;
                self.l.depth() > 1 && !via && first.kind != Tok::Instance && !(how && self.l.peek_at(1).kind == Tok::Instance)
            }
            _ => false,
        }
    }
    /// Whether `k` may end an implicit block. When recovering, a stray token
    /// must not end it, or everything after would be lost.
    fn may_close(&self, k: Tok, depth: usize) -> bool {
        !self.recover || match k {
            Tok::RParen | Tok::RBracket | Tok::RBrace | Tok::RUnboxed => self.brackets > 0,
            Tok::Eof => true,
            _ => depth > 1,
        }
    }

    // ----- names -----

    fn qual(&self, t: Token) -> Name {
        match t.kind {
            Tok::QVarId | Tok::QConId | Tok::QVarSym | Tok::QConSym => {
                let (q, n) = self.lexed.quals[t.val as usize];
                Name { q, n }
            }
            _ => Name::unqual(Sym(t.val)),
        }
    }
    /// `x` or `(+)`.
    fn var(&mut self) -> P<Sym> {
        if self.at(Tok::VarId) {
            return Ok(Sym(self.next().val));
        }
        self.expect(Tok::LParen, "a variable")?;
        if !matches!(self.cur().kind, Tok::VarSym | Tok::Tilde) {
            return self.unexpected("an operator");
        }
        let s = Sym(self.next().val);
        self.expect(Tok::RParen, "`)'")?;
        Ok(s)
    }
    fn con_name(&mut self) -> P<Sym> {
        if self.at(Tok::LParen) && self.l.peek_raw().kind == Tok::ConSym {
            self.next();
            let s = Sym(self.next().val);
            self.expect(Tok::RParen, "`)'")?;
            return Ok(s);
        }
        Ok(Sym(self.expect(Tok::ConId, "a constructor name")?.val))
    }
    fn module_name(&mut self) -> P<Sym> {
        let t = self.cur();
        match t.kind {
            Tok::ConId => Ok(Sym(self.next().val)),
            Tok::QConId => {
                self.next();
                let n = self.qual(t);
                let full = format!("{}.{}", self.names.str(n.q), self.names.str(n.n));
                Ok(self.names.intern(&full))
            }
            _ => self.unexpected("a module name"),
        }
    }
    // ----- module -----

    fn header(&mut self) -> P<()> {
        if self.eat(Tok::Module) {
            self.a.name = self.module_name()?;
            if self.at(Tok::LParen) {
                self.a.exports = Some(self.items()?);
            }
            self.expect(Tok::Where, "`where'")?;
        }
        Ok(())
    }
    fn module(&mut self) -> P<()> {
        match self.header() {
            Err(e) if self.recover => {
                self.report(e);
                self.l.restart();
            }
            r => r?,
        }
        let mark = self.mark();
        let r = self.block(|p| {
            if p.at(Tok::Import) {
                let i = p.import()?;
                p.a.imports.push(i);
                Ok(())
            } else {
                p.top_decl()
            }
        });
        match r {
            Err(e) if self.recover => self.report(e),
            r => r?,
        }
        self.a.decls = self.scratch.drain(mark..).map(DeclId).collect();
        if !self.at(Tok::Eof) && self.errors.is_empty() {
            return self.unexpected("a declaration");
        }
        Ok(())
    }

    fn items(&mut self) -> P<Vec<Item>> {
        let mut out = Vec::new();
        self.items_into(&mut out)?;
        Ok(out)
    }
    fn items_into(&mut self, out: &mut Vec<Item>) -> P<()> {
        self.expect(Tok::LParen, "`('")?;
        loop {
            while self.eat(Tok::Comma) {}
            if self.eat(Tok::RParen) {
                return Ok(());
            }
            let lo = self.lo();
            if self.eat(Tok::Module) {
                let n = Name::unqual(self.module_name()?);
                out.push(Item { name: n, module: true, pattern: false, typ: false, subs: Subs::None, span: self.since(lo) });
            } else {
                let typ = self.eat(Tok::Type);
                let pattern = (self.at_word(self.known.pattern) || self.at(Tok::Data))
                    && matches!(self.l.peek_raw().kind, Tok::ConId | Tok::QConId | Tok::LParen);
                if pattern {
                    self.next();
                }
                let paren = self.eat(Tok::LParen);
                let t = self.next();
                if !matches!(t.kind, Tok::VarId | Tok::ConId | Tok::QVarId | Tok::QConId
                    | Tok::VarSym | Tok::ConSym | Tok::QVarSym | Tok::QConSym | Tok::Tilde)
                {
                    return self.fail(t.span, "parse error in import or export list");
                }
                if paren {
                    self.expect(Tok::RParen, "`)'")?;
                }
                // Equality of types is built in.
                if t.kind == Tok::Tilde || typ && matches!(t.kind, Tok::VarSym | Tok::QVarSym) && self.qual(t).n == self.known.heq || typ && t.kind == Tok::QVarSym && self.qual(t).n == self.known.tilde {
                    if !self.eat(Tok::Comma) {
                        self.expect(Tok::RParen, "`,' or `)'")?;
                        return Ok(());
                    }
                    continue;
                }
                let name = self.qual(t);
                let mut subs = Subs::None;
                if self.eat(Tok::LParen) {
                    let mut all = self.eat(Tok::DotDot);
                    if all && !self.at(Tok::RParen) {
                        self.expect(Tok::Comma, "`,'")?;
                    }
                    if all && self.eat(Tok::RParen) {
                        subs = Subs::All;
                    } else {
                        let m = self.mark();
                        while !self.eat(Tok::RParen) {
                            if !all && self.eat(Tok::DotDot) {
                                all = true;
                                if !self.at(Tok::RParen) {
                                    self.expect(Tok::Comma, "`,'")?;
                                }
                                continue;
                            }
                            self.eat(Tok::Type);
                            if self.at_word(self.known.pattern) && !matches!(self.l.peek_raw().kind, Tok::Comma | Tok::RParen) {
                                self.next();
                            }
                            let s = if matches!(self.cur().kind, Tok::QVarId | Tok::QConId) {
                                let t = self.next();
                                self.qual(t).n
                            } else if self.at(Tok::ConId) || self.l.peek_raw().kind == Tok::ConSym {
                                self.con_name()?
                            } else {
                                self.var()?
                            };
                            self.save(s.0);
                            if !self.at(Tok::RParen) {
                                self.expect(Tok::Comma, "`,'")?;
                            }
                        }
                        let l: List<Sym> = self.list(m);
                        subs = if all { Subs::Both(l.start, l.len) } else { Subs::Some(l.start, l.len) };
                    }
                }
                out.push(Item { name, module: false, pattern, typ, subs, span: self.since(lo) });
            }
            if !self.at(Tok::RParen) {
                self.expect(Tok::Comma, "`,'")?;
            }
        }
    }

    /// The string literal that comes next.
    fn text(&mut self) -> String {
        let t = self.next();
        match self.lexed.lits.get(t.val as usize) {
            Some(Lit::Str(s)) => s.iter().filter_map(|c| char::from_u32(*c)).collect(),
            _ => String::new(),
        }
    }

    fn import(&mut self) -> P<Import> {
        let lo = self.lo();
        self.next();
        let mut qualified = false;
        if self.at_word(self.known.foreign_words[3]) {
            self.next();
        }
        if self.at_word(self.known.qualified) {
            self.next();
            qualified = true;
        }
        let package = if self.at(Tok::Str) { Some(self.text()) } else { None };
        let package = package.filter(|p| !p.is_empty()).map(|p| self.names.intern(&p));
        // `import C "x.h"`; a module called C has no string behind it.
        let first = self.module_name()?;
        let c = first == self.known.c && self.at(Tok::Str);
        let module = if c {
            let at = self.cur().span;
            let text = self.text();
            if text.is_empty() {
                return self.fail(at, "name a header, as in `import C \"math.h\" as M'");
            }
            self.names.intern(&text)
        } else {
            first
        };
        if self.at_word(self.known.qualified) {
            self.next();
            qualified = true;
        }
        let mut alias = None;
        if self.at_word(self.known.as_) {
            self.next();
            alias = Some(self.module_name()?);
        }
        let hiding = self.at_word(self.known.hiding);
        if hiding {
            self.next();
        }
        let mut items = None;
        if self.at(Tok::LParen) {
            let mut l = Vec::new();
            let mark = self.mark();
            match self.items_into(&mut l) {
                Err(e) if self.recover => {
                    // Else what was read so far would count as declarations.
                    self.scratch.truncate(mark);
                    self.report(e);
                }
                r => r?,
            }
            items = Some(l);
        }
        if c {
            // Headers have names like `exp', so they stay behind the alias.
            qualified |= alias.is_some() && (items.is_none() || hiding);
            if alias.is_none() {
                let stem = self.names.str(module).rsplit('/').next().unwrap().split('.').next().unwrap();
                let mut cs = stem.chars().map(|c| if c.is_ascii_alphanumeric() { c } else { '_' });
                let first = cs.next().map(|c| c.to_ascii_uppercase());
                let name: String = first.into_iter().chain(cs).collect();
                alias = Some(self.names.intern(&name));
            }
        }
        Ok(Import { module, c, package, qualified, alias, hiding, items, span: self.since(lo) })
    }

    // ----- declarations -----

    fn top_decl(&mut self) -> P<()> {
        let lo = self.lo();
        let d = match self.cur().kind {
            Tok::Data => {
                self.next();
                if self.at_word(self.known.family) {
                    self.next();
                    self.family(true, true)?
                } else if self.eat(Tok::Instance) {
                    self.data(false, true)?
                } else {
                    self.data(false, false)?
                }
            }
            Tok::Newtype => {
                self.next();
                let inst = self.eat(Tok::Instance);
                self.data(true, inst)?
            }
            Tok::Type => {
                self.next();
                if self.at_word(self.known.family) {
                    self.next();
                    let d = self.family(false, true)?;
                    let d = self.decl(d, self.since(lo));
                    self.save(d);
                    return Ok(());
                }
                if self.eat(Tok::Instance) {
                    return self.equation(lo);
                }
                if self.eat(Tok::Data) {
                    return self.type_data(lo);
                }
                if self.at_word(self.known.role) && matches!(self.l.peek_raw().kind, Tok::ConId | Tok::LParen) {
                    // Roles only restrict `coerce`, which is not checked.
                    while !matches!(self.cur().kind, Tok::Semi | Tok::VSemi | Tok::VRBrace | Tok::RBrace | Tok::Eof) {
                        self.next();
                    }
                    return Ok(());
                }
                // `type T :: kind`
                let (_, name, vars) = self.type_head()?;
                if self.eat(Tok::DColon) {
                    let k = self.ty_sig()?;
                    if !self.in_quote {
                        self.a.kind_sigs.push((name, k));
                    }
                    return Ok(());
                }
                self.expect(Tok::Equals, "`='")?;
                let t = self.ty_sig()?;
                // `type T = t :: kind`
                if self.eat(Tok::DColon) {
                    self.ty_sig()?;
                }
                Decl::TypeSyn(name, vars, t)
            }
            Tok::Class => self.class()?,
            Tok::Instance => {
                self.next();
                let head = self.ty_sig()?;
                let decls = self.members(true)?;
                let i = put(self.in_quote, &mut self.a.inst, &mut self.a.quoted.inst, InstDecl { head, decls });
                Decl::Instance(i)
            }
            Tok::Deriving => {
                self.next();
                let mut s = self.strategy();
                let mut via = NONE;
                if self.at_word(self.known.via) {
                    self.next();
                    s = Strategy::Via;
                    via = self.atype_or_app()?.0;
                }
                self.expect(Tok::Instance, "`instance'")?;
                Decl::Deriving(s, self.ty_sig()?, via)
            }
            Tok::Default => {
                self.next();
                self.expect(Tok::LParen, "`('")?;
                let m = self.mark();
                while !self.eat(Tok::RParen) {
                    let t = self.ty()?;
                    self.save(t);
                    if !self.at(Tok::RParen) {
                        self.expect(Tok::Comma, "`,'")?;
                    }
                }
                Decl::Default(self.list(m))
            }
            Tok::Foreign => self.foreign()?,
            Tok::VarId
                if self.known.synonyms
                    && self.at_word(self.known.pattern)
                    && matches!(self.l.peek_raw().kind, Tok::ConId | Tok::LParen | Tok::VarId) =>
            {
                self.pattern_synonym()?
            }
            _ if self.known.quotes => return self.value_or_splice(),
            _ => return self.value_decl(),
        };
        let d = self.decl(d, self.since(lo));
        self.save(d);
        Ok(())
    }
    /// An expression alone in place of a declaration is a splice.
    fn value_or_splice(&mut self) -> P<()> {
        let first = self.cur().kind;
        if matches!(first, Tok::Infixl | Tok::Infixr | Tok::Infix) {
            return self.value_decl();
        }
        let lo = self.lo();
        let head = self.op_expr()?;
        let end = matches!(self.cur().kind, Tok::Semi | Tok::VSemi | Tok::VRBrace | Tok::RBrace | Tok::Eof | Tok::Close);
        if !end {
            return self.value_decl_from(lo, head);
        }
        let e = match self.a[head] {
            Expr::Splice(e, false) => e,
            _ => head,
        };
        let d = self.decl(Decl::Splice(e), self.since(lo));
        self.save(d);
        Ok(())
    }

    fn foreign(&mut self) -> P<Decl> {
        self.next();
        // `export' is a name everywhere else.
        let export = self.at(Tok::VarId) && self.cur().val == self.known.export.0;
        if export {
            self.next();
        } else {
            self.expect(Tok::Import, "`import'")?;
        }
        while self.at(Tok::VarId) && self.known.foreign_words.contains(&Sym(self.cur().val)) {
            self.next();
        }
        let entity = if self.at(Tok::Str) { self.next().val } else { NONE };
        let name = self.var()?;
        self.expect(Tok::DColon, "`::'")?;
        let ty = self.ty_sig()?;
        Ok(if export { Decl::Export(Name::unqual(name), entity, ty) } else { Decl::Foreign(name, entity, ty) })
    }

    /// `[ctx =>] T a b`, also for infix heads.
    fn type_head(&mut self) -> P<(List<TypeId>, Sym, List<TypeId>)> {
        if self.at_word(self.known.forall) {
            self.binders()?;
        }
        let t = self.ty()?;
        let (ctx, t) = match self.a[t] {
            Type::Qual(c, t) => (c, t),
            _ => (List::empty(), t),
        };
        let (name, args) = self.applied(t)?;
        self.head_qual = name.q;
        Ok((ctx, name.n, args))
    }
    /// Head and arguments of `T a b`, `a :+: b` or `(a :+: b) c`.
    fn applied(&mut self, t: TypeId) -> P<(Name, List<TypeId>)> {
        let span = self.a.type_span(t);
        let (con, mut args) = match self.a[t] {
            Type::App(f, args) => (f, args),
            _ => (t, List::empty()),
        };
        match self.a[con] {
            Type::Con(n) => return Ok((n, args)),
            Type::Ops(l) if l.len == 3 => {
                let v: Vec<TypeId> = self.a.list(l).collect();
                if let Type::Con(n) = self.a[v[1]] {
                    let m = self.mark();
                    self.save(v[0]);
                    self.save(v[2]);
                    self.scratch.extend_from_slice(self.a.raw(args));
                    args = self.list(m);
                    return Ok((n, args));
                }
            }
            Type::App(..) => {
                let more: Vec<u32> = self.a.raw(args).to_vec();
                let (n, args) = self.applied(con)?;
                let m = self.mark();
                self.scratch.extend_from_slice(self.a.raw(args));
                self.scratch.extend(more);
                return Ok((n, self.list(m)));
            }
            // `a ~ b` can be defined too, but only by the compiler.
            _ => {}
        }
        self.fail(span, "malformed head of type or class declaration")
    }
    /// Number of arrows in a kind.
    fn arity(&self, mut k: TypeId) -> u32 {
        let mut n = 0;
        loop {
            match self.a[k] {
                Type::Fun(a, r) if self.a.is_required(a, self.names) => k = r,
                Type::Fun(_, r) => (k, n) = (r, n + 1),
                Type::Forall(_, r) => k = r,
                _ => return n,
            }
        }
    }

    /// After `type family`, `data family`, or `type` and `data` in a class.
    fn family(&mut self, data: bool, top: bool) -> P<Decl> {
        let (_, name, vars) = self.type_head()?;
        let (mut more, mut kind) = (0, TypeId(NONE));
        let m = self.mark();
        let mut right = false;
        if self.eat(Tok::DColon) {
            kind = self.ty()?;
            more = self.arity(kind);
        } else if self.eat(Tok::Equals) {
            let r = self.atype()?;
            if let Type::Kinded(_, k) = self.a[r] {
                kind = k;
            }
            if self.eat(Tok::Bar) {
                while matches!(self.cur().kind, Tok::VarId | Tok::RArrow) {
                    let t = self.next();
                    if t.kind == Tok::VarId && right {
                        self.save(t.val);
                    } else if t.kind == Tok::RArrow {
                        right = true;
                    }
                }
            }
        }
        let inj = self.list(m);
        let closed = top && !data && self.eat(Tok::Where);
        let m = self.mark();
        if closed {
            self.block(|p| {
                let lo = p.lo();
                p.equation(lo)
            })?;
        }
        let eqs = self.list(m);
        let i = put(self.in_quote, &mut self.a.family, &mut self.a.quoted.family, FamDecl { data, name, vars, more, kind, closed, inj, eqs });
        Ok(Decl::Family(i))
    }
    /// `F [a] b = t`
    fn equation(&mut self, lo: u32) -> P<()> {
        if self.at_word(self.known.forall) {
            self.binders()?;
        }
        let l = self.optype()?;
        self.expect(Tok::Equals, "`='")?;
        let r = self.ty()?;
        if self.eat(Tok::DColon) {
            self.ty()?;
        }
        let d = self.decl(Decl::TyInst(l, r), self.since(lo));
        self.save(d);
        Ok(())
    }
    /// Whether `F a = t` follows, and not `F a :: k` or `F a = r | r -> a`.
    fn is_equation(&self) -> bool {
        let at = |n| self.l.peek_at(n);
        let (mut n, mut depth) = (0, 0);
        while !(depth == 0 && matches!(at(n).kind, Tok::Equals | Tok::DColon)) && at(n).kind != Tok::Eof && !at(n).bol {
            match at(n).kind {
                Tok::LParen | Tok::LBracket => depth += 1,
                Tok::RParen | Tok::RBracket => depth -= 1,
                _ => {}
            }
            n += 1;
        }
        if at(n).kind != Tok::Equals {
            return false;
        }
        // The result's name, perhaps with a kind.
        let mut k = n + 1;
        if at(k).kind == Tok::LParen {
            while !matches!(at(k).kind, Tok::RParen | Tok::Eof) || depth > 1 {
                match at(k).kind {
                    Tok::LParen => depth += 1,
                    Tok::RParen => depth -= 1,
                    Tok::Eof => return true,
                    _ => {}
                }
                k += 1;
            }
        }
        at(k + 1).kind != Tok::Bar
    }
    /// Body of a class or instance.
    fn members(&mut self, inst: bool) -> P<List<DeclId>> {
        if !self.eat(Tok::Where) {
            return Ok(List::empty());
        }
        let m = self.mark();
        self.block(|p| {
            let lo = p.lo();
            let k = p.cur().kind;
            let d = match k {
                Tok::Default if !inst => {
                    p.next();
                    let m = p.mark();
                    loop {
                        let v = p.var()?;
                        p.save(v.0);
                        if !p.eat(Tok::Comma) {
                            break;
                        }
                    }
                    let vs = p.list(m);
                    p.expect(Tok::DColon, "`::'")?;
                    Decl::DefaultSig(vs, p.ty_sig()?)
                }
                Tok::Type | Tok::Data | Tok::Newtype => {
                    p.next();
                    let named = p.eat(Tok::Instance);
                    if inst && k != Tok::Type {
                        p.data(k == Tok::Newtype, true)?
                    } else if inst || named {
                        return p.equation(lo);
                    } else {
                        let family = p.at_word(p.known.family);
                        if family {
                            p.next();
                        }
                        // `type F a = t` is a default, `type F a = r | r -> a` is not.
                        if k == Tok::Type && !family && p.is_equation() {
                            return p.equation(lo);
                        }
                        p.family(k == Tok::Data, false)?
                    }
                }
                _ => return p.value_decl(),
            };
            let d = p.decl(d, p.since(lo));
            p.save(d);
            Ok(())
        })?;
        Ok(self.list(m))
    }

    /// `pattern P a b = p`, `pattern P a <- p where ...` or `pattern P :: t`.
    fn pattern_synonym(&mut self) -> P<Decl> {
        self.next();
        let head = self.op_expr()?;
        if self.at(Tok::Comma) || self.at(Tok::DColon) {
            let m = self.mark();
            let first = match self.a[head] {
                Expr::Con(n) => n.n,
                _ => return self.fail(self.a.expr_span(head), "expected the name of a pattern synonym"),
            };
            self.save(first.0);
            while self.eat(Tok::Comma) {
                let c = self.con_name()?;
                self.save(c.0);
            }
            let names = self.list(m);
            self.expect(Tok::DColon, "`::'")?;
            return Ok(Decl::PatSig(names, self.ty_sig()?));
        }
        let hspan = self.a.expr_span(head);
        let (mut record, mut infix) = (false, false);
        let (name, args): (Name, Vec<Option<Sym>>) = {
            let var = |a: &Ast, e: ExprId| match a[e] {
                Expr::Var(n) if n.q == Sym(0) => Some(n.n),
                _ => None,
            };
            let a = &self.a;
            match a[head] {
                Expr::Con(n) => (n, vec![]),
                Expr::App(f, l) => match a[f] {
                    Expr::Con(n) => (n, a.list(l).map(|e| var(a, e)).collect()),
                    _ => return self.fail(hspan, "malformed pattern synonym"),
                },
                Expr::Ops(l) if l.len == 3 => {
                    let v: Vec<ExprId> = a.list(l).collect();
                    infix = true;
                    match a[v[1]] {
                        Expr::Con(n) => (n, vec![var(a, v[0]), var(a, v[2])]),
                        _ => return self.fail(hspan, "malformed pattern synonym"),
                    }
                }
                Expr::RecCon(n, l) => {
                    record = true;
                    (n, a.list(l).map(|f| Some(a[f].name.n)).collect())
                }
                _ => return self.fail(hspan, "malformed pattern synonym"),
            }
        };
        let m = self.mark();
        for a in args {
            match a {
                Some(s) => self.save(s.0),
                None => return self.fail(hspan, "the arguments of a pattern synonym have to be variables"),
            }
        }
        let args = self.list(m);
        let mut dir = if self.eat(Tok::Equals) {
            PatDir::Both
        } else {
            self.expect(Tok::LArrow, "`=' or `<-'")?;
            PatDir::Match
        };
        let expr = self.exp()?;
        let pat = self.to_pat(expr)?;
        let mut build = List::empty();
        if self.at(Tok::Where) {
            dir = PatDir::Explicit;
            build = self.where_block()?;
        }
        let i = put(self.in_quote, &mut self.a.patsyn, &mut self.a.quoted.patsyn, PatSyn { name: name.n, args, record, infix, dir, pat, expr, build });
        Ok(Decl::PatSyn(i))
    }
    /// The type after `via`, up to `instance`.
    fn atype_or_app(&mut self) -> P<TypeId> {
        self.ty()
    }

    fn class(&mut self) -> P<Decl> {
        self.next();
        let (ctx, name, vars) = self.type_head()?;
        let m = self.mark();
        if self.eat(Tok::Bar) {
            loop {
                let at = self.mark();
                self.save(0u32);
                self.save(0u32);
                while self.at(Tok::VarId) {
                    let v = self.next().val;
                    self.save(v);
                }
                self.scratch[at] = (self.mark() - at - 2) as u32;
                self.expect(Tok::RArrow, "`->'")?;
                let mid = self.mark();
                while self.at(Tok::VarId) {
                    let v = self.next().val;
                    self.save(v);
                }
                self.scratch[at + 1] = (self.mark() - mid) as u32;
                if !self.eat(Tok::Comma) {
                    break;
                }
            }
        }
        let deps = self.list(m);
        let decls = self.members(false)?;
        let i = put(self.in_quote, &mut self.a.class, &mut self.a.quoted.class, ClassDecl { ctx, name, vars, deps, decls });
        Ok(Decl::Class(i))
    }

    fn data(&mut self, newtype: bool, inst: bool) -> P<Decl> {
        let (ctx, name, vars) = self.type_head()?;
        let qual = std::mem::replace(&mut self.head_qual, Sym(0));
        let (mut more, mut kind) = (0, TypeId(NONE));
        if self.eat(Tok::DColon) {
            kind = self.ty_sig()?;
            more = self.arity(kind);
        }
        let m = self.mark();
        if self.eat(Tok::Equals) {
            loop {
                let at = self.mark();
                let c = match self.constructor() {
                    Err(e) if self.recover => {
                        self.report(e);
                        self.scratch.truncate(at);
                        break;
                    }
                    c => c?,
                };
                self.save(c);
                if !self.eat(Tok::Bar) {
                    break;
                }
            }
        } else if self.eat(Tok::Where) {
            self.block(|p| p.gadt_con())?;
        }
        let cons = self.list(m);
        let m = self.mark();
        // Clauses may follow GADT blocks at the block's own indentation level.
        while self.at(Tok::Deriving) {
            self.next();
            let s = self.strategy();
            let many = self.eat(Tok::LParen);
            let first = self.mark();
            loop {
                if many && self.eat(Tok::RParen) {
                    break;
                }
                let t = if many { self.ty()? } else { self.atype()? };
                self.save(s as u32);
                self.save(t);
                self.save(NONE);
                if !many {
                    break;
                }
                if !self.at(Tok::RParen) {
                    self.expect(Tok::Comma, "`,'")?;
                }
            }
            if self.at_word(self.known.via) {
                self.next();
                let t = self.ty()?;
                if self.eat(Tok::DColon) {
                    self.ty()?;
                }
                for i in (first..self.mark()).step_by(3) {
                    self.scratch[i] = Strategy::Via as u32;
                    self.scratch[i + 2] = t.0;
                }
            }
        }
        let deriv = self.list(m);
        let i = put(self.in_quote, &mut self.a.data, &mut self.a.quoted.data, DataDecl { newtype, ctx, qual, of: None, name, vars, more, kind, cons, deriv });
        Ok(if inst { Decl::DataInst(i) } else { Decl::Data(i) })
    }

    /// The constructors of a `type data` are types: each becomes one without values.
    fn type_data(&mut self, lo: u32) -> P<()> {
        let d = self.data(false, false)?;
        let Decl::Data(i) = d else { unreachable!() };
        let all = if self.in_quote { &mut self.a.quoted.data } else { &mut self.a.data };
        let i = if self.in_quote { i - QUOTED } else { i };
        let whole = all[i as usize];
        all[i as usize].cons = List::empty();
        let d = self.decl(d, self.since(lo));
        self.save(d);
        for c in self.a.list(whole.cons).collect::<Vec<ConId>>() {
            let (span, c) = (self.a.con_span(c), self.a[c]);
            let one = DataDecl {
                newtype: false,
                ctx: List::empty(),
                qual: Sym(0),
                of: Some(whole.name),
                name: c.name,
                vars: List::empty(),
                more: c.args.len,
                kind: TypeId(NONE),
                cons: List::empty(),
                deriv: List::empty(),
            };
            let i = put(self.in_quote, &mut self.a.data, &mut self.a.quoted.data, one);
            let d = self.decl(Decl::Data(i), span);
            self.save(d);
        }
        Ok(())
    }

    fn strategy(&mut self) -> Strategy {
        let s = if self.at_word(self.known.stock) {
            Strategy::Stock
        } else if self.at_word(self.known.anyclass) {
            Strategy::Anyclass
        } else if self.at(Tok::Newtype) {
            Strategy::Newtype
        } else {
            return Strategy::None;
        };
        self.next();
        s
    }

    fn constructor(&mut self) -> P<ConId> {
        let lo = self.lo();
        let forall = if self.at_word(self.known.forall) { self.binders()? } else { List::empty() };
        let mut ctx = List::empty();
        if self.at(Tok::LParen) || self.at(Tok::ConId) || self.at(Tok::QConId) {
            // A record has its brace right after the name.
            let named = match self.cur().kind {
                Tok::ConId => self.l.peek_raw().kind == Tok::LBrace,
                Tok::LParen => {
                    self.l.peek_raw().kind == Tok::ConSym && self.l.peek_at(2).kind == Tok::LBrace
                }
                _ => false,
            };
            if named {
                return self.record_con(lo, forall, ctx);
            }
            if self.at(Tok::LParen) && self.l.peek_raw().kind == Tok::ConSym {
                return self.prefix_con(lo, forall, ctx);
            }
        }
        // `C a b`, `a :+: b` and `ctx => ...` all start with a type.
        let mut first = self.con_btype()?;
        // The operator of a context, not of a constructor.
        if self.at(Tok::VarSym) {
            first = self.ops_after(first)?;
        }
        if self.eat(Tok::Tilde) {
            let r = self.btype()?;
            let r = self.ops_after(r)?;
            first = self.mkty(Type::Equal(first, r), self.since(lo));
        }
        if self.eat(Tok::DArrow) {
            ctx = self.context(first)?;
            let k = self.l.peek_raw().kind;
            if self.at(Tok::ConId) && k == Tok::LBrace {
                return self.record_con(lo, forall, ctx);
            }
            if self.at(Tok::LParen) && k == Tok::ConSym {
                return self.prefix_con(lo, forall, ctx);
            }
            first = self.con_btype()?;
        }
        let op = match self.cur().kind {
            Tok::ConSym => Some(Sym(self.next().val)),
            Tok::Backquote => {
                self.next();
                let c = Sym(self.expect(Tok::ConId, "a constructor name")?.val);
                self.expect(Tok::Backquote, "``'")?;
                Some(c)
            }
            _ => None,
        };
        if let Some(name) = op {
            let r = self.con_btype()?;
            let m = self.mark();
            self.save(first);
            self.save(r);
            let args = self.list(m);
            let c = Con { name, args, labels: List::empty(), forall, ctx, result: NONE, infix: true };
            return Ok(self.con(c, self.since(lo)));
        }
        let (head, args) = match self.a[first] {
            Type::App(f, args) => (f, args),
            _ => (first, List::empty()),
        };
        let Type::Con(name) = self.a[head] else {
            return self.fail(self.a.type_span(head), "expected a constructor name");
        };
        let c = Con {
            name: name.n, args, labels: List::empty(), forall, ctx, result: NONE, infix: false,
        };
        Ok(self.con(c, self.since(lo)))
    }
    fn prefix_con(&mut self, lo: u32, forall: List<TypeId>, ctx: List<TypeId>) -> P<ConId> {
        let name = self.con_name()?;
        let m = self.mark();
        while self.starts_atype() {
            let t = self.field_atype()?;
            self.save(t);
        }
        let args = self.list(m);
        let c = Con { name, args, labels: List::empty(), forall, ctx, result: NONE, infix: false };
        Ok(self.con(c, self.since(lo)))
    }
    fn record_con(&mut self, lo: u32, forall: List<TypeId>, ctx: List<TypeId>) -> P<ConId> {
        let name = self.con_name()?;
        let (args, labels) = self.record_fields()?;
        let c = Con { name, args, labels, forall, ctx, result: NONE, infix: false };
        Ok(self.con(c, self.since(lo)))
    }
    fn record_fields(&mut self) -> P<(List<TypeId>, List<Sym>)> {
        self.expect(Tok::LBrace, "`{'")?;
        let mut labels = Vec::new();
        let m = self.mark();
        while !self.eat(Tok::RBrace) {
            let first = labels.len();
            loop {
                labels.push(self.var()?.0);
                if !self.eat(Tok::Comma) {
                    break;
                }
            }
            self.expect(Tok::DColon, "`::'")?;
            let lo = self.lo();
            let bang = self.eat_strict();
            let mut t = self.ty_sig()?;
            if bang {
                t = self.mkty(Type::Bang(t), self.since(lo));
            }
            for _ in first..labels.len() {
                self.save(t);
            }
            if !self.at(Tok::RBrace) {
                self.expect(Tok::Comma, "`,'")?;
            }
        }
        let args = self.list(m);
        self.scratch.extend(labels);
        let labels = self.list(m);
        Ok((args, labels))
    }
    fn eat_strict(&mut self) -> bool {
        let yes = self.at_sym(Tok::VarSym, self.known.bang);
        // `~T` marks a lazy field, which is the default.
        if yes || self.at(Tok::Tilde) {
            self.next();
        }
        yes
    }
    fn field_atype(&mut self) -> P<TypeId> {
        let lo = self.lo();
        let bang = self.eat_strict();
        let t = self.atype()?;
        Ok(if bang { self.mkty(Type::Bang(t), self.since(lo)) } else { t })
    }
    /// `btype` whose arguments may be strict.
    fn con_btype(&mut self) -> P<TypeId> {
        let lo = self.lo();
        let head = self.field_atype()?;
        let m = self.mark();
        while self.starts_atype()
            || (self.at_sym(Tok::VarSym, self.known.bang) || self.at(Tok::Tilde)) && self.prefix_occurrence()
        {
            if self.eat(Tok::At) {
                self.atype()?;
                continue;
            }
            let t = self.field_atype()?;
            self.save(t);
        }
        if self.mark() == m {
            return Ok(head);
        }
        let args = self.list(m);
        Ok(self.mkty(Type::App(head, args), self.since(lo)))
    }

    /// `(#,#)`, after its first part.
    fn unboxed_name(&mut self) -> Option<Name> {
        if !self.at(Tok::Comma) {
            return None;
        }
        let mut n = 0;
        while self.l.peek_at(n).kind == Tok::Comma {
            n += 1;
        }
        if self.l.peek_at(n).kind != Tok::RUnboxed {
            return None;
        }
        (0..n + 2).for_each(|_| {
            self.next();
        });
        Some(Name { q: self.names.intern("B'"), n: self.names.intern(&format!("(#{}#)", ",".repeat(n + 1))) })
    }

    /// `C1, C2 :: forall a. ctx => t1 -> t2 -> T r`, or a record form.
    fn gadt_con(&mut self) -> P<()> {
        let lo = self.lo();
        let mut names = vec![self.con_name()?];
        while self.eat(Tok::Comma) {
            names.push(self.con_name()?);
        }
        self.expect(Tok::DColon, "`::'")?;
        let mut forall = List::empty();
        let mut ctx = List::empty();
        let mut labels = List::empty();
        let args;
        let result;
        let mut first_args = Vec::new();
        while self.at_word(self.known.forall) {
            let more = self.binders()?;
            if self.after_arrow() {
                first_args.extend(self.required(more));
            }
            let m = self.mark();
            self.scratch.extend_from_slice(self.a.raw(forall));
            self.scratch.extend_from_slice(self.a.raw(more));
            forall = self.list(m);
        }
        let record = |p: &mut Self| -> P<_> {
            let (args, labels) = p.record_fields()?;
            p.expect(Tok::RArrow, "`->'")?;
            Ok((args, labels, p.ty()?))
        };
        if self.at(Tok::LBrace) {
            (args, labels, result) = record(self)?;
        } else {
            'body: {
            let mut first = self.con_btype()?;
            first = self.ops_after(first)?;
            let mut all: Vec<u32> = Vec::new();
            loop {
                if self.eat(Tok::Tilde) {
                    let r = self.btype()?;
                    let r = self.ops_after(r)?;
                    first = self.mkty(Type::Equal(first, r), self.since(lo));
                }
                if !self.eat(Tok::DArrow) {
                    break;
                }
                let c = self.context(first)?;
                all.extend(self.a.raw(c));
                if self.at(Tok::LBrace) {
                    let m = self.mark();
                    self.scratch.extend(all);
                    ctx = self.list(m);
                    (args, labels, result) = record(self)?;
                    break 'body;
                }
                first = self.con_btype()?;
                first = self.ops_after(first)?;
            }
            let m = self.mark();
            self.scratch.extend(all);
            ctx = self.list(m);
            let m = self.mark();
            self.scratch.extend(first_args.iter().map(|t| t.0));
            while self.eat(Tok::RArrow) {
                self.save(first);
                first = self.con_btype()?;
                first = self.ops_after(first)?;
            }
            args = self.list(m);
            result = first;
            }
        }
        for name in names {
            let c = Con { name, args, labels, forall, ctx, result: result.0, infix: false };
            let c = self.con(c, self.since(lo));
            self.save(c);
        }
        Ok(())
    }

    fn where_block(&mut self) -> P<List<DeclId>> {
        if self.eat(Tok::Where) { self.decls() } else { Ok(List::empty()) }
    }
    fn decls(&mut self) -> P<List<DeclId>> {
        let m = self.mark();
        self.block(|p| p.value_decl())?;
        Ok(self.list(m))
    }

    /// Signature, fixity declaration, function clause or pattern binding.
    fn value_decl(&mut self) -> P<()> {
        let lo = self.lo();
        let assoc = match self.cur().kind {
            Tok::Infixl => Some(Assoc::Left),
            Tok::Infixr => Some(Assoc::Right),
            Tok::Infix => Some(Assoc::None),
            _ => None,
        };
        if let Some(a) = assoc {
            self.next();
            let mut prec = 9;
            if self.at(Tok::Int) {
                let t = self.next();
                match self.lexed.lits[t.val as usize] {
                    crate::lexer::Lit::Int(n) if n <= 9 => prec = n as u32,
                    _ => return self.fail(t.span, "precedence must be from 0 to 9"),
                }
            }
            let m = self.mark();
            loop {
                let t = self.next();
                match t.kind {
                    Tok::VarSym | Tok::ConSym => self.save(t.val),
                    Tok::Backquote => {
                        let n = self.next();
                        self.save(n.val);
                        self.expect(Tok::Backquote, "``'")?;
                    }
                    _ => return self.fail(t.span, "expected an operator"),
                }
                if !self.eat(Tok::Comma) {
                    break;
                }
            }
            let ops = self.list(m);
            let d = self.decl(Decl::Fixity(a, prec, ops), self.since(lo));
            self.save(d);
            return Ok(());
        }

        if self.at(Tok::IParam) {
            let (t, v) = self.param();
            let r = self.any_rhs(Tok::Equals)?;
            let d = self.decl(Decl::Clause(v, List::empty(), r), self.since(lo));
            self.params.push((v, t));
            self.save(d);
            return Ok(());
        }
        let head = self.op_expr()?;
        self.value_decl_from(lo, head)
    }
    /// The token `?x`, and the variable that a `let` gives its value to.
    fn param(&mut self) -> (Token, Sym) {
        let t = self.next();
        let crate::lexer::Lit::Str(s) = &self.lexed.lits[t.val as usize] else { unreachable!() };
        let s: String = std::iter::once('?').chain(s.iter().filter_map(|c| char::from_u32(*c))).collect();
        (t, self.names.intern(&s))
    }
    /// `let ?x = a in e` is `let v = a in bindIP @"x" v e`: this makes the part after `in`.
    fn with_params(&mut self, ds: List<DeclId>, mut e: ExprId) -> ExprId {
        let ds: Vec<DeclId> = self.a.list(ds).collect();
        for d in ds {
            let Decl::Clause(v, ..) = self.a[d] else { continue };
            let Some((_, t)) = self.params.iter().rev().find(|p| p.0 == v).copied() else { continue };
            let (f, x) = self.at_name("bindIP", t);
            let v = self.expr(Expr::Var(Name::unqual(v)), t.span);
            let m = self.mark();
            [x, v, e].into_iter().for_each(|a| self.save(a));
            let l = self.list(m);
            let span = self.a.expr_span(e);
            e = self.expr(Expr::App(f, l), span);
        }
        e
    }
    /// In a block all statements after such a `let` are its body.
    fn params_in_do(&mut self, l: List<StmtId>) -> List<StmtId> {
        if self.params.is_empty() {
            return l;
        }
        let mut ss: Vec<StmtId> = self.a.list(l).collect();
        for i in (0..ss.len().saturating_sub(1)).rev() {
            let Stmt::Let(ds) = self.a[ss[i]] else { continue };
            let binds = |p: &Self| p.a.list(ds).any(|d| matches!(p.a[d], Decl::Clause(v, ..) if p.params.iter().any(|x| x.0 == v)));
            if !binds(self) {
                continue;
            }
            let span = self.a.stmt_span(ss[i + 1]).to(self.a.stmt_span(ss[ss.len() - 1]));
            let m = self.mark();
            ss.drain(i + 1..).for_each(|s| self.save(s));
            let rest = self.list(m);
            let e = self.expr(Expr::Do(rest), span);
            let e = self.with_params(ds, e);
            ss.push(self.stmt(Stmt::Expr(e), span));
        }
        let m = self.mark();
        ss.into_iter().for_each(|s| self.save(s));
        self.list(m)
    }
    fn value_decl_from(&mut self, lo: u32, head: ExprId) -> P<()> {
        if self.at(Tok::Comma) || self.at(Tok::DColon) {
            let first = self.sig_var(head);
            let mut vars = Vec::new();
            while self.eat(Tok::Comma) {
                vars.push(self.var()?);
            }
            self.expect(Tok::DColon, "`::'")?;
            let t = self.ty_sig()?;
            if vars.is_empty() && self.at(Tok::Equals) {
                // `p :: t = e` binds a pattern.
                let p = self.to_pat(head)?;
                let p = self.pat(Pat::Sig(p, t), self.since(lo));
                let r = self.any_rhs(Tok::Equals)?;
                let d = self.decl(Decl::PatBind(p, r), self.since(lo));
                self.save(d);
                return Ok(());
            }
            vars.insert(0, first?);
            let m = self.mark();
            self.scratch.extend(vars.iter().map(|v| v.0));
            let vars = self.list(m);
            let d = self.decl(Decl::Sig(vars, t), self.since(lo));
            self.save(d);
            return Ok(());
        }
        if !self.at(Tok::Equals) && !self.at(Tok::Bar) {
            return self.unexpected("`=', `|' or `::'");
        }
        let m = self.mark();
        let fun = self.clause_head(head)?;
        let d = match fun {
            Some(f) => {
                let pats = self.list(m);
                let r = self.any_rhs(Tok::Equals)?;
                Decl::Clause(f, pats, r)
            }
            None => {
                let p = self.to_pat(head)?;
                let r = self.any_rhs(Tok::Equals)?;
                Decl::PatBind(p, r)
            }
        };
        let d = self.decl(d, self.since(lo));
        self.save(d);
        Ok(())
    }
    fn sig_var(&self, e: ExprId) -> P<Sym> {
        match self.a[e] {
            Expr::Var(n) if n.q == Sym(0) => Ok(n.n),
            _ => self.fail(self.a.expr_span(e), "a type signature needs a variable on its left"),
        }
    }

    /// If `e` is a function head, pushes its argument patterns and returns the
    /// name. `None` means a pattern binding.
    fn clause_head(&mut self, e: ExprId) -> P<Option<Sym>> {
        match self.a[e] {
            Expr::Var(n) if n.q == Sym(0) => Ok(Some(n.n)),
            Expr::App(f, args) => {
                // The head may itself be a parenthesised infix head.
                let inner = match self.a[f] {
                    Expr::Paren(i) => i,
                    Expr::Var(_) => f,
                    _ => return Ok(None),
                };
                let is_head = matches!(self.a[inner], Expr::Var(_) | Expr::App(..) | Expr::Ops(_));
                if !is_head {
                    return Ok(None);
                }
                let Some(name) = self.clause_head(inner)? else { return Ok(None) };
                for i in 0..args.len {
                    let p = self.to_pat(ExprId(self.a.extra[(args.start + i) as usize]))?;
                    self.save(p);
                }
                Ok(Some(name))
            }
            Expr::Ops(items) => {
                let v: Vec<ExprId> = self.a.list(items).collect();
                // Operators sit at odd places once negation marks are skipped.
                let mut operand = true;
                let mut found = None;
                for (i, x) in v.iter().enumerate() {
                    match self.a[*x] {
                        Expr::NegMark => {}
                        Expr::Var(n) if !operand => {
                            found = Some((i, n.n));
                            break;
                        }
                        _ => operand = !operand,
                    }
                }
                let Some((i, name)) = found else { return Ok(None) };
                let l = self.chain_pat(&v[..i])?;
                let r = self.chain_pat(&v[i + 1..])?;
                self.save(l);
                self.save(r);
                Ok(Some(name))
            }
            _ => Ok(None),
        }
    }

    /// `rhs`, or `Bad` in its place when recovering, which keeps the left side.
    fn any_rhs(&mut self, sep: Tok) -> P<RhsId> {
        let (m, lo) = (self.mark(), self.lo());
        match self.rhs(sep) {
            Err(e) if self.recover => {
                self.report(e);
                self.scratch.truncate(m);
                let e = self.bad_expr();
                self.a.extra.extend([0, 0, e.0]);
                let guards = List::new(self.a.extra.len() as u32 - 3, 3);
                Ok(self.rhs_node(Rhs { guards, wheres: List::empty() }, self.since(lo)))
            }
            r => r,
        }
    }
    /// `= e` or guards, then an optional `where`.
    fn rhs(&mut self, sep: Tok) -> P<RhsId> {
        let lo = self.lo();
        let what = if sep == Tok::Equals { "`='" } else { "`->'" };
        let m = self.mark();
        if self.at(Tok::Bar) {
            while self.eat(Tok::Bar) {
                self.guard_alt(sep, what)?;
            }
        } else {
            self.expect(sep, what)?;
            let e = self.exp()?;
            self.save(0u32);
            self.save(0u32);
            self.save(e);
        }
        let guards = self.list(m);
        let wheres = self.where_block()?;
        if !self.params.is_empty() && !wheres.is_empty() {
            // Each guard is its statements and an expression.
            for i in (guards.start..guards.start + guards.len).step_by(3) {
                let at = i as usize + 2;
                let e = self.with_params(wheres, ExprId(self.a.extra[at]));
                self.a.extra[at] = e.0;
            }
        }
        Ok(self.rhs_node(Rhs { guards, wheres }, self.since(lo)))
    }
    fn guard_alt(&mut self, sep: Tok, what: &str) -> P<()> {
        let g = self.mark();
        loop {
            let s = self.stmt_item()?;
            self.save(s);
            if !self.eat(Tok::Comma) {
                break;
            }
        }
        let g: List<StmtId> = self.list(g);
        self.expect(sep, what)?;
        let e = self.exp()?;
        self.save(g.start);
        self.save(g.len);
        self.save(e);
        Ok(())
    }

    // ----- types -----

    /// Type where `forall` and a context may lead.
    fn ty_sig(&mut self) -> P<TypeId> {
        self.ty()
    }
    fn binders(&mut self) -> P<List<TypeId>> {
        self.next();
        let m = self.mark();
        loop {
            let lo = self.lo();
            if self.at(Tok::VarId) {
                let v = self.next().val;
                let t = self.mkty(Type::Var(Sym(v)), self.since(lo));
                self.save(t);
            } else if self.at(Tok::LParen) {
                let t = self.atype()?;
                self.save(t);
            } else if self.eat(Tok::LBrace) {
                let t = self.ty()?;
                let t = if self.eat(Tok::DColon) {
                    let k = self.ty()?;
                    self.mkty(Type::Kinded(t, k), self.since(lo))
                } else {
                    t
                };
                self.expect(Tok::RBrace, "`}'")?;
                // Trying a type a second time makes a new one.
                self.a.braced.push(t.0);
                self.save(t);
            } else {
                break;
            }
        }
        if !self.at_sym(Tok::VarSym, self.known.dot) && !self.at(Tok::RArrow) {
            return self.unexpected("`.' after forall");
        }
        self.arrow = self.at(Tok::RArrow);
        self.next();
        Ok(self.list(m))
    }
    /// The types of the arguments that `forall a b ->` asks for, `(type) a` and `(type) b`.
    fn required(&mut self, l: List<TypeId>) -> Vec<TypeId> {
        let name = Name { q: self.names.intern("B'"), n: self.names.intern(REQUIRED) };
        let v: Vec<TypeId> = self.a.list(l).collect();
        let mut out = Vec::new();
        for b in v {
            let span = self.a.type_span(b);
            let v = if let Type::Kinded(v, _) = self.a[b] { v } else { b };
            let c = self.mkty(Type::Con(name), span);
            let m = self.mark();
            self.save(v);
            let args = self.list(m);
            out.push(self.mkty(Type::App(c, args), span));
        }
        out
    }
    /// Whether the last token was `->`.
    fn after_arrow(&mut self) -> bool {
        std::mem::take(&mut self.arrow)
    }
    fn ty(&mut self) -> P<TypeId> {
        let lo = self.lo();
        if self.at_word(self.known.forall) {
            let bs = self.binders()?;
            let visible = self.after_arrow();
            let mut t = self.ty()?;
            if visible {
                for a in self.required(bs).into_iter().rev() {
                    t = self.mkty(Type::Fun(a, t), self.since(lo));
                }
            }
            return Ok(self.mkty(Type::Forall(bs, t), self.since(lo)));
        }
        if self.at(Tok::IParam) {
            // `?x :: t` is the constraint `IP "x" t`.
            let x = self.next();
            self.expect(Tok::DColon, "`::'")?;
            let t = self.ty()?;
            let name = Name { q: self.names.intern("B'"), n: self.names.intern("IP") };
            let c = self.mkty(Type::Con(name), x.span);
            let l = self.mkty(Type::Lit(LitId(x.val)), x.span);
            let m = self.mark();
            self.save(l);
            self.save(t);
            let args = self.list(m);
            return Ok(self.mkty(Type::App(c, args), self.since(lo)));
        }
        let t = self.optype()?;
        if self.at_multiplicity() {
            // `a %1 -> b`: linearity is not checked.
            self.next();
            self.atype()?;
            if !self.at(Tok::RArrow) {
                return self.unexpected("`->'");
            }
        }
        match self.cur().kind {
            Tok::RArrow => {
                self.next();
                let r = self.ty()?;
                Ok(self.mkty(Type::Fun(t, r), self.since(lo)))
            }
            Tok::DArrow => {
                self.next();
                let ctx = self.context(t)?;
                let r = self.ty()?;
                Ok(self.mkty(Type::Qual(ctx, r), self.since(lo)))
            }
            _ => Ok(t),
        }
    }
    /// Operator chain, or `a ~ b` of two of them.
    fn optype(&mut self) -> P<TypeId> {
        let lo = self.lo();
        let t0 = self.btype()?;
        let t = self.ops_after(t0)?;
        if self.at_equal() {
            self.next();
            // What was in parentheses is one operand.
            let ops = |p: &Self, one: TypeId, t: TypeId| match p.a[t] {
                Type::Ops(l) if one != t => p.a.raw(l).to_vec(),
                _ => vec![t.0],
            };
            let r0 = self.btype()?;
            let r = self.ops_after(r0)?;
            let (mut l, r0) = (ops(self, t0, t), ops(self, r0, r));
            if l.len() + r0.len() == 2 && !self.at_equal() {
                return Ok(self.mkty(Type::Equal(t, r), self.since(lo)));
            }
            // It is an operator of strength 4 among the others.
            let eq = Name { q: self.names.intern("B'"), n: self.names.intern("~") };
            let eq = self.mkty(Type::Con(eq), self.a.type_span(t));
            l.push(eq.0);
            l.extend(r0);
            while self.at_equal() {
                self.next();
                let r0 = self.btype()?;
                let r = self.ops_after(r0)?;
                l.push(eq.0);
                l.extend(ops(self, r0, r));
            }
            let m = self.mark();
            self.scratch.extend(l);
            let l = self.list(m);
            return Ok(self.mkty(Type::Ops(l), self.since(lo)));
        }
        Ok(t)
    }
    fn ops_after(&mut self, first: TypeId) -> P<TypeId> {
        let lo = self.a.type_span(first).lo;
        let m = self.mark();
        self.save(first);
        while let Some(op) = self.type_operator()? {
            self.save(op);
            let t = self.btype()?;
            self.save(t);
        }
        if self.mark() == m + 1 {
            self.scratch.truncate(m);
            return Ok(first);
        }
        let l = self.list(m);
        Ok(self.mkty(Type::Ops(l), self.since(lo)))
    }
    /// `~`, `~~` or one of them with a qualifier.
    fn at_equal(&mut self) -> bool {
        let t = self.cur();
        match t.kind {
            Tok::Tilde => true,
            Tok::VarSym => Sym(t.val) == self.known.heq,
            Tok::QVarSym => {
                let n = self.qual(t).n;
                n == self.known.heq || self.names.str(n) == "~"
            }
            _ => false,
        }
    }
    /// The `%` of `a %1 -> b`, which stands right before its operand. Others are operators.
    fn at_multiplicity(&mut self) -> bool {
        let at = self.cur().span;
        self.at_sym(Tok::VarSym, self.known.percent) && self.prev_end < at.lo && self.l.peek_raw().span.lo == at.hi
    }
    fn type_operator(&mut self) -> P<Option<TypeId>> {
        let lo = self.lo();
        let tick = self.at(Tok::Tick) && matches!(self.l.peek_raw().kind, Tok::ConSym | Tok::QConSym | Tok::Backquote);
        if tick {
            self.next();
        }
        if self.at_equal() {
            return Ok(None);
        }
        let t = self.cur();
        let name = match t.kind {
            Tok::VarSym if self.at_multiplicity() => return Ok(None),
            Tok::VarSym if Sym(t.val) == self.known.heq || Sym(t.val) == self.known.bang && self.prefix_occurrence() => return Ok(None),
            Tok::VarSym | Tok::ConSym | Tok::QVarSym | Tok::QConSym => {
                self.next();
                self.qual(t)
            }
            Tok::Backquote => {
                self.next();
                let n = self.next();
                if !matches!(n.kind, Tok::VarId | Tok::ConId | Tok::QConId) {
                    return self.fail(n.span, "expected a name between backquotes");
                }
                self.expect(Tok::Backquote, "``'")?;
                if n.kind == Tok::VarId {
                    return Ok(Some(self.mkty(Type::Var(Sym(n.val)), self.since(lo))));
                }
                self.qual(n)
            }
            _ => return Ok(None),
        };
        let node = if tick { Type::Promoted(name) } else { Type::Con(name) };
        Ok(Some(self.mkty(node, self.since(lo))))
    }
    /// The class that `(~)` is.
    fn type_eq(&mut self) -> Name {
        Name { q: self.names.intern("B'"), n: self.names.intern("TyEq") }
    }
    fn context(&mut self, t: TypeId) -> P<List<TypeId>> {
        Ok(match self.a[t] {
            Type::Tuple(l) => l,
            Type::TupleCon(0) => List::empty(),
            _ => self.one(t),
        })
    }
    fn starts_atype(&self) -> bool {
        match self.cur().kind {
            Tok::VarId => self.cur().val != self.known.forall.0,
            Tok::VarSym => self.cur().val == self.known.star.0 && !self.known.no_star,
            Tok::Tick => !matches!(self.l.peek_raw().kind, Tok::ConSym | Tok::QConSym | Tok::Backquote),
            // `T @k`
            Tok::At => self.prefix_occurrence(),
            k => matches!(k, Tok::ConId | Tok::QConId | Tok::LParen | Tok::LBracket | Tok::LUnboxed | Tok::Splice | Tok::Quasi
                | Tok::Int | Tok::Str | Tok::Char | Tok::Underscore),
        }
    }
    fn btype(&mut self) -> P<TypeId> {
        let lo = self.lo();
        let head = self.atype()?;
        let m = self.mark();
        let mut kinds = Vec::new();
        while self.starts_atype() {
            if self.eat(Tok::At) {
                kinds.push(self.atype()?);
                continue;
            }
            let t = self.atype()?;
            self.save(t);
        }
        let t = if self.mark() == m {
            head
        } else {
            let args = self.list(m);
            self.mkty(Type::App(head, args), self.since(lo))
        };
        self.a.kind_args.extend(kinds.into_iter().map(|k| (t, k)));
        Ok(t)
    }
    fn atype(&mut self) -> P<TypeId> {
        let t = self.cur();
        let lo = t.span.lo;
        let node = match t.kind {
            Tok::VarId => {
                self.next();
                Type::Var(Sym(t.val))
            }
            Tok::ConId | Tok::QConId => {
                self.next();
                Type::Con(self.qual(t))
            }
            Tok::Underscore => {
                self.next();
                Type::Wild
            }
            Tok::Splice | Tok::Quasi => Type::Splice(self.splice()?),
            Tok::Int | Tok::Str | Tok::Char => {
                self.next();
                Type::Lit(LitId(t.val))
            }
            Tok::LUnboxed => {
                self.next();
                if let Some(name) = self.unboxed_name() {
                    return Ok(self.mkty(Type::Con(name), self.since(lo)));
                }
                let m = self.mark();
                let mut sum = false;
                if !self.at(Tok::RUnboxed) {
                    let t = self.ty()?;
                    self.save(t);
                    sum = self.at(Tok::Bar);
                    while self.eat(if sum { Tok::Bar } else { Tok::Comma }) {
                        let t = self.ty()?;
                        self.save(t);
                    }
                }
                self.expect(Tok::RUnboxed, "`#)'")?;
                if sum { Type::Sum(self.list(m)) } else { Type::Unboxed(self.list(m)) }
            }
            Tok::Tick => {
                self.next();
                let t = self.cur();
                match t.kind {
                    Tok::LBracket => {
                        self.next();
                        Type::PromotedList(self.types_to(Tok::RBracket, "`]'")?)
                    }
                    Tok::LParen if matches!(self.l.peek_raw().kind, Tok::ConSym | Tok::QConSym) => {
                        self.next();
                        let t = self.next();
                        self.expect(Tok::RParen, "`)'")?;
                        Type::Promoted(self.qual(t))
                    }
                    Tok::LParen if self.l.peek_raw().kind == Tok::Comma => {
                        // The constructor itself: `'(,)`.
                        self.next();
                        let mut name = String::from("(");
                        while self.cur().kind == Tok::Comma {
                            self.next();
                            name.push(',');
                        }
                        self.expect(Tok::RParen, "`)'")?;
                        name.push(')');
                        Type::Promoted(Name { q: Sym(0), n: self.names.intern(&name) })
                    }
                    Tok::LParen => {
                        self.next();
                        Type::PromotedTuple(self.types_to(Tok::RParen, "`)'")?)
                    }
                    Tok::ConId | Tok::QConId => {
                        self.next();
                        Type::Promoted(self.qual(t))
                    }
                    _ => return self.unexpected("a constructor"),
                }
            }
            Tok::VarSym if t.val == self.known.star.0 => {
                self.next();
                Type::Star
            }
            Tok::LBracket => {
                self.next();
                if self.eat(Tok::RBracket) {
                    Type::ListCon
                } else {
                    let e = self.ty()?;
                    if self.at(Tok::Comma) {
                        let m = self.mark();
                        self.save(e);
                        while self.eat(Tok::Comma) {
                            let t = self.ty()?;
                            self.save(t);
                        }
                        self.expect(Tok::RBracket, "`]'")?;
                        Type::PromotedList(self.list(m))
                    } else {
                        self.expect(Tok::RBracket, "`]'")?;
                        Type::List(e)
                    }
                }
            }
            Tok::LParen => {
                self.next();
                match self.cur().kind {
                    Tok::RParen => {
                        self.next();
                        Type::TupleCon(0)
                    }
                    Tok::Tilde if self.l.peek_raw().kind == Tok::RParen => {
                        self.next();
                        self.next();
                        Type::Con(self.type_eq())
                    }
                    Tok::VarSym if Sym(self.cur().val) == self.known.heq && self.l.peek_raw().kind == Tok::RParen => {
                        self.next();
                        self.next();
                        Type::Con(self.type_eq())
                    }
                    Tok::RArrow => {
                        self.next();
                        self.expect(Tok::RParen, "`)'")?;
                        Type::FunCon
                    }
                    Tok::VarSym | Tok::ConSym | Tok::QVarSym | Tok::QConSym if self.l.peek_raw().kind == Tok::RParen => {
                        let t = self.next();
                        self.next();
                        Type::Con(self.qual(t))
                    }
                    Tok::Comma => {
                        let mut n = 1;
                        while self.eat(Tok::Comma) {
                            n += 1;
                        }
                        self.expect(Tok::RParen, "`)'")?;
                        Type::TupleCon(n)
                    }
                    _ => {
                        let first = self.ty()?;
                        if self.eat(Tok::DColon) {
                            let k = self.ty()?;
                            self.expect(Tok::RParen, "`)'")?;
                            Type::Kinded(first, k)
                        } else if self.at(Tok::Comma) {
                            let m = self.mark();
                            self.save(first);
                            while self.eat(Tok::Comma) {
                                let mut t = self.ty()?;
                                if self.eat(Tok::DColon) {
                                    let k = self.ty()?;
                                    t = self.mkty(Type::Kinded(t, k), self.a.type_span(t));
                                }
                                self.save(t);
                            }
                            self.expect(Tok::RParen, "`)'")?;
                            Type::Tuple(self.list(m))
                        } else {
                            self.expect(Tok::RParen, "`)'")?;
                            return Ok(first);
                        }
                    }
                }
            }
            _ => return self.unexpected("a type"),
        };
        Ok(self.mkty(node, self.since(lo)))
    }

    fn types_to(&mut self, end: Tok, what: &str) -> P<List<TypeId>> {
        let m = self.mark();
        while !self.eat(end) {
            let t = self.ty()?;
            let t = if self.eat(Tok::DColon) {
                let k = self.ty()?;
                let span = self.a.type_span(t).to(self.a.type_span(k));
                self.mkty(Type::Kinded(t, k), span)
            } else {
                t
            };
            self.save(t);
            if !self.at(end) {
                self.expect(Tok::Comma, what)?;
            }
        }
        Ok(self.list(m))
    }

    // ----- expressions -----

    pub fn exp(&mut self) -> P<ExprId> {
        let lo = self.lo();
        let e = self.op_expr()?;
        if self.eat(Tok::DColon) {
            let t = self.ty_sig()?;
            return Ok(self.expr(Expr::Sig(e, t), self.since(lo)));
        }
        Ok(e)
    }

    /// The current token as an infix operator, consumed.
    fn operator(&mut self) -> P<Option<ExprId>> {
        let t = self.cur();
        if self.at_tail() {
            return Ok(None);
        }
        let node = match t.kind {
            Tok::VarSym | Tok::QVarSym => Expr::Var(self.qual(t)),
            Tok::ConSym | Tok::QConSym => Expr::Con(self.qual(t)),
            Tok::Backquote => {
                self.next();
                let n = self.next();
                let node = match n.kind {
                    Tok::VarId | Tok::QVarId => Expr::Var(self.qual(n)),
                    Tok::ConId | Tok::QConId => Expr::Con(self.qual(n)),
                    _ => return self.fail(n.span, "expected a name between backquotes"),
                };
                if !self.at(Tok::Backquote) {
                    return self.unexpected("``'");
                }
                self.next();
                return Ok(Some(self.expr(node, self.since(t.span.lo))));
            }
            _ => return Ok(None),
        };
        self.next();
        Ok(Some(self.expr(node, t.span)))
    }

    /// Operator chain without a type annotation.
    fn op_expr(&mut self) -> P<ExprId> {
        let (e, trailing) = self.op_chain()?;
        match trailing {
            None => Ok(e),
            Some(op) => self.fail(self.a.expr_span(op), "parse error: operator without right operand"),
        }
    }
    fn at_tail(&self) -> bool {
        self.known.arrows && self.cur().kind == Tok::VarSym && [self.known.tail, self.known.tail2].contains(&Sym(self.cur().val))
    }
    /// Also returns a final operator when `)` follows it, for left sections.
    fn op_chain(&mut self) -> P<(ExprId, Option<ExprId>)> {
        let lo = self.lo();
        let (e, trailing) = self.op_items()?;
        if !self.at_tail() {
            return Ok((e, trailing));
        }
        // The command `f -< x`.
        let t = self.next();
        let x = self.exp()?;
        let f = self.expr(Expr::Var(Name { q: self.known.tail, n: Sym(t.val) }), t.span);
        let l = self.pair(e, x);
        Ok((self.expr(Expr::App(f, l), self.since(lo)), None))
    }
    fn op_items(&mut self) -> P<(ExprId, Option<ExprId>)> {
        let lo = self.lo();
        let m = self.mark();
        let mut trailing = None;
        loop {
            while self.at_sym(Tok::VarSym, self.known.minus) && !self.tight_minus() {
                let sp = self.next().span;
                let n = self.expr(Expr::NegMark, sp);
                self.save(n);
            }
            let e = self.operand()?;
            self.save(e);
            let Some(op) = self.operator()? else { break };
            if matches!(self.cur().kind, Tok::RParen) {
                trailing = Some(op);
                break;
            }
            self.save(op);
        }
        if self.mark() == m + 1 {
            let e = ExprId(self.scratch.pop().unwrap());
            return Ok((e, trailing));
        }
        let items = self.list(m);
        let hi = trailing.map_or(self.prev_end, |t| self.a.expr_span(t).lo);
        Ok((self.expr(Expr::Ops(items), Span::new(lo, hi)), trailing))
    }

    fn operand(&mut self) -> P<ExprId> {
        let lo = self.lo();
        if self.known.arrows && self.cur().kind == Tok::VarId && Sym(self.cur().val) == self.known.proc {
            self.next();
            let e = self.aexp()?;
            let p = self.to_pat(e)?;
            self.expect(Tok::RArrow, "`->'")?;
            let outer = std::mem::replace(&mut self.in_proc, true);
            let c = self.exp();
            self.in_proc = outer;
            return self.proc(p, c?, self.since(lo));
        }
        let node = match self.cur().kind {
            Tok::Backslash => {
                self.next();
                if self.eat(Tok::Case) {
                    Expr::LamCase(self.alts()?)
                } else if self.eat(Tok::Cases) {
                    let m = self.mark();
                    self.block(|p| {
                        let lo = p.lo();
                        let m = p.mark();
                        while !matches!(p.cur().kind, Tok::RArrow | Tok::Bar) {
                            let e = p.aexp()?;
                            let q = p.to_pat(e)?;
                            p.save(q);
                        }
                        let ps = p.list(m);
                        let r = p.any_rhs(Tok::RArrow)?;
                        let d = p.decl(Decl::Clause(Sym(0), ps, r), p.since(lo));
                        p.save(d);
                        Ok(())
                    })?;
                    Expr::LamCases(self.list(m))
                } else {
                    let m = self.mark();
                    while !self.at(Tok::RArrow) {
                        let e = self.aexp()?;
                        let p = self.to_pat(e)?;
                        self.save(p);
                    }
                    if self.mark() == m {
                        return self.unexpected("a pattern");
                    }
                    let ps = self.list(m);
                    self.next();
                    Expr::Lam(ps, self.exp()?)
                }
            }
            Tok::Let => {
                self.next();
                let ds = self.decls()?;
                self.expect(Tok::In, "`in'")?;
                let e = self.exp()?;
                Expr::Let(ds, self.with_params(ds, e))
            }
            Tok::If => {
                self.next();
                if self.at(Tok::Bar) {
                    let lo = self.lo();
                    let m = self.mark();
                    // A line further left goes on with an `if` around this one.
                    let col = self.cur().col;
                    while self.at(Tok::Bar) && !(self.cur().bol && self.cur().col < col) {
                        self.next();
                        self.guard_alt(Tok::RArrow, "`->'")?;
                    }
                    let guards = self.list(m);
                    let r = Rhs { guards, wheres: List::empty() };
                    Expr::MultiIf(self.rhs_node(r, self.since(lo)))
                } else {
                    let c = self.exp()?;
                    self.optional_semi(Tok::Then);
                    self.expect(Tok::Then, "`then'")?;
                    let t = self.exp()?;
                    self.optional_semi(Tok::Else);
                    self.expect(Tok::Else, "`else'")?;
                    Expr::If(c, t, self.exp()?)
                }
            }
            Tok::Case => {
                self.next();
                let e = self.exp()?;
                self.expect(Tok::Of, "`of'")?;
                Expr::Case(e, self.alts()?)
            }
            Tok::Do => {
                let t = self.next().val;
                let rec = t & 3 == 1;
                let from_mod = if t > 3 { self.lexed.quals[(t >> 2) as usize - 1].0 } else { Sym(0) };
                let around = std::mem::replace(&mut self.do_from, from_mod);
                let (m, mut from) = (self.mark(), Vec::new());
                let block = self.block(|p| {
                    let at = p.expr_count();
                    let s = p.stmt_item()?;
                    if rec {
                        from.push((if matches!(p.a[s], Stmt::Bind(..)) { p.rhs_from } else { at }, p.expr_count()));
                    }
                    p.save(s);
                    Ok(())
                });
                let l: List<StmtId> = self.list(m);
                let l = if rec { self.segments(l, &from) } else { l };
                self.do_from = around;
                block?;
                let l = self.params_in_do(l);
                if from_mod != Sym(0) {
                    let e = self.expr(Expr::Do(l), self.since(lo));
                    self.a.do_from.push((e, from_mod));
                    return Ok(e);
                }
                if self.known.applicative && !rec {
                    let span = self.since(lo);
                    if let Some(e) = self.applicative(l, span) {
                        return Ok(e);
                    }
                }
                Expr::Do(l)
            }
            _ => return self.fexp(),
        };
        Ok(self.expr(node, self.since(lo)))
    }
    /// `do { if a ; then b ; else c }` is legal.
    fn optional_semi(&mut self, before: Tok) {
        if matches!(self.cur().kind, Tok::Semi | Tok::VSemi) && self.l.peek_raw().kind == before {
            self.next();
        }
    }

    fn alts(&mut self) -> P<List<AltId>> {
        let m = self.mark();
        if self.recover && !matches!(self.cur().kind, Tok::LBrace | Tok::VLBrace) {
            return Ok(List::empty());
        }
        self.block(|p| {
            let lo = p.lo();
            let e = p.exp()?;
            let pat = p.to_pat(e)?;
            let rhs = p.any_rhs(Tok::RArrow)?;
            let a = p.alt(Alt { pat, rhs }, p.since(lo));
            p.save(a);
            Ok(())
        })?;
        Ok(self.list(m))
    }

    fn expr_count(&self) -> usize {
        self.a.expr.nodes.len()
    }
    fn stmt_vars(&self, s: StmtId) -> Vec<Sym> {
        let mut out = Vec::new();
        match self.a[s] {
            Stmt::Bind(p, _) => self.a.pat_vars(p, &mut out),
            Stmt::Let(ds) => {
                for d in self.a.list(ds) {
                    match self.a[d] {
                        Decl::Clause(s, ..) => out.push(s),
                        Decl::PatBind(p, _) => self.a.pat_vars(p, &mut out),
                        _ => {}
                    }
                }
            }
            Stmt::Expr(_) => {}
        }
        out.sort_unstable_by_key(|s| s.0);
        out.dedup();
        out
    }
    /// `rec { ss }` is `vs <- mfix (\ ~vs -> do { ss; return vs })`.
    fn recursive(&mut self, ss: List<StmtId>, span: Span) -> StmtId {
        let ss: Vec<StmtId> = self.a.list(ss).collect();
        let mut vars: Vec<Sym> = ss.iter().flat_map(|s| self.stmt_vars(*s)).collect();
        vars.sort_unstable_by_key(|s| s.0);
        vars.dedup();
        let known = |p: &mut Self, f: &str| {
            let q = if p.do_from == Sym(0) { p.names.intern("B'") } else { p.do_from };
            let name = Name { q, n: p.names.intern(f) };
            p.expr(Expr::Var(name), span)
        };
        let tuple = |p: &mut Self| {
            let vs: Vec<PatId> = vars.iter().map(|v| p.pat(Pat::Var(*v), span)).collect();
            if let [v] = vs[..] {
                return v;
            }
            let m = p.mark();
            vs.into_iter().for_each(|v| p.save(v));
            let l = p.list(m);
            p.pat(Pat::Tuple(l), span)
        };
        let vs: Vec<ExprId> = vars.iter().map(|v| self.expr(Expr::Var(Name::unqual(*v)), span)).collect();
        let all = if let [v] = vs[..] {
            v
        } else if vs.is_empty() {
            let unit = self.tuple_con(0);
            self.expr(unit, span)
        } else {
            let m = self.mark();
            vs.into_iter().for_each(|v| self.save(v));
            let l = self.list(m);
            self.expr(Expr::Tuple(l), span)
        };
        let ret = known(self, "return");
        let l = self.one(all);
        let ret = self.expr(Expr::App(ret, l), span);
        let last = self.stmt(Stmt::Expr(ret), span);
        let m = self.mark();
        ss.into_iter().for_each(|s| self.save(s));
        self.save(last);
        let l = self.list(m);
        let body = self.expr(Expr::Do(l), span);
        if self.do_from != Sym(0) {
            self.a.do_from.push((body, self.do_from));
        }
        let arg = tuple(self);
        let arg = self.pat(Pat::Lazy(arg), span);
        let l = self.one(arg);
        let f = self.expr(Expr::Lam(l, body), span);
        let fix = known(self, "mfix");
        let l = self.one(f);
        let e = self.expr(Expr::App(fix, l), span);
        let p = tuple(self);
        self.stmt(Stmt::Bind(p, e), span)
    }
    /// The statements of `mdo`, the smallest runs that use what comes later as
    /// `rec`. `from` says which expressions belong to each.
    fn segments(&mut self, ss: List<StmtId>, from: &[(usize, usize)]) -> List<StmtId> {
        let ss: Vec<StmtId> = self.a.list(ss).collect();
        let defs: Vec<Vec<Sym>> = ss.iter().map(|s| self.stmt_vars(*s)).collect();
        // The last statement that each one needs.
        let mut upto: Vec<usize> = Vec::new();
        for (i, (a, b)) in from.iter().enumerate() {
            let nodes = &self.a.expr.nodes;
            let mut uses: Vec<Sym> = Vec::new();
            for e in &nodes[*a..*b] {
                match *e {
                    Expr::Var(Name { q: Sym(0), n }) => uses.push(n),
                    // `C { x }` uses the variable.
                    Expr::RecCon(_, l) | Expr::RecUpd(_, l) => uses.extend(self.a.list(l).map(|f| self.a[f]).filter(|f| f.val == NONE).map(|f| f.name.n)),
                    _ => {}
                }
            }
            let own = usize::from(matches!(self.a[ss[i]], Stmt::Let(_)));
            upto.push((i + own..ss.len()).rev().find(|j| defs[*j].iter().any(|d| uses.contains(d))).map_or(0, |j| j + 1));
        }
        let mut out: Vec<StmtId> = Vec::new();
        let mut i = 0;
        while i < ss.len() {
            let (mut k, mut end) = (i, upto.get(i).map_or(0, |u| *u));
            if end <= i {
                out.push(ss[i]);
                i += 1;
                continue;
            }
            while k < end {
                end = end.max(upto[k]);
                k += 1;
            }
            let m = self.mark();
            ss[i..end].iter().for_each(|s| self.save(*s));
            let l = self.list(m);
            let span = self.a.stmt_span(ss[i]);
            out.push(self.recursive(l, span));
            i = end;
        }
        let m = self.mark();
        out.into_iter().for_each(|s| self.save(s));
        self.list(m)
    }

    /// Statement of a do block, comprehension or guard.
    fn stmt_item(&mut self) -> P<StmtId> {
        let lo = self.lo();
        if self.at(Tok::Let) {
            self.next();
            let ds = self.decls()?;
            if !self.eat(Tok::In) {
                return Ok(self.stmt(Stmt::Let(ds), self.since(lo)));
            }
            // It was a `let` expression, which may go on as an operand.
            let body = self.exp()?;
            let body = self.with_params(ds, body);
            let e = self.expr(Expr::Let(ds, body), self.since(lo));
            return Ok(self.stmt(Stmt::Expr(e), self.since(lo)));
        }
        if self.at(Tok::Do) && self.cur().val == 2 {
            self.next();
            let m = self.mark();
            self.block(|p| {
                let s = p.stmt_item()?;
                p.save(s);
                Ok(())
            })?;
            let l = self.list(m);
            if self.in_proc {
                let span = self.since(lo);
                let f = self.expr(Expr::Var(Name { q: self.known.tail, n: self.known.rec }), span);
                let e = self.expr(Expr::Do(l), span);
                let l = self.one(e);
                let e = self.expr(Expr::App(f, l), span);
                return Ok(self.stmt(Stmt::Expr(e), span));
            }
            return Ok(self.recursive(l, self.since(lo)));
        }
        let e = self.exp()?;
        if self.eat(Tok::LArrow) {
            let p = self.to_pat(e)?;
            self.rhs_from = self.expr_count();
            let e = self.exp()?;
            return Ok(self.stmt(Stmt::Bind(p, e), self.since(lo)));
        }
        Ok(self.stmt(Stmt::Expr(e), self.since(lo)))
    }

    fn starts_aexp(&self) -> bool {
        let t = self.cur();
        match t.kind {
            Tok::VarId | Tok::QVarId | Tok::ConId | Tok::QConId | Tok::Underscore | Tok::LParen | Tok::LUnboxed
            | Tok::LBracket | Tok::Int | Tok::Frac | Tok::Char | Tok::Str | Tok::IntHash
            | Tok::WordHash | Tok::DoubleHash | Tok::FloatHash | Tok::CharHash | Tok::StrHash
            | Tok::Tilde | Tok::Open | Tok::Splice | Tok::Quasi | Tok::Label | Tok::IParam => true,
            Tok::Tick => self.known.quotes,
            // BlockArguments
            Tok::Do | Tok::Backslash | Tok::Case | Tok::Let | Tok::If => true,
            Tok::VarSym => t.val == self.known.bang.0 && self.prefix_occurrence() || self.tight_minus(),
            Tok::At => self.prefix_occurrence(),
            _ => false,
        }
    }

    /// `[e | s, c]` is `do {s; guard c; return e}`.
    fn monad_comp(&mut self, e: ExprId, l: List<StmtId>) -> Expr {
        let base = self.names.intern("B'");
        let call = |me: &mut Self, f: &str, x: ExprId| {
            let span = me.a.expr_span(x);
            let f = Name { q: base, n: me.names.intern(f) };
            let f = me.expr(Expr::Var(f), span);
            let l = me.list_of(x);
            me.expr(Expr::App(f, l), span)
        };
        let mut out = Vec::new();
        for s in self.a.list(l).collect::<Vec<_>>() {
            out.push(match self.a[s] {
                Stmt::Expr(c) => {
                    let g = call(self, "guard", c);
                    let span = self.a.expr_span(c);
                    self.stmt(Stmt::Expr(g), span)
                }
                _ => s,
            });
        }
        let r = call(self, "return", e);
        let span = self.a.expr_span(e);
        out.push(self.stmt(Stmt::Expr(r), span));
        let m = self.mark();
        out.into_iter().for_each(|s| self.save(s));
        Expr::Do(self.list(m))
    }
    fn list_of(&mut self, x: ExprId) -> List<ExprId> {
        let m = self.mark();
        self.save(x);
        self.list(m)
    }

    /// The `-` of `f -x` with LexicalNegation, or of `f -1` with NegativeLiterals.
    fn tight_minus(&self) -> bool {
        self.known.negative.is_some_and(|all| {
            self.at_sym(Tok::VarSym, self.known.minus) && self.prefix_occurrence() && (all || matches!(self.l.peek_raw().kind, Tok::Int | Tok::Frac))
        })
    }

    fn fexp(&mut self) -> P<ExprId> {
        let lo = self.lo();
        let f = self.aexp()?;
        if !self.starts_aexp() {
            return Ok(f);
        }
        let m = self.mark();
        while self.starts_aexp() {
            let block = matches!(
                self.cur().kind,
                Tok::Do | Tok::Backslash | Tok::Case | Tok::Let | Tok::If
            );
            let at = self.prev_end;
            let e = if block { self.operand()? } else { self.aexp()? };
            if self.prev_end == at {
                // A stand-in for something that cannot be an argument.
                break;
            }
            self.save(e);
        }
        let args = self.list(m);
        Ok(self.expr(Expr::App(f, args), self.since(lo)))
    }

    /// Atom followed by any number of record braces.
    /// Counts and passes `|`; `||` is two.
    fn bars(&mut self) -> u8 {
        let mut n = 0u8;
        loop {
            let t = self.cur();
            n = n.saturating_add(match t.kind {
                Tok::Bar => 1,
                Tok::VarSym if self.names.str(Sym(t.val)).bytes().all(|c| c == b'|') => (t.span.hi - t.span.lo) as u8,
                _ => return n,
            });
            self.next();
        }
    }
    fn aexp(&mut self) -> P<ExprId> {
        let lo = self.lo();
        let mut e = self.atom()?;
        loop {
            if self.at(Tok::Proj) && self.tight_before() {
                let t = self.next();
                e = self.field_of(e, t, lo);
                continue;
            }
            if !self.at(Tok::LBrace) {
                break;
            }
            self.next();
            self.brackets += 1;
            let m = self.mark();
            while !self.at(Tok::RBrace) {
                let flo = self.lo();
                if self.eat(Tok::DotDot) {
                    let f = Field { name: Name::unqual(Sym(0)), val: NONE };
                    let f = self.field(f, self.since(flo));
                    self.save(f);
                    break;
                }
                let name = if self.at(Tok::QVarId) {
                    let t = self.next();
                    self.qual(t)
                } else {
                    Name::unqual(self.var()?)
                };
                let val = if self.eat(Tok::Equals) {
                    let e = self.exp()?;
                    if self.eat(Tok::RArrow) {
                        let p = self.list_item()?;
                        let span = self.a.expr_span(e).to(self.a.expr_span(p));
                        self.expr(Expr::View(e, p), span).0
                    } else {
                        e.0
                    }
                } else {
                    NONE
                };
                let f = self.field(Field { name, val }, self.since(flo));
                self.save(f);
                if !self.eat(Tok::Comma) {
                    break;
                }
            }
            self.expect(Tok::RBrace, "`}'")?;
            self.brackets -= 1;
            let fs = self.list(m);
            let node = match self.a[e] {
                Expr::Con(n) => Expr::RecCon(n, fs),
                _ => Expr::RecUpd(e, fs),
            };
            e = self.expr(node, self.since(lo));
        }
        Ok(e)
    }

    /// `getField @"x" e`, with the names of the library.
    fn field_of(&mut self, e: ExprId, t: Token, lo: u32) -> ExprId {
        let f = self.at_name("getField", t);
        let args = self.pair(f.1, e);
        self.expr(Expr::App(f.0, args), self.since(lo))
    }
    /// A function of the library, and the type argument with the name in a token.
    fn at_name(&mut self, f: &str, t: Token) -> (ExprId, ExprId) {
        let own = t.kind == Tok::Label && self.lexed.exts.iter().any(|e| self.names.str(*e) == "RebindableSyntax");
        let q = if own { Sym(0) } else { self.names.intern("B'") };
        let name = Name { q, n: self.names.intern(f) };
        let f = self.expr(Expr::Var(name), t.span);
        let ty = self.mkty(Type::Lit(LitId(t.val)), t.span);
        (f, self.expr(Expr::TyArg(ty), t.span))
    }
    fn pair(&mut self, a: ExprId, b: ExprId) -> List<ExprId> {
        let m = self.mark();
        self.save(a);
        self.save(b);
        self.list(m)
    }
    fn atom(&mut self) -> P<ExprId> {
        let t = self.cur();
        let lo = t.span.lo;
        let node = match t.kind {
            Tok::VarSym if self.tight_minus() => {
                self.next();
                let mark = self.expr(Expr::NegMark, t.span);
                let e = self.aexp()?;
                let l = self.pair(mark, e);
                let e = self.expr(Expr::Ops(l), self.since(lo));
                Expr::Paren(e)
            }
            Tok::VarId => {
                self.next();
                if self.at(Tok::At) && self.tight_before() && self.tight_after() {
                    self.next();
                    Expr::As(Sym(t.val), self.aexp()?)
                } else {
                    Expr::Var(Name::unqual(Sym(t.val)))
                }
            }
            Tok::QVarId => {
                self.next();
                Expr::Var(self.qual(t))
            }
            Tok::ConId | Tok::QConId => {
                self.next();
                Expr::Con(self.qual(t))
            }
            Tok::Underscore => {
                self.next();
                Expr::Wild
            }
            Tok::Int | Tok::Frac | Tok::Char | Tok::Str | Tok::IntHash | Tok::WordHash
            | Tok::DoubleHash | Tok::FloatHash | Tok::CharHash | Tok::StrHash => {
                self.next();
                Expr::Lit(LitId(t.val))
            }
            Tok::Tilde => {
                self.next();
                Expr::Lazy(self.aexp()?)
            }
            Tok::VarSym if t.val == self.known.bang.0 => {
                self.next();
                Expr::Bang(self.aexp()?)
            }
            Tok::At => {
                self.next();
                Expr::TyArg(self.atype()?)
            }
            Tok::LUnboxed => {
                self.next();
                if let Some(name) = self.unboxed_name() {
                    return Ok(self.expr(Expr::Con(name), self.since(lo)));
                }
                self.brackets += 1;
                let m = self.mark();
                let before = self.bars();
                while !self.at(Tok::RUnboxed) {
                    let e = self.exp()?;
                    let e = if self.eat(Tok::RArrow) {
                        let p = self.list_item()?;
                        let span = self.a.expr_span(e).to(self.a.expr_span(p));
                        self.expr(Expr::View(e, p), span)
                    } else {
                        e
                    };
                    self.save(e);
                    let after = self.bars();
                    if before + after > 0 {
                        self.expect(Tok::RUnboxed, "`#)'")?;
                        self.brackets -= 1;
                        self.scratch.truncate(m);
                        return Ok(self.expr(Expr::Sum(e, before, before + after + 1), self.since(lo)));
                    }
                    if !self.eat(Tok::Comma) {
                        break;
                    }
                }
                self.expect(Tok::RUnboxed, "`#)'")?;
                self.brackets -= 1;
                Expr::Unboxed(self.list(m))
            }
            Tok::LParen | Tok::LBracket => {
                self.brackets += 1;
                let r = if t.kind == Tok::LParen { self.paren() } else { self.bracket() };
                self.brackets -= 1;
                return r;
            }
            Tok::Splice => {
                let typed = t.val == 1;
                Expr::Splice(self.splice()?, typed)
            }
            Tok::Quasi => {
                self.next();
                let (q, n, l) = self.lexed.quasi[t.val as usize];
                Expr::Quasi(Name { q, n }, LitId(l))
            }
            Tok::Label | Tok::IParam => {
                self.next();
                let (f, x) = self.at_name(if t.kind == Tok::Label { "fromLabel" } else { "ip" }, t);
                let m = self.mark();
                self.save(x);
                Expr::App(f, self.list(m))
            }
            Tok::Open => return self.quote(),
            Tok::Tick if self.known.quotes => self.name_of()?,
            Tok::Tick => return self.fail(t.span, "lexical error in character literal"),
            _ => match self.unexpected("an expression") {
                Err(e) if self.recover => {
                    self.report(e);
                    return Ok(self.bad_expr());
                }
                r => return r,
            },
        };
        Ok(self.expr(node, self.since(lo)))
    }

    /// What stands after `$`, or a quasi-quotation.
    fn splice(&mut self) -> P<ExprId> {
        if self.at(Tok::Splice) {
            self.next();
            // `$x{..}` updates the result, so there is no `aexp` here.
        }
        match self.cur().kind {
            Tok::VarId => {
                let t = self.next();
                Ok(self.expr(Expr::Var(Name::unqual(Sym(t.val))), t.span))
            }
            _ => self.atom(),
        }
    }
    fn quote(&mut self) -> P<ExprId> {
        let t = self.next();
        let lo = t.span.lo;
        self.brackets += 1;
        let kinds = [Quote::Exp, Quote::Typed, Quote::Pat, Quote::Type, Quote::Decls];
        let kind = kinds[t.val as usize];
        let m = self.mark();
        match kind {
            Quote::Exp | Quote::Typed => {
                let e = self.exp()?;
                self.save(e);
            }
            Quote::Pat => {
                let e = self.exp()?;
                let e = if self.eat(Tok::RArrow) {
                    let p = self.list_item()?;
                    self.expr(Expr::View(e, p), self.since(lo))
                } else {
                    e
                };
                let p = self.to_pat(e)?;
                self.save(p);
            }
            Quote::Type => {
                let t = self.ty_sig()?;
                self.save(t);
            }
            Quote::Decls => {
                let old = std::mem::replace(&mut self.in_quote, true);
                let r = self.block(|p| p.top_decl());
                self.in_quote = old;
                r?
            }
        }
        self.expect(Tok::Close, "`|]'")?;
        self.brackets -= 1;
        let l = self.list(m);
        Ok(self.expr(Expr::Quote(kind, l), self.since(lo)))
    }
    /// `'f`, `'(+)`, `''T`, `''[]`
    fn name_of(&mut self) -> P<Expr> {
        self.next();
        let typ = self.eat(Tok::Tick);
        let t = self.cur();
        if typ && self.at(Tok::LParen) && self.l.peek_raw().kind == Tok::Tilde {
            self.next();
            self.next();
            self.expect(Tok::RParen, "`)'")?;
            return Ok(Expr::NameOf(self.type_eq(), true));
        }
        if typ {
            let node = self.atype()?;
            let n = match self.a[node] {
                Type::Con(n) => n,
                Type::Var(s) => Name::unqual(s),
                Type::ListCon => Name::unqual(self.names.intern("[]")),
                Type::FunCon => Name::unqual(self.names.intern("->")),
                Type::TupleCon(0) => Name::unqual(tuple_name(self.names, 0)),
                Type::TupleCon(n) => Name::unqual(tuple_name(self.names, n - 1)),
                _ => return self.fail(t.span, "expected the name of a type"),
            };
            return Ok(Expr::NameOf(n, true));
        }
        match t.kind {
            Tok::LBracket => {
                self.next();
                self.expect(Tok::RBracket, "`]'")?;
                Ok(Expr::NameOf(Name::unqual(self.names.intern("[]")), false))
            }
            Tok::VarId | Tok::QVarId | Tok::ConId | Tok::QConId => {
                self.next();
                Ok(Expr::NameOf(self.qual(t), false))
            }
            Tok::LParen => {
                let e = self.paren()?;
                match self.a[e] {
                    Expr::Var(n) | Expr::Con(n) => Ok(Expr::NameOf(n, false)),
                    _ => self.fail(t.span, "expected a name"),
                }
            }
            _ => self.unexpected("a name"),
        }
    }

    fn tuple_con(&mut self, commas: u32) -> Expr {
        // `(,)` and `()` are constructors named by their arity.
        Expr::Con(Name::unqual(tuple_name(self.names, commas)))
    }

    /// With RequiredTypeArguments also `(type t)`, and types that are no expressions, such as
    /// `(Int -> Int)` and `(forall a. a)`. These are `Paren(TyArg(t))`.
    fn paren(&mut self) -> P<ExprId> {
        if !self.known.required {
            return self.paren_expr();
        }
        let (lo, next) = (self.lo(), self.l.peek_raw());
        let end = self.l.peek_at(1).kind == Tok::RParen;
        if next.kind == Tok::Type || next.kind == Tok::RArrow && end || next.kind == Tok::VarId && next.val == self.known.forall.0 {
            if next.kind == Tok::RArrow {
                let t = self.atype()?;
                return Ok(self.embedded(t, lo));
            }
            self.next();
            self.eat(Tok::Type);
            let t = self.ty()?;
            self.expect(Tok::RParen, "`)'")?;
            return Ok(self.embedded(t, lo));
        }
        if next.kind == Tok::At {
            self.next();
            return self.unexpected("an expression");
        }
        let state = |p: &Self| (p.l.clone(), p.prev_end, p.brackets, p.scratch.len(), p.errors.len());
        let start = state(self);
        let r = self.paren_expr();
        // `(a -> b)` is a view pattern or a type.
        let view = |p: &Self, e: ExprId| matches!(p.a[e], Expr::Paren(e) if matches!(p.a[e], Expr::View(..)));
        match r {
            Ok(e) if !view(self, e) => return Ok(e),
            _ => {}
        }
        let after = state(self);
        let set = |p: &mut Self, s: (Layout<'a>, u32, u32, usize, usize)| {
            (p.l, p.prev_end, p.brackets) = (s.0, s.1, s.2);
            p.scratch.truncate(s.3);
            p.errors.truncate(s.4);
        };
        set(self, start);
        self.next();
        let t = self.ty();
        match (r, t) {
            (Ok(e), Ok(t)) if self.at(Tok::RParen) => {
                set(self, after);
                self.a.view_types.push((e.0, t.0));
                Ok(e)
            }
            (Err(_), Ok(t)) if self.eat(Tok::RParen) => Ok(self.embedded(t, lo)),
            (r, _) => {
                set(self, after);
                r
            }
        }
    }
    fn embedded(&mut self, t: TypeId, lo: u32) -> ExprId {
        let e = self.expr(Expr::TyArg(t), self.since(lo));
        self.expr(Expr::Paren(e), self.since(lo))
    }
    /// What was read as an expression, as a type in a pattern.
    fn expr_type(&mut self, e: ExprId) -> Option<TypeId> {
        let span = self.a.expr_span(e);
        let many = |p: &mut Self, l: List<ExprId>| {
            let v: Vec<ExprId> = p.a.list(l).collect();
            let v: Vec<TypeId> = v.into_iter().map(|e| p.expr_type(e)).collect::<Option<_>>()?;
            let m = p.mark();
            v.into_iter().for_each(|t| p.save(t));
            Some(p.list(m))
        };
        let t = match self.a[e] {
            Expr::Var(n) if n.q == Sym(0) => Type::Var(n.n),
            Expr::Con(n) => Type::Con(n),
            Expr::Lit(l) => Type::Lit(l),
            Expr::Wild => Type::Wild,
            Expr::TyArg(t) => return Some(t),
            Expr::Paren(e) => return self.expr_type(e),
            Expr::App(f, l) => {
                let f = self.expr_type(f)?;
                Type::App(f, many(self, l)?)
            }
            Expr::Tuple(l) => Type::PromotedTuple(many(self, l)?),
            Expr::List(l) => Type::PromotedList(many(self, l)?),
            _ => return None,
        };
        Some(self.mkty(t, span))
    }
    fn paren_expr(&mut self) -> P<ExprId> {
        let lo = self.lo();
        self.next();
        let t = self.cur();
        let node = match t.kind {
            Tok::RParen => {
                self.next();
                self.tuple_con(0)
            }
            // `(.x.y)`
            Tok::Proj => {
                let r = self.names.intern("r'");
                let mut e = self.expr(Expr::Var(Name::unqual(r)), t.span);
                while self.at(Tok::Proj) {
                    let t = self.next();
                    e = self.field_of(e, t, lo);
                }
                self.expect(Tok::RParen, "`)'")?;
                let p = self.pat(Pat::Var(r), t.span);
                let m = self.mark();
                self.save(p);
                Expr::Lam(self.list(m), e)
            }
            // `(op)`, `(op e)`. A minus or a tight bang starts an operand.
            Tok::VarSym | Tok::ConSym | Tok::QVarSym | Tok::QConSym | Tok::Backquote
                if self.l.peek_raw().kind == Tok::RParen
                    || !(self.at_sym(Tok::VarSym, self.known.minus) && (self.known.negative != Some(true) || self.tight_minus())
                        || self.at_sym(Tok::VarSym, self.known.bang) && self.tight_after()) =>
            {
                let op = self.operator()?.unwrap();
                if self.eat(Tok::RParen) {
                    let n = self.a[op];
                    return Ok(self.expr(n, self.since(lo)));
                }
                let e = self.op_expr()?;
                self.expect(Tok::RParen, "`)'")?;
                Expr::SectionR(op, e)
            }
            Tok::Tilde if self.l.peek_raw().kind == Tok::RParen => {
                return self.unexpected("an expression")
            }
            _ => {
                let m = self.mark();
                let mut holes = false;
                let mut elems = 0;
                let mut commas = 0;
                loop {
                    let here = self.lo();
                    if matches!(self.cur().kind, Tok::Comma | Tok::RParen) {
                        holes = true;
                        let w = self.expr(Expr::Wild, Span::new(here, here));
                        self.save(w);
                    } else {
                        elems += 1;
                        let (mut e, trailing) = self.op_chain()?;
                        if let Some(op) = trailing {
                            if commas > 0 {
                                return self.unexpected("an operand");
                            }
                            self.next();
                            return Ok(self.expr(Expr::SectionL(e, op), self.since(lo)));
                        }
                        if self.eat(Tok::DColon) {
                            let t = self.ty_sig()?;
                            e = self.expr(Expr::Sig(e, t), self.since(here));
                        } else if self.eat(Tok::RArrow) {
                            let p = self.list_item()?;
                            e = self.expr(Expr::View(e, p), self.since(here));
                        }
                        self.save(e);
                    }
                    if !self.eat(Tok::Comma) {
                        break;
                    }
                    commas += 1;
                }
                self.expect(Tok::RParen, "`)'")?;
                if elems == 0 {
                    self.scratch.truncate(m);
                    self.tuple_con(commas)
                } else if commas == 0 {
                    Expr::Paren(ExprId(self.scratch.pop().unwrap()))
                } else if holes {
                    Expr::TupleSection(self.list(m))
                } else {
                    Expr::Tuple(self.list(m))
                }
            }
        };
        Ok(self.expr(node, self.since(lo)))
    }

    /// An expression, or `f -> p` in a pattern.
    fn list_item(&mut self) -> P<ExprId> {
        let lo = self.lo();
        let e = self.exp()?;
        if !self.eat(Tok::RArrow) {
            return Ok(e);
        }
        let p = self.list_item()?;
        Ok(self.expr(Expr::View(e, p), self.since(lo)))
    }
    fn bracket(&mut self) -> P<ExprId> {
        let lo = self.lo();
        self.next();
        let none = ExprId(NONE);
        let m = self.mark();
        if self.eat(Tok::RBracket) {
            return Ok(self.expr(Expr::List(List::empty()), self.since(lo)));
        }
        let first = self.list_item()?;
        let node = match self.cur().kind {
            Tok::DotDot => {
                self.next();
                let to = if self.at(Tok::RBracket) { none } else { self.exp()? };
                Expr::Seq(first, none, to)
            }
            Tok::Bar => {
                self.next();
                loop {
                    let s = self.stmt_item()?;
                    self.save(s);
                    if !self.eat(Tok::Comma) {
                        break;
                    }
                }
                let mut l = self.list(m);
                if self.at(Tok::Bar) {
                    let mut groups = vec![l];
                    while self.eat(Tok::Bar) {
                        let m = self.mark();
                        loop {
                            let s = self.stmt_item()?;
                            self.save(s);
                            if !self.eat(Tok::Comma) {
                                break;
                            }
                        }
                        groups.push(self.list(m));
                    }
                    l = self.parallel(groups, self.since(lo));
                }
                if self.known.monads {
                    self.monad_comp(first, l)
                } else {
                    Expr::ListComp(first, l)
                }
            }
            _ => {
                self.save(first);
                let mut seq = None;
                while self.eat(Tok::Comma) {
                    let e = self.list_item()?;
                    if self.mark() == m + 1 && self.eat(Tok::DotDot) {
                        let to = if self.at(Tok::RBracket) { none } else { self.exp()? };
                        seq = Some(Expr::Seq(first, e, to));
                        self.scratch.truncate(m);
                        break;
                    }
                    self.save(e);
                }
                match seq {
                    Some(s) => s,
                    None => Expr::List(self.list(m)),
                }
            }
        };
        self.expect(Tok::RBracket, "`]'")?;
        Ok(self.expr(node, self.since(lo)))
    }

    // ----- patterns -----

    fn chain_pat(&mut self, v: &[ExprId]) -> P<PatId> {
        if let [one] = v {
            return self.to_pat(*one);
        }
        let m = self.mark();
        let mut i = 0;
        while i < v.len() {
            let sp = self.a.expr_span(v[i]);
            let p = match self.a[v[i]] {
                Expr::NegMark => {
                    i += 1;
                    match v.get(i).map(|e| self.a[*e]) {
                        Some(Expr::Lit(l)) => {
                            let sp = sp.to(self.a.expr_span(v[i]));
                            self.pat(Pat::NegLit(l), sp)
                        }
                        _ => return self.fail(sp, "only a literal can be negated in a pattern"),
                    }
                }
                _ => self.to_pat(v[i])?,
            };
            self.save(p);
            i += 1;
        }
        if self.mark() == m + 1 {
            return Ok(PatId(self.scratch.pop().unwrap()));
        }
        // Every second element has to be a constructor operator.
        for k in (m + 1..self.mark()).step_by(2) {
            let p = PatId(self.scratch[k]);
            if self.mark() == m + 3 {
                if let Some(p) = self.n_plus_k(PatId(self.scratch[m]), p, PatId(self.scratch[m + 2])) {
                    self.scratch.truncate(m);
                    return Ok(p);
                }
            }
            if !matches!(self.a[p], Pat::Con(_, l) if l.is_empty()) {
                return self.fail(self.a.pat_span(p), "parse error in pattern");
            }
        }
        let l = self.list(m);
        let sp = self.a.expr_span(v[0]).to(self.a.expr_span(v[v.len() - 1]));
        Ok(self.pat(Pat::Ops(l), sp))
    }

    /// `n + k`, a pattern of Haskell 98, is `((\x -> if x >= k then Just (x - k) else Nothing) -> Just n)`.
    fn n_plus_k(&mut self, n: PatId, plus: PatId, k: PatId) -> Option<PatId> {
        let span = self.a.pat_span(n).to(self.a.pat_span(k));
        let (Pat::Var(_), Pat::Var(p), Pat::Lit(k)) = (self.a[n], self.a[plus], self.a[k]) else { return None };
        if !self.lexed.exts.iter().any(|e| self.names.str(*e) == "NPlusKPatterns") || self.names.str(p) != "+" {
            return None;
        }
        let x = self.names.intern("x'");
        let var = |p: &mut Self| p.expr(Expr::Var(Name::unqual(x)), span);
        let known = |p: &mut Self, f: &str| Name { q: p.names.intern("B'"), n: p.names.intern(f) };
        let rebind = self.lexed.exts.iter().any(|e| self.names.str(*e) == "RebindableSyntax");
        let call = |p: &mut Self, f: &str| {
            let name = if rebind { Name::unqual(p.names.intern(f)) } else { known(p, f) };
            let (f, a, b) = (p.expr(Expr::Var(name), span), var(p), p.expr(Expr::Lit(k), span));
            let l = p.pair(a, b);
            p.expr(Expr::App(f, l), span)
        };
        let (ge, minus) = (call(self, ">="), call(self, "-"));
        let (just, nothing) = (known(self, "Just"), known(self, "Nothing"));
        let (yes, no, l) = (self.expr(Expr::Con(just), span), self.expr(Expr::Con(nothing), span), self.one(minus));
        let yes = self.expr(Expr::App(yes, l), span);
        let body = self.expr(Expr::If(ge, yes, no), span);
        let arg = self.pat(Pat::Var(x), span);
        let l = self.one(arg);
        let f = self.expr(Expr::Lam(l, body), span);
        let l = self.one(n);
        let p = self.pat(Pat::Con(just, l), span);
        Some(self.pat(Pat::View(f, p), span))
    }

    fn pats(&mut self, l: List<ExprId>) -> P<List<PatId>> {
        let m = self.mark();
        for i in 0..l.len {
            let p = self.to_pat(ExprId(self.a.extra[(l.start + i) as usize]))?;
            self.save(p);
        }
        Ok(self.list(m))
    }

    fn to_pat(&mut self, e: ExprId) -> P<PatId> {
        let span = self.a.expr_span(e);
        let node = match self.a[e] {
            Expr::Wild => Pat::Wild,
            Expr::Var(n) if n.q == Sym(0) => Pat::Var(n.n),
            Expr::Con(n) => Pat::Con(n, List::empty()),
            Expr::Lit(l) => Pat::Lit(l),
            Expr::App(f, args) => match self.a[f] {
                Expr::Con(n) => Pat::Con(n, self.pats(args)?),
                Expr::Paren(t) if matches!(self.a[t], Expr::TyArg(_)) => match self.expr_type(e) {
                    Some(t) => {
                        let p = self.pat(Pat::TyArg(t), span);
                        Pat::Paren(p)
                    }
                    None => return self.fail(span, "parse error in pattern"),
                },
                _ => return self.fail(span, "parse error in pattern"),
            },
            Expr::Ops(items) => {
                let v: Vec<ExprId> = self.a.list(items).collect();
                return self.chain_pat(&v);
            }
            Expr::RecCon(n, fs) => {
                let v: Vec<FieldId> = self.a.list(fs).collect();
                let m = self.mark();
                let mut rest = false;
                for f in v {
                    let Field { name, val } = self.a[f];
                    if name.n == Sym(0) {
                        rest = true;
                        continue;
                    }
                    let val = if val == NONE { NONE } else { self.to_pat(ExprId(val))?.0 };
                    let sp = self.a.field_span(f);
                    let f = self.field(Field { name, val }, sp);
                    self.save(f);
                }
                Pat::Rec(n, self.list(m), rest)
            }
            Expr::Tuple(l) => Pat::Tuple(self.pats(l)?),
            Expr::Unboxed(l) => Pat::Unboxed(self.pats(l)?),
            Expr::Sum(e, i, n) => Pat::Sum(self.to_pat(e)?, i, n),
            Expr::List(l) => Pat::List(self.pats(l)?),
            Expr::As(n, e) => Pat::As(n, self.to_pat(e)?),
            Expr::Lazy(e) => Pat::Lazy(self.to_pat(e)?),
            Expr::Bang(e) => Pat::Bang(self.to_pat(e)?),
            Expr::TyArg(t) => Pat::TyArg(t),
            Expr::Sig(e, t) => Pat::Sig(self.to_pat(e)?, t),
            Expr::View(f, e) => Pat::View(f, self.to_pat(e)?),
            Expr::Paren(e) => Pat::Paren(self.to_pat(e)?),
            Expr::Splice(e, _) => Pat::Splice(e),
            Expr::Quasi(..) => Pat::Splice(e),
            _ => return self.fail(span, "parse error in pattern"),
        };
        Ok(self.pat(node, span))
    }
}

/// Tuple constructors are ordinary names: `()`, `(,)`, `(,,)`.
pub fn tuple_name(names: &mut Interner, commas: u32) -> Sym {
    names.intern(&format!("({})", ",".repeat(commas as usize)))
}
