//! The concrete tree that `fmt` prints: every token of the file is somewhere in it.
//!
//! The compiler's own tree leaves out what does not matter to it, such as
//! parentheses in types. The text has been parsed before, and the parser has told
//! where layout opens and closes blocks, so there are no errors to report here;
//! `None` means a construct this module does not know.
use crate::lexer::Tok;
use crate::span::Span;

/// `None` as the kind is a pragma that stands as a declaration.
#[derive(Clone, Copy)]
pub struct Tk {
    pub k: Option<Tok>,
    pub sp: Span,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum K {
    /// Missing optional part.
    None,
    /// Printed as its tokens without spaces: names, literals, `(+)`, `` `f` ``.
    Atom,
    // Expressions, patterns and types.
    App, TyApp, Ops, Neg, Lam, LamCase, LamCases, Let, If, MultiIf, Case, Do, Tuple, Hole, List, Seq, SeqBy, Comp,
    SectL, SectR, Rec, Field, Sig, Paren, As, Prefix, View,
    /// `(type t)` and `(forall a. t)` as an argument, without the parentheses.
    TypeArg, TypeOnly,
    Fun, Forall, Qual,
    /// `(# a, b #)`, `'[a, b]`, `f @k` in a type, `@k`, `{k}`.
    Unboxed, Sum, Tick, KindApp, KindArg, Inferred,
    // Parts of them.
    Binds, Alt, Rhs, Grhs, Where, Bind, LetS, Group,
    // Declarations.
    TypeSig, Fixity, Funs, Clause, Infix, PatBind, Data, Con, ConInfix, ConRec, RecFields, RecField, Gadt, Clauses,
    Syn, KindSig, Class, Dep, Inst, Deriv, Default, Foreign, Pragma,
    Family, TyInst, TyEq, Result, DefaultSig, Role, PatSig, PatSyn, PatSynInfix, PatSynRec,
    // Module.
    Module, Import, Item,
}

#[derive(Clone, Debug)]
pub struct N {
    pub k: K,
    pub sp: Span,
    /// Tokens `t0..t1`.
    pub t0: u32,
    pub t1: u32,
    pub c: Vec<N>,
}

pub struct Tree<'a> {
    pub src: &'a str,
    pub t: Vec<Tk>,
    i: usize,
    /// End of the last real token, and its index.
    hi: u32,
    exts: Exts,
}

/// Extensions that change how tokens are read.
#[derive(Clone, Copy, Default)]
pub struct Exts {
    /// `*` is an operator in types.
    pub no_star: bool,
    /// `pattern` begins a declaration.
    pub synonyms: bool,
}

type P<T> = Option<T>;

impl<'a> Tree<'a> {
    pub fn read(src: &'a str, t: Vec<Tk>, exts: Exts) -> (P<N>, Vec<Tk>) {
        let mut p = Tree { src, t, i: 0, hi: 0, exts };
        let m = p.module();
        (m, p.t)
    }

    // ----- tokens -----

    fn k(&self) -> Option<Tok> {
        self.t[self.i].k
    }
    fn at(&self, k: Tok) -> bool {
        self.k() == Some(k)
    }
    fn peek(&self, n: usize) -> Option<Tok> {
        self.t.get(self.i + n).and_then(|t| t.k)
    }
    /// Whether the token is the first on its line, and its column.
    fn place(&self) -> (bool, u32) {
        let at = self.t[self.i].sp.lo as usize;
        let before = &self.src[self.src[..at].rfind('\n').map_or(0, |n| n + 1)..at];
        (before.trim().is_empty(), super::width(0, before))
    }
    fn text(&self) -> &'a str {
        let s = self.t[self.i].sp;
        &self.src[s.lo as usize..s.hi as usize]
    }
    fn word(&self, w: &str) -> bool {
        self.at(Tok::VarId) && self.text() == w
    }
    fn sym(&self, w: &str) -> bool {
        self.at(Tok::VarSym) && self.text() == w
    }
    fn next(&mut self) {
        if !matches!(self.k(), Some(Tok::VLBrace | Tok::VRBrace | Tok::VSemi)) {
            self.hi = self.t[self.i].sp.hi;
        }
        self.i = (self.i + 1).min(self.t.len() - 1);
    }
    fn eat(&mut self, k: Tok) -> bool {
        let yes = self.at(k);
        if yes {
            self.next();
        }
        yes
    }
    fn need(&mut self, k: Tok) -> P<()> {
        self.eat(k).then_some(())
    }
    fn node(&self, k: K, t0: usize, c: Vec<N>) -> N {
        let lo = self.t[t0].sp.lo;
        N { k, sp: Span::new(lo, self.hi.max(lo)), t0: t0 as u32, t1: self.i as u32, c }
    }
    fn none(&self) -> N {
        let lo = self.t[self.i].sp.lo;
        N { k: K::None, sp: Span::new(lo, lo), t0: self.i as u32, t1: self.i as u32, c: vec![] }
    }
    /// One token.
    fn tok(&mut self) -> N {
        let t0 = self.i;
        self.next();
        self.node(K::Atom, t0, vec![])
    }
    fn tight_after(&self) -> bool {
        self.t.get(self.i + 1).is_some_and(|t| t.sp.lo == self.t[self.i].sp.hi)
    }
    /// ` !x`: space before and none after.
    fn prefix_occurrence(&self) -> bool {
        use Tok::*;
        let closed = matches!(self.peek(1), Some(RParen | Comma | RBracket | RUnboxed));
        let open = self.i > 0 && matches!(self.t[self.i - 1].k,
            Some(LParen | LUnboxed | LBracket | Comma | Semi | LBrace | Backslash | VLBrace | VSemi));
        !closed && self.tight_after() && (self.hi != self.t[self.i].sp.lo || open)
    }

    fn block(&mut self, mut item: impl FnMut(&mut Self) -> P<N>) -> P<Vec<N>> {
        let close = if self.eat(Tok::LBrace) { Tok::RBrace } else {
            self.need(Tok::VLBrace)?;
            Tok::VRBrace
        };
        let mut out = Vec::new();
        loop {
            while self.eat(Tok::Semi) || self.eat(Tok::VSemi) {}
            if self.eat(close) {
                return Some(out);
            }
            out.push(item(self)?);
            if !matches!(self.k(), Some(Tok::Semi | Tok::VSemi)) && !self.at(close) {
                return None;
            }
        }
    }
    fn sep_by(&mut self, close: Tok, mut item: impl FnMut(&mut Self) -> P<N>) -> P<Vec<N>> {
        let mut out = Vec::new();
        while !self.eat(close) {
            out.push(item(self)?);
            if !self.at(close) {
                self.need(Tok::Comma)?;
            }
        }
        Some(out)
    }

    // ----- module -----

    fn module(&mut self) -> P<N> {
        let (mut name, mut exports) = (self.none(), self.none());
        if self.at(Tok::Module) {
            let t0 = self.i;
            self.next();
            self.next();
            name = self.node(K::Atom, t0 + 1, vec![]);
            name.sp.lo = self.t[t0].sp.lo;
            if self.at(Tok::LParen) {
                exports = self.items()?;
            }
            self.need(Tok::Where)?;
        }
        let all = self.block(|p| if p.at(Tok::Import) { p.import() } else { p.decl(true) })?;
        let (imports, decls): (Vec<N>, Vec<N>) = all.into_iter().partition(|n| n.k == K::Import);
        let group = |k, c: Vec<N>| N { k, sp: Span::default(), t0: 0, t1: 0, c };
        self.at(Tok::Eof).then(|| group(K::Module, vec![name, exports, group(K::Group, imports), group(K::Group, join_clauses(decls, self))]))
    }
    /// Entries: optional `module` or `type`, a name, then `..` or names.
    fn items(&mut self) -> P<N> {
        let t0 = self.i;
        self.need(Tok::LParen)?;
        let mut out = Vec::new();
        loop {
            while self.eat(Tok::Comma) {}
            if self.eat(Tok::RParen) {
                return Some(self.node(K::Group, t0, out));
            }
            let t0 = self.i;
            let mut c = vec![self.kind_of_item(), self.name()?];
            let mut subs = self.none();
            if self.at(Tok::LParen) {
                let t0 = self.i;
                self.next();
                let l = self.sep_by(Tok::RParen, |p| {
                    if p.at(Tok::DotDot) {
                        return Some(p.tok());
                    }
                    let t0 = p.i;
                    let word = p.kind_of_item();
                    let name = p.name()?;
                    let c = vec![word, name, p.none()];
                    Some(if c[0].k == K::None { c.into_iter().nth(1)? } else { p.node(K::Item, t0, c) })
                })?;
                subs = self.node(K::Group, t0, l);
            }
            c.push(subs);
            out.push(self.node(K::Item, t0, c));
        }
    }
    /// `module`, `type` or `pattern` before a name.
    fn kind_of_item(&mut self) -> N {
        let pattern = self.word("pattern") && matches!(self.peek(1), Some(Tok::ConId | Tok::QConId | Tok::LParen));
        if pattern || self.at(Tok::Module) || self.at(Tok::Type) { self.tok() } else { self.none() }
    }
    /// `x`, `M.x` or `(+)`.
    fn name(&mut self) -> P<N> {
        let t0 = self.i;
        if self.eat(Tok::LParen) {
            self.next();
            self.need(Tok::RParen)?;
        } else {
            self.next();
        }
        Some(self.node(K::Atom, t0, vec![]))
    }
    /// Parts: `qualified`, package, module, `qualified` after it, alias, `hiding`, items, `safe`.
    fn import(&mut self) -> P<N> {
        let t0 = self.i;
        self.next();
        let opt = |p: &mut Self, yes: bool| if yes { p.tok() } else { p.none() };
        let safe = opt(self, self.word("safe"));
        let mut c = Vec::new();
        c.push(opt(self, self.word("qualified")));
        // A package, or the `C` before a header.
        c.push(opt(self, self.at(Tok::Str) || self.at(Tok::ConId) && self.text() == "C" && self.peek(1) == Some(Tok::Str)));
        c.push(self.tok());
        c.push(opt(self, self.word("qualified")));
        let alias = self.word("as");
        if alias {
            self.next();
        }
        c.push(opt(self, alias));
        c.push(opt(self, self.word("hiding")));
        let l = if self.at(Tok::LParen) { self.items()? } else { self.none() };
        c.push(l);
        c.push(safe);
        Some(self.node(K::Import, t0, c))
    }

    // ----- declarations -----

    fn decl(&mut self, top: bool) -> P<N> {
        let t0 = self.i;
        let Some(k) = self.k() else {
            self.next();
            return Some(self.node(K::Pragma, t0, vec![]));
        };
        match k {
            Tok::Data | Tok::Newtype => self.data(top),
            Tok::Type if self.peek(1) == Some(Tok::Instance) => {
                self.next();
                let word = self.tok();
                let word = if top { word } else { self.none() };
                let eq = self.type_equation()?;
                Some(self.node(K::TyInst, t0, vec![word, eq]))
            }
            Tok::Type if !top || self.next_word("family") => self.family(top),
            Tok::Type if self.next_word("role") && matches!(self.peek(2), Some(Tok::ConId | Tok::LParen)) => {
                self.next();
                self.next();
                let mut c = vec![self.name()?];
                while matches!(self.k(), Some(Tok::VarId | Tok::Underscore)) {
                    c.push(self.tok());
                }
                Some(self.node(K::Role, t0, c))
            }
            Tok::Type => {
                self.next();
                let head = self.ty()?;
                let kind = self.eat(Tok::DColon);
                if !kind {
                    self.need(Tok::Equals)?;
                }
                let t = self.ty()?;
                Some(self.node(if kind { K::KindSig } else { K::Syn }, t0, vec![head, t]))
            }
            Tok::Class if top => {
                self.next();
                let (ctx, head) = self.head()?;
                let mut deps = self.none();
                if self.at(Tok::Bar) {
                    let b0 = self.i;
                    self.next();
                    let mut l = Vec::new();
                    loop {
                        let d0 = self.i;
                        let mut c = Vec::new();
                        while self.at(Tok::VarId) || self.at(Tok::RArrow) {
                            c.push(self.tok());
                        }
                        l.push(self.node(K::Dep, d0, c));
                        if !self.eat(Tok::Comma) {
                            break;
                        }
                    }
                    deps = self.node(K::Group, b0 + 1, l);
                }
                let body = self.body()?;
                Some(self.node(K::Class, t0, vec![ctx, head, deps, body]))
            }
            Tok::Instance if top => {
                self.next();
                let t = self.ty()?;
                let body = self.body()?;
                Some(self.node(K::Inst, t0, vec![t, body]))
            }
            Tok::Deriving if top => {
                self.next();
                let via = self.word("via");
                let how = if self.at(Tok::Instance) { self.none() } else { self.tok() };
                let via = if via { self.ty()? } else { self.none() };
                self.need(Tok::Instance)?;
                let t = self.ty()?;
                Some(self.node(K::Deriv, t0, vec![how, t, via]))
            }
            Tok::Default if top => {
                self.next();
                self.need(Tok::LParen)?;
                let l = self.sep_by(Tok::RParen, |p| p.ty())?;
                Some(self.node(K::Default, t0, l))
            }
            Tok::Default => {
                self.next();
                let s = self.value()?;
                (s.k == K::TypeSig).then(|| self.node(K::DefaultSig, t0, vec![s]))
            }
            Tok::VarId if top && self.exts.synonyms && self.word("pattern") && matches!(self.peek(1), Some(Tok::ConId | Tok::LParen | Tok::VarId)) => self.synonym(),
            Tok::Foreign if top => {
                self.next();
                let mut c = Vec::new();
                while !(self.peek(1) == Some(Tok::DColon) || self.at(Tok::LParen)) {
                    if self.at(Tok::Eof) {
                        return None;
                    }
                    c.push(self.tok());
                }
                c.push(self.name()?);
                self.need(Tok::DColon)?;
                c.push(self.ty()?);
                Some(self.node(K::Foreign, t0, c))
            }
            Tok::Infixl | Tok::Infixr | Tok::Infix => {
                let mut c = vec![self.tok()];
                c.push(if self.at(Tok::Int) { self.tok() } else { self.none() });
                loop {
                    c.push(self.operator()?);
                    if !self.eat(Tok::Comma) {
                        break;
                    }
                }
                Some(self.node(K::Fixity, t0, c))
            }
            _ => self.value(),
        }
    }
    fn next_word(&self, w: &str) -> bool {
        self.peek(1) == Some(Tok::VarId) && {
            let s = self.t[self.i + 1].sp;
            &self.src[s.lo as usize..s.hi as usize] == w
        }
    }
    /// `type` in a class or instance, or `type family`. Parts: the word `family` when it
    /// has to stay, head, result, what the result determines, equations.
    fn family(&mut self, top: bool) -> P<N> {
        let t0 = self.i;
        self.next();
        let named = self.word("family");
        let word = if named { self.tok() } else { self.none() };
        let word = if top { word } else { self.none() };
        let e0 = self.i;
        if self.word_forall() {
            let eq = self.type_equation()?;
            return Some(self.node(K::TyInst, t0, vec![word, eq]));
        }
        let head = self.ty()?;
        let (mut result, mut inj) = (self.none(), self.none());
        let r0 = self.i;
        if self.eat(Tok::DColon) {
            let k = self.ty()?;
            result = self.node(K::Result, r0, vec![k]);
        } else if self.eat(Tok::Equals) {
            let t = self.ty()?;
            if !named && !self.at(Tok::Bar) {
                let none = self.none();
                let eq = self.node(K::TyEq, e0, vec![none, head, t]);
                return Some(self.node(K::TyInst, t0, vec![word, eq]));
            }
            result = self.node(K::Result, r0, vec![t]);
            if self.eat(Tok::Bar) {
                let d0 = self.i;
                let mut c = Vec::new();
                while self.at(Tok::VarId) || self.at(Tok::RArrow) {
                    c.push(self.tok());
                }
                inj = self.node(K::Dep, d0, c);
            }
        }
        let mut eqs = self.none();
        if top && self.eat(Tok::Where) {
            eqs.c = self.block(|p| p.type_equation())?;
            eqs.k = K::Where;
        }
        Some(self.node(K::Family, t0, vec![word, head, result, inj, eqs]))
    }
    /// Parts: binders, left side, right side.
    fn type_equation(&mut self) -> P<N> {
        let t0 = self.i;
        let b = if self.word_forall() { self.binders()? } else { self.none() };
        let l = self.type_ops(false)?;
        self.need(Tok::Equals)?;
        let r = self.ty()?;
        Some(self.node(K::TyEq, t0, vec![b, l, r]))
    }
    /// Parts: name, sign, pattern, `where` with its clauses, then the arguments.
    fn synonym(&mut self) -> P<N> {
        let t0 = self.i;
        self.next();
        let s0 = self.i;
        let head = self.ops()?;
        if self.at(Tok::Comma) || self.at(Tok::DColon) {
            let s = self.signature(s0, head)?;
            return Some(self.node(K::PatSig, t0, vec![s]));
        }
        let (k, name, args) = match head.k {
            K::Atom => (K::PatSyn, head, vec![]),
            K::App => {
                let mut c = head.c;
                let args = c.split_off(1);
                (K::PatSyn, c.pop()?, args)
            }
            K::Rec => {
                let mut c = head.c;
                let args = c.split_off(1).into_iter().filter_map(|mut f| f.c.pop()).collect();
                (K::PatSynRec, c.pop()?, args)
            }
            K::Ops if head.c.len() == 3 => {
                let mut c = head.c;
                let (r, op, l) = (c.pop()?, c.pop()?, c.pop()?);
                (K::PatSynInfix, op, vec![l, r])
            }
            _ => return None,
        };
        let sign = if matches!(self.k(), Some(Tok::Equals | Tok::LArrow)) { self.tok() } else { return None };
        let pat = self.exp()?;
        let mut wh = self.none();
        if self.at(Tok::Where) {
            let w0 = self.i;
            self.next();
            let l = self.block(|p| p.build())?;
            wh = self.node(K::Where, w0, l);
        }
        let mut c = vec![name, sign, pat, wh];
        c.extend(args);
        Some(self.node(k, t0, c))
    }
    /// A clause that builds the constructor of a pattern synonym.
    fn build(&mut self) -> P<N> {
        let mut n = self.value()?;
        if n.k != K::PatBind {
            return None;
        }
        let rhs = n.c.pop()?;
        let head = n.c.pop()?;
        (n.k, n.c) = match head.k {
            K::Atom => (K::Clause, vec![head]),
            K::App => (K::Clause, head.c),
            K::Ops if head.c.len() == 3 => {
                let mut c = head.c;
                c.swap(0, 1);
                (K::Infix, c)
            }
            _ => return None,
        };
        n.c.push(rhs);
        Some(n)
    }
    /// The declarations after `where`, if there are any.
    fn body(&mut self) -> P<N> {
        if !self.at(Tok::Where) {
            return Some(self.none());
        }
        let t0 = self.i;
        self.next();
        let l = self.block(|p| p.decl(false))?;
        let l = join_clauses(l, self);
        Some(self.node(K::Group, t0, l))
    }
    fn binds(&mut self) -> P<N> {
        let l = self.block(|p| p.decl(false))?;
        let l = join_clauses(l, self);
        let mut n = self.none();
        (n.k, n.sp) = (K::Binds, around(&l).unwrap_or(n.sp));
        n.c = l;
        Some(n)
    }

    fn head(&mut self) -> P<(N, N)> {
        let mut t = self.ty()?;
        if t.k == K::Qual {
            t.c.truncate(2);
            let h = t.c.pop()?;
            return Some((t.c.pop()?, h));
        }
        Some((self.none(), t))
    }
    /// Parts: `data`, context, head, kind, constructors, deriving clauses, and `family`
    /// or `instance` when it has to stay.
    fn data(&mut self, top: bool) -> P<N> {
        let t0 = self.i;
        let word = self.tok();
        let of = if self.at(Tok::Instance) || self.word("family") { self.tok() } else { self.none() };
        let of = if top { of } else { self.none() };
        let (ctx, head) = self.head()?;
        let kind = if self.eat(Tok::DColon) { self.ty()? } else { self.none() };
        let mut cons = self.none();
        if self.eat(Tok::Equals) {
            cons.k = K::Group;
            loop {
                cons.c.push(self.constructor()?);
                if !self.eat(Tok::Bar) {
                    break;
                }
            }
        } else if self.eat(Tok::Where) {
            cons.c = self.block(|p| if p.k().is_none() { p.decl(false) } else { p.gadt_con() })?;
            cons.k = K::Where;
        }
        let mut derivs = self.none();
        while self.at(Tok::Deriving) {
            let d0 = self.i;
            self.next();
            let how = if self.at(Tok::Newtype) || self.word("stock") || self.word("anyclass") { self.tok() } else { self.none() };
            let l0 = self.i;
            let l = if self.eat(Tok::LParen) { self.sep_by(Tok::RParen, |p| p.ty())? } else { vec![self.atype()?] };
            let l = self.node(K::Group, l0, l);
            let via = if self.word("via") {
                self.next();
                self.kinded()?
            } else {
                self.none()
            };
            derivs.c.push(self.node(K::Clauses, d0, vec![how, l, via]));
        }
        Some(self.node(K::Data, t0, vec![word, ctx, head, kind, cons, derivs, of]))
    }
    fn binders(&mut self) -> P<N> {
        let t0 = self.i;
        self.next();
        let mut l = Vec::new();
        while !self.sym(".") && !self.at(Tok::RArrow) {
            if self.at(Tok::Eof) {
                return None;
            }
            l.push(self.atype()?);
        }
        let n = self.node(K::Group, t0, l);
        self.next();
        Some(n)
    }
    /// Parts: binders, context, name, arguments.
    fn constructor(&mut self) -> P<N> {
        let t0 = self.i;
        let forall = if self.word_forall() { self.binders()? } else { self.none() };
        let record = |p: &Self| p.at(Tok::ConId) && p.peek(1) == Some(Tok::LBrace) || p.at(Tok::LParen) && p.peek(1) == Some(Tok::ConSym) && p.peek(3) == Some(Tok::LBrace);
        let prefix = |p: &Self| p.at(Tok::LParen) && p.peek(1) == Some(Tok::ConSym);
        let mut ctx = self.none();
        let mut first = None;
        if !record(self) && !prefix(self) {
            let t = self.type_ops(true)?;
            if self.eat(Tok::DArrow) {
                ctx = t;
                if !record(self) && !prefix(self) {
                    first = Some(self.type_ops(true)?);
                }
            } else {
                first = Some(t);
            }
        }
        let Some(first) = first else {
            let name = self.name()?;
            let mut c = vec![forall, ctx, name];
            if self.at(Tok::LBrace) {
                c.push(self.record_fields()?);
                return Some(self.node(K::ConRec, t0, c));
            }
            while self.starts_atype(true) {
                c.push(self.strict_atype()?);
            }
            return Some(self.node(K::Con, t0, c));
        };
        if first.k == K::Ops {
            // The others are operators of types.
            let con = |o: &N| matches!(self.t[o.t0 as usize].k, Some(Tok::ConSym | Tok::Backquote));
            let mut at = (1..first.c.len()).step_by(2).filter(|i| con(&first.c[*i]));
            let i = at.next().filter(|_| at.next().is_none())?;
            let c = vec![forall, ctx, first.c[i].clone(), chain_of(&first.c[..i]), chain_of(&first.c[i + 1..])];
            return Some(self.node(K::ConInfix, t0, c));
        }
        let mut c = vec![forall, ctx];
        if first.k == K::App { c.extend(first.c) } else { c.push(first) }
        Some(self.node(K::Con, t0, c))
    }
    fn record_fields(&mut self) -> P<N> {
        let t0 = self.i;
        self.need(Tok::LBrace)?;
        let l = self.sep_by(Tok::RBrace, |p| {
            let t0 = p.i;
            let mut c = vec![p.name()?];
            while p.eat(Tok::Comma) {
                c.push(p.name()?);
            }
            p.need(Tok::DColon)?;
            c.push(if p.sym("!") || p.at(Tok::Tilde) { p.prefixed(|p| p.ty())? } else { p.ty()? });
            Some(p.node(K::RecField, t0, c))
        })?;
        Some(self.node(K::RecFields, t0, l))
    }
    /// Parts: names, type. A record keeps its fields as the first argument.
    fn gadt_con(&mut self) -> P<N> {
        let t0 = self.i;
        let mut c = vec![self.name()?];
        while self.eat(Tok::Comma) {
            c.push(self.name()?);
        }
        self.need(Tok::DColon)?;
        c.push(self.gadt_type()?);
        Some(self.node(K::Gadt, t0, c))
    }
    fn gadt_type(&mut self) -> P<N> {
        let t0 = self.i;
        if self.word_forall() {
            let b = self.binders()?;
            let t = self.gadt_type()?;
            return Some(self.node(K::Forall, t0, vec![b, t]));
        }
        let a = if self.at(Tok::LBrace) { self.record_fields()? } else { self.type_ops(true)? };
        let mult = self.multiplicity()?;
        for (t, k) in [(Tok::DArrow, K::Qual), (Tok::RArrow, K::Fun)] {
            if self.eat(t) {
                let b = self.gadt_type()?;
                return Some(self.node(k, t0, vec![a, b, mult]));
            }
        }
        Some(a)
    }

    /// Signature, clause or pattern binding.
    fn value(&mut self) -> P<N> {
        let t0 = self.i;
        let head = self.ops()?;
        if self.at(Tok::Comma) || self.at(Tok::DColon) {
            return self.signature(t0, head);
        }
        let (k, mut c) = match self.clause_head(&head) {
            Some((infix, c)) => (if infix { K::Infix } else { K::Clause }, c),
            None => (K::PatBind, vec![head]),
        };
        c.push(self.rhs(Tok::Equals)?);
        Some(self.node(k, t0, c))
    }
    fn signature(&mut self, t0: usize, first: N) -> P<N> {
        let mut c = vec![first];
        while self.eat(Tok::Comma) {
            c.push(self.name()?);
        }
        self.need(Tok::DColon)?;
        c.push(self.ty()?);
        if c.len() == 2 && self.at(Tok::Equals) {
            // `p :: t = e`
            let p = self.node(K::Sig, t0, c);
            let r = self.rhs(Tok::Equals)?;
            return Some(self.node(K::PatBind, t0, vec![p, r]));
        }
        Some(self.node(K::TypeSig, t0, c))
    }
    /// The function and its arguments.
    fn clause_head(&self, e: &N) -> P<(bool, Vec<N>)> {
        match e.k {
            K::Atom if self.is_var(e) => Some((false, vec![e.clone()])),
            K::App if e.c[0].k == K::Atom => self.is_var(&e.c[0]).then(|| (false, e.c.clone())),
            K::App if e.c[0].k == K::Paren => {
                let (infix, mut c) = self.clause_head(&e.c[0].c[0])?;
                c.extend(e.c[1..].iter().cloned());
                Some((infix, c))
            }
            K::Ops => {
                let i = (1..e.c.len()).step_by(2).find(|i| self.is_var(&e.c[*i]))?;
                Some((true, vec![e.c[i].clone(), chain_of(&e.c[..i]), chain_of(&e.c[i + 1..])]))
            }
            _ => None,
        }
    }
    fn is_var(&self, n: &N) -> bool {
        n.k == K::Atom && (n.t0..n.t1).any(|i| matches!(self.t[i as usize].k, Some(Tok::VarId | Tok::VarSym | Tok::Tilde)))
    }
    /// Right-hand sides, then `where`.
    fn rhs(&mut self, sep: Tok) -> P<N> {
        let t0 = self.i;
        let mut c = Vec::new();
        if self.at(Tok::Bar) {
            while self.at(Tok::Bar) {
                c.push(self.guarded(sep)?);
            }
        } else {
            self.need(sep)?;
            let e = self.exp()?;
            c.push(self.node(K::Grhs, t0, vec![e]));
        }
        if self.at(Tok::Where) {
            let w0 = self.i;
            let w = self.tok();
            let b = self.binds()?;
            c.push(self.node(K::Where, w0, vec![w, b]));
        }
        Some(self.node(K::Rhs, t0, c))
    }
    /// Guards, then the body.
    fn guarded(&mut self, sep: Tok) -> P<N> {
        let t0 = self.i;
        self.next();
        let mut c = Vec::new();
        loop {
            c.push(self.stmt()?);
            if !self.eat(Tok::Comma) {
                break;
            }
        }
        self.need(sep)?;
        c.push(self.exp()?);
        Some(self.node(K::Grhs, t0, c))
    }

    // ----- types -----

    fn ty(&mut self) -> P<N> {
        let t0 = self.i;
        if self.word_forall() {
            let b = self.binders()?;
            let t = self.ty()?;
            return Some(self.node(K::Forall, t0, vec![b, t]));
        }
        let t = self.type_ops(false)?;
        let mult = self.multiplicity()?;
        for (tok, k) in [(Tok::DArrow, K::Qual), (Tok::RArrow, K::Fun)] {
            if self.eat(tok) {
                let r = self.ty()?;
                return Some(self.node(k, t0, vec![t, r, mult]));
            }
        }
        Some(t)
    }
    fn word_forall(&self) -> bool {
        self.word("forall") || self.word("∀")
    }
    /// `%1` before an arrow.
    fn multiplicity(&mut self) -> P<N> {
        if !self.sym("%") || !self.prefix_occurrence() {
            return Some(self.none());
        }
        self.prefixed(|p| p.atype())
    }
    /// A type, or one with its kind.
    fn kinded(&mut self) -> P<N> {
        let t0 = self.i;
        let t = self.ty()?;
        if !self.eat(Tok::DColon) {
            return Some(t);
        }
        let k = self.ty()?;
        Some(self.node(K::Sig, t0, vec![t, k]))
    }
    /// `a + b ~ c`
    fn type_ops(&mut self, strict: bool) -> P<N> {
        let t0 = self.i;
        let mut c = vec![self.btype(strict)?];
        while self.at_type_operator() {
            let o0 = self.i;
            self.eat(Tok::Tick);
            self.operator()?;
            c.push(self.node(K::Atom, o0, vec![]));
            c.push(self.btype(strict)?);
        }
        Some(if c.len() == 1 { c.pop()? } else { self.node(K::Ops, t0, c) })
    }
    fn at_type_operator(&self) -> bool {
        match self.k() {
            Some(Tok::VarSym) if ["%", "!"].contains(&self.text()) => !self.prefix_occurrence(),
            Some(Tok::VarSym) => self.text() != ".",
            Some(Tok::Tick) => matches!(self.peek(1), Some(Tok::ConSym | Tok::QConSym | Tok::Backquote)),
            k => matches!(k, Some(Tok::ConSym | Tok::QVarSym | Tok::QConSym | Tok::Backquote | Tok::Tilde)),
        }
    }
    fn starts_atype(&self, strict: bool) -> bool {
        match self.k() {
            Some(Tok::VarId) => !self.word_forall(),
            Some(Tok::VarSym) => self.text() == "*" && !self.exts.no_star || strict && self.text() == "!" && self.prefix_occurrence(),
            Some(Tok::Tilde) => strict && self.prefix_occurrence(),
            Some(Tok::At) => self.prefix_occurrence(),
            Some(Tok::Tick) => !self.at_type_operator(),
            k => matches!(k, Some(Tok::ConId | Tok::QConId | Tok::LParen | Tok::LUnboxed | Tok::LBracket | Tok::LBrace
                | Tok::Int | Tok::Str | Tok::Char | Tok::Underscore)),
        }
    }
    fn prefixed(&mut self, f: impl FnOnce(&mut Self) -> P<N>) -> P<N> {
        let t0 = self.i;
        let sign = self.tok();
        let t = f(self)?;
        Some(self.node(K::Prefix, t0, vec![sign, t]))
    }
    fn strict_atype(&mut self) -> P<N> {
        if self.sym("!") || self.at(Tok::Tilde) { self.prefixed(|p| p.atype()) } else { self.atype() }
    }
    fn btype(&mut self, strict: bool) -> P<N> {
        let t0 = self.i;
        let mut c = vec![if strict { self.strict_atype()? } else { self.atype()? }];
        while self.starts_atype(strict) {
            if self.at(Tok::At) {
                let f = if c.len() == 1 { c.pop()? } else { self.node(K::App, t0, c) };
                let k = self.atype()?;
                c = vec![self.node(K::KindApp, t0, vec![f, k])];
                continue;
            }
            c.push(if strict { self.strict_atype()? } else { self.atype()? });
        }
        Some(if c.len() == 1 { c.pop()? } else { self.node(K::App, t0, c) })
    }
    /// `(#,#)`, after its first part.
    fn unboxed_name(&mut self, t0: usize) -> P<N> {
        let n = (0..).take_while(|n| self.peek(*n) == Some(Tok::Comma)).count();
        if n == 0 || self.peek(n) != Some(Tok::RUnboxed) {
            return None;
        }
        (0..=n).for_each(|_| self.next());
        Some(self.node(K::Atom, t0, vec![]))
    }
    fn atype(&mut self) -> P<N> {
        let t0 = self.i;
        match self.k()? {
            Tok::VarId | Tok::ConId | Tok::QConId | Tok::VarSym | Tok::Underscore | Tok::Int | Tok::Str | Tok::Char => Some(self.tok()),
            Tok::LBracket => {
                self.next();
                let l = self.sep_by(Tok::RBracket, |p| p.kinded())?;
                Some(self.node(if l.is_empty() { K::Atom } else { K::List }, t0, l))
            }
            Tok::LUnboxed => {
                self.next();
                if let Some(n) = self.unboxed_name(t0) {
                    return Some(n);
                }
                if self.eat(Tok::RUnboxed) {
                    return Some(self.node(K::Unboxed, t0, Vec::new()));
                }
                let mut l = vec![self.kinded()?];
                let sum = self.at(Tok::Bar);
                while self.eat(if sum { Tok::Bar } else { Tok::Comma }) {
                    l.push(self.kinded()?);
                }
                self.need(Tok::RUnboxed)?;
                Some(self.node(if sum { K::Sum } else { K::Unboxed }, t0, l))
            }
            Tok::LBrace => {
                self.next();
                let t = self.kinded()?;
                self.need(Tok::RBrace)?;
                Some(self.node(K::Inferred, t0, vec![t]))
            }
            Tok::At => {
                self.next();
                let t = self.atype()?;
                Some(self.node(K::KindArg, t0, vec![t]))
            }
            Tok::Tick => {
                self.next();
                let t = self.atype()?;
                Some(if t.k == K::Atom { self.node(K::Atom, t0, vec![]) } else { self.node(K::Tick, t0, vec![t]) })
            }
            Tok::LParen => {
                self.next();
                if matches!(self.k(), Some(Tok::RParen | Tok::RArrow | Tok::Comma)) {
                    while !self.eat(Tok::RParen) {
                        self.next();
                    }
                    return Some(self.node(K::Atom, t0, vec![]));
                }
                if self.peek(1) == Some(Tok::RParen) && (self.at_operator() || self.at(Tok::Tilde)) {
                    self.next();
                    self.next();
                    return Some(self.node(K::Atom, t0, vec![]));
                }
                let t = self.kinded()?;
                if self.eat(Tok::RParen) {
                    return Some(self.node(K::Paren, t0, vec![t]));
                }
                let mut c = vec![t];
                while self.eat(Tok::Comma) {
                    c.push(self.kinded()?);
                }
                self.need(Tok::RParen)?;
                Some(self.node(K::Tuple, t0, c))
            }
            _ => None,
        }
    }

    // ----- expressions and patterns -----

    fn exp(&mut self) -> P<N> {
        let t0 = self.i;
        let e = self.ops()?;
        if self.eat(Tok::DColon) {
            let t = self.ty()?;
            return Some(self.node(K::Sig, t0, vec![e, t]));
        }
        Some(e)
    }
    fn at_operator(&self) -> bool {
        matches!(self.k(), Some(Tok::VarSym | Tok::ConSym | Tok::QVarSym | Tok::QConSym | Tok::Backquote))
    }
    fn operator(&mut self) -> P<N> {
        let t0 = self.i;
        if self.eat(Tok::Backquote) {
            self.next();
            self.need(Tok::Backquote)?;
            return Some(self.node(K::Atom, t0, vec![]));
        }
        Some(self.tok())
    }
    fn ops(&mut self) -> P<N> {
        let (e, op) = self.chain()?;
        op.is_none().then_some(e)
    }
    /// Also an operator before `)`.
    fn chain(&mut self) -> P<(N, Option<N>)> {
        let t0 = self.i;
        let mut c = vec![self.operand()?];
        while self.at_operator() {
            let (hi, i) = (self.hi, self.i);
            let op = self.operator()?;
            if self.at(Tok::RParen) {
                let e = if c.len() == 1 { c.pop()? } else {
                    let mut n = self.node(K::Ops, t0, c);
                    (n.sp.hi, n.t1) = (hi, i as u32);
                    n
                };
                return Some((e, Some(op)));
            }
            c.push(op);
            c.push(self.operand()?);
        }
        Some((if c.len() == 1 { c.pop()? } else { self.node(K::Ops, t0, c) }, None))
    }
    fn operand(&mut self) -> P<N> {
        let t0 = self.i;
        if self.sym("-") {
            self.next();
            let e = self.operand()?;
            return Some(self.node(K::Neg, t0, vec![e]));
        }
        self.fexp()
    }
    /// Expressions that begin with a keyword.
    fn keyword(&mut self) -> P<N> {
        let t0 = self.i;
        let (k, c) = match self.k()? {
            Tok::Backslash => {
                self.next();
                if self.eat(Tok::Case) {
                    (K::LamCase, self.alts()?)
                } else if self.eat(Tok::Cases) {
                    (K::LamCases, self.block(|p| {
                        let t0 = p.i;
                        let mut c = Vec::new();
                        while !p.at(Tok::RArrow) && !p.at(Tok::Bar) {
                            c.push(p.aexp()?);
                        }
                        c.push(p.rhs(Tok::RArrow)?);
                        Some(p.node(K::Alt, t0, c))
                    })?)
                } else {
                    let mut c = Vec::new();
                    while !self.at(Tok::RArrow) {
                        c.push(self.aexp()?);
                    }
                    let r = self.rhs_of_lambda()?;
                    c.push(r);
                    (K::Lam, c)
                }
            }
            Tok::Let => {
                self.next();
                let b = self.binds()?;
                self.need(Tok::In)?;
                (K::Let, vec![b, self.exp()?])
            }
            Tok::If => {
                self.next();
                if self.at(Tok::Bar) {
                    let mut c = Vec::new();
                    let (_, col) = self.place();
                    while self.at(Tok::Bar) && !matches!(self.place(), (true, c) if c < col) {
                        c.push(self.guarded(Tok::RArrow)?);
                    }
                    (K::MultiIf, c)
                } else {
                    let mut c = vec![self.exp()?];
                    for k in [Tok::Then, Tok::Else] {
                        while self.eat(Tok::Semi) || self.eat(Tok::VSemi) {}
                        if !self.at(k) {
                            return None;
                        }
                        c.push(self.tok());
                        c.push(self.exp()?);
                    }
                    (K::If, c)
                }
            }
            Tok::Case => {
                self.next();
                let mut c = vec![self.exp()?];
                self.need(Tok::Of)?;
                c.extend(self.alts()?);
                (K::Case, c)
            }
            Tok::Do => {
                self.next();
                (K::Do, self.block(|p| p.stmt())?)
            }
            _ => return None,
        };
        Some(self.node(k, t0, c))
    }
    /// Without `where`, which would belong to something further out.
    fn rhs_of_lambda(&mut self) -> P<N> {
        let t0 = self.i;
        self.need(Tok::RArrow)?;
        let e = self.exp()?;
        let g = self.node(K::Grhs, t0, vec![e]);
        Some(self.node(K::Rhs, t0, vec![g]))
    }
    fn alts(&mut self) -> P<Vec<N>> {
        self.block(|p| {
            let t0 = p.i;
            let pat = p.exp()?;
            let r = p.rhs(Tok::RArrow)?;
            Some(p.node(K::Alt, t0, vec![pat, r]))
        })
    }
    fn stmt(&mut self) -> P<N> {
        let t0 = self.i;
        if self.at(Tok::Let) {
            self.next();
            let b = self.binds()?;
            if !self.eat(Tok::In) {
                return Some(self.node(K::LetS, t0, vec![b]));
            }
            let e = self.exp()?;
            return Some(self.node(K::Let, t0, vec![b, e]));
        }
        let e = self.exp()?;
        if self.eat(Tok::LArrow) {
            let r = self.exp()?;
            return Some(self.node(K::Bind, t0, vec![e, r]));
        }
        Some(e)
    }

    fn starts_aexp(&self) -> bool {
        use Tok::*;
        match self.k() {
            Some(VarId | QVarId | ConId | QConId | Underscore | LParen | LUnboxed | LBracket | Int | Frac | Char | Str | IntHash
                | WordHash | DoubleHash | FloatHash | CharHash | StrHash | Tilde | Do | Backslash | Case | Let | If) => true,
            Some(VarSym) => self.text() == "!" && self.prefix_occurrence(),
            Some(At) => self.prefix_occurrence(),
            _ => false,
        }
    }
    fn fexp(&mut self) -> P<N> {
        use Tok::*;
        let t0 = self.i;
        let block = |p: &Self| matches!(p.k(), Some(Do | Backslash | Case | Let | If));
        if block(self) {
            return self.keyword();
        }
        let mut f = self.aexp()?;
        while self.starts_aexp() {
            if self.eat(At) {
                let t = self.atype()?;
                f = self.node(K::TyApp, t0, vec![f, t]);
                continue;
            }
            let e = if block(self) { self.keyword()? } else { self.aexp()? };
            if f.k == K::App && f.t0 as usize == t0 {
                f.c.push(e);
                let c = std::mem::take(&mut f.c);
                f = self.node(K::App, t0, c);
            } else {
                f = self.node(K::App, t0, vec![f, e]);
            }
        }
        Some(f)
    }
    /// An atom and any record braces after it.
    fn aexp(&mut self) -> P<N> {
        let t0 = self.i;
        let mut e = self.atom()?;
        while self.eat(Tok::LBrace) {
            let l = self.sep_by(Tok::RBrace, |p| {
                if p.at(Tok::DotDot) {
                    return Some(p.tok());
                }
                let t0 = p.i;
                let mut c = vec![p.name()?];
                if p.eat(Tok::Equals) {
                    c.push(p.item()?);
                }
                Some(p.node(K::Field, t0, c))
            })?;
            let mut c = vec![e];
            c.extend(l);
            e = self.node(K::Rec, t0, c);
        }
        Some(e)
    }
    fn atom(&mut self) -> P<N> {
        use Tok::*;
        let t0 = self.i;
        match self.k()? {
            VarId if self.peek(1) == Some(At) && self.tight_after() && self.t[self.i + 1].sp.hi == self.t[self.i + 2].sp.lo => {
                let n = self.tok();
                self.next();
                let p = self.aexp()?;
                Some(self.node(K::As, t0, vec![n, p]))
            }
            VarSym | Tilde => self.prefixed(|p| p.aexp()),
            LParen => self.paren(),
            LBracket => self.bracket(),
            LUnboxed => {
                self.next();
                if let Some(n) = self.unboxed_name(t0) {
                    return Some(n);
                }
                let mut l = Vec::new();
                while self.eat(Bar) {
                    l.push(self.hole());
                }
                let start = self.i;
                let mut first = if self.at(RUnboxed) || self.at(Comma) { None } else { Some(self.exp()?) };
                if !l.is_empty() || self.at(Bar) {
                    l.push(first?);
                    while self.eat(Bar) {
                        l.push(self.hole());
                    }
                    self.need(RUnboxed)?;
                    return Some(self.node(K::Sum, t0, l));
                }
                while first.is_some() || !self.eat(RUnboxed) {
                    let e0 = if first.is_some() { start } else { self.i };
                    if first.is_none() && self.at(Comma) {
                        l.push(self.hole());
                    } else {
                        let mut e = if let Some(e) = first.take() { e } else { self.exp()? };
                        if self.eat(RArrow) {
                            let q = self.item()?;
                            e = self.node(K::View, e0, vec![e, q]);
                        }
                        l.push(e);
                    }
                    if self.eat(Comma) {
                        if self.at(RUnboxed) {
                            l.push(self.hole());
                        }
                    } else if !self.at(RUnboxed) {
                        return None;
                    }
                }
                Some(self.node(K::Unboxed, t0, l))
            }
            VarId | QVarId | ConId | QConId | Underscore | Int | Frac | Char | Str | IntHash | WordHash | DoubleHash
            | FloatHash | CharHash | StrHash => Some(self.tok()),
            _ => None,
        }
    }
    /// A missing element.
    fn hole(&self) -> N {
        N { k: K::Hole, ..self.none() }
    }
    fn paren(&mut self) -> P<N> {
        let t0 = self.i;
        self.next();
        // `()`, `(,)`, `(+)`.
        let mut j = self.i;
        while self.t[j].k == Some(Tok::Comma) {
            j += 1;
        }
        if j == self.i && self.at_operator() {
            j += if self.at(Tok::Backquote) { 3 } else { 1 };
        }
        if self.t[j].k == Some(Tok::RParen) {
            while self.i <= j {
                self.next();
            }
            return Some(self.node(K::Atom, t0, vec![]));
        }
        let i0 = self.i;
        if self.at(Tok::Type) || self.word("forall") {
            let k = if self.eat(Tok::Type) { K::TypeArg } else { K::TypeOnly };
            let t = self.ty()?;
            let t = self.node(k, i0, vec![t]);
            self.need(Tok::RParen)?;
            return Some(self.node(K::Paren, t0, vec![t]));
        }
        if self.at_operator() && !self.sym("-") && !(self.sym("!") && self.tight_after()) {
            let op = self.operator()?;
            let e = self.ops()?;
            let s = self.node(K::SectR, i0, vec![op, e]);
            self.need(Tok::RParen)?;
            return Some(self.node(K::Paren, t0, vec![s]));
        }
        let mut c = Vec::new();
        loop {
            if matches!(self.k(), Some(Tok::Comma | Tok::RParen)) {
                c.push(self.hole());
            } else {
                let e0 = self.i;
                let (mut e, op) = self.chain()?;
                if let Some(op) = op {
                    let s = self.node(K::SectL, i0, vec![e, op]);
                    self.need(Tok::RParen)?;
                    return Some(self.node(K::Paren, t0, vec![s]));
                }
                if self.eat(Tok::DColon) {
                    let t = self.ty()?;
                    e = self.node(K::Sig, e0, vec![e, t]);
                } else if self.eat(Tok::RArrow) {
                    let p = self.item()?;
                    e = self.node(K::View, e0, vec![e, p]);
                }
                c.push(e);
            }
            if !self.eat(Tok::Comma) {
                break;
            }
        }
        self.need(Tok::RParen)?;
        Some(self.node(if c.len() == 1 { K::Paren } else { K::Tuple }, t0, c))
    }
    /// An expression, or `f -> p` in a pattern.
    fn item(&mut self) -> P<N> {
        let t0 = self.i;
        let e = self.exp()?;
        if !self.eat(Tok::RArrow) {
            return Some(e);
        }
        let p = self.item()?;
        Some(self.node(K::View, t0, vec![e, p]))
    }
    fn bracket(&mut self) -> P<N> {
        let t0 = self.i;
        self.next();
        if self.eat(Tok::RBracket) {
            return Some(self.node(K::Atom, t0, vec![]));
        }
        let mut c = vec![self.item()?];
        let mut k = K::List;
        if self.eat(Tok::Bar) {
            k = K::Comp;
            loop {
                c.push(self.stmt()?);
                if !self.eat(Tok::Comma) {
                    break;
                }
            }
        }
        while self.eat(Tok::Comma) {
            c.push(self.item()?);
        }
        if self.eat(Tok::DotDot) {
            k = if c.len() == 2 { K::SeqBy } else { K::Seq };
            if !self.at(Tok::RBracket) {
                c.push(self.exp()?);
            }
        }
        self.need(Tok::RBracket)?;
        Some(self.node(k, t0, c))
    }
}

pub fn around(l: &[N]) -> Option<Span> {
    let (a, b) = (l.first()?, l.last()?);
    Some(Span::new(a.sp.lo, b.sp.hi))
}

/// Operands with operators between them.
fn chain_of(l: &[N]) -> N {
    match l {
        [one] => one.clone(),
        _ => N { k: K::Ops, sp: around(l).unwrap(), t0: l[0].t0, t1: l[l.len() - 1].t1, c: l.to_vec() },
    }
}

/// Puts the clauses of a function next to each other in one node.
fn join_clauses(l: Vec<N>, p: &Tree) -> Vec<N> {
    let name = |n: &N| {
        (n.c[0].t0..n.c[0].t1).map(|i| p.t[i as usize]).find(|t| matches!(t.k, Some(Tok::VarId | Tok::VarSym | Tok::Tilde)))
            .map(|t| &p.src[t.sp.lo as usize..t.sp.hi as usize])
    };
    let mut out: Vec<N> = Vec::new();
    for n in l {
        if !matches!(n.k, K::Clause | K::Infix) {
            out.push(n);
            continue;
        }
        // Without arguments they are definitions of their own.
        match out.last_mut().filter(|o| o.k == K::Funs && n.c.len() > 2 && name(&o.c[0]) == name(&n)) {
            Some(o) => {
                (o.sp.hi, o.t1) = (n.sp.hi, n.t1);
                o.c.push(n);
            }
            None => out.push(N { k: K::Funs, c: vec![n.clone()], ..n }),
        }
    }
    out
}
