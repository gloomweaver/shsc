//! How each construct is laid out. The choices are those of Ormolu 0.9.
use super::ops::{Dir, Op};
use super::print::{Printer, W};
use super::tree::{around, K, N};
use crate::lexer::Tok;
use crate::span::Span;

#[derive(Clone, Copy, PartialEq)]
enum Group {
    Fun,
    Bind,
    Case,
    Lambda,
}

/// Places of an expression that change how its parts go in.
#[derive(Clone, Copy, PartialEq)]
struct Ctx {
    /// It is the function of an application.
    head: bool,
    /// It is a statement, so closing brackets have to go in.
    stmt: bool,
}
const PLAIN: Ctx = Ctx { head: false, stmt: false };

fn there(n: &N) -> bool {
    n.k != K::None
}
fn end(s: Span) -> Span {
    Span::new(s.hi, s.hi)
}

impl Printer<'_> {
    fn text(&self, n: &N) -> String {
        let l = &self.toks[n.t0 as usize..n.t1 as usize];
        l.iter().filter(|t| !matches!(t.k, Some(Tok::VLBrace | Tok::VRBrace | Tok::VSemi)))
            .map(|t| if t.k == Some(Tok::RArrow) { "->" } else { &self.src[t.sp.lo as usize..t.sp.hi as usize] }).collect()
    }
    /// The name without backquotes or parentheses.
    fn bare(&self, n: &N) -> String {
        let s = self.text(n);
        let s = s.strip_prefix('\'').unwrap_or(&s);
        s.trim_matches('`').strip_prefix('(').and_then(|s| s.strip_suffix(')')).map_or(s.trim_matches('`').to_string(), str::to_string)
    }
    fn name(&mut self, n: &N) {
        self.node(n, |p, n| p.leaf(n));
    }
    fn leaf(&mut self, n: &N) {
        let s = self.text(n);
        if s.starts_with('"') && s.contains('\\') {
            return self.gaps(&s);
        }
        // `(#` is a bracket of its own with some extensions.
        let s = if self.unboxed && s.starts_with("(#") && !s.starts_with("(#,") { format!("( {} )", &s[1..s.len() - 1]) } else { s };
        // `'T'` would be a character.
        if self.toks[n.t0 as usize].k == Some(Tok::Tick) && s.chars().nth(2) == Some('\'') {
            return self.atom(&format!("' {}", &s[1..]));
        }
        self.atom(&s);
    }
    /// A string over several lines: each piece between gaps on its own.
    fn gaps(&mut self, s: &str) {
        let mut parts = Vec::new();
        let (mut from, mut i, b) = (0, 1, s.as_bytes());
        while i < b.len() {
            if b[i] != b'\\' {
                i += 1;
            } else if b[i + 1].is_ascii_whitespace() {
                parts.push(&s[from..i]);
                i += 1 + s[i + 1..].find('\\').unwrap() + 1;
                from = i;
            } else {
                // `\\^\\` is one character.
                i += if b[i + 1] == b'^' { 3 } else { 2 };
            }
        }
        parts.push(&s[from..]);
        if !s.contains('\n') {
            return self.atom(&parts.join("\\ \\"));
        }
        self.here(|p| {
            for (i, t) in parts.iter().enumerate() {
                let (a, z) = (if i > 0 { "\\" } else { "" }, if i + 1 < parts.len() { "\\" } else { "" });
                if i > 0 {
                    p.newline();
                }
                p.atom(&format!("{a}{t}{z}"));
            }
        });
    }

    // ----- types -----

    pub fn ty(&mut self, n: &N) {
        self.node(n, |p, n| p.ty_in(n));
    }
    fn ty_in(&mut self, n: &N) {
        let item = |p: W, t: &N| p.here(|p| p.ty(t));
        match n.k {
            K::Forall => {
                self.forall(&n.c[0]);
                self.soft();
                self.ty(&n.c[1]);
            }
            K::Qual | K::Fun => {
                if n.k == K::Qual { self.context(&n.c[0]) } else { self.ty(&n.c[0]) }
                self.space();
                self.multiplicity(&n.c[2]);
                self.txt(if n.k == K::Fun { "->" } else { "=>" });
                self.soft();
                // Arrows after each other are one list.
                if n.c[1].k == n.k { self.ty_in(&n.c[1]) } else { self.ty(&n.c[1]) }
            }
            K::App => self.across(&[around(&n.c).unwrap()], |p| {
                p.here(|p| {
                    p.ty(&n.c[0]);
                    p.soft();
                    p.inci(|p| p.sep(&n.c[1..], |p| p.soft(), |p, t| p.ty(t)));
                })
            }),
            K::KindApp => self.here(|p| {
                p.ty(&n.c[0]);
                p.soft();
                p.inci(|p| p.ty(&n.c[1]));
            }),
            K::KindArg => {
                self.txt("@");
                self.ty(&n.c[0]);
            }
            K::Inferred => self.enclosed("{", "}", false, |p| p.ty(&n.c[0])),
            K::List if n.c.len() == 1 => self.across(&[n.c[0].sp], |p| p.enclosed("[", "]", false, |p| p.ty(&n.c[0]))),
            K::List => self.enclosed("[", "]", false, |p| p.sep(&n.c, |p| p.comma(), item)),
            K::Tuple => self.enclosed("(", ")", false, |p| p.sep(&n.c, |p| p.comma(), item)),
            K::Sum => self.sum(&n.c, item),
            K::Unboxed => self.hashes(false, |p| p.sep(&n.c, |p| p.comma(), item)),
            K::Tick => {
                let l = &n.c[0];
                let (open, close) = if l.k == K::List { ("'[", "]") } else { ("'(", ")") };
                self.enclosed(open, close, false, |p| {
                    // `'['a` would begin with a character.
                    if p.ticked(&l.c[0]) {
                        p.space();
                    }
                    p.sep(&l.c, |p| p.comma(), item);
                });
            }
            K::Paren => self.in_parens(n, false, |p| p.ty(&n.c[0])),
            K::Sig => self.here(|p| {
                p.ty(&n.c[0]);
                p.space();
                p.txt("::");
                p.soft();
                p.inci(|p| p.ty(&n.c[1]));
            }),
            K::Prefix => {
                let sign = self.text(&n.c[0]);
                self.txt(&sign);
                self.ty(&n.c[1]);
            }
            K::Ops => {
                let t = self.grouped(n);
                self.type_chain(&t);
            }
            K::RecFields => self.fields(n),
            _ => self.leaf(n),
        }
    }
    fn type_chain(&mut self, t: &Op) {
        let (l, ops) = match t {
            Op::Leaf(n) => return self.ty(n),
            Op::Chain(l, ops) => (l, ops),
        };
        self.across(&[t.span()], |p| {
            p.type_chain(&l[0]);
            for ((op, _), y) in ops.iter().zip(&l[1..]) {
                p.place(false, |p| {
                    p.name(op);
                    p.space();
                    p.type_chain(y);
                });
            }
        });
    }
    /// A chain of operators by their precedence.
    fn grouped<'n>(&self, n: &'n N) -> Op<'n> {
        let (l, ops): (Vec<_>, Vec<_>) = n.c.iter().enumerate().partition(|(i, _)| i % 2 == 0);
        let ops = ops.into_iter().map(|(_, o)| {
            let s = self.bare(o);
            let f = self.fix.get(&s).or_else(|| self.fix.get(s.trim_start_matches(|c: char| c.is_alphanumeric() || "._'".contains(c))).filter(|_| s.contains('.')));
            (o, f.copied().unwrap_or((Dir::L, 9)))
        });
        let ops = ops.collect();
        Op::build(l.into_iter().map(|x| x.1).collect(), ops)
    }
    /// Whether a type begins with an apostrophe.
    fn ticked(&self, n: &N) -> bool {
        match n.k {
            K::Tick => true,
            K::App => self.ticked(&n.c[0]),
            K::Atom => matches!(self.toks[n.t0 as usize].k, Some(Tok::Tick | Tok::Char)),
            _ => false,
        }
    }
    fn multiplicity(&mut self, m: &N) {
        if there(m) {
            self.ty(m);
            self.space();
        }
    }
    /// What stands before `=>` always has parentheses.
    fn context(&mut self, n: &N) {
        if matches!(n.k, K::Paren | K::Tuple) || self.text(n) == "()" {
            return self.ty(n);
        }
        self.node(n, |p, n| p.enclosed("(", ")", false, |p| p.ty_in(n)));
    }
    /// Parentheses in the source. Comments inside count for the layout.
    fn in_parens(&mut self, n: &N, far: bool, f: impl FnOnce(&mut Self)) {
        let mut l = self.comments_in(n.sp);
        l.push(n.c[0].sp);
        self.across(&l, |p| p.enclosed("(", ")", far, f));
    }
    fn binder(&mut self, n: &N) {
        self.node(n, |p, n| match (n.k, n.c.first().map(|c| c.k)) {
            (K::KindArg, _) => {
                p.txt("@");
                p.binder(&n.c[0]);
            }
            (K::Paren | K::Inferred, Some(K::Sig)) => p.enclosed(if n.k == K::Paren { "(" } else { "{" }, if n.k == K::Paren { ")" } else { "}" }, false, |p| {
                let s = &n.c[0];
                p.ty(&s.c[0]);
                p.space();
                p.txt("::");
                p.soft();
                p.inci(|p| p.ty(&s.c[1]));
            }),
            _ => p.ty_in(n),
        });
    }
    fn forall(&mut self, b: &N) {
        if b.c.is_empty() {
            return self.txt("forall.");
        }
        self.across(&[around(&b.c).unwrap()], |p| {
            p.txt("forall");
            p.soft();
            p.inci(|p| {
                p.here(|p| p.sep(&b.c, |p| p.soft(), |p, v| p.here(|p| p.binder(v))));
                if p.toks[b.t1 as usize].k == Some(Tok::RArrow) {
                    p.space();
                    p.txt("->");
                } else {
                    p.txt(".");
                }
            });
        });
    }
    /// ` :: type`
    fn ascription(&mut self, t: &N) {
        self.inci(|p| {
            p.space();
            p.txt("::");
            p.soft();
            p.ty(t);
        });
    }

    // ----- expressions -----

    fn exp(&mut self, n: &N) {
        self.exp_at(n, PLAIN);
    }
    fn exp_at(&mut self, n: &N, c: Ctx) {
        self.node(n, |p, n| p.exp_in(n, c));
    }
    fn exp_in(&mut self, n: &N, cx: Ctx) {
        let far = cx.stmt;
        match n.k {
            K::App => self.app(n, cx),
            K::TyApp => {
                self.exp(&n.c[0]);
                self.soft();
                self.inci(|p| {
                    p.txt("@");
                    p.ty(&n.c[1]);
                });
            }
            K::Ops => {
                let t = self.grouped(n);
                self.chain(&t, far);
            }
            K::Neg => {
                self.txt("-");
                self.exp(&n.c[0]);
            }
            K::Lam => {
                let i = n.c.len() - 1;
                self.equation(Group::Lambda, None, false, &n.c[..i], &n.c[i]);
            }
            K::LamCase => {
                self.txt("\\case");
                self.alts(&n.c, cx);
            }
            K::LamCases => {
                self.txt("\\cases");
                self.alts(&n.c, cx);
            }
            K::Case => {
                self.txt("case");
                self.space();
                self.exp(&n.c[0]);
                self.space();
                self.txt("of");
                self.alts(&n.c[1..], cx);
            }
            K::Let => self.here(|p| {
                p.txt("let");
                p.space();
                p.with_braces(false, |p| p.here(|p| p.binds(&n.c[0])));
                if p.multi {
                    p.newline();
                    p.txt(" ");
                } else {
                    p.space();
                }
                p.txt("in");
                p.space();
                p.here(|p| p.exp(&n.c[1]));
            }),
            K::If => {
                self.txt("if");
                self.space();
                self.exp(&n.c[0]);
                self.soft();
                self.inci(|p| {
                    p.branch(&n.c[1], &n.c[2]);
                    p.soft();
                    p.branch(&n.c[3], &n.c[4]);
                });
            }
            K::MultiIf => {
                self.txt("if");
                self.soft();
                self.inner(cx, |p| p.sep(&n.c, |p| p.soft(), |p, g| p.node(g, |p, g| p.guarded(false, Group::Case, g))));
            }
            K::Do => {
                self.txt("do");
                self.soft();
                let Some(all) = around(&n.c) else { return self.txt("{}") };
                let ub = !self.multi;
                self.inner(cx, |p| p.at(all, |p| {
                    let last = n.c.last().unwrap().sp;
                    p.block(&n.c, |p, s| {
                        let b = p.braces || ub && s.sp != last;
                        p.with_braces(b, |p| p.spaced(s, |p, s| p.stmt_in(s, true)));
                    });
                }));
            }
            K::Tuple if n.c.iter().any(|c| c.k == K::Hole) => self.in_layout(false, |p| {
                p.enclosed("(", ")", far, |p| p.sep(&n.c, |p| p.txt(","), |p, e| if e.k != K::Hole { p.here(|p| p.exp(e)) }))
            }),
            K::Tuple => self.enclosed("(", ")", far, |p| p.sep(&n.c, |p| p.comma(), |p, e| p.here(|p| p.exp(e)))),
            K::Sum => self.sum(&n.c, |p, e| p.here(|p| p.exp(e))),
            K::Unboxed if n.c.iter().any(|c| c.k == K::Hole) => self.in_layout(false, |p| {
                p.hashes(far, |p| p.sep(&n.c, |p| p.txt(","), |p, e| if e.k != K::Hole { p.here(|p| p.exp(e)) }))
            }),
            K::Unboxed => self.hashes(far, |p| p.sep(&n.c, |p| p.comma(), |p, e| p.here(|p| p.exp(e)))),
            K::List => self.enclosed("[", "]", far, |p| p.sep(&n.c, |p| p.comma(), |p, e| p.here(|p| p.exp(e)))),
            K::Paren => self.in_parens(n, far, |p| p.node(&n.c[0], |p, e| p.with_braces(false, |p| p.exp_in(e, PLAIN)))),
            K::SectL | K::SectR => {
                self.exp(&n.c[0]);
                self.soft();
                self.inci(|p| p.exp(&n.c[1]));
            }
            K::Seq | K::SeqBy => self.enclosed("[", "]", far, |p| {
                let from = if n.k == K::Seq { 1 } else { 2 };
                p.sep(&n.c[..from], |p| p.comma(), |p, e| p.exp(e));
                p.soft();
                p.txt("..");
                if let Some(to) = n.c.get(from) {
                    p.space();
                    p.exp(to);
                }
            }),
            K::Comp => self.comprehension(n, far),
            K::Rec => {
                self.exp(&n.c[0]);
                self.soft();
                self.inci(|p| p.enclosed("{", "}", false, |p| p.sep(&n.c[1..], |p| p.comma(), |p, f| p.here(|p| p.field(f, false)))));
            }
            K::Sig => self.here(|p| {
                p.exp(&n.c[0]);
                p.space();
                p.txt("::");
                p.soft();
                p.inci(|p| p.ty(&n.c[1]));
            }),
            // Only patterns have these.
            K::As | K::Prefix | K::View | K::TypeArg | K::TypeOnly => self.pat_in(n),
            K::Bind | K::LetS => self.stmt_in(n, false),
            _ => self.leaf(n),
        }
    }
    /// Indents the block of an expression.
    fn inner(&mut self, cx: Ctx, f: impl FnOnce(&mut Self)) {
        self.inci(|p| p.inci_if(cx.head, f));
    }

    fn field(&mut self, f: &N, pat: bool) {
        self.node(f, |p, f| {
            if f.k != K::Field {
                return p.leaf(f);
            }
            p.name(&f.c[0]);
            let Some(v) = f.c.get(1) else { return };
            p.space();
            p.txt("=");
            if pat {
                p.soft();
                return p.inci(|p| p.pat(v));
            }
            let hang = p.same_line(f.c[0].sp, v.sp) && p.hangs(v);
            p.place(hang, |p| p.exp(v));
        });
    }

    fn app(&mut self, n: &N, cx: Ctx) {
        // Applications of applications are one.
        let mut l: Vec<&N> = n.c.iter().collect();
        while l[0].k == K::App {
            let inner = l.remove(0);
            l.splice(0..0, inner.c.iter());
        }
        let (f, args) = (l[0], &l[1..]);
        let (last, init) = args.split_last().unwrap();
        let init_span = Span::new(f.sp.lo, last.sp.lo);
        let head = Ctx { head: true, ..cx };
        if self.one_line(init_span) && self.hangs(last) {
            self.with_braces(true, |p| p.across(&[init_span], |p| {
                p.exp_at(f, head);
                p.soft();
                p.sep(init, |p| p.soft(), |p, a| p.exp(a));
            }));
            return self.place(true, |p| p.exp(last));
        }
        let b = self.braces || !self.multi;
        self.with_braces(b, |p| {
            p.exp_at(f, head);
            p.soft();
            p.inci(|p| p.sep(init, |p| p.soft(), |p, a| p.exp(a)));
        });
        self.inci(|p| {
            if !init.is_empty() {
                p.soft();
            }
            p.exp(last);
        });
    }

    fn chain(&mut self, t: &Op, far: bool) {
        let Op::Chain(l, ops) = t else {
            let Op::Leaf(n) = t else { unreachable!() };
            return self.exp_at(n, Ctx { head: false, stmt: far });
        };
        let hang_last = |p: &Self, a: &Op, z: &Op| matches!(z, Op::Leaf(n) if p.one_line(Span::new(a.span().lo, n.sp.lo)) && p.hangs(n));
        let hang = hang_last(self, &l[0], &l[l.len() - 1]);
        // `f $` at the end of a line, instead of `$` at the start of the next.
        let splits = |f: &(&N, (Dir, u32))| f.1 == (Dir::R, 0);
        let trailing = !hang
            && (ops.len() == 1 || self.hangs(t.last()))
            && !ops.iter().any(|o| self.has_before(o.0.sp))
            && ops.iter().zip(l).all(|(o, a)| splits(o) && self.one_line(a.span()) && a.last().k != K::Do);
        self.across(&[t.span()], |p| {
            let b = trailing || !p.multi || hang;
            let first = |p: W, b: bool| p.with_braces(b, |p| p.chain(&l[0], far));
            first(p, b);
            if trailing {
                return p.stairs(l, ops);
            }
            for (i, (op, _)) in ops.iter().enumerate() {
                let y = &l[i + 1];
                let b = if i + 1 < ops.len() { b } else { p.braces };
                p.place(hang, |p| {
                    p.exp(op);
                    p.space();
                    p.with_braces(b, |p| p.chain(y, false));
                });
            }
        });
    }
    fn stairs(&mut self, l: &[Op], ops: &[(&N, (Dir, u32))]) {
        let Some((op, _)) = ops.first() else { return };
        self.space();
        self.exp(op);
        let (a, y) = (&l[0], &l[1]);
        let last = ops.len() == 1;
        let hang = last && !self.one_line(y.span())
            && matches!(y, Op::Leaf(n) if self.one_line(Span::new(a.span().lo, n.sp.lo)) && self.hangs(n));
        self.place(hang, |p| {
            let b = p.braces || !last;
            p.with_braces(b, |p| p.chain(y, false));
            p.stairs(&l[1..], &ops[1..]);
        });
    }

    /// Whether an expression may start on the line of what it belongs to, with its
    /// own lines below.
    fn hangs(&self, n: &N) -> bool {
        match n.k {
            K::Lam => {
                let pats = &n.c[..n.c.len() - 1];
                self.one_line(around(pats).unwrap())
            }
            K::LamCase | K::LamCases | K::Case | K::Do => true,
            K::Ops => self.text(&n.c[n.c.len() - 2]) == "$" && self.hangs(&n.c[n.c.len() - 1]),
            K::App => self.hangs(&n.c[n.c.len() - 1]),
            _ => false,
        }
    }

    fn branch(&mut self, word: &N, e: &N) {
        let s = self.text(word);
        self.at(word.sp, |p| p.txt(&s));
        self.space();
        let between = Span::new(word.sp.hi, e.sp.lo);
        let hang = self.comments_in(between).is_empty() && self.hangs(e);
        self.across(&[word.sp, e.sp], |p| p.place(hang, |p| p.exp(e)));
    }

    fn comprehension(&mut self, n: &N, far: bool) {
        let body = |p: W| {
            p.here(|p| p.stmt(&n.c[0]));
            p.soft();
            p.txt("|");
            p.space();
            p.here(|p| p.sep(&n.c[1..], |p| p.comma(), |p, s| p.here(|p| p.stmt(s))));
        };
        self.here(|p| {
            p.txt("[");
            if !p.multi {
                body(p);
                return p.txt("]");
            }
            p.space();
            let rest = |p: W| {
                body(p);
                p.newline();
                p.txt("]");
            };
            if far { p.here(rest) } else { rest(p) }
        });
    }

    fn stmt(&mut self, n: &N) {
        self.node(n, |p, n| p.stmt_in(n, false));
    }
    fn stmt_in(&mut self, n: &N, far: bool) {
        match n.k {
            K::Bind => {
                let (l, e) = (&n.c[0], &n.c[1]);
                self.pat(l);
                self.space();
                self.txt("<-");
                let hang = self.same_line(l.sp, e.sp) && self.hangs(e);
                self.across(&[l.sp, e.sp], |p| p.place(hang, |p| p.exp(e)));
            }
            K::LetS => {
                self.txt("let");
                self.space();
                self.here(|p| p.binds(&n.c[0]));
            }
            _ => self.exp_in(n, Ctx { head: false, stmt: far }),
        }
    }

    // ----- patterns -----

    fn pat(&mut self, n: &N) {
        self.node(n, |p, n| p.pat_in(n));
    }
    fn pat_in(&mut self, n: &N) {
        match n.k {
            K::Prefix => {
                let sign = self.text(&n.c[0]);
                self.txt(&sign);
                self.pat(&n.c[1]);
            }
            K::As => {
                self.name(&n.c[0]);
                self.txt("@");
                self.pat(&n.c[1]);
            }
            K::Paren => self.node(&n.c[0], |p, x| p.enclosed("(", ")", true, |p| p.pat_in(x))),
            K::List => self.enclosed("[", "]", true, |p| p.sep(&n.c, |p| p.comma(), |p, x| p.pat(x))),
            K::Tuple => self.enclosed("(", ")", true, |p| p.sep(&n.c, |p| p.comma(), |p, x| p.here(|p| p.pat(x)))),
            K::Sum => self.sum(&n.c, |p, x| p.here(|p| p.pat(x))),
            K::Unboxed => self.hashes(true, |p| p.sep(&n.c, |p| p.comma(), |p, x| p.here(|p| p.pat(x)))),
            K::App | K::TyApp => self.here(|p| {
                let (mut l, mut f) = (Vec::new(), n);
                while matches!(f.k, K::App | K::TyApp) {
                    let ty = f.k == K::TyApp;
                    l.splice(0..0, f.c[1..].iter().map(|x| (ty, x)));
                    f = &f.c[0];
                }
                p.name(f);
                p.soft();
                p.inci(|p| p.here(|p| p.sep(&l, |p| p.soft(), |p, (ty, x)| p.here(|p| {
                    if *ty {
                        p.txt("@");
                        p.ty(x);
                    } else {
                        p.pat(x);
                    }
                }))));
            }),
            K::Rec => {
                self.name(&n.c[0]);
                self.soft();
                self.inci(|p| p.enclosed("{", "}", false, |p| p.sep(&n.c[1..], |p| p.comma(), |p, f| p.field(f, true))));
            }
            K::Ops => self.pat_ops(&n.c),
            K::TypeArg => {
                self.txt("type");
                self.space();
                self.ty(&n.c[0]);
            }
            K::TypeOnly => self.ty(&n.c[0]),
            K::View => self.here(|p| {
                p.exp(&n.c[0]);
                p.space();
                p.txt("->");
                p.soft();
                p.inci(|p| p.pat(&n.c[1]));
            }),
            K::Sig => {
                self.pat(&n.c[0]);
                self.ascription(&n.c[1]);
            }
            K::Neg => {
                self.txt("-");
                self.name(&n.c[0]);
            }
            _ => self.leaf(n),
        }
    }
    /// `a : b : c`, grouped to the left as they are read.
    fn pat_ops(&mut self, l: &[N]) {
        let [init @ .., op, r] = l else { unreachable!() };
        self.across(&[around(l).unwrap()], |p| {
            match init {
                [one] => p.pat(one),
                _ => p.at(around(init).unwrap(), |p| p.pat_ops(init)),
            }
            p.soft();
            p.inci(|p| {
                p.name(op);
                p.space();
                p.pat(r);
            });
        });
    }

    // ----- equations -----

    fn alts(&mut self, l: &[N], cx: Ctx) {
        self.soft();
        let ub = self.braces || cx.stmt && !self.multi && !cx.head || l.is_empty();
        self.with_braces(ub, |p| p.inner(cx, |p| p.block(l, |p, a| p.with_braces(ub || p.braces, |p| {
            p.node(a, |p, a| {
                let i = a.c.len() - 1;
                p.equation(Group::Case, None, false, &a.c[..i], &a.c[i])
            })
        }))));
    }

    /// One equation, alternative or lambda.
    fn equation(&mut self, g: Group, name: Option<&N>, infix: bool, pats: &[N], rhs: &N) {
        let pat_span = around(pats);
        let mut far = false;
        match (name, pat_span) {
            (Some(f), None) => self.name(f),
            (_, Some(sp)) => {
                let all = if infix { sp } else { name.map_or(sp, |f| f.sp.to(sp)) };
                let all = pats.iter().fold(all, |a, p| a.to(p.sp));
                far = !self.one_line(all);
                self.across(&[all], |p| match (name, g) {
                    (Some(f), _) => p.head(infix, far, |p| p.name(f), pats, |p, x| p.pat(x)),
                    (_, Group::Lambda) => {
                        p.txt("\\");
                        if pats[0].k == K::Prefix {
                            p.space();
                        }
                        p.here(|p| p.sep(pats, |p| p.soft(), |p, x| p.pat(x)));
                    }
                    _ => {
                        p.pat(&pats[0]);
                        if pats.len() > 1 {
                            p.soft();
                            p.inci(|p| p.sep(&pats[1..], |p| p.soft(), |p, x| p.pat(x)));
                        }
                    }
                });
            }
            _ => {}
        }
        let (rs, wh) = match rhs.c.split_last() {
            Some((w, l)) if w.k == K::Where => (l, Some(w)),
            _ => (&rhs.c[..], None),
        };
        // The part after `=` or `->`, without that.
        let body = Span::new(rs[0].c[0].sp.lo, rhs_end(rs));
        let guards = rs[0].c.len() > 1;
        let last = pats.iter().map(|p| p.sp).max_by_key(|s| s.hi).or(if g == Group::Bind { None } else { name.map(|n| n.sp) });
        let breaks = |p: &Self, r: &N| match &r.c[..r.c.len() - 1] {
            [] => false,
            [one] => !p.one_line(one.sp),
            _ => true,
        };
        let split = last.is_some_and(|l| rs.iter().any(|r| breaks(self, r)) || !self.same_line(l, body));
        let hang = !split && rs.len() == 1 && self.hangs(rs[0].c.last().unwrap());
        self.inci_if(far, |p| {
            if !guards {
                p.space();
                let sign = if matches!(g, Group::Fun | Group::Bind) { "=" } else { "->" };
                p.inci(|p| p.txt(sign));
            }
            let whole = last.map_or(body, |l| end(l).to(body));
            p.across(&[whole], |p| p.place(hang, |p| p.sep(rs, |p| p.soft(), |p, r| p.node(r, |p, r| p.guarded(hang, g, r)))));
            let Some(w) = wh else { return };
            p.inci(|p| {
                p.soft();
                p.at(w.c[0].sp, |p| p.txt("where"));
                p.soft();
                p.inci(|p| p.binds(&w.c[1]));
            });
        });
    }
    /// The left side of a definition: a name with arguments, or an operator between two.
    fn head(&mut self, infix: bool, far: bool, name: impl Fn(&mut Self), args: &[N], f: impl Fn(&mut Self, &N)) {
        let mut rest = args;
        if infix {
            let (a, b) = (&args[0], &args[1]);
            rest = &args[2..];
            let two = |p: &mut Self| {
                f(p, a);
                p.soft();
                p.inci(|p| p.here(|p| {
                    name(p);
                    p.space();
                    f(p, b);
                }));
            };
            if rest.is_empty() {
                return two(self);
            }
            self.enclosed("(", ")", false, two);
        } else {
            name(self);
        }
        if !rest.is_empty() {
            self.soft();
            self.inci_if(far, |p| p.here(|p| p.sep(rest, |p| p.soft(), |p, x| p.here(|p| f(p, x)))));
        }
    }
    /// Guards, if there are any, and the body.
    fn guarded(&mut self, parent_hangs: bool, g: Group, r: &N) {
        let (body, guards) = r.c.split_last().unwrap();
        let Some(last) = guards.last() else { return self.exp(body) };
        self.txt("|");
        self.space();
        self.here(|p| p.sep(guards, |p| p.comma(), |p, s| p.here(|p| p.stmt(s))));
        self.space();
        let sign = if matches!(g, Group::Fun | Group::Bind) { "=" } else { "->" };
        self.inci(|p| p.txt(sign));
        let hang = self.same_line(last.sp, body.sp) && self.hangs(body);
        self.inci_if(!parent_hangs, |p| p.place(hang, |p| p.exp(body)));
    }

    fn binds(&mut self, b: &N) {
        if b.c.is_empty() {
            return if self.multi { () } else { self.txt("{}") };
        }
        self.at(b.sp, |p| {
            let last = b.c.last().unwrap().sp;
            let ub = !p.multi;
            p.here(|p| p.block(&b.c, |p, d| {
                let b = p.braces || ub && d.sp != last;
                p.with_braces(b, |p| p.spaced(d, |p, d| p.decl_in(d)));
            }));
        });
    }

    // ----- declarations -----

    /// Declarations with blank lines between those that do not belong together.
    /// With `keep`, only where the source has them.
    pub fn decls(&mut self, l: &[N], keep: bool) {
        if !self.multi {
            return self.block(l, |p, d| p.node(d, |p, d| p.decl_in(d)));
        }
        let mut i = 0;
        let mut prev: Option<(Span, bool)> = None;
        while i < l.len() {
            let mut j = i + 1;
            while j < l.len() && (self.goes_with(&l[i], &l[j]) || self.goes_with(&l[j - 1], &l[j]) || !keep && l[j - 1].k == K::TypeSig && l[j].k == K::TypeSig) {
                j += 1;
            }
            let doc = l[i..j].iter().any(|d| self.documented(d.sp));
            if let Some((sp, was_doc)) = prev {
                self.newline();
                let apart = self.lines.of(l[i].sp.lo) >= self.lines.of(sp.hi) + 2;
                if !keep || apart || doc || was_doc {
                    self.newline();
                }
            }
            for (k, d) in l[i..j].iter().enumerate() {
                if k > 0 {
                    self.newline();
                }
                self.node(d, |p, d| p.with_braces(false, |p| p.decl_in(d)));
            }
            prev = Some((l[j - 1].sp, doc));
            i = j;
        }
    }
    fn documented(&self, s: Span) -> bool {
        self.notes.before.get(&(s.lo, s.hi)).is_some_and(|l| l.iter().any(|c| c.doc))
    }
    /// What a declaration is about, to keep it with others about the same.
    fn about(&self, n: &N) -> Vec<String> {
        match n.k {
            K::TypeSig => n.c[..n.c.len() - 1].iter().map(|x| self.bare(x)).collect(),
            K::Funs => vec![self.bare(&n.c[0].c[0])],
            K::PatBind => {
                let mut l = Vec::new();
                self.vars(&n.c[0], &mut l);
                l
            }
            K::Data if there(&n.c[6]) && self.text(&n.c[6]) == "instance" => vec![],
            K::Data => vec![self.head_name(&n.c[2])],
            K::Family => vec![self.head_name(&n.c[1])],
            K::DefaultSig | K::PatSig => self.about(&n.c[0]),
            K::PatSyn | K::PatSynRec | K::PatSynInfix => vec![self.bare(&n.c[0])],
            K::Class => vec![self.head_name(&n.c[1])],
            K::Syn | K::KindSig => vec![self.head_name(&n.c[0])],
            K::Pragma => {
                let s = self.text(n);
                let mut w = s.trim_start_matches("{-#").trim_end_matches("#-}").split(|c: char| c.is_whitespace() || c == ',').filter(|w| !w.is_empty());
                let kind = w.next().unwrap_or_default().to_uppercase();
                if !["INLINE", "NOINLINE", "NOTINLINE", "INLINABLE", "INLINEABLE", "OPAQUE", "SPECIALIZE", "SPECIALISE", "SCC", "ANN", "WARNING", "DEPRECATED"].contains(&kind.as_str()) {
                    return vec![];
                }
                let skip = ["INLINE", "NOINLINE", "CONLIKE", "type", "instance"];
                let w = w.filter(|w| !w.starts_with('[') && !skip.contains(w)).map(|w| w.trim_matches(['(', ')']).to_string());
                if ["WARNING", "DEPRECATED"].contains(&kind.as_str()) { w.skip_while(|w| w == "in" || w.starts_with('"')).take_while(|w| !w.starts_with(['"', '['])).collect() } else { w.take(1).collect() }
            }
            _ => vec![],
        }
    }
    fn vars(&self, n: &N, out: &mut Vec<String>) {
        if n.k == K::Atom {
            out.push(self.text(n));
        }
        n.c.iter().for_each(|c| self.vars(c, out));
    }
    fn head_name(&self, n: &N) -> String {
        self.bare(&split_head(n).1)
    }
    fn goes_with(&self, a: &N, b: &N) -> bool {
        let prag = |n: &N| n.k == K::Pragma;
        let body = |n: &N| matches!(n.k, K::Funs | K::PatBind);
        let sig = |n: &N| matches!(n.k, K::TypeSig | K::DefaultSig | K::PatSig);
        let ok = match (a.k, b.k) {
            (K::TypeSig, K::DefaultSig) | (K::DefaultSig, K::TypeSig) => true,
            (K::PatSig, _) => prag(b) || matches!(b.k, K::PatSyn | K::PatSynRec | K::PatSynInfix),
            (K::TypeSig | K::DefaultSig, _) => body(b) || prag(b),
            (K::Pragma, _) => body(b) || prag(b) || b.k == K::Data || sig(b),
            (K::KindSig, _) => matches!(b.k, K::Data | K::Class | K::Syn | K::Family),
            _ => prag(b) && (body(a) || a.k == K::Data),
        };
        ok && {
            let l = self.about(a);
            self.about(b).iter().any(|x| l.contains(x))
        }
    }

    fn decl_in(&mut self, n: &N) {
        match n.k {
            K::TypeSig => {
                let (t, names) = n.c.split_last().unwrap();
                self.name(&names[0]);
                self.inci_if(names.len() > 1, |p| {
                    for x in &names[1..] {
                        p.comma();
                        p.name(x);
                    }
                    p.ascription(t);
                });
            }
            K::DefaultSig => {
                self.txt("default");
                self.space();
                self.decl_in(&n.c[0]);
            }
            K::PatSig => {
                self.txt("pattern");
                let s = &n.c[0];
                let (t, names) = s.c.split_last().unwrap();
                let body = |p: W| {
                    p.sep(names, |p| p.comma(), |p, x| p.name(x));
                    p.ascription(t);
                };
                if names.len() > 1 {
                    self.soft();
                    self.inci(body);
                } else {
                    self.space();
                    body(self);
                }
            }
            K::PatSyn | K::PatSynRec | K::PatSynInfix => self.synonym(n),
            K::Role => {
                self.txt("type role");
                self.soft();
                self.inci(|p| {
                    p.name(&n.c[0]);
                    p.soft();
                    p.inci(|p| p.here(|p| p.sep(&n.c[1..], |p| p.soft(), |p, r| p.name(r))));
                });
            }
            K::Family => self.family(n),
            K::TyInst => {
                self.txt(if there(&n.c[0]) { "type instance" } else { "type" });
                self.soft();
                self.inci(|p| p.type_equation(&n.c[1]));
            }
            K::Funs => self.clauses(&n.c),
            K::PatBind => self.equation(Group::Bind, None, false, &n.c[..1], &n.c[1]),
            K::Fixity => {
                for x in n.c[..2].iter().filter(|x| there(x)) {
                    let s = self.text(x);
                    self.txt(&s);
                    self.space();
                }
                self.here(|p| p.sep(&n.c[2..], |p| p.comma(), |p, o| p.name(o)));
            }
            K::Pragma => self.pragma(n),
            K::Data => self.data(n),
            K::Syn | K::KindSig => {
                self.txt("type");
                self.space();
                self.type_head(&n.c[0], true);
                self.inci(|p| {
                    p.space();
                    p.txt(if n.k == K::Syn { "=" } else { "::" });
                    p.soft();
                    p.ty(&n.c[1]);
                });
            }
            K::Class => self.class(n),
            K::Inst => {
                self.txt("instance");
                let body = &n.c[1];
                self.across(&[n.c[0].sp], |p| {
                    p.soft();
                    // `{-# OVERLAPPING #-}` stands on the line of what follows only by itself.
                    let over = p.notes.before.get_mut(&super::comments::key(n.c[0].sp)).filter(|l| l.len() == 1 && l[0].pragma());
                    if let Some(c) = over.and_then(|l| l.pop()) {
                        p.inci(|p| p.txt(&c.text[0]));
                        p.soft();
                    }
                    p.inci(|p| p.node(&n.c[0], |p, t| {
                        p.ty_in(t);
                        if !body.c.is_empty() {
                            p.soft();
                            p.txt("where");
                        }
                    }));
                });
                self.members(body);
            }
            K::Deriv => {
                self.txt("deriving");
                self.space();
                if there(&n.c[0]) {
                    let s = self.text(&n.c[0]);
                    self.txt(&s);
                    self.space();
                }
                let via = &n.c[2];
                if there(via) {
                    self.soft();
                    self.inci(|p| p.ty(via));
                    self.soft();
                }
                self.inci(|p| {
                    p.txt("instance");
                    p.soft();
                    p.inci_if(there(via), |p| p.ty(&n.c[1]));
                });
            }
            K::Default => {
                self.txt("default");
                self.soft();
                self.inci(|p| p.enclosed("(", ")", false, |p| p.sep(&n.c, |p| p.comma(), |p, t| p.here(|p| p.ty(t)))));
            }
            K::Foreign => {
                let [words @ .., name, t] = &n.c[..] else { unreachable!() };
                self.txt("foreign");
                for w in words {
                    self.space();
                    if self.toks[w.t0 as usize].k == Some(Tok::Str) {
                        self.inci(|p| p.name(w));
                    } else {
                        self.name(w);
                    }
                }
                self.soft();
                self.inci(|p| p.across(&[name.sp, t.sp], |p| {
                    p.name(name);
                    p.ascription(t);
                }));
            }
            _ => self.leaf(n),
        }
    }
    fn pragma(&mut self, n: &N) {
        let c = super::comments::Comment::new(self.src, n.sp);
        if c.text.len() == 1 {
            let w: Vec<&str> = c.text[0].trim_start_matches("{-#").trim_end_matches("#-}").split_whitespace().collect();
            return self.atom(&format!("{{-# {} #-}}", w.join(" ")));
        }
        self.here(|p| p.sep(&c.text, |p| p.newline(), |p, l| match l.trim() {
            "#-}" => p.atom("  #-}"),
            _ => p.atom(l),
        }));
    }
    fn members(&mut self, body: &N) {
        if !body.c.is_empty() {
            self.inci(|p| {
                p.soft();
                p.decls(&body.c, true);
            });
        }
    }
    /// The name with its parameters, which are types in instances.
    fn type_head(&mut self, h: &N, binders: bool) {
        let (infix, name, args) = split_head(h);
        self.across(&[h.sp], |p| p.head(infix, true, |p| p.name(&name), &args, |p, v| if binders { p.binder(v) } else { p.ty(v) }));
    }
    fn clauses(&mut self, l: &[N]) {
        let b = self.braces;
        self.with_braces(false, |p| p.block(l, |p, c| p.with_braces(b, |p| p.node(c, |p, c| {
            let r = c.c.len() - 1;
            p.equation(Group::Fun, Some(&c.c[0]), c.k == K::Infix, &c.c[1..r], &c.c[r]);
        }))));
    }
    fn type_equation(&mut self, n: &N) {
        self.node(n, |p, n| {
            let [forall, head, rhs] = &n.c[..] else { unreachable!() };
            if there(forall) {
                p.forall(forall);
                p.soft();
            }
            p.inci_if(there(forall) && !forall.c.is_empty(), |p| {
                p.type_head(head, false);
                p.inci(|p| {
                    p.space();
                    p.txt("=");
                    p.soft();
                    p.ty(rhs);
                });
            });
        });
    }
    fn family(&mut self, n: &N) {
        let [word, head, result, inj, eqs] = &n.c[..] else { unreachable!() };
        self.txt(if there(word) { "type family" } else { "type" });
        let top: Vec<Span> = [head, result].iter().filter(|x| there(x)).map(|x| x.sp).collect();
        self.across(&top, |p| p.inci(|p| {
            p.soft();
            p.type_head(head, true);
            p.inci(|p| {
                if there(result) {
                    p.space();
                    let equals = p.toks[result.t0 as usize].k == Some(Tok::Equals);
                    p.txt(if equals { "=" } else { "::" });
                    p.soft();
                    if equals { p.binder(&result.c[0]) } else { p.ty(&result.c[0]) }
                }
                if there(inj) {
                    p.space();
                    p.txt("|");
                    p.space();
                    p.node(inj, |p, d| p.sep(&d.c, |p| p.space(), |p, x| p.name(x)));
                }
            });
        }));
        if there(eqs) {
            self.inci(|p| {
                p.across(&top, |p| {
                    p.soft();
                    p.txt("where");
                });
                if !eqs.c.is_empty() {
                    p.newline();
                    p.sep(&eqs.c, |p| p.newline(), |p, e| p.type_equation(e));
                }
            });
        }
    }
    fn synonym(&mut self, n: &N) {
        let [name, sign, pat, wh, args @ ..] = &n.c[..] else { unreachable!() };
        self.txt("pattern");
        self.space();
        let spans: Vec<Span> = args.iter().map(|a| a.sp).collect();
        if n.k == K::PatSynInfix {
            self.across(&spans, |p| {
                p.name(&args[0]);
                p.soft();
                p.inci(|p| {
                    p.name(name);
                    p.space();
                    p.name(&args[1]);
                });
            });
        } else {
            self.name(name);
            self.inci(|p| p.across(&spans, |p| {
                if !args.is_empty() {
                    p.soft();
                }
                if n.k == K::PatSynRec {
                    p.enclosed("{", "}", false, |p| p.sep(args, |p| p.comma(), |p, x| p.name(x)));
                } else {
                    p.here(|p| p.sep(args, |p| p.soft(), |p, x| p.name(x)));
                }
            }));
        }
        self.inci(|p| {
            p.space();
            let all: Vec<Span> = [name.sp, pat.sp].into_iter().chain(spans).collect();
            let sign = p.toks[sign.t0 as usize].k;
            p.across(&all, |p| {
                p.txt(if sign == Some(Tok::Equals) { "=" } else { "<-" });
                p.soft();
                p.pat(pat);
            });
            if there(wh) {
                p.soft();
                p.txt("where");
                p.soft();
                p.inci(|p| p.clauses(&wh.c));
            }
        });
    }
    fn class(&mut self, n: &N) {
        let [ctx, head, deps, body] = &n.c[..] else { unreachable!() };
        self.txt("class");
        let spans: Vec<Span> = [ctx, head, deps].iter().filter(|x| there(x)).map(|x| x.sp).collect();
        self.across(&spans, |p| {
            p.soft();
            p.inci(|p| {
                if there(ctx) {
                    p.context(ctx);
                    p.space();
                    p.txt("=>");
                    p.soft();
                }
                p.type_head(head, true);
                if there(deps) {
                    p.inci(|p| {
                        p.soft();
                        p.txt("|");
                        p.space();
                        p.inci(|p| p.sep(&deps.c, |p| p.comma(), |p, d| p.here(|p| p.node(d, |p, d| p.sep(&d.c, |p| p.space(), |p, x| p.name(x))))));
                    });
                }
                if !body.c.is_empty() {
                    p.soft();
                    p.txt("where");
                }
            });
        });
        self.members(body);
    }

    fn data(&mut self, n: &N) {
        let [word, ctx, head, kind, cons, derivs, of] = &n.c[..] else { unreachable!() };
        let s = self.text(word);
        self.txt(&s);
        let of = if there(of) { self.text(of) } else { String::new() };
        if !of.is_empty() {
            self.space();
            self.txt(&of);
        }
        let top: Vec<Span> = [ctx, head, kind].iter().filter(|x| there(x)).map(|x| x.sp).collect();
        self.across(&top, |p| p.inci(|p| {
            p.soft();
            if there(ctx) {
                p.context(ctx);
                p.space();
                p.txt("=>");
                p.soft();
            }
            p.type_head(head, of != "instance");
            if there(kind) {
                p.space();
                p.txt("::");
                p.soft();
                p.inci(|p| p.ty(kind));
            }
        }));
        if cons.k == K::Where {
            self.inci(|p| {
                p.across(&top, |p| {
                    p.soft();
                    p.txt("where");
                });
                p.soft();
                p.block(&cons.c, |p, c| p.node(c, |p, c| if c.k == K::Pragma { p.pragma(c) } else { p.gadt(c) }));
            });
        } else if there(cons) {
            let name = split_head(head).1;
            let mut all: Vec<Span> = vec![name.sp];
            all.extend(cons.c.iter().map(|c| c.sp));
            let record = cons.c.len() == 1 && cons.c[0].k == K::ConRec;
            self.across(&all, |p| p.inci(|p| {
                if record && p.same_line(name.sp, cons.c[0].c[2].sp) { p.space() } else { p.soft() }
                p.txt("=");
                p.space();
                let bar = |p: W| {
                    p.soft();
                    p.txt("|");
                    p.space();
                };
                p.sep(&cons.c, bar, |p, c| if record { p.con(c, true) } else { p.here(|p| p.con(c, false)) });
            }));
        }
        if !derivs.c.is_empty() {
            self.soft();
            self.inci(|p| p.sep(&derivs.c, |p| p.newline(), |p, d| p.node(d, |p, d| {
                p.txt("deriving");
                p.space();
                if there(&d.c[0]) {
                    let s = p.text(&d.c[0]);
                    p.txt(&s);
                }
                p.soft();
                p.inci(|p| {
                    p.node(&d.c[1], |p, l| p.enclosed("(", ")", false, |p| p.sep(&l.c, |p| p.comma(), |p, t| p.here(|p| p.ty(t)))));
                    if there(&d.c[2]) {
                        p.soft();
                        p.txt("via");
                        p.space();
                        p.ty(&d.c[2]);
                    }
                });
            })));
        }
    }
    fn con(&mut self, n: &N, alone: bool) {
        self.node(n, |p, n| {
            let (forall, ctx, name, args) = (&n.c[0], &n.c[1], &n.c[2], &n.c[3..]);
            let before: Vec<Span> = [forall, ctx, name].iter().filter(|x| there(x)).map(|x| x.sp).collect();
            p.across(&before, |p| {
                if there(forall) {
                    p.forall(forall);
                    p.soft();
                }
                if there(ctx) {
                    p.context(ctx);
                    p.space();
                    p.txt("=>");
                    p.soft();
                }
            });
            let mut all = vec![name.sp];
            all.extend(args.iter().map(|a| a.sp));
            p.across(&all, |p| match n.k {
                K::ConInfix => {
                    p.ty(&args[0]);
                    p.soft();
                    p.inci(|p| {
                        p.name(name);
                        p.soft();
                        p.ty(&args[1]);
                    });
                }
                K::ConRec => {
                    p.name(name);
                    p.soft();
                    p.inci_if(!alone, |p| p.node(&args[0], |p, f| p.fields(f)));
                }
                _ => {
                    p.name(name);
                    if !args.is_empty() {
                        p.soft();
                        p.inci(|p| p.here(|p| p.sep(args, |p| p.soft(), |p, a| p.here(|p| p.ty(a)))));
                    }
                }
            });
        });
    }
    fn fields(&mut self, n: &N) {
        self.enclosed("{", "}", false, |p| p.sep(&n.c, |p| p.comma(), |p, f| p.here(|p| p.node(f, |p, f| {
            let (t, names) = f.c.split_last().unwrap();
            p.here(|p| p.sep(names, |p| p.comma(), |p, x| p.name(x)));
            p.space();
            p.txt("::");
            p.soft();
            p.here(|p| p.inci(|p| p.ty(t)));
        }))));
    }
    fn gadt(&mut self, n: &N) {
        let (t, names) = n.c.split_last().unwrap();
        self.name(&names[0]);
        self.inci_if(names.len() > 1, |p| {
            for x in &names[1..] {
                p.comma();
                p.name(x);
            }
        });
        self.space();
        self.txt("::");
        self.soft();
        self.inci(|p| p.across(&[t.sp], |p| {
            let mut t = t;
            while matches!(t.k, K::Forall | K::Qual) {
                if t.k == K::Forall {
                    p.forall(&t.c[0]);
                } else {
                    p.context(&t.c[0]);
                    p.space();
                    p.txt("=>");
                }
                p.soft();
                t = &t.c[1];
            }
            // The arguments and the result are one list.
            p.across(&[t.sp], |p| {
                while t.k == K::Fun {
                    p.ty(&t.c[0]);
                    p.space();
                    p.multiplicity(&t.c[2]);
                    p.txt("->");
                    p.soft();
                    t = &t.c[1];
                }
                p.ty(t);
            });
        }));
    }

    // ----- module -----

    /// Entries of an export or import list.
    pub fn items(&mut self, l: &N) {
        let multi = self.multi;
        self.enclosed("(", ")", false, |p| {
            for (i, x) in l.c.iter().enumerate() {
                let last = i + 1 == l.c.len();
                p.set_headings_apart(x.sp);
                if i > 0 {
                    p.soft();
                    if p.notes.before.get(&(x.sp.lo, x.sp.hi)).is_some_and(|l| l.iter().any(|c| c.heading())) {
                        p.newline();
                    }
                }
                p.here(|p| p.node(x, |p, x| {
                    p.item(x);
                    if multi || !last {
                        p.txt(",");
                    }
                }));
            }
        });
    }
    fn item(&mut self, x: &N) {
        let [word, name, subs] = &x.c[..] else { unreachable!() };
        if there(word) {
            let s = self.text(word);
            self.txt(&s);
            self.space();
        }
        self.name(name);
        if there(subs) {
            self.soft();
            self.inci(|p| p.enclosed("(", ")", false, |p| p.sep(&subs.c, |p| p.comma(), |p, s| p.here(|p| if s.k == K::Item { p.node(s, |p, s| p.item(s)) } else { p.name(s) }))));
        }
    }
    pub fn import(&mut self, n: &N, post: bool) {
        self.node(n, |p, n| {
            let [q0, pkg, module, q1, alias, hiding, items, safe] = &n.c[..] else { unreachable!() };
            let qualified = there(q0) || there(q1);
            p.txt("import");
            p.space();
            if there(safe) {
                p.txt("safe");
                p.space();
            }
            if qualified && !post {
                p.txt("qualified");
                p.space();
            }
            if there(pkg) {
                p.name(pkg);
                p.space();
            }
            p.inci(|p| {
                p.name(module);
                p.space();
                if qualified && post {
                    p.txt("qualified");
                    p.space();
                }
                if there(alias) {
                    p.txt("as");
                    p.space();
                    p.name(alias);
                    p.space();
                }
                if there(hiding) {
                    p.txt("hiding");
                }
                if there(items) {
                    p.soft();
                    p.items(items);
                }
            });
        });
    }
    pub fn header(&mut self, name: &N, exports: &N) {
        let s = self.text(name);
        self.node(name, |p, _| p.atom(&format!("module {s}")));
        self.soft();
        if there(exports) {
            self.node(exports, |p, e| p.inci(|p| p.items(e)));
            self.soft();
        }
        self.txt("where");
        self.newline();
    }
}

/// Whether the name stands between its parameters, the name, and those.
fn split_head(h: &N) -> (bool, N, Vec<N>) {
    match h.k {
        K::Paren if h.c[0].k != K::Sig => split_head(&h.c[0]),
        K::App | K::KindApp => {
            let (infix, name, mut args) = split_head(&h.c[0]);
            args.extend(h.c[1..].iter().cloned());
            (infix, name, args)
        }
        K::Ops if h.c.len() == 3 => (true, h.c[1].clone(), vec![h.c[0].clone(), h.c[2].clone()]),
        _ => (false, h.clone(), vec![]),
    }
}

fn rhs_end(l: &[N]) -> u32 {
    l.last().unwrap().c.last().unwrap().sp.hi
}
