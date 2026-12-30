//! `do` blocks with ApplicativeDo: statements that do not need each other are joined with
//! `<*>`, and a block that ends with `pure e` or `return e` then needs no `Monad`.
use super::*;

enum Body {
    /// `e` of `pure e`.
    Pure(ExprId),
    Any(ExprId),
}

impl Parser<'_> {
    fn base_var(&mut self, f: &str, span: Span) -> ExprId {
        let name = Name { q: self.names.intern("B'"), n: self.names.intern(f) };
        self.expr(Expr::Var(name), span)
    }
    fn is_return(&self, e: ExprId) -> bool {
        matches!(self.a[e], Expr::Var(n) if matches!(self.names.str(n.n), "pure" | "return"))
    }
    fn body(&mut self, e: ExprId) -> Body {
        match self.a[e] {
            Expr::Paren(x) => match self.body(x) {
                Body::Any(_) => Body::Any(e),
                b => b,
            },
            Expr::App(f, l) if l.len == 1 && self.is_return(f) => Body::Pure(self.a.list(l).next().unwrap()),
            Expr::Ops(l) => {
                let v: Vec<ExprId> = self.a.list(l).collect();
                let [f, op, x, ref more @ ..] = v[..] else { return Body::Any(e) };
                if !self.is_return(f) || !matches!(self.a[op], Expr::Var(n) if self.names.str(n.n) == "$") {
                    return Body::Any(e);
                }
                if more.is_empty() {
                    return Body::Pure(x);
                }
                // Everything after `$' is its argument.
                let span = self.a.expr_span(e);
                let m = self.mark();
                v[2..].iter().for_each(|x| self.save(*x));
                let l = self.list(m);
                Body::Pure(self.expr(Expr::Ops(l), span))
            }
            _ => Body::Any(e),
        }
    }
    /// Matching it looks at nothing.
    fn lazy_pat(&self, p: PatId) -> bool {
        match self.a[p] {
            Pat::Wild | Pat::Var(_) | Pat::Lazy(_) => true,
            Pat::Paren(p) | Pat::Sig(p, _) => self.lazy_pat(p),
            _ => false,
        }
    }
    /// It cannot fail.
    fn total_pat(&self, p: PatId) -> bool {
        match self.a[p] {
            Pat::Tuple(l) => self.a.list(l).all(|p| self.total_pat(p)),
            Pat::Paren(p) | Pat::Sig(p, _) | Pat::As(_, p) | Pat::Bang(p) => self.total_pat(p),
            _ => self.lazy_pat(p),
        }
    }
    /// Whether the statement may mention one of the names: all its words count.
    fn mentions(&self, s: StmtId, names: &[Sym]) -> bool {
        let span = self.a.stmt_span(s);
        let toks = &self.lexed.toks;
        let from = toks.partition_point(|t| t.span.lo < span.lo);
        let to = toks.partition_point(|t| t.span.lo < span.hi);
        toks[from..to].iter().enumerate().any(|(i, t)| match t.kind {
            Tok::VarId | Tok::VarSym => names.iter().any(|n| n.0 == t.val),
            // `C {..}` takes fields from everywhere.
            Tok::DotDot => !names.is_empty() && toks.get(from + i + 1).is_some_and(|t| t.kind == Tok::RBrace),
            _ => false,
        })
    }

    pub(super) fn applicative(&mut self, l: List<StmtId>, span: Span) -> Option<ExprId> {
        let ss: Vec<StmtId> = self.a.list(l).collect();
        let (last, ss) = ss.split_last()?;
        let Stmt::Expr(e) = self.a[*last] else { return None };
        let b = self.body(e);
        // Definitions that need nothing from the statements before them come first.
        let mut order: Vec<StmtId> = Vec::new();
        let mut lets = 0;
        for (i, s) in ss.iter().enumerate() {
            if let Stmt::Let(_) = self.a[*s] {
                let before: Vec<Sym> = ss[..i].iter().filter(|s| !order[..lets].contains(s)).flat_map(|s| self.stmt_vars(*s)).collect();
                let own = self.stmt_vars(*s);
                if !self.mentions(*s, &before) && !ss[..i].iter().any(|s| self.mentions(*s, &own)) {
                    order.insert(lets, *s);
                    lets += 1;
                    continue;
                }
            }
            order.push(*s);
        }
        self.joined(&order, b, span)
    }
    fn joined(&mut self, ss: &[StmtId], body: Body, span: Span) -> Option<ExprId> {
        let (first, rest) = ss.split_first()?;
        if let Stmt::Let(ds) = self.a[*first] {
            let e = self.joined(rest, body, span)?;
            return Some(self.expr(Expr::Let(ds, e), span));
        }
        // A new part starts where nothing after it needs anything from before.
        let mut parts: Vec<&[StmtId]> = Vec::new();
        let mut from = 0;
        for i in 1..ss.len() {
            let own: Vec<Sym> = ss[from..i].iter().flat_map(|s| self.stmt_vars(*s)).collect();
            let strict = ss[from..i].iter().any(|s| matches!(self.a[*s], Stmt::Bind(p, _) if !self.lazy_pat(p)));
            if !strict && !matches!(self.a[ss[i]], Stmt::Let(_)) && !ss[i..].iter().any(|s| self.mentions(*s, &own)) {
                parts.push(&ss[from..i]);
                from = i;
            }
        }
        parts.push(&ss[from..]);
        let whole = match body {
            Body::Pure(_) => parts.len() == 1 && ss.len() > 1,
            Body::Any(_) => parts.len() == 1,
        };
        if whole {
            return None;
        }
        let (mut pats, mut args) = (Vec::new(), Vec::new());
        for part in parts {
            if let [s] = part {
                match self.a[*s] {
                    Stmt::Bind(p, _) if ss.len() == 1 && !self.lazy_pat(p) || !self.total_pat(p) => return None,
                    Stmt::Bind(p, e) => {
                        pats.push(p);
                        args.push(e);
                    }
                    Stmt::Expr(e) => {
                        pats.push(self.pat(Pat::Wild, span));
                        args.push(e);
                    }
                    Stmt::Let(_) => unreachable!(),
                }
                continue;
            }
            // Statements that need each other are a block that gives what they bind.
            let mut vars: Vec<Sym> = part.iter().flat_map(|s| self.stmt_vars(*s)).collect();
            vars.sort_unstable_by_key(|v| v.0);
            vars.dedup();
            let (e, p) = (self.env(&vars, span), self.env_pat(&vars, &[], span));
            let f = self.base_var("pure", span);
            let e = self.apply(f, &[e], span);
            let end = self.stmt(Stmt::Expr(e), span);
            let m = self.mark();
            part.iter().for_each(|s| self.save(*s));
            self.save(end);
            let l = self.list(m);
            pats.push(p);
            args.push(self.expr(Expr::Do(l), span));
        }
        let m = self.mark();
        pats.into_iter().for_each(|p| self.save(p));
        let pats = self.list(m);
        let (e, more) = match body {
            Body::Pure(e) => (e, false),
            Body::Any(e) => (e, true),
        };
        let f = self.expr(Expr::Lam(pats, e), span);
        let fmap = self.base_var("fmap", span);
        let mut all = self.apply(fmap, &[f, args[0]], span);
        for a in &args[1..] {
            let ap = self.base_var("<*>", span);
            all = self.apply(ap, &[all, *a], span);
        }
        if more {
            let join = self.base_var("join", span);
            all = self.apply(join, &[all], span);
        }
        Some(all)
    }
}
