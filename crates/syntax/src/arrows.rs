//! Arrow notation, `proc p -> c`, and parallel comprehensions. Both become ordinary
//! expressions in which the variables bound so far travel together as nested pairs.
use super::*;

/// What a block of commands gives.
enum End {
    /// Its last statement.
    Last,
    /// These variables.
    Vars(Vec<Sym>),
}

fn with(vars: &[Sym], more: Vec<Sym>) -> Vec<Sym> {
    let mut out: Vec<Sym> = vars.iter().filter(|v| !more.contains(v)).copied().collect();
    let from = out.len();
    more.into_iter().for_each(|v| if !out[from..].contains(&v) { out.push(v) });
    out
}

impl Parser<'_> {
    fn arrow_name(&mut self, f: &str, span: Span) -> ExprId {
        let name = Name { q: self.names.intern("A'"), n: self.names.intern(f) };
        self.expr(Expr::Var(name), span)
    }
    fn base_con(&mut self, f: &str, span: Span) -> ExprId {
        let name = Name { q: self.names.intern("B'"), n: self.names.intern(f) };
        self.expr(Expr::Con(name), span)
    }
    pub(super) fn apply(&mut self, f: ExprId, args: &[ExprId], span: Span) -> ExprId {
        let m = self.mark();
        args.iter().for_each(|a| self.save(*a));
        let l = self.list(m);
        self.expr(Expr::App(f, l), span)
    }
    fn two(&mut self, a: ExprId, b: ExprId, span: Span) -> ExprId {
        let l = self.pair(a, b);
        self.expr(Expr::Tuple(l), span)
    }
    fn two_pats(&mut self, a: PatId, b: PatId, span: Span) -> PatId {
        let m = self.mark();
        self.save(a);
        self.save(b);
        let l = self.list(m);
        self.pat(Pat::Tuple(l), span)
    }
    pub(super) fn env(&mut self, vars: &[Sym], span: Span) -> ExprId {
        let Some((v, rest)) = vars.split_first() else {
            let unit = self.tuple_con(0);
            return self.expr(unit, span);
        };
        let v = self.expr(Expr::Var(Name::unqual(*v)), span);
        if rest.is_empty() {
            return v;
        }
        let r = self.env(rest, span);
        self.two(v, r, span)
    }
    /// The same as a pattern, without the variables that `not` binds.
    pub(super) fn env_pat(&mut self, vars: &[Sym], not: &[Sym], span: Span) -> PatId {
        let Some((v, rest)) = vars.split_first() else { return self.pat(Pat::Wild, span) };
        let v = self.pat(if not.contains(v) { Pat::Wild } else { Pat::Var(*v) }, span);
        if rest.is_empty() {
            return v;
        }
        let r = self.env_pat(rest, not, span);
        self.two_pats(v, r, span)
    }
    /// `arr (\p -> e)`
    fn arr(&mut self, p: PatId, e: ExprId, span: Span) -> ExprId {
        let l = self.one(p);
        let f = self.expr(Expr::Lam(l, e), span);
        let arr = self.arrow_name("arr", span);
        self.apply(arr, &[f], span)
    }
    /// `a >>> b`
    fn after(&mut self, a: ExprId, b: ExprId, span: Span) -> ExprId {
        let f = self.arrow_name(">>>", span);
        self.apply(f, &[a, b], span)
    }

    pub(super) fn proc(&mut self, p: PatId, c: ExprId, span: Span) -> P<ExprId> {
        let mut vars = Vec::new();
        self.a.pat_vars(p, &mut vars);
        let vars = with(&[], vars);
        let env = self.env(&vars, span);
        let first = self.arr(p, env, span);
        let c = self.command(&vars, c)?;
        Ok(self.after(first, c, span))
    }

    /// The arrow from the variables to what the command gives.
    fn command(&mut self, vars: &[Sym], c: ExprId) -> P<ExprId> {
        let span = self.a.expr_span(c);
        match self.a[c] {
            Expr::Paren(c) => self.command(vars, c),
            Expr::App(f, l) if matches!(self.a[f], Expr::Var(n) if n.q == self.known.tail) => {
                let Expr::Var(n) = self.a[f] else { unreachable!() };
                let l: Vec<ExprId> = self.a.list(l).collect();
                let p = self.env_pat(vars, &[], span);
                if n.n == self.known.tail {
                    let arg = self.arr(p, l[1], span);
                    return Ok(self.after(arg, l[0], span));
                }
                let both = self.two(l[0], l[1], span);
                let arg = self.arr(p, both, span);
                let app = self.arrow_name("app", span);
                Ok(self.after(arg, app, span))
            }
            Expr::Do(ss) => {
                let ss: Vec<StmtId> = self.a.list(ss).collect();
                self.commands(vars, &ss, &End::Last, span)
            }
            Expr::Let(ds, c) => {
                let s = self.stmt(Stmt::Let(ds), span);
                let c = self.stmt(Stmt::Expr(c), span);
                self.commands(vars, &[s, c], &End::Last, span)
            }
            Expr::If(e, a, b) => {
                let env = self.env(vars, span);
                let (l, r) = (self.base_con("Left", span), self.base_con("Right", span));
                let (l, r) = (self.apply(l, &[env], span), self.apply(r, &[env], span));
                let e = self.expr(Expr::If(e, l, r), span);
                let (a, b) = (self.command(vars, a)?, self.command(vars, b)?);
                self.choose(vars, e, vec![a, b], span)
            }
            Expr::Case(e, alts) => {
                let alts: Vec<Alt> = self.a.list(alts).map(|a: AltId| self.a[a]).collect();
                let n: usize = alts.iter().map(|a| self.a[a.rhs].guards.len as usize / 3).sum();
                if n == 0 {
                    return self.fail(span, "a command needs alternatives");
                }
                let (mut arms, mut new) = (Vec::new(), Vec::new());
                for a in alts {
                    let r = self.a[a.rhs];
                    let mut here = Vec::new();
                    self.a.pat_vars(a.pat, &mut here);
                    for d in self.a.list(r.wheres).collect::<Vec<_>>() {
                        let s = self.one(d);
                        let s = self.stmt(Stmt::Let(s), span);
                        here.extend(self.stmt_vars(s));
                    }
                    let here = with(vars, here);
                    let raw = self.a.raw(r.guards).to_vec();
                    let mut guards = Vec::new();
                    for g in raw.chunks(3) {
                        let more: Vec<Sym> = self.a.list(List::<StmtId>::new(g[0], g[1])).collect::<Vec<_>>().into_iter().flat_map(|s| self.stmt_vars(s)).collect();
                        let here = with(&here, more);
                        let env = self.env(&here, span);
                        let to = self.inject(env, arms.len(), n, span);
                        arms.push(self.command(&here, ExprId(g[2]))?);
                        guards.extend([g[0], g[1], to.0]);
                    }
                    let m = self.mark();
                    guards.into_iter().for_each(|g| self.save(g));
                    let guards = self.list(m);
                    let rhs = self.rhs_node(Rhs { guards, wheres: r.wheres }, span);
                    new.push(self.alt(Alt { pat: a.pat, rhs }, span));
                }
                let m = self.mark();
                new.into_iter().for_each(|a| self.save(a));
                let l = self.list(m);
                let e = self.expr(Expr::Case(e, l), span);
                self.choose(vars, e, arms, span)
            }
            // An operator between commands gets their arrows.
            Expr::Ops(l) => {
                let l: Vec<ExprId> = self.a.list(l).collect();
                let mut out = Vec::new();
                for (i, x) in l.into_iter().enumerate() {
                    out.push(if i % 2 == 0 { self.command(vars, x)? } else { x });
                }
                let m = self.mark();
                out.into_iter().for_each(|x| self.save(x));
                let l = self.list(m);
                Ok(self.expr(Expr::Ops(l), span))
            }
            _ => self.fail(span, "expected a command, such as `f -< x'"),
        }
    }

    /// The way to arm `i` of `n`, all of which are nested to the right.
    fn inject(&mut self, e: ExprId, i: usize, n: usize, span: Span) -> ExprId {
        let mut e = e;
        if i + 1 < n {
            let l = self.base_con("Left", span);
            e = self.apply(l, &[e], span);
        }
        for _ in 0..i {
            let r = self.base_con("Right", span);
            e = self.apply(r, &[e], span);
        }
        e
    }
    fn choose(&mut self, vars: &[Sym], e: ExprId, mut arms: Vec<ExprId>, span: Span) -> P<ExprId> {
        let p = self.env_pat(vars, &[], span);
        let first = self.arr(p, e, span);
        let mut all = arms.pop().unwrap();
        while let Some(a) = arms.pop() {
            let or = self.arrow_name("|||", span);
            all = self.apply(or, &[a, all], span);
        }
        Ok(self.after(first, all, span))
    }

    /// Runs `c`, whose result `p` binds, next to the variables.
    fn beside(&mut self, vars: &[Sym], c: ExprId, p: PatId, span: Span) -> (ExprId, Vec<Sym>) {
        let mut own = Vec::new();
        self.a.pat_vars(p, &mut own);
        let all = with(vars, own.clone());
        let (from, a, b) = (self.env_pat(vars, &[], span), self.env(vars, span), self.env(vars, span));
        let twice = self.two(a, b, span);
        let twice = self.arr(from, twice, span);
        let first = self.arrow_name("first", span);
        let c = self.apply(first, &[c], span);
        let rest = self.env_pat(vars, &own, span);
        let got = self.two_pats(p, rest, span);
        let env = self.env(&all, span);
        let end = self.arr(got, env, span);
        let c = self.after(c, end, span);
        (self.after(twice, c, span), all)
    }

    fn commands(&mut self, vars: &[Sym], ss: &[StmtId], end: &End, span: Span) -> P<ExprId> {
        let Some((s, rest)) = ss.split_first() else {
            let End::Vars(vs) = end else { return self.fail(span, "the last statement of a `do' block has to be a command") };
            let (p, a, b) = (self.env_pat(vars, &[], span), self.env(vs, span), self.env(vs, span));
            let both = self.two(a, b, span);
            return Ok(self.arr(p, both, span));
        };
        let at = self.a.stmt_span(*s);
        let (first, all) = match self.a[*s] {
            Stmt::Let(ds) => {
                let all = with(vars, self.stmt_vars(*s));
                let (p, env) = (self.env_pat(vars, &[], at), self.env(&all, at));
                let e = self.expr(Expr::Let(ds, env), at);
                (self.arr(p, e, at), all)
            }
            Stmt::Bind(p, c) => {
                let c = self.command(vars, c)?;
                self.beside(vars, c, p, at)
            }
            Stmt::Expr(e) => {
                if let Expr::App(f, l) = self.a[e] {
                    if matches!(self.a[f], Expr::Var(n) if n.q == self.known.tail && n.n == self.known.rec) {
                        let l = self.a.list(l).next().unwrap();
                        let Expr::Do(l) = self.a[l] else { unreachable!() };
                        let (c, own) = self.knot(vars, l, at)?;
                        let p = self.env_pat(&own, &[], at);
                        let p = if own.is_empty() { p } else { self.pat(Pat::Lazy(p), at) };
                        let (first, all) = self.beside(vars, c, p, at);
                        let r = self.commands(&all, rest, end, span)?;
                        return Ok(self.after(first, r, span));
                    }
                }
                let c = self.command(vars, e)?;
                if rest.is_empty() && matches!(end, End::Last) {
                    return Ok(c);
                }
                let p = self.pat(Pat::Wild, at);
                self.beside(vars, c, p, at)
            }
        };
        let r = self.commands(&all, rest, end, span)?;
        Ok(self.after(first, r, span))
    }

    /// `rec` is `loop` around its statements, which get their own variables.
    fn knot(&mut self, vars: &[Sym], ss: List<StmtId>, span: Span) -> P<(ExprId, Vec<Sym>)> {
        let ss: Vec<StmtId> = self.a.list(ss).collect();
        let own = with(&[], ss.iter().flat_map(|s| self.stmt_vars(*s)).collect());
        let (p, q) = (self.env_pat(vars, &own, span), self.env_pat(&own, &[], span));
        let q = self.pat(Pat::Lazy(q), span);
        let from = self.two_pats(p, q, span);
        let all = with(vars, own.clone());
        let env = self.env(&all, span);
        let first = self.arr(from, env, span);
        let body = self.commands(&all, &ss, &End::Vars(own.clone()), span)?;
        let body = self.after(first, body, span);
        let f = self.arrow_name("loop", span);
        Ok((self.apply(f, &[body], span), own))
    }

    /// `[e | a | b]` is `[e | (vars of a, vars of b) <- zip [vars of a | a] [vars of b | b]]`.
    pub(super) fn parallel(&mut self, groups: Vec<List<StmtId>>, span: Span) -> List<StmtId> {
        let mut all: Option<(ExprId, PatId)> = None;
        for g in groups.into_iter().rev() {
            let vars = with(&[], self.a.list(g).collect::<Vec<_>>().into_iter().flat_map(|s| self.stmt_vars(s)).collect());
            let (e, p) = (self.env(&vars, span), self.env_pat(&vars, &[], span));
            let l = self.expr(Expr::ListComp(e, g), span);
            all = Some(match all {
                None => (l, p),
                Some((m, q)) => {
                    let zip = Name { q: self.names.intern("B'"), n: self.names.intern("zip") };
                    let zip = self.expr(Expr::Var(zip), span);
                    (self.apply(zip, &[l, m], span), self.two_pats(p, q, span))
                }
            });
        }
        let (e, p) = all.unwrap();
        let s = self.stmt(Stmt::Bind(p, e), span);
        self.one(s)
    }
}
