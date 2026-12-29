//! Types, kinds and declarations the way `:type`, `:info` and `:browse` show them.
use crate::session::Front;
use front::hir::*;
use front::rename::{Ty as Named, Val};
use front::typecheck;
use front::types::{TyNode, TyPrinter};
use syntax::ast::Assoc;
use syntax::intern::{FxMap, Interner, Sym};

pub struct Show<'a> {
    pub f: &'a mut Front,
    pub names: &'a Interner,
    pub lib: String,
}

fn is_op(s: &str) -> bool {
    !s.starts_with(|c: char| c.is_alphanumeric() || matches!(c, '_' | '(' | '['))
}
/// A name in prefix position.
pub fn prefix(s: &str) -> String {
    if is_op(s) { format!("({s})") } else { s.into() }
}
fn par(s: String, yes: bool) -> String {
    if yes { format!("({s})") } else { s }
}

impl<'a> Show<'a> {
    fn h(&self) -> &Hir {
        &self.f.out.hir
    }
    fn s(&self, s: Sym) -> &'static str {
        self.names.str(s)
    }

    /// A type as its author wrote it.
    pub fn ty(&self, t: TId, prec: u32) -> String {
        let h = self.h();
        match h.tys[t.0 as usize] {
            HTy::Var(s) => self.s(s).into(),
            HTy::Con(c) => prefix(self.s(h.tycon(c).name)),
            HTy::Class(c) => prefix(self.s(h.class(c).name)),
            HTy::Star => "*".into(),
            HTy::Hole => "_".into(),
            HTy::App(f, l) => {
                let mut args: Vec<TId> = h.list(l).collect();
                let mut f = f;
                while let HTy::App(g, l) = h.tys[f.0 as usize] {
                    let mut v: Vec<TId> = h.list(l).collect();
                    v.append(&mut args);
                    (f, args) = (g, v);
                }
                let name = self.ty(f, 1);
                match (&name[..], &args[..]) {
                    ("[]", [a]) => return format!("[{}]", self.ty(*a, 0)),
                    ("(->)", [a, b]) => return par(format!("{} -> {}", self.ty(*a, 1), self.ty(*b, 0)), prec > 0),
                    (n, _) if n.starts_with("(,") && n.len() == args.len() + 1 => {
                        let v: Vec<String> = args.iter().map(|a| self.ty(*a, 0)).collect();
                        return format!("({})", v.join(", "));
                    }
                    _ => {}
                }
                let v: Vec<String> = args.iter().map(|a| self.ty(*a, 2)).collect();
                par(format!("{name} {}", v.join(" ")), prec > 1)
            }
            HTy::Fun(a, b) => par(format!("{} -> {}", self.ty(a, 1), self.ty(b, 0)), prec > 0),
            HTy::Forall(vs, b) => {
                let v: Vec<&str> = h.list(vs).map(|v| self.s(v)).collect();
                par(format!("forall {}. {}", v.join(" "), self.ty(b, 0)), prec > 0)
            }
            HTy::Qual(c, b) => {
                let c: Vec<TId> = h.list(c).collect();
                par(self.context(&c) + &self.ty(b, 0), prec > 0)
            }
            HTy::Equal(a, b) => format!("{} ~ {}", self.ty(a, 1), self.ty(b, 1)),
        }
    }
    fn context(&self, c: &[TId]) -> String {
        match c {
            [] => String::new(),
            [c] => format!("{} => ", self.ty(*c, 0)),
            _ => format!("({}) => ", c.iter().map(|c| self.ty(*c, 0)).collect::<Vec<_>>().join(", ")),
        }
    }
    /// The same without quantifiers at the front.
    fn outer(&self, mut t: TId) -> TId {
        while let HTy::Forall(_, b) = self.h().tys[t.0 as usize] {
            t = b;
        }
        t
    }

    pub fn var_type(&mut self, v: VarId) -> String {
        let h = self.h();
        if let VarKind::Method(c, i) = h.var(v).kind {
            let k = h.class(c);
            let vars: Vec<&str> = k.vars.iter().map(|v| self.s(*v)).collect();
            let head = format!("{} {}", prefix(self.s(k.name)), vars.join(" "));
            let sig = self.outer(k.sigs[i as usize]);
            return match h.tys[sig.0 as usize] {
                HTy::Qual(c, b) => {
                    let c: Vec<String> = h.list(c).map(|c| self.ty(c, 0)).collect();
                    format!("({head}, {}) => {}", c.join(", "), self.ty(b, 0))
                }
                _ => format!("{head} => {}", self.ty(sig, 0)),
            };
        }
        if let Some(t) = h.sigs.get(&v) {
            return self.ty(self.outer(*t), 0);
        }
        if let VarKind::Foreign(i) = h.var(v).kind {
            return self.ty(self.outer(h.foreigns[i as usize].ty), 0);
        }
        let t = self.f.typed.var_ty[v.0 as usize];
        self.typed(t)
    }
    /// A type as an argument, without its context.
    pub fn argument(&mut self, t: front::types::Ty) -> String {
        let ty = &mut self.f.typed;
        let mut t = typecheck::zonk(&mut ty.tys, &mut ty.metas, t);
        while let TyNode::Forall(_, _, b) = ty.tys.node(t) {
            t = b;
        }
        let mut p = TyPrinter::new(&self.f.typed.tys, &self.f.out.hir, self.names);
        p.plain = true;
        p.go(t, 2)
    }
    pub fn typed(&mut self, t: front::types::Ty) -> String {
        let ty = &mut self.f.typed;
        let t = typecheck::zonk(&mut ty.tys, &mut ty.metas, t);
        let mut p = TyPrinter::new(&self.f.typed.tys, &self.f.out.hir, self.names);
        p.plain = true;
        p.show(t)
    }
    pub fn name(&self, v: Val) -> String {
        self.s(match v {
            Val::Var(v) => self.h().var(v).name,
            Val::Con(c) => self.h().con(c).name,
        })
        .into()
    }
    pub fn val_type(&mut self, v: Val) -> String {
        match v {
            Val::Var(v) => self.var_type(v),
            Val::Con(c) => {
                let t = self.f.typed.cons[c.0 as usize].sigma;
                self.typed(t)
            }
        }
    }

    // ----- declarations -----

    fn module(&self, m: ModId) -> &'static str {
        self.s(self.h().modules[m.0 as usize].name)
    }
    fn place(&self, m: ModId, at: u32) -> String {
        let k = &self.h().modules[m.0 as usize];
        if k.file.starts_with(&self.lib) {
            return format!("-- Defined in ‘{}’", self.module(m));
        }
        if let Some(c) = &k.c {
            // The definition starts with its name, which may follow a keyword.
            let text = &k.src[at as usize..];
            let names = text.split(|c: char| !c.is_alphanumeric() && c != '_' && c != '\'').filter(|w| !w.is_empty());
            if let Some(i) = names.take(6).find_map(|n| c.item(n, true).or(c.item(n, false))) {
                return format!("-- Defined at {}:{}:{}", i.file, i.line, i.col);
            }
        }
        let (l, c) = syntax::span::line_col(&k.src, at);
        format!("-- Defined at {}:{l}:{c}", k.file)
    }
    fn fixity(&self, f: Option<(Assoc, u32)>, name: &str) -> String {
        let Some((a, n)) = f else { return String::new() };
        let a = match a {
            Assoc::Left => "infixl",
            Assoc::Right => "infixr",
            Assoc::None => "infix",
        };
        let name = if is_op(name) { name.to_string() } else { format!("`{name}`") };
        format!("\n{a} {n} {name}")
    }

    fn con(&self, c: DConId) -> String {
        let h = self.h();
        let c = h.con(c);
        let name = self.s(c.name);
        let field = |i: usize, p: u32| {
            let t = c.args[i];
            if c.strict[i] { format!("!{}", self.ty(t, 2)) } else { self.ty(t, p) }
        };
        let mut s = String::new();
        if !c.ex_vars.is_empty() {
            let v: Vec<&str> = c.ex_vars.iter().map(|v| self.s(*v)).collect();
            s = format!("forall {}. ", v.join(" "));
        }
        s += &self.context(&c.ctx);
        if !c.fields.is_empty() {
            let v: Vec<String> = (c.fields.iter().enumerate())
                .map(|(i, f)| format!("{} :: {}", prefix(self.s(h.var(*f).name)), field(i, 0)))
                .collect();
            return format!("{s}{} {{{}}}", prefix(name), v.join(", "));
        }
        if c.infix && c.args.len() == 2 {
            let op = if is_op(name) { name.to_string() } else { format!("`{name}`") };
            return format!("{s}{} {op} {}", field(0, 1), field(1, 1));
        }
        s += &prefix(name);
        for i in 0..c.args.len() {
            s += " ";
            s += &field(i, 2);
        }
        s
    }

    pub fn tycon(&self, t: TyConId) -> String {
        let h = self.h();
        let c = h.tycon(t);
        let name = prefix(self.s(c.name));
        let mut s = format!("type {name} :: {}\n", Kinds::new(h).tycon(t).show());
        let vars: String = c.vars.iter().map(|v| format!(" {}", self.s(*v))).collect();
        if let Some(b) = c.synonym {
            return s + &format!("type {name}{vars} = {}", self.ty(b, 0));
        }
        s += if c.newtype { "newtype " } else { "data " };
        s += &format!("{name}{vars}");
        if let Some(k) = c.cons.iter().find(|k| h.con(**k).result.is_some()) {
            let _ = k;
            s += " where";
            for k in &c.cons {
                let d = h.con(*k);
                let args: String = d.args.iter().map(|a| self.ty(*a, 1) + " -> ").collect();
                let r = d.result.map_or(format!("{name}{vars}"), |r| self.ty(r, 0));
                s += &format!("\n  {} :: {}{args}{r}", prefix(self.s(d.name)), self.context(&d.ctx));
            }
            return s;
        }
        let cons: Vec<String> = c.cons.iter().map(|c| self.con(*c)).collect();
        if cons.is_empty() {
            return s;
        }
        let one = cons.join(" | ");
        let last = s.lines().last().unwrap().chars().count();
        if last + 3 + one.chars().count() < 80 {
            s + " = " + &one
        } else {
            s + "\n  = " + &cons.join("\n  | ")
        }
    }

    /// `only` limits the methods that are listed.
    pub fn class(&self, k: ClassId, only: Option<VarId>) -> String {
        let h = self.h();
        let c = h.class(k);
        let name = prefix(self.s(c.name));
        let mut s = format!("type {name} :: {}\n", Kinds::new(h).class(k).show());
        let vars: String = c.vars.iter().map(|v| format!(" {}", self.s(*v))).collect();
        s += &format!("class {}{name}{vars}", self.context(&c.supers));
        for (i, (a, b)) in c.deps.iter().enumerate() {
            let side = |v: &[u32]| v.iter().map(|i| self.s(c.vars[*i as usize])).collect::<Vec<_>>().join(" ");
            s += &format!("{} {} -> {}", if i == 0 { " |" } else { "," }, side(a), side(b));
        }
        if !c.methods.is_empty() {
            s += " where";
        }
        let mut dots = false;
        for (i, m) in c.methods.iter().enumerate() {
            if only.is_some_and(|o| o != *m) {
                if !std::mem::replace(&mut dots, true) {
                    s += "\n  ...";
                }
                continue;
            }
            dots = false;
            s += &format!("\n  {} :: {}", prefix(self.s(h.var(*m).name)), self.ty(self.outer(c.sigs[i]), 0));
        }
        s
    }

    fn mentions(&self, t: TId, c: TyConId) -> bool {
        let h = self.h();
        match h.tys[t.0 as usize] {
            HTy::Con(d) => c == d,
            HTy::App(f, l) => self.mentions(f, c) || h.list(l).any(|t| self.mentions(t, c)),
            HTy::Fun(a, b) => c == h.known.fun || self.mentions(a, c) || self.mentions(b, c),
            HTy::Forall(_, b) | HTy::Qual(_, b) => self.mentions(b, c),
            _ => false,
        }
    }
    pub fn instances(&mut self, of: Named) -> Vec<String> {
        let h = self.h();
        let fits = |i: &Inst| match of {
            Named::Class(c) => i.class == c,
            Named::Con(c) => i.class != ClassId::NONE && i.args.iter().any(|a| self.mentions(*a, c)),
        };
        let ids: Vec<usize> = (0..h.insts.len()).filter(|i| fits(&h.insts[*i])).collect();
        let mut out = Vec::new();
        for i in ids {
            let (class, module, span) = {
                let k = &self.h().insts[i];
                let mut head = k.args.last().map(|a| self.h().tys[a.0 as usize]);
                if let Some(HTy::App(f, _)) = head {
                    head = Some(self.h().tys[f.0 as usize]);
                }
                match head {
                    // Derived ones stand in text of their own.
                    Some(HTy::Con(c)) if k.infer_ctx || k.via_newtype => (k.class, k.module, self.h().tycon(c).span),
                    _ => (k.class, k.module, k.span),
                }
            };
            let t = &self.f.typed.inst_tys[i];
            let (args, ctx) = (t.args.clone(), t.ctx.clone());
            let tys = &mut self.f.typed.tys;
            let head = tys.dict(class, &args);
            let t = tys.forall(&[], &ctx, head);
            out.push(format!("instance {} {}", self.typed(t), self.place(module, span.lo)));
        }
        out.sort();
        out
    }

    /// For `:doc`: the name, its module, its type, and whether it is a type itself.
    pub fn heads(&mut self, vals: &[Val], types: &[Named]) -> Vec<(String, ModId, String, bool)> {
        let mut out = Vec::new();
        for t in types {
            let h = self.h();
            let (name, module) = match *t {
                Named::Con(c) => (h.tycon(c).name, h.tycon(c).module),
                Named::Class(c) => (h.class(c).name, h.class(c).module),
            };
            let word = if matches!(t, Named::Class(_)) { "class" } else { "type" };
            out.push((self.s(name).to_string(), module, format!("{word} {}", prefix(self.s(name))), true));
        }
        for v in vals {
            let h = self.h();
            let (name, module) = match *v {
                Val::Var(v) => (h.var(v).name, h.var(v).module),
                Val::Con(c) => (h.con(c).name, h.con(c).module),
            };
            let t = self.val_type(*v);
            out.push((self.s(name).to_string(), module, format!("{} :: {t}", prefix(self.s(name))), false));
        }
        out
    }

    /// How the type of a pattern synonym starts.
    fn synonym(&self, v: VarId) -> &'static str {
        let h = self.h();
        if h.syn_of.get(&v).is_some_and(|s| h.syns[*s as usize].builder == v) { "pattern " } else { "" }
    }
    /// The answer to `:info` for one meaning of a name.
    pub fn info_val(&mut self, v: Val) -> String {
        match v {
            Val::Con(c) => {
                let t = self.h().con(c).tycon;
                self.info_ty(Named::Con(t), false)
            }
            Val::Var(v) => {
                let (name, m, at, fix) = {
                    let x = self.h().var(v);
                    (self.s(x.name), x.module, x.span.lo, x.fixity)
                };
                let end = format!("\n  \t{}{}", self.place(m, at), self.fixity(fix, name));
                match self.h().var(v).kind {
                    VarKind::Method(c, _) => self.class(c, Some(v)) + &end,
                    VarKind::Selector(t) => self.tycon(t) + &end,
                    _ => format!("{}{} :: {}{end}", self.synonym(v), prefix(name), self.var_type(v)),
                }
            }
        }
    }
    pub fn info_ty(&mut self, t: Named, instances: bool) -> String {
        let h = self.h();
        let (text, m, at) = match t {
            Named::Con(c) => (self.tycon(c), h.tycon(c).module, h.tycon(c).span.lo),
            Named::Class(c) => (self.class(c, None), h.class(c).module, h.class(c).span.lo),
        };
        let mut s = format!("{text}\n  \t{}", self.place(m, at));
        if let Named::Con(c) = t {
            for k in &h.tycon(c).cons {
                let k = h.con(*k);
                s += &self.fixity(k.fixity, self.s(k.name));
            }
        }
        if instances {
            for i in self.instances(t) {
                s += "\n";
                s += &i;
            }
        }
        s
    }

    /// The answer to `:browse`: types and values in the order of their source.
    pub fn browse(&mut self, vals: Vec<Val>, types: Vec<Named>) -> Vec<String> {
        let h = self.h();
        let mut out: Vec<((u32, u32), String)> = Vec::new();
        for t in types {
            out.push(match t {
                Named::Con(c) => ((h.tycon(c).module.0, h.tycon(c).span.lo), self.tycon(c)),
                Named::Class(c) => ((h.class(c).module.0, h.class(c).span.lo), self.class(c, None)),
            });
        }
        for v in vals {
            let Val::Var(v) = v else { continue };
            let x = self.h().var(v);
            if matches!(x.kind, VarKind::Method(..) | VarKind::Selector(_)) {
                continue;
            }
            let (at, name) = ((x.module.0, x.span.lo), prefix(self.s(x.name)));
            out.push((at, format!("{}{name} :: {}", self.synonym(v), self.var_type(v))));
        }
        out.sort();
        out.into_iter().map(|x| x.1).collect()
    }
}

/// Kinds, which nothing else in the compiler needs.
#[derive(Clone, PartialEq, Debug)]
pub enum K {
    Star,
    Constraint,
    To(Box<K>, Box<K>),
    Meta(usize),
}
pub struct Kinds<'a> {
    h: &'a Hir,
    sol: Vec<Option<K>>,
    tycons: FxMap<TyConId, K>,
    classes: FxMap<ClassId, K>,
    pub wrong: bool,
}
type Env = FxMap<Sym, K>;

impl K {
    pub fn show(&self) -> String {
        match self {
            K::Star | K::Meta(_) => "*".into(),
            K::Constraint => "Constraint".into(),
            K::To(a, b) => {
                let left = a.show();
                format!("{} -> {}", if matches!(**a, K::To(..)) { format!("({left})") } else { left }, b.show())
            }
        }
    }
}
fn to(args: Vec<K>, r: K) -> K {
    args.into_iter().rev().fold(r, |r, a| K::To(Box::new(a), Box::new(r)))
}

impl<'a> Kinds<'a> {
    pub fn new(h: &'a Hir) -> Kinds<'a> {
        Kinds { h, sol: vec![], tycons: FxMap::default(), classes: FxMap::default(), wrong: false }
    }
    fn fresh(&mut self) -> K {
        self.sol.push(None);
        K::Meta(self.sol.len() - 1)
    }
    pub fn full(&self, k: &K) -> K {
        match k {
            K::Meta(m) => self.sol[*m].as_ref().map_or(k.clone(), |k| self.full(k)),
            K::To(a, b) => K::To(Box::new(self.full(a)), Box::new(self.full(b))),
            k => k.clone(),
        }
    }
    fn same(&mut self, a: &K, b: &K) {
        match (self.full(a), self.full(b)) {
            (a, b) if a == b => {}
            (K::Meta(m), k) | (k, K::Meta(m)) => {
                fn has(k: &K, m: usize) -> bool {
                    match k {
                        K::Meta(n) => *n == m,
                        K::To(a, b) => has(a, m) || has(b, m),
                        _ => false,
                    }
                }
                if has(&k, m) { self.wrong = true } else { self.sol[m] = Some(k) }
            }
            (K::To(a, b), K::To(c, d)) => {
                self.same(&a, &c);
                self.same(&b, &d);
            }
            _ => self.wrong = true,
        }
    }

    pub fn tycon(&mut self, c: TyConId) -> K {
        if let Some(k) = self.tycons.get(&c) {
            return self.full(&k.clone());
        }
        if c == self.h.known.fun {
            return to(vec![K::Star, K::Star], K::Star);
        }
        let t = self.h.tycon(c);
        let args: Vec<K> = t.vars.iter().map(|_| self.fresh()).collect();
        let mut env: Env = t.vars.iter().copied().zip(args.iter().cloned()).collect();
        let r = if t.synonym.is_some() { self.fresh() } else { K::Star };
        self.tycons.insert(c, to(args, r.clone()));
        if let Some(b) = t.synonym {
            let k = self.of(b, &mut env);
            self.same(&k, &r);
        }
        for d in &t.cons {
            let d = self.h.con(*d);
            let mut env = env.clone();
            if d.result.is_some() {
                env.clear();
            }
            for v in &d.ex_vars {
                let k = self.fresh();
                env.insert(*v, k);
            }
            for a in d.args.iter().chain(&d.result) {
                let k = self.of(*a, &mut env);
                self.same(&k, &K::Star);
            }
            for a in &d.ctx {
                self.of(*a, &mut env);
            }
        }
        self.full(&self.tycons[&c].clone())
    }
    pub fn class(&mut self, c: ClassId) -> K {
        if let Some(k) = self.classes.get(&c) {
            return self.full(&k.clone());
        }
        let t = self.h.class(c);
        let args: Vec<K> = t.vars.iter().map(|_| self.fresh()).collect();
        let env: Env = t.vars.iter().copied().zip(args.iter().cloned()).collect();
        self.classes.insert(c, to(args, K::Constraint));
        for s in &t.supers {
            self.of(*s, &mut env.clone());
        }
        for s in &t.sigs {
            let k = self.of(*s, &mut env.clone());
            self.same(&k, &K::Star);
        }
        self.full(&self.classes[&c].clone())
    }
    /// Kind of a type; unknown variables join `env`.
    pub fn of(&mut self, t: TId, env: &mut Env) -> K {
        let h = self.h;
        match h.tys[t.0 as usize] {
            HTy::Var(v) => match env.get(&v) {
                Some(k) => k.clone(),
                None => {
                    let k = self.fresh();
                    env.insert(v, k.clone());
                    k
                }
            },
            HTy::Con(c) => self.tycon(c),
            HTy::Class(c) => self.class(c),
            HTy::App(f, l) => {
                let mut k = self.of(f, env);
                for a in h.list(l) {
                    let a = self.of(a, env);
                    let r = self.fresh();
                    self.same(&k, &K::To(Box::new(a), Box::new(r.clone())));
                    k = r;
                }
                k
            }
            HTy::Fun(a, b) => {
                for t in [a, b] {
                    let k = self.of(t, env);
                    self.same(&k, &K::Star);
                }
                K::Star
            }
            HTy::Forall(vs, b) => {
                let mut env = env.clone();
                for v in h.list(vs) {
                    let k = self.fresh();
                    env.insert(v, k);
                }
                self.of(b, &mut env)
            }
            HTy::Qual(c, b) => {
                for c in h.list(c) {
                    self.of(c, env);
                }
                self.of(b, env)
            }
            HTy::Equal(a, b) => {
                let (a, b) = (self.of(a, env), self.of(b, env));
                self.same(&a, &b);
                K::Constraint
            }
            HTy::Star => K::Star,
            HTy::Hole => self.fresh(),
        }
    }
}
