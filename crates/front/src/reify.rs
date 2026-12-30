//! What splices ask about a module and what it imports: `reify` and the like. Answers
//! are words in prefix order, which `Shsc.TH.Run` reads.
use crate::hir::*;
use crate::load::Source;
use crate::rename::{lookup_ty, lookup_val, Names, Output, Ty as Named, Val};
use crate::splice::{dec, enc, package, parts, placed};
use crate::typecheck::Typed;
use crate::types::{Ty, TyLit, TyNode};
use syntax::ast::{Assoc, Ast, Decl, List, Name, Type, TypeId};
use syntax::intern::{Interner, Sym};
use syntax::lexer::Lit;

pub struct Asked<'a> {
    out: &'a Output,
    h: &'a Hir,
    typed: Option<&'a Typed>,
    names: &'a Interner,
    /// The module itself is the last one.
    mods: &'a [Source],
}

/// What a name in a question means.
#[derive(Clone, Copy)]
enum Thing {
    Ty(Named),
    Val(Val),
}

/// A type for matching: only variables, constants and applications.
#[derive(Clone, PartialEq, Debug)]
enum T {
    Var(String),
    Con(u32),
    Class(u32),
    Lit(String),
    App(Box<T>, Box<T>),
}
fn app(f: T, a: T) -> T {
    T::App(Box::new(f), Box::new(a))
}

type R = Result<String, String>;

/// Whether the answer needs a type that only the type checker knows.
pub fn needs_types(out: &Output, names: &Interner, mods: &[Source], words: &[&str]) -> bool {
    let a = Asked::new(out, None, names, mods);
    match a.thing(&mut words.iter().copied()) {
        Ok(Thing::Val(Val::Var(v))) => matches!(a.h.var(v).kind, VarKind::Top) && !a.h.sigs.contains_key(&v),
        _ => false,
    }
}

fn count(l: Vec<String>) -> String {
    let mut o = l.len().to_string();
    l.iter().for_each(|x| {
        o.push(' ');
        o.push_str(x);
    });
    o
}

impl<'a> Asked<'a> {
    pub fn new(out: &'a Output, typed: Option<&'a Typed>, names: &'a Interner, mods: &'a [Source]) -> Asked<'a> {
        Asked { out, h: &out.hir, typed, names, mods }
    }

    /// The modules whose instances the module sees: those that it imports, and what they import.
    fn near(&self) -> Vec<bool> {
        let n = self.mods.len();
        let (mut near, mut todo) = (vec![false; n], vec![n - 1]);
        while let Some(i) = todo.pop() {
            if !std::mem::replace(&mut near[i], true) {
                let m = &self.mods[i];
                todo.extend(m.deps.iter().chain(&m.also).copied());
                todo.extend((0..n).filter(|&j| self.mods[j].of_boot == Some(i) || m.of_boot == Some(j)));
            }
        }
        near
    }

    pub fn answer(&self, what: &str, words: &[&str], ty: Option<&Ast>) -> R {
        let mut w = words.iter().copied();
        match what {
            "lookup" => {
                let types = w.next() == Some("t");
                let n = self.split(&dec(w.next().unwrap_or("")));
                let found = n.and_then(|n| self.find(n, types, !types));
                Ok(count(found.map(|t| self.thing_name(t)).into_iter().collect()))
            }
            "reify" => {
                let t = self.thing(&mut w)?;
                self.info(t)
            }
            "type" => match self.thing(&mut w)? {
                Thing::Val(v) => self.val_type(v),
                Thing::Ty(t) => Err(format!("the kind of `{}' is not known here", self.str(self.ty_sym(t)))),
            },
            "fixity" => {
                let f = match self.thing(&mut w)? {
                    Thing::Val(Val::Var(v)) => self.h.var(v).fixity,
                    Thing::Val(Val::Con(c)) => self.h.con(c).fixity,
                    Thing::Ty(Named::Con(c)) => self.h.tycon(c).fixity,
                    Thing::Ty(Named::Class(c)) => self.h.class(c).fixity,
                };
                let show = |(a, n)| format!("{} {n}", match a { Assoc::Left => "l", Assoc::Right => "r", Assoc::None => "n" });
                Ok(count(f.map(show).into_iter().collect()))
            }
            "roles" => match self.thing(&mut w)? {
                Thing::Ty(t) => {
                    let n = match t {
                        Named::Con(c) => self.h.tycon(c).vars.len(),
                        Named::Class(c) => self.h.class(c).vars.len(),
                    };
                    let role = if matches!(t, Named::Class(_)) { "n" } else { "r" };
                    Ok(count(vec![role.into(); n]))
                }
                _ => Err("only types have roles".into()),
            },
            "strictness" => match self.thing(&mut w)? {
                Thing::Val(Val::Con(c)) => Ok(count(self.h.con(c).strict.iter().map(|s| if *s { "!" } else { "." }.into()).collect())),
                _ => Err("only constructors have strict fields".into()),
            },
            "instances" => {
                let Thing::Ty(t) = self.thing(&mut w)? else { return Err("only classes and type families have instances".into()) };
                self.instances(t, ty)
            }
            _ => Err(format!("internal error: the splice asks for `{what}'")),
        }
    }

    // ----- names -----

    fn str(&self, s: Sym) -> &str {
        self.names.str(s)
    }
    /// A name as in `mkName`, if all of its parts occur anywhere.
    fn split(&self, s: &str) -> Option<Name> {
        let at = s.char_indices().filter(|(i, c)| *c == '.' && *i > 0 && s[..*i].ends_with(|c: char| c == '_' || c == '\'' || c.is_alphanumeric())).map(|x| x.0).filter(|i| i + 1 < s.len() && s[..*i].starts_with(char::is_uppercase)).last();
        let (q, n) = at.map_or(("", s), |i| (&s[..i], &s[i + 1..]));
        Some(Name { q: self.names.known(q)?, n: self.names.known(n)? })
    }
    fn find(&self, n: Name, types: bool, vals: bool) -> Option<Thing> {
        let m = self.mods.len() - 1;
        let tops = |m: usize| {
            let t = &self.out.scopes[m].tops;
            let ty = t.types.get(&n.n).filter(|_| types).map(|t| Thing::Ty(*t));
            ty.or_else(|| t.vals.get(&n.n).filter(|_| vals).map(|v| Thing::Val(*v)))
        };
        if let Some(q) = parts(self.str(n.q)) {
            return self.placed(q, n.n, types, vals);
        }
        let own = n.q == Sym(0) || n.q == self.mods[m].name;
        if let Some(t) = own.then(|| tops(m)).flatten() {
            return Some(t);
        }
        let ty = || lookup_ty(&self.out.scopes, self.mods, m, n).first().map(|t| Thing::Ty(*t));
        let val = || lookup_val(&self.out.scopes, self.mods, m, n).first().map(|v| Thing::Val(*v));
        let found = types.then(ty).flatten().or_else(|| vals.then(val).flatten());
        // Built-in syntax is there without an import.
        let s = self.str(n.n);
        let built = n.q == Sym(0) && (s.starts_with('(') || matches!(s, "[]" | ":" | "->"));
        found.or_else(|| built.then(|| tops0(self.out, n.n, types, vals)).flatten())
    }
    fn placed(&self, q: (String, String), n: Sym, types: bool, vals: bool) -> Option<Thing> {
        let at = |get: &dyn Fn(&Names) -> Option<Thing>| placed(&self.out.scopes, self.mods, self.names, q.clone(), get);
        let ty = types.then(|| at(&|s| s.types.get(&n).map(|t| Thing::Ty(*t)))).flatten();
        ty.or_else(|| vals.then(|| at(&|s| s.vals.get(&n).map(|v| Thing::Val(*v)))).flatten())
    }
    fn thing(&self, w: &mut dyn Iterator<Item = &str>) -> Result<Thing, String> {
        let k = w.next().unwrap_or("");
        let mut next = || dec(w.next().unwrap_or(""));
        let (found, shown) = match k {
            "g" => {
                let types = next() == "t";
                let (p, m, o) = (next(), next(), next());
                let found = self.names.known(&o).and_then(|n| self.placed((p, m.clone()), n, types, !types));
                let found = found.or_else(|| tops0(self.out, self.names.known(&tuple_name(&o)?)?, types, !types));
                (found, format!("{m}.{o}"))
            }
            "q" => {
                let (m, o) = (next(), next());
                let n = self.names.known(&m).zip(self.names.known(&o)).map(|(q, n)| Name { q, n });
                (n.and_then(|n| self.find(n, true, true)), format!("{m}.{o}"))
            }
            _ => {
                let o = next();
                let o = o.strip_prefix('(').and_then(|s| s.strip_suffix(')')).filter(|s| !s.is_empty() && !s.starts_with([',', '#'])).map_or(o.clone(), String::from);
                (self.names.known(&o).and_then(|n| self.find(Name::unqual(n), true, true)), o)
            }
        };
        found.ok_or_else(|| format!("`{shown}' is not in scope at a reify; a splice only sees what is above the last top-level splice before it, or above itself if it is one"))
    }
    fn global(&self, tag: &str, m: ModId, con: Option<Sym>, n: Sym) -> String {
        let s = &self.mods[m.0 as usize];
        let mut o = format!("{tag} {} {}", enc(&package(s.unit)), enc(self.str(s.name)));
        for x in con.into_iter().chain([n]) {
            o.push(' ');
            o.push_str(&enc(self.str(x)));
        }
        o
    }
    fn ty_sym(&self, t: Named) -> Sym {
        match t {
            Named::Con(c) => self.h.tycon(c).name,
            Named::Class(c) => self.h.class(c).name,
        }
    }
    fn tycon_name(&self, c: TyConId) -> String {
        let t = self.h.tycon(c);
        match tuple(self.str(t.name)).filter(|_| t.module.0 == 0) {
            Some(n) => format!("tuple {n}"),
            None => self.global("t", t.module, None, t.name),
        }
    }
    fn class_name(&self, c: ClassId) -> String {
        self.global("t", self.h.class(c).module, None, self.h.class(c).name)
    }
    fn con_name(&self, c: DConId) -> String {
        let d = self.h.con(c);
        match tuple(self.str(d.name)).filter(|_| d.module.0 == 0) {
            Some(n) => format!("tupled {n}"),
            None => self.global("d", d.module, None, d.name),
        }
    }
    fn var_name(&self, v: VarId) -> String {
        let x = self.h.var(v);
        match x.kind {
            _ if self.h.syn_of.contains_key(&v) => self.global("d", x.module, None, x.name),
            VarKind::Selector(t) if !self.h.tycon(t).cons.is_empty() => {
                let c = self.h.con(self.h.tycon(t).cons[0]).name;
                self.global("f", x.module, Some(c), x.name)
            }
            _ => self.global("v", x.module, None, x.name),
        }
    }
    fn thing_name(&self, t: Thing) -> String {
        match t {
            Thing::Ty(Named::Con(c)) => self.tycon_name(c),
            Thing::Ty(Named::Class(c)) => self.class_name(c),
            Thing::Val(Val::Con(c)) => self.con_name(c),
            Thing::Val(Val::Var(v)) => self.var_name(v),
        }
    }
    fn local(&self, s: Sym) -> String {
        format!("s {}", enc(self.str(s)))
    }

    // ----- types -----

    fn apply(&self, f: String, args: impl IntoIterator<Item = String>) -> String {
        args.into_iter().fold(f, |f, a| format!("app {f} {a}"))
    }
    fn tycon(&self, c: TyConId) -> String {
        let t = self.h.tycon(c);
        if let Some(l) = &t.lit {
            let text = |s: &[u32]| s.iter().filter_map(|c| char::from_u32(*c)).collect::<String>();
            return match l {
                Lit::Str(s) => format!("str {}", enc(&text(s))),
                Lit::Char(c) => format!("chr {}", enc(&text(&[*c]))),
                _ => format!("num {}", enc(self.str(t.name))),
            };
        }
        let s = self.str(t.name);
        if t.module.0 == 0 {
            if let Some(p) = s.strip_prefix('\'') {
                let con = self.out.more.promoted.iter().find(|x| *x.1 == c).map(|x| *x.0);
                return con.map_or(format!("pcon s {}", enc(p)), |c| format!("pcon {}", self.con_name(c)));
            }
            match s {
                "[]" => return "list".into(),
                "->" => return "fun".into(),
                _ => {}
            }
            if let Some(n) = tuple(s) {
                return format!("tuple {n}");
            }
        }
        if self.str(self.mods[t.module.0 as usize].name) == "Data.Kind" {
            match s {
                "Type" => return "star".into(),
                "Constraint" => return "constraint".into(),
                _ => {}
            }
        }
        format!("con {}", self.tycon_name(c))
    }
    fn hty(&self, t: TId) -> String {
        match self.h.tys[t.0 as usize] {
            HTy::Var(s) => format!("var {}", self.local(s)),
            HTy::Con(c) => self.tycon(c),
            HTy::Class(c) => format!("con {}", self.class_name(c)),
            HTy::App(f, args) => self.apply(self.hty(f), self.h.list(args).map(|a| self.hty(a))),
            HTy::Fun(a, b) => self.apply("fun".into(), [self.hty(a), self.hty(b)]),
            HTy::Forall(vs, b) => {
                let (vs, ctx, b) = match self.h.tys[b.0 as usize] {
                    HTy::Qual(c, b) => (vs, self.htys(c), b),
                    _ => (vs, "0".into(), b),
                };
                let vs: Vec<Sym> = self.h.raw(vs).iter().map(|s| Sym(*s)).collect();
                format!("forall {} {ctx} {}", self.binders(&vs), self.hty(b))
            }
            HTy::Qual(c, b) => format!("forall 0 {} {}", self.htys(c), self.hty(b)),
            HTy::Equal(a, b) => self.apply("eq".into(), [self.hty(a), self.hty(b)]),
            HTy::Star => "star".into(),
            HTy::Hole => "wild".into(),
        }
    }
    fn htys(&self, l: List<TId>) -> String {
        count(self.h.list(l).map(|t| self.hty(t)).collect())
    }
    fn many(&self, l: &[TId]) -> String {
        count(l.iter().map(|t| self.hty(*t)).collect())
    }
    fn binders(&self, vs: &[Sym]) -> String {
        count(vs.iter().map(|v| format!("p {}", self.local(*v))).collect())
    }
    fn free(&self, t: TId, bound: &mut Vec<Sym>, out: &mut Vec<Sym>) {
        match self.h.tys[t.0 as usize] {
            HTy::Var(s) if !bound.contains(&s) && !out.contains(&s) => out.push(s),
            HTy::App(f, l) => {
                self.free(f, bound, out);
                self.h.list(l).for_each(|a| self.free(a, bound, out));
            }
            HTy::Fun(a, b) | HTy::Equal(a, b) => {
                self.free(a, bound, out);
                self.free(b, bound, out);
            }
            HTy::Forall(vs, b) => {
                let n = bound.len();
                bound.extend(self.h.raw(vs).iter().map(|s| Sym(*s)));
                self.free(b, bound, out);
                bound.truncate(n);
            }
            HTy::Qual(c, b) => {
                self.h.list(c).for_each(|a| self.free(a, bound, out));
                self.free(b, bound, out);
            }
            _ => {}
        }
    }
    /// A type from a signature, where variables need no `forall`.
    fn closed(&self, t: TId, around: &[Sym]) -> String {
        let mut vs = Vec::new();
        self.free(t, &mut around.to_vec(), &mut vs);
        if vs.is_empty() {
            return self.hty(t);
        }
        match self.h.tys[t.0 as usize] {
            HTy::Qual(c, b) => format!("forall {} {} {}", self.binders(&vs), self.htys(c), self.hty(b)),
            _ => format!("forall {} 0 {}", self.binders(&vs), self.hty(t)),
        }
    }
    /// A type that the type checker found.
    fn found(&self, t: &Typed, x: Ty) -> String {
        let tv = |v: crate::types::TvId| {
            let n = t.tys.tv_names[v.0 as usize];
            let n = self.str(n);
            let plain = n.starts_with(|c: char| c == '_' || c.is_alphabetic());
            format!("s {}", enc(&format!("{}_{}", if plain { n } else { "t" }, v.0)))
        };
        let all = |l| t.tys.vec::<Ty>(l).into_iter().map(|a| self.found(t, a)).collect::<Vec<_>>();
        match t.tys.node(x) {
            TyNode::Con(c, l) | TyNode::Fam(c, l) => self.apply(self.tycon(c), all(l)),
            TyNode::Dict(c, l) => self.apply(format!("con {}", self.class_name(c)), all(l)),
            TyNode::App(f, a) => self.apply(self.found(t, f), [self.found(t, a)]),
            TyNode::Var(v) => format!("var {}", tv(v)),
            TyNode::Meta(m) => t.metas[m as usize].sol.map_or("wild".into(), |s| self.found(t, s)),
            TyNode::Forall(vs, c, b) => {
                let vs = t.tys.vec(vs).into_iter().map(|v| format!("p {}", tv(v))).collect();
                format!("forall {} {} {}", count(vs), count(all(c)), self.found(t, b))
            }
            TyNode::Eq(a, b) => self.apply("eq".into(), [self.found(t, a), self.found(t, b)]),
            TyNode::Lit(l) => match &t.tys.lits[l as usize] {
                TyLit::Num(n) => format!("num {n}"),
                TyLit::Str(s) => format!("str {}", enc(&s.iter().filter_map(|c| char::from_u32(*c)).collect::<String>())),
                TyLit::Char(c) => format!("chr {}", enc(&char::from_u32(*c).into_iter().collect::<String>())),
            },
        }
    }

    /// Such a type as program text that means the same in any module; none for one that
    /// has variables or is not made of plain types only.
    pub fn source(&self, t: &Typed, x: Ty) -> Option<String> {
        match t.tys.node(x) {
            TyNode::Con(c, l) => {
                let con = self.h.tycon(c);
                let (s, m) = (self.str(con.name), &self.mods[con.module.0 as usize]);
                if con.lit.is_some() || s.starts_with('\'') {
                    return None;
                }
                let mut o = if con.module.0 == 0 && s == "->" {
                    "((->)".to_string()
                } else if con.module.0 == 0 && s.starts_with(['(', '[']) {
                    format!("({s}")
                } else {
                    let place = format!("{}:{}", package(m.unit), self.str(m.name));
                    let one = |c: char| if c.is_ascii_alphanumeric() { c.to_string() } else { format!("'{:x}'", c as u32) };
                    let q: String = place.chars().map(one).collect();
                    let word = s.starts_with(|c: char| c == '_' || c.is_alphabetic());
                    if word { format!("(Th'{q}.{s}") } else { format!("((Th'{q}.{s})") }
                };
                for a in t.tys.vec::<Ty>(l) {
                    o.push(' ');
                    o.push_str(&self.source(t, a)?);
                }
                Some(o + ")")
            }
            TyNode::Meta(m) => t.metas[m as usize].sol.and_then(|s| self.source(t, s)),
            _ => None,
        }
    }

    /// How many arguments a parameter of a type takes, from how it is used. Kinds are
    /// not checked, so this is all there is to say about them.
    fn takes(&self, t: Named, i: usize, open: &mut Vec<(Named, usize)>) -> usize {
        if open.contains(&(t, i)) {
            return 0;
        }
        open.push((t, i));
        let mut all = Vec::new();
        let v = match t {
            Named::Con(c) => {
                let x = self.h.tycon(c);
                for d in &x.cons {
                    let d = self.h.con(*d);
                    all.extend(d.args.iter().chain(&d.ctx).copied());
                }
                all.extend(x.synonym);
                x.vars.get(i)
            }
            Named::Class(c) => {
                let x = self.h.class(c);
                all.extend(x.supers.iter().chain(&x.sigs).copied());
                x.vars.get(i)
            }
        };
        let n = v.and_then(|v| all.iter().find_map(|t| self.applied(*t, *v, open))).unwrap_or(0);
        open.pop();
        n
    }
    fn applied(&self, t: TId, v: Sym, open: &mut Vec<(Named, usize)>) -> Option<usize> {
        let is = |t: TId| matches!(self.h.tys[t.0 as usize], HTy::Var(s) if s == v);
        match self.h.tys[t.0 as usize] {
            HTy::Var(_) | HTy::Con(_) | HTy::Class(_) | HTy::Star | HTy::Hole => None,
            HTy::App(f, l) => {
                if is(f) {
                    return Some(l.len as usize);
                }
                let of = match self.h.tys[f.0 as usize] {
                    HTy::Con(c) => Some(Named::Con(c)),
                    HTy::Class(c) => Some(Named::Class(c)),
                    _ => None,
                };
                self.h.list(l).enumerate().find_map(|(i, a)| match of {
                    Some(t) if is(a) => Some(self.takes(t, i, open)).filter(|n| *n > 0),
                    _ => self.applied(a, v, open),
                })
            }
            HTy::Fun(a, b) | HTy::Equal(a, b) => self.applied(a, v, open).or_else(|| self.applied(b, v, open)),
            HTy::Forall(_, b) => self.applied(b, v, open),
            HTy::Qual(c, b) => self.h.list(c).find_map(|a| self.applied(a, v, open)).or_else(|| self.applied(b, v, open)),
        }
    }
    fn params(&self, t: Named, vs: &[Sym]) -> String {
        // What the type checker found, for modules that it has seen.
        let known = self.typed.and_then(|c| {
            let l = match t {
                Named::Con(x) => &c.tys.con_kinds.get(x.0 as usize)?.0,
                Named::Class(x) => &c.tys.class_kinds.get(x.0 as usize)?.0,
            };
            (l.len() == vs.len() && !l.iter().any(|k| c.tys.any.is_some_and(|a| c.tys.mentions(*k, a)))).then_some((c, l))
        });
        let one = |(i, v): (usize, &Sym)| {
            if let Some((c, l)) = known {
                return format!("k {} {}", self.local(*v), self.found(c, l[i]));
            }
            let n = self.takes(t, i, &mut Vec::new());
            let k = (0..n).fold(String::from("star"), |k, _| format!("app app fun star {k}"));
            format!("k {} {k}", self.local(*v))
        };
        count(vs.iter().enumerate().map(one).collect())
    }

    // ----- declarations -----

    fn con(&self, c: DConId) -> String {
        let d = self.h.con(c);
        let strict = |i: usize| if d.strict.get(i) == Some(&true) { "!" } else { "." };
        let field = |i: usize| format!("{} {}", strict(i), self.hty(d.args[i]));
        let named = |i: usize| {
            let v = self.h.var(d.fields[i]);
            format!("{} {}", self.global("f", v.module, Some(d.name), v.name), field(i))
        };
        let n = d.args.len();
        let name = self.con_name(c);
        let main = match (d.result, d.fields.is_empty()) {
            (Some(r), true) => format!("gadt {name} {} {}", count((0..n).map(field).collect()), self.hty(r)),
            (Some(r), false) => format!("recgadt {name} {} {}", count((0..n).map(named).collect()), self.hty(r)),
            (None, false) => format!("rec {name} {}", count((0..n).map(named).collect())),
            _ if d.infix && n == 2 => format!("infix {name} {} {}", field(0), field(1)),
            _ => format!("normal {name} {}", count((0..n).map(field).collect())),
        };
        let mut vs = d.ex_vars.clone();
        if let Some(r) = d.result {
            for t in d.args.iter().chain(&d.ctx).chain([&r]) {
                self.free(*t, &mut Vec::new(), &mut vs);
            }
        }
        if vs.is_empty() && d.ctx.is_empty() { main } else { format!("forall {} {} {main}", self.binders(&vs), self.many(&d.ctx)) }
    }
    fn cons(&self, c: TyConId) -> String {
        let t = self.h.tycon(c);
        if t.newtype && t.cons.len() == 1 { self.con(t.cons[0]) } else { count(t.cons.iter().map(|c| self.con(*c)).collect()) }
    }
    fn con_type(&self, c: DConId) -> String {
        let d = self.h.con(c);
        let t = self.h.tycon(d.tycon);
        let res = match d.result {
            Some(r) => self.hty(r),
            None => self.apply(self.tycon(d.tycon), t.vars.iter().map(|v| format!("var {}", self.local(*v)))),
        };
        let body = d.args.iter().rev().fold(res, |r, a| format!("app app fun {} {r}", self.hty(*a)));
        let mut vs = if d.result.is_none() { t.vars.clone() } else { vec![] };
        vs.extend(&d.ex_vars);
        for t in d.args.iter().chain(&d.ctx).chain(&d.result) {
            self.free(*t, &mut Vec::new(), &mut vs);
        }
        if vs.is_empty() && d.ctx.is_empty() { body } else { format!("forall {} {} {body}", self.binders(&vs), self.many(&d.ctx)) }
    }
    fn val_type(&self, v: Val) -> R {
        let v = match v {
            Val::Con(c) => return Ok(self.con_type(c)),
            Val::Var(v) => v,
        };
        let x = self.h.var(v);
        match x.kind {
            VarKind::Method(c, i) => {
                let k = self.h.class(c);
                let vs: Vec<String> = k.vars.iter().map(|v| format!("var {}", self.local(*v))).collect();
                let ctx = self.apply(format!("con {}", self.class_name(c)), vs);
                return Ok(format!("forall {} 1 {ctx} {}", self.binders(&k.vars), self.closed(k.sigs[i as usize], &k.vars)));
            }
            VarKind::Selector(t) => {
                let con = self.h.tycon(t).cons.iter().map(|c| self.h.con(*c)).find_map(|c| c.fields.iter().position(|f| *f == v).map(|i| (c, i)));
                if let Some((c, i)) = con {
                    let k = self.h.tycon(t);
                    let from = match c.result {
                        Some(r) => self.hty(r),
                        None => self.apply(self.tycon(t), k.vars.iter().map(|v| format!("var {}", self.local(*v)))),
                    };
                    let body = format!("app app fun {from} {}", self.hty(c.args[i]));
                    return Ok(if k.vars.is_empty() { body } else { format!("forall {} 0 {body}", self.binders(&k.vars)) });
                }
            }
            VarKind::Foreign(i) => return Ok(self.closed(self.h.foreigns[i as usize].ty, &[])),
            _ => {}
        }
        if let Some(t) = self.h.sigs.get(&v) {
            return Ok(self.closed(*t, &[]));
        }
        let t = self.typed.and_then(|t| Some((t, *t.var_ty.get(v.0 as usize)?)));
        t.map(|(t, x)| self.found(t, x)).ok_or_else(|| format!("the type of `{}' is not known here", self.str(x.name)))
    }

    fn info(&self, t: Thing) -> R {
        match t {
            Thing::Val(Val::Con(c)) => Ok(format!("con {} {} {}", self.con_name(c), self.con_type(c), self.tycon_name(self.h.con(c).tycon))),
            Thing::Val(v @ Val::Var(x)) => {
                let (n, ty) = (self.var_name(x), self.val_type(v)?);
                Ok(match self.h.var(x).kind {
                    VarKind::Method(c, _) => format!("method {n} {ty} {}", self.class_name(c)),
                    _ if self.h.syn_of.contains_key(&x) => format!("synonym {n} {ty}"),
                    _ => format!("var {n} {ty}"),
                })
            }
            Thing::Ty(Named::Class(c)) => {
                let k = self.h.class(c);
                let sig = |(i, m): (usize, &VarId)| Some(format!("sig {} {}", self.var_name(*m), self.val_type(Val::Var(*m)).ok().filter(|_| i < k.sigs.len())?));
                let mut decls: Vec<String> = k.methods.iter().enumerate().filter_map(sig).collect();
                let own = |t: &(usize, &TyCon)| t.1.family.is_some_and(|f| f.class == c);
                decls.extend(self.h.tycons.iter().enumerate().filter(own).map(|t| self.head(TyConId(t.0 as u32))));
                let vars = |l: &[u32]| count(l.iter().map(|i| self.local(k.vars[*i as usize])).collect());
                let deps = k.deps.iter().map(|(a, b)| format!("{} {}", vars(a), vars(b))).collect();
                let near = self.near();
                let insts = self.h.insts.iter().filter(|i| i.class == c && near[i.module.0 as usize]).map(|i| self.inst(i)).collect();
                Ok(format!(
                    "class class {} {} {} {} {} {}",
                    self.many(&k.supers), self.class_name(c), self.params(Named::Class(c), &k.vars), count(deps), count(decls), count(insts)
                ))
            }
            Thing::Ty(Named::Con(c)) => {
                let t = self.h.tycon(c);
                if t.family.is_some() {
                    let near = self.near();
                    let eqs = self.h.eqns.iter().filter(|e| e.fam == c && !e.default && near[e.module.0 as usize]).map(|e| self.eqn(e)).collect();
                    let closed = t.family.is_some_and(|f| f.closed);
                    return Ok(format!("family {} {}", self.head(c), if closed { "0".into() } else { count(eqs) }));
                }
                let s = self.str(t.name);
                if t.cons.is_empty() && t.synonym.is_none() && (t.module.0 == 0 && s.ends_with('#') || s == "->") {
                    return Ok(format!("prim {} {} {}", self.tycon_name(c), if s == "->" { 2 } else { t.vars.len() }, (s != "->") as u8));
                }
                Ok(format!("tycon {}", self.head(c)))
            }
        }
    }
    fn head(&self, c: TyConId) -> String {
        let t = self.h.tycon(c);
        let start = format!("{} {}", self.tycon_name(c), self.params(Named::Con(c), &t.vars));
        match (t.family, t.synonym) {
            (Some(f), _) if f.data => format!("datafam {start} star"),
            (Some(f), _) if f.closed => {
                let eq = |e: &TyEqn| self.eqn(e).split_once(' ').unwrap().1.to_string();
                format!("closed {start} star {}", count(self.h.eqns.iter().filter(|e| e.fam == c).map(eq).collect()))
            }
            (Some(_), _) => format!("open {start} star"),
            (_, Some(s)) => format!("synonym {start} {}", self.hty(s)),
            _ => format!("{} {start} {}", if t.newtype && t.cons.len() == 1 { "newtype" } else { "data" }, self.cons(c)),
        }
    }
    fn eqn(&self, e: &TyEqn) -> String {
        let lhs = self.apply(self.tycon(e.fam), e.lhs.iter().map(|t| self.hty(*t)));
        match e.rhs {
            EqnRhs::Ty(t) => format!("eqn {lhs} {}", self.hty(t)),
            EqnRhs::Data(c) => {
                let t = self.h.tycon(c);
                format!("{} {lhs} {}", if t.newtype && t.cons.len() == 1 { "newinst" } else { "datainst" }, self.cons(c))
            }
        }
    }
    fn inst(&self, i: &Inst) -> String {
        let head = self.apply(format!("con {}", self.class_name(i.class)), i.args.iter().map(|t| self.hty(*t)));
        format!("instance {} {head}", self.many(&i.ctx))
    }

    // ----- instances for given types -----

    fn instances(&self, t: Named, asked: Option<&Ast>) -> R {
        let a = asked.ok_or("internal error: no types to look for")?;
        let args = match a.decls.first().map(|d| a[*d]) {
            Some(Decl::TypeSyn(_, _, t)) => match a[t] {
                Type::App(_, l) => a.list(l).map(|t| self.written(a, t)).collect::<Result<Vec<T>, String>>()?,
                _ => vec![],
            },
            _ => return Err("internal error: no types to look for".into()),
        };
        let fits = |l: &[TId]| {
            let mut s = Vec::new();
            l.len() == args.len() && l.iter().zip(&args).all(|(x, y)| unify(&self.plain(*x, "i"), y, &mut s))
        };
        let near = self.near();
        Ok(count(match t {
            Named::Class(c) => self.h.insts.iter().filter(|i| i.class == c && near[i.module.0 as usize] && fits(&i.args)).map(|i| self.inst(i)).collect(),
            Named::Con(c) if self.h.tycon(c).family.is_some() => self.h.eqns.iter().filter(|e| e.fam == c && !e.default && near[e.module.0 as usize] && fits(&e.lhs)).map(|e| self.eqn(e)).collect(),
            _ => return Err("only classes and type families have instances".into()),
        }))
    }
    /// With type synonyms replaced by what they stand for.
    fn plain(&self, t: TId, mark: &str) -> T {
        match self.h.tys[t.0 as usize] {
            HTy::Var(s) => T::Var(format!("{mark}{}", self.str(s))),
            HTy::Con(c) => self.constant(c, vec![]),
            HTy::Class(c) => T::Class(c.0),
            HTy::App(f, l) => {
                let args: Vec<T> = self.h.list(l).map(|a| self.plain(a, mark)).collect();
                match self.h.tys[f.0 as usize] {
                    HTy::Con(c) => self.constant(c, args),
                    _ => args.into_iter().fold(self.plain(f, mark), app),
                }
            }
            HTy::Fun(a, b) => app(app(T::Con(self.h.known.fun.0), self.plain(a, mark)), self.plain(b, mark)),
            HTy::Forall(_, b) | HTy::Qual(_, b) => self.plain(b, mark),
            HTy::Equal(a, b) => app(app(T::Lit("~".into()), self.plain(a, mark)), self.plain(b, mark)),
            HTy::Star => T::Lit("*".into()),
            HTy::Hole => T::Var(format!("_{}", t.0)),
        }
    }
    fn constant(&self, c: TyConId, args: Vec<T>) -> T {
        let t = self.h.tycon(c);
        if let Some(s) = t.synonym.filter(|_| args.len() >= t.vars.len()) {
            let mut body = self.plain(s, "s");
            let n = t.vars.len();
            let sub: Vec<(String, T)> = t.vars.iter().map(|v| format!("s{}", self.str(*v))).zip(args.iter().cloned()).collect();
            replace(&mut body, &sub);
            return args.into_iter().skip(n).fold(body, app);
        }
        let head = if t.lit.is_some() { T::Lit(self.tycon(c)) } else { T::Con(c.0) };
        args.into_iter().fold(head, app)
    }
    /// A type out of the text that a splice sent.
    fn written(&self, a: &Ast, t: TypeId) -> Result<T, String> {
        let name = |n: Name, args: Vec<T>| match self.find(n, true, false) {
            Some(Thing::Ty(Named::Con(c))) => Ok(self.constant(c, args)),
            Some(Thing::Ty(Named::Class(c))) => Ok(args.into_iter().fold(T::Class(c.0), app)),
            _ => Err(format!("type not in scope: `{}'", self.str(n.n))),
        };
        let built = |s: &str, args: Vec<T>| name(Name::unqual(self.names.known(s).unwrap_or(Sym(0))), args);
        let all = |l: List<TypeId>| a.list(l).map(|t| self.written(a, t)).collect::<Result<Vec<T>, String>>();
        Ok(match a[t] {
            Type::Var(s) => T::Var(format!("q{}", self.str(s))),
            Type::Con(n) => name(n, vec![])?,
            Type::App(f, l) => match a[f] {
                Type::Con(n) => name(n, all(l)?)?,
                _ => all(l)?.into_iter().fold(self.written(a, f)?, app),
            },
            Type::Fun(x, y) => app(app(T::Con(self.h.known.fun.0), self.written(a, x)?), self.written(a, y)?),
            Type::List(x) => app(T::Con(self.h.known.list.0), self.written(a, x)?),
            Type::ListCon => T::Con(self.h.known.list.0),
            Type::FunCon => T::Con(self.h.known.fun.0),
            Type::Tuple(l) if l.len == 1 => self.written(a, a.list(l).next().unwrap())?,
            Type::Tuple(l) => built(&tuple_text(l.len as usize), all(l)?)?,
            Type::TupleCon(n) => built(&tuple_text(n as usize), vec![])?,
            Type::Kinded(x, _) => self.written(a, x)?,
            Type::Forall(_, b) | Type::Qual(_, b) => self.written(a, b)?,
            Type::Equal(x, y) => app(app(T::Lit("~".into()), self.written(a, x)?), self.written(a, y)?),
            Type::Star => T::Lit("*".into()),
            Type::Lit(l) => T::Lit(match &a.lits[l.0 as usize] {
                Lit::Int(n) => format!("num {n}"),
                Lit::Str(s) => format!("str {}", enc(&s.iter().filter_map(|c| char::from_u32(*c)).collect::<String>())),
                l => format!("{l:?}"),
            }),
            _ => T::Var(format!("w{}", t.0)),
        })
    }
}

fn tops0(out: &Output, n: Sym, types: bool, vals: bool) -> Option<Thing> {
    let t = &out.scopes[0].tops;
    let ty = t.types.get(&n).filter(|_| types).map(|t| Thing::Ty(*t));
    ty.or_else(|| t.vals.get(&n).filter(|_| vals).map(|v| Thing::Val(*v)))
}

fn tuple_text(n: usize) -> String {
    if n == 0 { "()".into() } else { format!("({})", ",".repeat(n - 1)) }
}
/// `Tuple2` and the like as they are called here.
fn tuple_name(s: &str) -> Option<String> {
    match s {
        "Unit" => Some("()".into()),
        "List" => Some("[]".into()),
        _ if s.starts_with('(') || matches!(s, "[]" | ":" | "->") => Some(s.into()),
        _ => s.strip_prefix("Tuple")?.parse().ok().map(tuple_text),
    }
}
/// The size of the tuple that this is the constructor of.
fn tuple(s: &str) -> Option<usize> {
    if s == "()" {
        return Some(0);
    }
    let inner = s.strip_prefix('(')?.strip_suffix(')')?;
    (!inner.is_empty() && inner.bytes().all(|b| b == b',')).then_some(inner.len() + 1)
}

fn replace(t: &mut T, sub: &[(String, T)]) {
    match t {
        T::Var(v) => {
            if let Some((_, x)) = sub.iter().find(|s| s.0 == *v) {
                *t = x.clone();
            }
        }
        T::App(f, a) => {
            replace(f, sub);
            replace(a, sub);
        }
        _ => {}
    }
}
fn occurs(v: &str, t: &T, s: &[(String, T)]) -> bool {
    match t {
        T::Var(w) => w == v || s.iter().find(|x| x.0 == *w).is_some_and(|x| occurs(v, &x.1, s)),
        T::App(f, a) => occurs(v, f, s) || occurs(v, a, s),
        _ => false,
    }
}
fn unify(a: &T, b: &T, s: &mut Vec<(String, T)>) -> bool {
    let known = |t: &T, s: &[(String, T)]| match t {
        T::Var(v) => s.iter().find(|x| x.0 == *v).map(|x| x.1.clone()),
        _ => None,
    };
    if let Some(a) = known(a, s) {
        return unify(&a, b, s);
    }
    if let Some(b) = known(b, s) {
        return unify(a, &b, s);
    }
    match (a, b) {
        _ if a == b => true,
        (T::Var(v), t) | (t, T::Var(v)) => {
            if occurs(v, t, s) {
                return false;
            }
            s.push((v.clone(), t.clone()));
            true
        }
        (T::App(f, x), T::App(g, y)) => unify(f, g, s) && unify(x, y, s),
        _ => false,
    }
}
