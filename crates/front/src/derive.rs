//! `deriving` clauses, turned into Haskell source for ordinary instances. The
//! text goes through the normal lexer and parser, so later passes never see a
//! special case. Library names use the qualifier `B'`, which cannot clash with
//! a user's module name and always means `Shsc.Base`.
use std::fmt::Write;
use syntax::span::Span;
use syntax::ast::*;
use syntax::intern::{Interner, Sym};
use syntax::span::Diag;

pub const BASE_QUAL: &str = "B'";
/// The modules that `Generic`, `Data` and `Lift` need, with their qualifiers.
pub const QUALS: [(&str, &str); 6] =
    [(crate::splice::QUAL, crate::splice::RUN), ("T'", "Data.Typeable"), ("G'", "GHC.Generics"), ("D'", "Data.Data"), ("L'", "Language.Haskell.TH.Syntax"), ("A'", "Control.Arrow")];

struct C {
    /// As an expression or pattern head: `Foo` or `(:+:)`.
    head: String,
    /// As shown: `Foo` or `:+:`.
    plain: String,
    n: usize,
    labels: Vec<String>,
    infix: bool,
    prec: u32,
    assoc: Assoc,
    /// For fields without a box: what makes a box around them, and how `show` ends.
    boxes: Vec<Option<(&'static str, &'static str)>>,
}

fn is_op(s: &str) -> bool {
    !s.starts_with(|c: char| c.is_alphabetic() || c == '_')
}
/// How to show a field of a primitive type: the constructor of the boxed one, and what
/// stands behind the number. The type can have another name from the same module.
fn unboxed(a: &Ast, names: &Interner, t: TypeId) -> Option<(&'static str, &'static str)> {
    match a[t] {
        Type::Bang(t) => unboxed(a, names, t),
        Type::Con(n) => match names.str(n.n) {
            "Int#" => Some(("B'.I#", "#")),
            "Char#" => Some(("B'.C#", "#")),
            "Word#" => Some(("B'.W#", "##")),
            "Double#" => Some(("B'.D#", "##")),
            "Float#" => Some(("B'.F#", "#")),
            "Addr#" => Some(("B'.addrWord#", "")),
            _ => a.decls.iter().find_map(|d| match a[*d] {
                Decl::TypeSyn(s, vs, t) if s == n.n && vs.len == 0 && !matches!(a[t], Type::Con(m) if m.n == s) => Some(t),
                _ => None,
            }).and_then(|t| unboxed(a, names, t)),
        },
        _ => None,
    }
}
fn paren_op(s: &str) -> String {
    if is_op(s) { format!("({s})") } else { s.to_string() }
}
fn vars(p: &str, n: usize) -> Vec<String> {
    (0..n).map(|i| format!("{p}{i}")).collect()
}
impl C {
    fn pat(&self, p: &str) -> String {
        format!("({} {})", self.head, vars(p, self.n).join(" "))
    }
    /// Field `i` as something that classes know.
    fn field(&self, p: &str, i: usize) -> String {
        self.boxes[i].map_or(format!("{p}{i}"), |b| format!("({} {p}{i})", b.0))
    }
    fn shown(&self, prec: u32, i: usize) -> String {
        let end = self.boxes[i].map_or(String::new(), |b| format!(" B'.. B'.showString {:?}", b.1));
        // `F -3#` has no parentheses.
        let prec = if self.boxes[i].is_some() { 0 } else { prec };
        format!("B'.showsPrec {prec} {}{end}", self.field("a", i))
    }
}

/// Finds what a name stands for in a module, if it is a type synonym: the module that has
/// it, its parameters and the type.
pub type Synonyms<'a> = &'a dyn Fn(&'a Ast, Name) -> Option<(&'a Ast, List<TypeId>, TypeId)>;

/// Whether the class is one that the compiler writes instances for.
fn stock(a: &Ast, names: &Interner, head: TypeId) -> bool {
    let Type::App(c, _) = a[head] else { return false };
    let Type::Con(c) = a[c] else { return false };
    matches!(names.str(c.n), "Eq" | "Ord" | "Show" | "Read" | "Enum" | "Bounded" | "Ix" | "Data" | "Generic" | "Generic1" | "Lift" | "Functor" | "Foldable" | "Traversable")
}

/// Instances for every deriving clause of the module. Newtype-derived classes
/// become `instance {- newtype -}` heads without a body, which the renamer
/// recognises by the marker method `newtype'deriving`.
/// Also says where each instance starts in the text and where it was asked for.
/// `other` finds a data type of another module.
pub fn instances<'a>(a: &'a Ast, names: &Interner, other: impl Fn(Name, TypeId) -> Option<(&'a Ast, DataDecl)>, syn: Synonyms<'a>) -> Result<(String, Vec<(u32, Span)>), Box<Diag>> {
    let mut out = String::new();
    let mut from = Vec::new();
    let mut standalone: Vec<((Strategy, u32), TypeId, (Sym, &'a Ast, DataDecl))> = Vec::new();
    // Instances of data families may be in class instances.
    let inner = a.inst.iter().flat_map(|i| a.list(i.decls)).filter(|d| matches!(a[*d], Decl::DataInst(_)));
    let all: Vec<DeclId> = a.decls.iter().copied().chain(inner).collect();
    for d in &all {
        match a[*d] {
            Decl::Data(i) | Decl::DataInst(i) => {
                let data = a.data[i as usize];
                for c in a.raw(data.deriv).to_vec().chunks(3) {
                    from.push((out.len() as u32, a.type_span(TypeId(c[1]))));
                    emit(&mut out, a, names, (Sym(0), a, &data), (c[0], c[2]), TypeId(c[1]), None, syn)?;
                }
            }
            Decl::Deriving(s, t, v) => {
                let head = match a[t] {
                    Type::Qual(_, h) => h,
                    _ => t,
                };
                if let Type::App(c, _) = a[head] {
                    if matches!(a[c], Type::Con(c) if names.str(c.n) == "Typeable") {
                        continue;
                    }
                }
                let data = subject(a, head).and_then(|Name { q, n }| {
                    let own = all.iter().find_map(|d| match a[*d] {
                        Decl::Data(i) if a.data[i as usize].name == n => Some(a.data[i as usize]),
                        Decl::DataInst(i) if a.data[i as usize].name == n && same_args(a, names, head, a, &a.data[i as usize]) => {
                            Some(a.data[i as usize])
                        }
                        _ => None,
                    });
                    own.map(|d| (q, a, d)).or_else(|| other(Name { q, n }, head).map(|(b, d)| (q, b, d)))
                });
                match data {
                    Some(d) => standalone.push(((s, v), t, d)),
                    // Without a strategy of its own this is an instance without a body, which
                    // any type can have, also `()` and pairs.
                    None if s == Strategy::Anyclass || a.exts.iter().any(|e| names.str(*e) == "DeriveAnyClass") && !stock(a, names, head) => {
                        let ctx = match a[t] {
                            Type::Qual(c, _) => a.list(c).map(|t| ty(a, names, t)).collect::<Vec<_>>().join(", "),
                            _ => String::new(),
                        };
                        let Type::App(c, l) = a[head] else { continue };
                        let args: Vec<String> = a.list(l).map(|t| ty(a, names, t)).collect();
                        from.push((out.len() as u32, a.type_span(head)));
                        let _ = writeln!(out, "instance ({ctx}) => {} {} where {{\n}}", ty(a, names, c), args.join(" "));
                    }
                    None => {
                        let m = "standalone deriving needs a data type or newtype";
                        return Err(Box::new(Diag::new(a.type_span(t), m)));
                    }
                }
            }
            _ => {}
        }
    }
    for (s, t, d) in standalone {
        let (ctx, head) = match a[t] {
            Type::Qual(c, h) => (a.list(c).map(|t| ty_kinds(a, names, t)).collect(), h),
            _ => (vec![], t),
        };
        let Type::App(cls, args) = a[head] else { unreachable!() };
        let arg = a.list(args).last().unwrap();
        let ctx = format!("({}) => ", ctx.join(", "));
        let given = match a[about(a, head).unwrap_or(arg)] {
            Type::App(_, l) => a.list(l).map(|t| ty(a, names, t)).collect(),
            Type::Ops(l) if l.len == 3 => a.list(l).step_by(2).map(|t| ty(a, names, t)).collect(),
            _ => vec![],
        };
        let args: Vec<TypeId> = a.list(args).collect();
        let class = args[..args.len() - 1].iter().map(|t| ty(a, names, *t)).collect::<Vec<_>>().join(" ");
        from.push((out.len() as u32, a.type_span(head)));
        emit(&mut out, a, names, (d.0, d.1, &d.2), (s.0 as u32, s.1), cls, Some((ctx, class, ty_kinds(a, names, arg), given)), syn)?;
    }
    Ok((out, from))
}

/// Whether a standalone deriving head is about this instance of a family.
/// Whether a deriving declaration in `a` is about this instance of a data family in `b`.
pub fn same_args(a: &Ast, names: &Interner, head: TypeId, b: &Ast, d: &DataDecl) -> bool {
    let Type::App(_, args) = a[head] else { return false };
    let Type::App(_, args) = a[a.list(args).last().unwrap()] else { return true };
    a.list(args).zip(b.list(d.vars)).all(|(x, y)| matches!(a[x], Type::Var(_)) || ty(a, names, x) == ty(b, names, y))
}

/// Data type that a standalone deriving head is about.
/// What a deriving declaration is about, with the module's own synonyms like
/// `type Blocks = Many Block` replaced.
fn about(a: &Ast, head: TypeId) -> Option<TypeId> {
    let Type::App(_, args) = a[head] else { return None };
    let mut t = a.list(args).last()?;
    for _ in 0..20 {
        let Type::Con(Name { q: Sym(0), n }) = a[t] else { break };
        let Some(to) = a.decls.iter().find_map(|d| match a[*d] {
            Decl::TypeSyn(s, vars, to) if s == n && vars.is_empty() => Some(to),
            _ => None,
        }) else {
            break;
        };
        t = to;
    }
    Some(t)
}
fn subject(a: &Ast, head: TypeId) -> Option<Name> {
    let mut t = about(a, head)?;
    loop {
        match a[t] {
            Type::App(f, _) => t = f,
            // `a :~: b`
            Type::Ops(l) if l.len == 3 => t = a.list(l).nth(1)?,
            Type::Con(n) => return Some(n),
            _ => return None,
        }
    }
}

fn ty(a: &Ast, names: &Interner, t: TypeId) -> String {
    ty_in(a, names, t, &[], false)
}
/// With the kinds that are written in it.
fn ty_kinds(a: &Ast, names: &Interner, t: TypeId) -> String {
    ty_in(a, names, t, &[], true)
}
/// With other types for some variables.
fn ty_in(a: &Ast, names: &Interner, t: TypeId, s: &[(Sym, String)], kinds: bool) -> String {
    let go = |t| ty_in(a, names, t, s, kinds);
    let many = |l: List<TypeId>, sep: &str| a.list(l).map(go).collect::<Vec<_>>().join(sep);
    match a[t] {
        Type::Var(v) => s.iter().find(|x| x.0 == v).map_or_else(|| names.str(v).to_string(), |x| x.1.clone()),
        Type::Con(n) if n.q == Sym(0) => paren_op(names.str(n.n)),
        Type::Con(n) => format!("{}.{}", names.str(n.q), names.str(n.n)),
        Type::App(f, l) => format!("({} {})", go(f), many(l, " ")),
        Type::Fun(x, y) => format!("({} -> {})", go(x), go(y)),
        Type::List(x) => format!("[{}]", go(x)),
        Type::Tuple(l) => format!("({})", many(l, ", ")),
        Type::ListCon => "[]".into(),
        Type::FunCon => "(->)".into(),
        Type::TupleCon(n) => format!("({})", ",".repeat(n.saturating_sub(1) as usize)),
        Type::Kinded(t, k) if kinds => format!("({} :: {})", go(t), go(k)),
        Type::Kinded(t, _) | Type::Bang(t) => go(t),
        Type::Forall(vs, t) => format!("(forall {}. {})", many(vs, " "), go(t)),
        Type::Qual(c, t) => format!("(({}) => {})", many(c, ", "), go(t)),
        Type::Equal(x, y) => format!("({} ~ {})", go(x), go(y)),
        Type::Star => "*".into(),
        // The renamer resolves the operators; the text keeps their order.
        Type::Ops(l) => format!(
            "({})",
            a.list(l)
                .enumerate()
                .map(|(i, t)| match a[t] {
                    _ if i % 2 == 0 => go(t),
                    Type::Con(n) | Type::Promoted(n) => {
                        let tick = if matches!(a[t], Type::Promoted(_)) { "'" } else { "" };
                        let q = if n.q == Sym(0) { String::new() } else { format!("{}.", names.str(n.q)) };
                        let n = names.str(n.n);
                        if is_op(n) { format!("{tick}{q}{n}") } else { format!("{tick}`{q}{n}`") }
                    }
                    _ => format!("`{}`", go(t)),
                })
                .collect::<Vec<_>>()
                .join(" ")
        ),
        Type::Promoted(n) if n.q == Sym(0) => format!("'{}", paren_op(names.str(n.n))),
        Type::Promoted(n) => format!("'{}.{}", names.str(n.q), names.str(n.n)),
        Type::PromotedList(l) => format!("'[ {} ]", many(l, ", ")),
        Type::PromotedTuple(l) => format!("'( {} )", many(l, ", ")),
        Type::Unboxed(l) => format!("(# {} #)", many(l, ", ")),
        Type::Sum(l) => format!("(# {} #)", many(l, " | ")),
        Type::Lit(l) => syntax::dump::lit_text(&a.lits[l.0 as usize], names),
        Type::Wild | Type::Splice(_) => "_".into(),
    }
}

#[allow(clippy::too_many_arguments)]
fn emit<'a>(
    out: &mut String,
    a: &Ast,
    names: &Interner,
    // The data type, the module it is from and how that is written here.
    (qual, b, d): (Sym, &'a Ast, &DataDecl),
    (strategy, via): (u32, u32),
    class: TypeId,
    head: Option<(String, String, String, Vec<String>)>,
    syn: Synonyms<'a>,
) -> Result<(), Box<Diag>> {
    // `C t` of a class with several parameters.
    let head_con = if let Type::App(f, _) = a[class] { f } else { class };
    let Type::Con(cn) = a[head_con] else {
        return Err(Box::new(Diag::new(a.type_span(class), "cannot derive this class")));
    };
    let cname = names.str(cn.n);
    if cname == "Typeable" {
        // Every type has it.
        return Ok(());
    }
    let cons: Vec<C> = b
        .list(d.cons)
        .map(|c| {
            let c = b[c];
            let plain = names.str(c.name).to_string();
            let prec = b.decls.iter().find_map(|d| match b[*d] {
                Decl::Fixity(a, p, ops) if b.list(ops).any(|o| o == c.name) => Some((a, p)),
                _ => None,
            });
            C {
                head: if qual == Sym(0) { paren_op(&plain) } else { paren_op(&format!("{}.{plain}", names.str(qual))) },
                n: c.args.len as usize,
                labels: b.list(c.labels).map(|l| names.str(l).to_string()).collect(),
                infix: c.infix,
                prec: prec.map_or(9, |p| p.1),
                assoc: prec.map_or(Assoc::Left, |p| p.0),
                boxes: b.list(c.args).map(|t| unboxed(b, names, t)).collect(),
                plain,
            }
        })
        .collect();
    let mut tyvars: Vec<String> = b.list(d.vars).map(|v| ty(b, names, v)).collect();
    let functor = matches!(cname, "Functor" | "Foldable" | "Traversable");
    // Without kinds, classes over type constructors are known by name.
    let higher = functor
        || matches!(cname, "Applicative" | "Alternative" | "Generic1")
        || cname.starts_with("Monad");
    tyvars.extend((0..d.more).map(|i| format!("k'{i}")));
    let shown = if higher && !tyvars.is_empty() { &tyvars[..tyvars.len() - 1] } else { &tyvars[..] };
    let t = format!("({} {})", paren_op(names.str(d.name)), shown.join(" "));
    let (ctx, more, t, given) = head.unwrap_or_else(|| (String::new(), String::new(), t, vec![]));
    let sub: Vec<(Sym, String)> = b
        .list(d.vars)
        .zip(given)
        .filter_map(|(v, t)| match b[v] {
            Type::Var(v) => Some((v, t)),
            Type::Kinded(v, _) => match b[v] {
                Type::Var(v) => Some((v, t)),
                _ => None,
            },
            _ => None,
        })
        .collect();
    let class_text = if more.is_empty() { ty(a, names, class) } else { ty(a, names, class) + " " + &more };
    let anyclass = a.exts.iter().any(|e| names.str(*e) == "DeriveAnyClass");
    let module = match (names.str(b.name), names.str(d.name)) {
        ("", _) => "Main",
        // Where GHC has the types of our base module.
        ("Shsc.Base", "Bool" | "Ordering") => "GHC.Types",
        ("Shsc.Base", "Maybe") => "GHC.Internal.Maybe",
        ("Shsc.Base", "Either") => "GHC.Internal.Data.Either",
        ("Shsc.Base", _) => "GHC.Internal.Base",
        (m, _) => m,
    };
    let standalone = !ctx.is_empty();
    let start = out.len();
    let stock = strategy != Strategy::Newtype as u32 && via == NONE;
    let _ = writeln!(out, "instance {ctx}{class_text} {t} where {{");
    match cname {
        "Eq" if stock => eq(out, &cons),
        "Ord" if stock => ord(out, &cons),
        "Show" if stock => show(out, &cons),
        "Read" if stock => read(out, &cons),
        "Enum" if stock && cons.iter().all(|c| c.n == 0) => enum_(out, &cons),
        "Bounded" if stock => bounded(out, &cons),
        "Ix" if stock => ix(out, &cons),
        "Functor" | "Foldable" | "Traversable" if stock => {
            let v = b.list(d.vars).last().map(|v| match b[v] {
                Type::Kinded(v, _) => b[v],
                v => v,
            });
            let v = match v {
                Some(Type::Var(v)) if d.more == 0 => v,
                _ if d.more > 0 => Sym(0),
                _ => {
                    let m = format!("cannot derive `{cname}' for a type without parameters");
                    return Err(Box::new(Diag::new(a.type_span(class), m)));
                }
            };
            // Each constructor with a result type has its own name for the parameter.
            let own = b.list(d.cons).map(|c| match b[c].result {
                NONE => v,
                r => match b[TypeId(r)] {
                    Type::App(_, l) => b.list(l).last().and_then(|t| if let Type::Var(v) = b[t] { Some(v) } else { None }).unwrap_or(v),
                    _ => v,
                },
            });
            let own = own.collect();
            let fields: Vec<Vec<TypeId>> = b.list(d.cons).map(|c| b.list(b[c].args).collect()).collect();
            let mut w = Walk { a: b, syn, v, own, next: 0, frames: vec![], at: 0 };
            let bad = match cname {
                "Functor" => w.functor(out, &cons, &fields),
                "Foldable" => w.foldable(out, &cons, &fields),
                _ => w.traversable(out, &cons, &fields),
            }
            .is_none();
            if bad {
                let m = format!("cannot derive `{cname}': the last type parameter is used in a function's argument");
                return Err(Box::new(Diag::new(a.type_span(class), m)));
            }
        }
        "Generic" | "Generic1" if stock => {
            let v = b.list(d.vars).last().filter(|_| cname == "Generic1").map(|v| match b[v] {
                Type::Kinded(v, _) => b[v],
                v => v,
            });
            let v = match (cname, v) {
                ("Generic", _) => None,
                (_, Some(Type::Var(v))) => Some(v),
                _ => return Err(Box::new(Diag::new(a.type_span(class), "cannot derive `Generic1' for a type without parameters"))),
            };
            let mut functors = Vec::new();
            if generic(out, b, names, d, &cons, module, &t, v, &sub, &mut functors, syn).is_none() {
                return Err(Box::new(Diag::new(a.type_span(class), format!("cannot derive `{cname}' for this type"))));
            }
            if !standalone {
                // Fields need no instances, but `:.:` needs functors.
                functors.sort();
                functors.dedup();
                out.insert_str(start + "instance ".len(), &format!("({}) => ", functors.join(", ")));
            }
        }
        "Lift" if stock => {
            let fields: Vec<Vec<TypeId>> = b.list(d.cons).map(|c| b.list(b[c].args).collect()).collect();
            lift(out, b, names, &cons, &fields);
        }
        "Data" if stock => data(out, b, names, d, &cons, module, &sub),
        _ if via != NONE => {
            let _ = writeln!(out, "newtype'deriving = () :: {}", ty(a, names, TypeId(via)));
        }
        _ if d.newtype && strategy != Strategy::Anyclass as u32 && !(anyclass && strategy != Strategy::Newtype as u32) => {
            let _ = writeln!(out, "newtype'deriving = ()");
        }
        _ if strategy == Strategy::Anyclass as u32 || anyclass => {}
        _ => {
            let m = format!("deriving `{cname}' is not supported yet");
            return Err(Box::new(Diag::new(a.type_span(class), m)));
        }
    }
    out.push_str("}\n");
    Ok(())
}

/// Code that follows the structure of field types to the last parameter.
struct Walk<'a> {
    /// The module that the types at hand are from.
    a: &'a Ast,
    syn: Synonyms<'a>,
    v: Sym,
    own: Vec<Sym>,
    next: u32,
    /// Type synonyms that the walk is in: what their parameters are, and the place where
    /// that was said, with its module.
    frames: Vec<(Vec<(Sym, TypeId)>, usize, &'a Ast)>,
    at: usize,
}
impl Walk<'_> {
    /// What a type synonym with its arguments stands for, or a parameter of one. The caller
    /// goes back to the old place.
    fn step(&mut self, t: TypeId) -> Option<TypeId> {
        let from = self.a;
        let (n, args): (Name, Vec<TypeId>) = match from[t] {
            Type::Var(v) if self.at > 0 => {
                let (l, outer, a) = &self.frames[self.at - 1];
                let t = l.iter().find(|x| x.0 == v)?.1;
                self.at = *outer;
                self.a = a;
                return Some(t);
            }
            Type::App(f, l) => match from[f] {
                Type::Con(n) => (n, from.list(l).collect()),
                _ => return None,
            },
            _ => return None,
        };
        let (a, vars, to) = (self.syn)(from, n).filter(|s| s.1.len as usize == args.len())?;
        let vars = a.list(vars).map(|v| match a[v] {
            Type::Var(v) => v,
            Type::Kinded(v, _) => if let Type::Var(v) = a[v] { v } else { Sym(0) },
            _ => Sym(0),
        });
        self.frames.push((vars.zip(args).collect(), self.at, from));
        self.at = self.frames.len();
        self.a = a;
        Some(to)
    }
    /// `f` in what `t` stands for.
    fn through<T>(&mut self, t: TypeId, f: impl FnOnce(&mut Self, TypeId) -> T) -> Option<T> {
        let old = (self.at, self.frames.len(), self.a);
        let u = self.step(t)?;
        let r = f(self, u);
        self.frames.truncate(old.1);
        (self.at, self.a) = (old.0, old.2);
        Some(r)
    }
    fn fresh(&mut self) -> String {
        self.next += 1;
        format!("x'{}", self.next)
    }
    fn has(&mut self, t: TypeId) -> bool {
        if let Some(r) = self.through(t, |w, t| w.has(t)) {
            return r;
        }
        let a = self.a;
        match a[t] {
            Type::Var(s) => self.at == 0 && s == self.v,
            Type::App(f, l) => self.has(f) || a.list(l).any(|t| self.has(t)),
            Type::Fun(x, y) => self.has(x) || self.has(y),
            Type::List(x) | Type::Kinded(x, _) | Type::Bang(x) | Type::Forall(_, x) | Type::Qual(_, x) => self.has(x),
            Type::Tuple(l) | Type::Ops(l) | Type::Unboxed(l) | Type::Sum(l) | Type::PromotedList(l) | Type::PromotedTuple(l) => {
                a.list(l).any(|t| self.has(t))
            }
            _ => false,
        }
    }
    /// `e :: t` with `f` applied to every part of the parameter's type;
    /// with `contra`, the other way round.
    fn map(&mut self, t: TypeId, e: &str, contra: bool) -> Option<String> {
        if !self.has(t) {
            return Some(e.to_string());
        }
        if let Some(r) = self.through(t, |w, t| w.map(t, e, contra)) {
            return r;
        }
        let a = self.a;
        Some(match a[t] {
            Type::Var(_) if contra => return None,
            Type::Var(_) => format!("(f {e})"),
            Type::Fun(x, y) => {
                let v = self.fresh();
                let arg = self.map(x, &v, !contra)?;
                let r = self.map(y, &format!("({e} {arg})"), contra)?;
                format!("(\\{v} -> {r})")
            }
            Type::Tuple(l) | Type::Unboxed(l) => {
                let ts: Vec<TypeId> = a.list(l).collect();
                let vs: Vec<String> = ts.iter().map(|_| self.fresh()).collect();
                let mut rs = Vec::new();
                for (t, v) in ts.iter().zip(&vs) {
                    rs.push(self.map(*t, v, contra)?);
                }
                let (l, r) = if matches!(a[t], Type::Unboxed(_)) { ("(#", "#)") } else { ("(", ")") };
                format!("(case {e} of {{ {l} {} {r} -> {l} {} {r} }})", vs.join(", "), rs.join(", "))
            }
            Type::Kinded(x, _) | Type::Bang(x) | Type::Forall(_, x) | Type::Qual(_, x) => self.map(x, e, contra)?,
            _ => {
                let x = self.inner(t)?;
                let v = self.fresh();
                let r = self.map(x, &v, contra)?;
                format!("(B'.fmap (\\{v} -> {r}) {e})")
            }
        })
    }
    /// Last argument of a type application, the only one with the parameter.
    fn inner(&mut self, t: TypeId) -> Option<TypeId> {
        match self.a[t] {
            Type::List(x) => Some(x),
            Type::App(f, l) => {
                let l: Vec<TypeId> = self.a.list(l).collect();
                let (x, rest) = l.split_last()?;
                (!self.has(f) && !rest.iter().any(|t| self.has(*t))).then_some(*x)
            }
            _ => None,
        }
    }
    fn fold(&mut self, t: TypeId, e: &str, z: &str) -> Option<String> {
        if !self.has(t) {
            return Some(z.to_string());
        }
        if let Some(r) = self.through(t, |w, t| w.fold(t, e, z)) {
            return r;
        }
        Some(match self.a[t] {
            Type::Var(_) => format!("(f {e} {z})"),
            Type::Tuple(l) | Type::Unboxed(l) => {
                let ts: Vec<TypeId> = self.a.list(l).collect();
                let vs: Vec<String> = ts.iter().map(|_| self.fresh()).collect();
                let mut r = z.to_string();
                for (t, v) in ts.iter().zip(&vs).rev() {
                    r = self.fold(*t, v, &r)?;
                }
                let (a, b) = if matches!(self.a[t], Type::Unboxed(_)) { ("(#", "#)") } else { ("(", ")") };
                format!("(case {e} of {{ {a} {} {b} -> {r} }})", vs.join(", "))
            }
            Type::Kinded(x, _) | Type::Bang(x) => self.fold(x, e, z)?,
            _ => {
                let x = self.inner(t)?;
                let (v, w) = (self.fresh(), self.fresh());
                let r = self.fold(x, &v, &w)?;
                format!("(B'.foldr (\\{v} {w} -> {r}) {z} {e})")
            }
        })
    }
    fn traverse(&mut self, t: TypeId, e: &str) -> Option<String> {
        if let Some(r) = self.through(t, |w, t| w.traverse(t, e)) {
            return r;
        }
        Some(match self.a[t] {
            Type::Var(_) => format!("(f {e})"),
            Type::Tuple(l) => {
                let ts: Vec<TypeId> = self.a.list(l).collect();
                let vs: Vec<String> = ts.iter().map(|_| self.fresh()).collect();
                let r = self.build(&format!("({})", ",".repeat(ts.len() - 1)), &ts, &vs)?;
                format!("(case {e} of {{ ({}) -> {r} }})", vs.join(", "))
            }
            Type::Kinded(x, _) | Type::Bang(x) => self.traverse(x, e)?,
            _ => {
                let x = self.inner(t)?;
                let v = self.fresh();
                let r = self.traverse(x, &v)?;
                format!("(B'.traverse (\\{v} -> {r}) {e})")
            }
        })
    }
    /// `con` applied to `vs`, running the effects of those with the parameter.
    fn build(&mut self, con: &str, ts: &[TypeId], vs: &[String]) -> Option<String> {
        let (mut ps, mut args, mut runs) = (Vec::new(), Vec::new(), Vec::new());
        for (t, v) in ts.iter().zip(vs) {
            if self.has(*t) {
                let p = self.fresh();
                runs.push(self.traverse(*t, v)?);
                args.push(p.clone());
                ps.push(p);
            } else {
                args.push(v.clone());
            }
        }
        let made = format!("({con} {})", args.join(" "));
        let f = format!("(\\{} -> {made})", ps.join(" "));
        Some(match runs.len() {
            0 => format!("(B'.pure {made})"),
            1 => format!("(B'.fmap {f} {})", runs[0]),
            _ => {
                let first = format!("(B'.liftA2 {f} {} {})", runs[0], runs[1]);
                runs[2..].iter().fold(first, |r, x| format!("({r} B'.<*> {x})"))
            }
        })
    }
    fn functor(&mut self, o: &mut String, cons: &[C], fields: &[Vec<TypeId>]) -> Option<()> {
        if cons.is_empty() {
            let _ = writeln!(o, "fmap _ v = B'.seq v (B'.error \"Void fmap\")");
        }
        for (k, (c, ts)) in cons.iter().zip(fields).enumerate() {
            self.v = self.own[k];
            let mut r = c.head.clone();
            for (i, t) in ts.iter().enumerate() {
                let _ = write!(r, " {}", self.map(*t, &format!("a{i}"), false)?);
            }
            let _ = writeln!(o, "{}fmap f {} = {r}", if k == 0 { "" } else { "; " }, c.pat("a"));
        }
        Some(())
    }
    fn foldable(&mut self, o: &mut String, cons: &[C], fields: &[Vec<TypeId>]) -> Option<()> {
        if cons.is_empty() {
            let _ = writeln!(o, "foldr _ z _ = z");
        }
        for (k, (c, ts)) in cons.iter().zip(fields).enumerate() {
            self.v = self.own[k];
            let mut r = "z".to_string();
            for (i, t) in ts.iter().enumerate().rev() {
                r = self.fold(*t, &format!("a{i}"), &r)?;
            }
            let _ = writeln!(o, "{}foldr f z {} = {r}", if k == 0 { "" } else { "; " }, c.pat("a"));
        }
        Some(())
    }
    fn traversable(&mut self, o: &mut String, cons: &[C], fields: &[Vec<TypeId>]) -> Option<()> {
        if cons.is_empty() {
            let _ = writeln!(o, "traverse _ v = B'.pure (B'.seq v (B'.error \"Void traverse\"))");
        }
        for (k, (c, ts)) in cons.iter().zip(fields).enumerate() {
            self.v = self.own[k];
            let r = self.build(&c.head, ts, &vars("a", ts.len()))?;
            let _ = writeln!(o, "{}traverse f {} = {r}", if k == 0 { "" } else { "; " }, c.pat("a"));
        }
        Some(())
    }
}

fn eq(o: &mut String, cons: &[C]) {
    let mut o2 = String::new();
    let mut nullary = 0;
    for c in cons {
        if c.n == 0 {
            nullary += 1;
            continue;
        }
        let e: Vec<String> = (0..c.n).map(|i| format!("({} B'.== {})", c.field("a", i), c.field("b", i))).collect();
        let _ = writeln!(o2, "; {} == {} = {}", c.pat("a"), c.pat("b"), e.join(" B'.&& "));
    }
    let _ = write!(o, "{}", o2.strip_prefix("; ").unwrap_or(&o2));
    if o2.is_empty() && cons.len() <= 1 {
        let _ = writeln!(o, "_ == _ = B'.True");
    } else if o2.is_empty() {
        let _ = writeln!(o, "a == b = B'.eqTag a b");
    } else if nullary > 0 {
        let _ = writeln!(o, "; a == b = B'.eqTag a b");
    } else if cons.len() > 1 {
        let _ = writeln!(o, "; _ == _ = B'.False");
    }
}

fn ord(o: &mut String, cons: &[C]) {
    let mut first = true;
    for c in cons.iter().filter(|c| c.n > 0) {
        let cmp = |i: usize| format!("B'.compare {} {}", c.field("a", i), c.field("b", i));
        let mut e = cmp(c.n - 1);
        for i in (0..c.n - 1).rev() {
            e = format!("B'.thenCmp ({}) ({e})", cmp(i));
        }
        let _ = writeln!(o, "{}compare {} {} = {e}", if first { "" } else { "; " }, c.pat("a"), c.pat("b"));
        first = false;
    }
    if cons.len() > 1 || cons.iter().all(|c| c.n == 0) {
        let e = if cons.is_empty() { "B'.EQ" } else { "B'.compareTag a b" };
        let _ = writeln!(o, "{}compare a b = {e}", if first { "" } else { "; " });
    }
    // One-field types: compare the fields directly instead of through `compare`.
    if let [c] = cons {
        if c.n == 1 {
            for op in ["<", "<=", ">", ">="] {
                let _ = writeln!(o, "; {} {op} {} = {} B'.{op} {}", c.pat("a"), c.pat("b"), c.field("a", 0), c.field("b", 0));
            }
        }
    }
    if cons.len() > 1 && cons.iter().all(|c| c.n == 0) {
        for (op, f) in [("<", "ltTag"), ("<=", "leTag"), (">", "gtTag"), (">=", "geTag")] {
            let _ = writeln!(o, "; a {op} b = B'.{f} a b");
        }
    }
}

fn show(o: &mut String, cons: &[C]) {
    if cons.is_empty() {
        let _ = writeln!(o, "showsPrec _ v = B'.seq v (B'.error \"Void showsPrec\")");
    }
    for (k, c) in cons.iter().enumerate() {
        let sep = if k == 0 { "" } else { "; " };
        let name = if is_op(&c.plain) { format!("({})", c.plain) } else { c.plain.clone() };
        if c.n == 0 && c.labels.is_empty() {
            let _ = writeln!(o, "{sep}showsPrec _ {} = B'.showString {name:?}", c.head);
            continue;
        }
        let body;
        let mut limit = 11;
        if !c.labels.is_empty() {
            let fields: Vec<String> = c
                .labels
                .iter()
                .enumerate()
                .map(|(i, l)| {
                    let l = paren_op(l);
                    format!("B'.showString {:?} B'.. {}", format!("{l} = "), c.shown(0, i))
                })
                .collect();
            body = format!(
                "B'.showString {:?} B'.. {} B'.. B'.showChar '}}'",
                format!("{name} {{"),
                fields.join(" B'.. B'.showString \", \" B'.. ")
            );
        } else if c.infix {
            limit = c.prec + 1;
            let op = if is_op(&c.plain) { c.plain.clone() } else { format!("`{}`", c.plain) };
            body = format!(
                "{} B'.. B'.showString {:?} B'.. {}",
                c.shown(c.prec + 1, 0),
                format!(" {op} "),
                c.shown(c.prec + 1, 1)
            );
        } else {
            let args: Vec<String> = (0..c.n).map(|i| c.shown(11, i)).collect();
            body = format!(
                "B'.showString {:?} B'.. {}",
                format!("{name} "),
                args.join(" B'.. B'.showChar ' ' B'.. ")
            );
        }
        let _ = writeln!(o, "{sep}showsPrec d {} = B'.showParen (d B'.>= {limit}) ({body})", c.pat("a"));
    }
}

/// Generators of one constructor's `ReadS` comprehension. `s<n>` is the input
/// left after `n` steps.
#[derive(Default)]
struct Reader {
    quals: Vec<String>,
    n: usize,
}
impl Reader {
    fn token(&mut self, t: &str) {
        self.quals.push(format!("({t:?}, s{}) <- B'.lex s{}", self.n + 1, self.n));
        self.n += 1;
    }
    fn name(&mut self, s: &str) {
        if is_op(s) {
            ["(", s, ")"].into_iter().for_each(|t| self.token(t));
        } else {
            self.token(s);
        }
    }
    fn arg(&mut self, i: usize, prec: u32) {
        self.quals.push(format!("(a{i}, s{}) <- B'.readsPrec {prec} s{}", self.n + 1, self.n));
        self.n += 1;
    }
}

fn read(o: &mut String, cons: &[C]) {
    let mut alts = Vec::new();
    for c in cons {
        let mut r = Reader::default();
        let mut limit = 10;
        if !c.labels.is_empty() {
            limit = 11;
            r.name(&c.plain);
            r.token("{");
            for (i, l) in c.labels.iter().enumerate() {
                if i > 0 {
                    r.token(",");
                }
                r.name(l);
                r.token("=");
                r.arg(i, 0);
            }
            r.token("}");
        } else if c.infix {
            limit = c.prec;
            r.arg(0, c.prec + 1);
            if is_op(&c.plain) {
                r.token(&c.plain);
            } else {
                ["`", &c.plain, "`"].into_iter().for_each(|t| r.token(t));
            }
            r.arg(1, c.prec + 1);
        } else {
            r.name(&c.plain);
            (0..c.n).for_each(|i| r.arg(i, 11));
        }
        // A bare constructor may be parenthesised but never has to be.
        let cond = if c.n == 0 { "B'.False".to_string() } else { format!("(d B'.> {limit})") };
        let e = format!("({} {})", c.head, vars("a", c.n).join(" "));
        let quals = r.quals.join(", ");
        alts.push(format!("B'.readParen {cond} (\\s0 -> [({e}, s{}) | {quals}]) r", r.n));
    }
    let body = if alts.is_empty() { "[]".to_string() } else { alts.join(" B'.++ ") };
    let _ = writeln!(o, "readsPrec d r = {body}");
}

fn enum_(o: &mut String, cons: &[C]) {
    let last = cons.len() as i64 - 1;
    let _ = writeln!(o, "fromEnum a = B'.tagOf a");
    let _ = write!(o, "; toEnum n = case n of {{ ");
    for (i, c) in cons.iter().enumerate() {
        let _ = write!(o, "{i} -> {}; ", c.head);
    }
    let _ = writeln!(o, "_ -> B'.toEnumError n }}");
    let _ = writeln!(o, "; succ a = if B'.tagOf a B'.== {last} then B'.succError else B'.toEnum (B'.tagOf a B'.+ 1)");
    let _ = writeln!(o, "; pred a = if B'.tagOf a B'.== 0 then B'.predError else B'.toEnum (B'.tagOf a B'.- 1)");
    let _ = writeln!(o, "; enumFrom a = B'.map B'.toEnum (B'.enumFromTo (B'.tagOf a) {last})");
    let _ = writeln!(
        o,
        "; enumFromThen a b = B'.map B'.toEnum (B'.enumFromThenTo (B'.tagOf a) (B'.tagOf b) \
         (if B'.tagOf b B'.>= B'.tagOf a then {last} else 0))"
    );
}

fn bounded(o: &mut String, cons: &[C]) {
    let (Some(f), Some(l)) = (cons.first(), cons.last()) else { return };
    if cons.len() == 1 {
        let _ = writeln!(o, "minBound = {} {}", f.head, vec!["B'.minBound"; f.n].join(" "));
        let _ = writeln!(o, "; maxBound = {} {}", f.head, vec!["B'.maxBound"; f.n].join(" "));
    } else {
        let _ = writeln!(o, "minBound = {}; maxBound = {}", f.head, l.head);
    }
}

fn ix(o: &mut String, cons: &[C]) {
    if let [c] = cons {
        if c.n > 0 {
            let tup = |p: &str| {
                let v = vars(p, c.n);
                if c.n == 1 { v[0].clone() } else { format!("({})", v.join(", ")) }
            };
            let (l, u, i) = (c.pat("l"), c.pat("u"), c.pat("i"));
            let rng: Vec<String> =
                (0..c.n).map(|k| format!("i{k} <- B'.range (l{k}, u{k})")).collect();
            let _ = writeln!(o, "range ({l}, {u}) = [{i} | {}]", rng.join(", "));
            let _ = writeln!(o, "; index ({l}, {u}) {i} = B'.index ({}, {}) {}", tup("l"), tup("u"), tup("i"));
            let _ = writeln!(o, "; inRange ({l}, {u}) {i} = B'.inRange ({}, {}) {}", tup("l"), tup("u"), tup("i"));
            return;
        }
    }
    let _ = write!(o, "range (a, b) = B'.map (\\n -> case n of {{ ");
    for (i, c) in cons.iter().enumerate() {
        let _ = write!(o, "{i} -> {}; ", c.head);
    }
    let _ = writeln!(o, "_ -> B'.toEnumError n }}) (B'.enumFromTo (B'.tagOf a) (B'.tagOf b))");
    let _ = writeln!(o, "; index (a, b) c = B'.index (B'.tagOf a, B'.tagOf b) (B'.tagOf c)");
    let _ = writeln!(o, "; inRange (a, b) c = B'.inRange (B'.tagOf a, B'.tagOf b) (B'.tagOf c)");
}

/// Splits like GHC does: the first half has the smaller part.
fn balanced(l: &[String], op: &str) -> String {
    match l {
        [] => unreachable!(),
        [x] => x.clone(),
        _ => {
            let (a, b) = l.split_at(l.len() / 2);
            format!("({} G'.{op} {})", balanced(a, op), balanced(b, op))
        }
    }
}
/// `e` in place `i` of a sum of `n`.
fn inject(i: usize, n: usize, e: &str) -> String {
    if n <= 1 {
        return e.to_string();
    }
    if i < n / 2 { format!("(G'.L1 {})", inject(i, n / 2, e)) } else { format!("(G'.R1 {})", inject(i - n / 2, n - n / 2, e)) }
}

/// How a field is represented: the type, and patterns around a value `_`.
struct Field {
    ty: String,
    from: String,
    to: String,
}

type Subst<'a> = &'a [(Sym, String)];

fn field(w: &mut Walk, names: &Interner, t: TypeId, v: Option<Sym>, x: &str, sub: Subst, functors: &mut Vec<String>) -> Option<Field> {
    let a = w.a;
    let new = |ty: String, con: &str| Field { ty, from: format!("(G'.{con} {x})"), to: x.to_string() };
    if let Type::Kinded(t, _) | Type::Bang(t) = a[t] {
        return field(w, names, t, v, x, sub, functors);
    }
    let shown = ty_in(a, names, t, sub, false);
    if v.is_none() || !w.has(t) {
        let raw = match shown.trim_end_matches('#') {
            _ if !shown.ends_with('#') => None,
            "Int" => Some("UInt"),
            "Word" => Some("UWord"),
            "Char" => Some("UChar"),
            "Double" => Some("UDouble"),
            "Float" => Some("UFloat"),
            "Addr" => Some("UAddr"),
            _ => return None,
        };
        return Some(match raw {
            Some(u) => new(format!("G'.{u}"), u),
            None => new(format!("(G'.Rec0 {shown})"), "K1"),
        });
    }
    if let Type::Var(_) = a[t] {
        return Some(new("G'.Par1".into(), "Par1"));
    }
    // A synonym of this module that has the parameter as one of its arguments.
    if let Type::App(g, l) = a[t] {
        let syn = match a[g] {
            Type::Con(Name { q: Sym(0), n }) => a.decls.iter().find_map(|d| match a[*d] {
                Decl::TypeSyn(s, vars, to) if s == n && vars.len == l.len => Some((vars, to)),
                _ => None,
            }),
            _ => None,
        };
        if let Some((vars, to)) = syn {
            let name = |t: TypeId| match a[t] {
                Type::Var(x) => Some(x),
                Type::Kinded(x, _) => if let Type::Var(x) = a[x] { Some(x) } else { None },
                _ => None,
            };
            let (mut inner, mut more) = (None, vec![]);
            for (x, y) in a.list(vars).zip(a.list(l)) {
                let x = name(x)?;
                if !w.has(y) {
                    more.push((x, ty_in(a, names, y, sub, false)));
                } else if inner.is_some() || name(y) != v {
                    return None;
                } else {
                    inner = Some(x);
                }
            }
            let mut w = Walk { a, syn: w.syn, v: inner?, own: vec![], next: 0, frames: vec![], at: 0 };
            return field(&mut w, names, to, inner, x, &more, functors);
        }
    }
    // The last argument has the parameter.
    let (f, arg) = match a[t] {
        Type::List(y) => ("[]".to_string(), y),
        Type::Fun(p, y) if !w.has(p) => (format!("((->) {})", ty_in(a, names, p, sub, false)), y),
        Type::Tuple(l) => {
            let l: Vec<TypeId> = a.list(l).collect();
            let (y, rest) = l.split_last()?;
            if rest.iter().any(|t| w.has(*t)) {
                return None;
            }
            let rest: Vec<String> = rest.iter().map(|t| ty_in(a, names, *t, sub, false)).collect();
            (format!("(({}) {})", ",".repeat(rest.len()), rest.join(" ")), *y)
        }
        Type::App(g, l) => {
            let y = w.inner(t)?;
            let l: Vec<String> = a.list(l).take(l.len as usize - 1).map(|t| ty_in(a, names, t, sub, false)).collect();
            (format!("({} {})", ty_in(a, names, g, sub, false), l.join(" ")), y)
        }
        _ => return None,
    };
    if matches!(a[arg], Type::Var(_)) {
        return Some(new(format!("(G'.Rec1 {f})"), "Rec1"));
    }
    let inner = field(w, names, arg, v, "y'", sub, functors)?;
    // Only a head with a variable needs an instance from outside.
    if matches!(a[t], Type::App(g, l) if variable(a, g) || a.list(l).take(l.len as usize - 1).any(|t| variable(a, t))) {
        functors.push(format!("B'.Functor {f}"));
    }
    let con = inner.from.trim_start_matches('(').split(' ').next().unwrap().to_string();
    Some(Field {
        ty: format!("({f} G'.:.: {})", inner.ty),
        from: format!("(G'.Comp1 (B'.fmap (\\y' -> {}) {x}))", inner.from),
        to: format!("(B'.fmap (\\({con} y') -> {}) {x})", inner.to),
    })
}

/// `v` is the last parameter for `Generic1`.
#[allow(clippy::too_many_arguments)]
fn generic<'a>(o: &mut String, a: &'a Ast, names: &Interner, d: &DataDecl, cons: &[C], module: &str, t: &str, v: Option<Sym>, sub: Subst, functors: &mut Vec<String>, syn: Synonyms<'a>) -> Option<()> {
    let mut w = Walk { a, syn, v: v.unwrap_or(Sym(0)), own: vec![], next: 0, frames: vec![], at: 0 };
    let one = if v.is_some() { "1" } else { "" };
    let mut sums = Vec::new();
    let (mut from, mut to) = (String::new(), String::new());
    for (i, (c, k)) in cons.iter().zip(a.list(d.cons)).enumerate() {
        let k = a[k];
        let (mut tys, mut fs, mut ps, mut ts) = (vec![], vec![], vec![], vec![]);
        for (j, t) in a.list(k.args).enumerate() {
            let f = field(&mut w, names, t, v, &format!("a{j}"), sub, functors)?;
            let bang = matches!(a[t], Type::Bang(_));
            let (s, dec) = if bang { ("SourceStrict", "DecidedStrict") } else { ("NoSourceStrictness", "DecidedLazy") };
            let name = match c.labels.get(j) {
                Some(l) => format!("(B'.Just {l:?})"),
                None => "B'.Nothing".into(),
            };
            tys.push(format!("(G'.S1 (G'.MetaSel {name} G'.NoSourceUnpackedness G'.{s} G'.{dec}) {})", f.ty));
            fs.push(format!("(G'.M1 {})", f.from));
            let con = f.from.trim_start_matches('(').split(' ').next().unwrap();
            ps.push(format!("(G'.M1 ({con} a{j}))"));
            ts.push(f.to);
        }
        let (prod, e, p) = if tys.is_empty() {
            ("G'.U1".to_string(), "G'.U1".to_string(), "G'.U1".to_string())
        } else {
            (balanced(&tys, ":*:"), balanced(&fs, ":*:"), balanced(&ps, ":*:"))
        };
        let fix = if c.infix {
            let s = match c.assoc {
                Assoc::Left => "Left",
                Assoc::Right => "Right",
                Assoc::None => "Not",
            };
            format!("(G'.InfixI G'.{s}Associative {})", c.prec)
        } else {
            "G'.PrefixI".into()
        };
        let rec = if c.labels.is_empty() { "False" } else { "True" };
        sums.push(format!("(G'.C1 (G'.MetaCons {:?} {fix} B'.{rec}) {prod})", c.plain));
        let _ = write!(from, "{} -> {}; ", c.pat("a"), inject(i, cons.len(), &format!("(G'.M1 {e})")));
        let _ = write!(to, "{} -> {} {}; ", inject(i, cons.len(), &format!("(G'.M1 {p})")), c.head, ts.join(" "));
    }
    let sum = if sums.is_empty() { "G'.V1".to_string() } else { balanced(&sums, ":+:") };
    if cons.is_empty() {
        from.push_str("y' -> B'.seq y' (B'.error \"Void from\")");
        to.push_str("y' -> B'.seq y' (B'.error \"Void to\")");
    }
    let nt = if d.newtype { "True" } else { "False" };
    let package = match module {
        "GHC.Types" => "ghc-prim",
        m if m.starts_with("GHC.Internal.") => "ghc-internal",
        _ => "main",
    };
    let _ = writeln!(o, "type G'.Rep{one} {t} = G'.D1 (G'.MetaData {:?} {module:?} {package:?} B'.{nt}) {sum}", names.str(d.name));
    let _ = writeln!(o, "; from{one} x' = G'.M1 (case x' of {{ {from} }})");
    let _ = writeln!(o, "; to{one} (G'.M1 x') = case x' of {{ {to} }}");
    Some(())
}

/// `lift (C a b) = [| C a b |]`, with literals for unboxed fields.
fn lift(o: &mut String, a: &Ast, names: &Interner, cons: &[C], fields: &[Vec<TypeId>]) {
    if cons.is_empty() {
        let _ = writeln!(o, "lift x' = B'.seq x' (B'.error \"Void lift\")");
    }
    for (i, (c, ts)) in cons.iter().zip(fields).enumerate() {
        let args: Vec<String> = ts
            .iter()
            .zip(vars("a", c.n))
            .map(|(t, x)| {
                let t = if let Type::Bang(t) = a[*t] { t } else { *t };
                let Type::Con(n) = a[t] else { return x };
                let (con, value) = match names.str(n.n) {
                    "Int#" => ("IntPrimL", format!("B'.toInteger (B'.I# {x})")),
                    "Word#" => ("WordPrimL", format!("B'.toInteger (B'.W# {x})")),
                    "Double#" => ("DoublePrimL", format!("B'.toRational (B'.D# {x})")),
                    "Float#" => ("FloatPrimL", format!("B'.toRational (B'.F# {x})")),
                    "Char#" => ("CharPrimL", format!("B'.C# {x}")),
                    _ => return x,
                };
                format!("$(B'.pure (L'.LitE (L'.{con} ({value}))))")
            })
            .collect();
        let sep = if i > 0 { "; " } else { "" };
        let _ = writeln!(o, "{sep}lift {} = [| {} {} |]", c.pat("a"), c.head, args.join(" "));
    }
}

fn data(o: &mut String, a: &Ast, names: &Interner, d: &DataDecl, cons: &[C], module: &str, sub: &[(Sym, String)]) {
    if cons.is_empty() {
        let _ = writeln!(o, "gfoldl _ _ v = B'.seq v (B'.error \"Void gfoldl\")\n; toConstr v = B'.seq v (B'.error \"Void toConstr\")");
    }
    for (i, c) in cons.iter().enumerate() {
        let vs = vars("a", c.n);
        let e = vs.iter().fold(format!("z' {}", c.head), |e, v| format!("k' ({e}) {v}"));
        let _ = writeln!(o, "{}gfoldl k' z' {} = {e}", if i == 0 { "" } else { "; " }, c.pat("a"));
    }
    if let [c] = cons {
        // A newtype has no tag of its own.
        let _ = writeln!(o, "; toConstr x'@{} = D'.indexConstr (D'.dataTypeOf x') 1", c.pat("_a"));
    } else if !cons.is_empty() {
        let _ = writeln!(o, "; toConstr x' = D'.indexConstr (D'.dataTypeOf x') (B'.tagOf x' B'.+ 1)");
    }
    let _ = write!(o, "; gunfold k' z' c' = case D'.constrIndex c' of {{ ");
    for (i, c) in cons.iter().enumerate() {
        let e = (0..c.n).fold(format!("z' {}", c.head), |e, _| format!("k' ({e})"));
        let _ = write!(o, "{} -> {e}; ", i + 1);
    }
    let _ = writeln!(o, "_ -> B'.errorWithoutStackTrace \"Data.Data.gunfold: no such constructor\" }}");
    let list: Vec<String> = cons
        .iter()
        .enumerate()
        .map(|(i, c)| {
            let l: Vec<String> = c.labels.iter().map(|l| format!("{l:?}")).collect();
            format!("D'.mkConstrTag t' {:?} {} [{}] D'.{}", c.plain, i + 1, l.join(", "), if is_op(&c.plain) { "Infix" } else { "Prefix" })
        })
        .collect();
    let _ = writeln!(o, "; dataTypeOf = let t' = D'.mkDataType \"{module}.{}\" [{}] in \\_ -> t'", names.str(d.name), list.join(", "));
    // For a type constructor over types, which is a guess without kinds.
    let vs: Vec<TypeId> = a.list(d.vars).collect();
    let applied = |v: Sym| a.list(d.cons).flat_map(|c| a.list(a[c].args)).any(|t| applies(a, t, v));
    let plain = vs.iter().all(|t| match a[*t] {
        // A literal or a constructor used as a type is not of kind `Type'.
        Type::Var(v) => !applied(v) && !sub.iter().any(|(w, t)| *w == v && t.starts_with(['\'', '"', '0', '1', '2', '3', '4', '5', '6', '7', '8', '9'])),
        Type::Kinded(_, k) => matches!(a[k], Type::Star) || matches!(a[k], Type::Con(n) if names.str(n.n) == "Type"),
        _ => false,
    });
    if plain && (vs.len() == 1 || vs.len() == 2) {
        let _ = writeln!(o, "; dataCast{0} f' = T'.gcast{0} f'", vs.len());
    }
}
/// Whether `v` is applied to something in `t`.
pub fn applies(a: &Ast, t: TypeId, v: Sym) -> bool {
    let any = |l: List<TypeId>| a.list(l).any(|t| applies(a, t, v));
    match a[t] {
        Type::App(f, l) => matches!(a[f], Type::Var(w) if w == v) || any(l),
        Type::Fun(x, y) => applies(a, x, v) || applies(a, y, v),
        Type::List(x) | Type::Kinded(x, _) | Type::Bang(x) | Type::Forall(_, x) | Type::Qual(_, x) => applies(a, x, v),
        Type::Tuple(l) | Type::Ops(l) | Type::Unboxed(l) | Type::Sum(l) => any(l),
        _ => false,
    }
}

/// Whether a type has a variable.
fn variable(a: &Ast, t: TypeId) -> bool {
    match a[t] {
        Type::Var(_) => true,
        Type::App(f, l) => variable(a, f) || a.list(l).any(|t| variable(a, t)),
        Type::Fun(x, y) => variable(a, x) || variable(a, y),
        Type::List(x) | Type::Kinded(x, _) | Type::Bang(x) | Type::Forall(_, x) | Type::Qual(_, x) => variable(a, x),
        Type::Tuple(l) | Type::Ops(l) | Type::Unboxed(l) | Type::Sum(l) => a.list(l).any(|t| variable(a, t)),
        _ => false,
    }
}
