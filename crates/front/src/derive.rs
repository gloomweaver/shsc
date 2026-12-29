//! `deriving` clauses, turned into Haskell source for ordinary instances. The
//! text goes through the normal lexer and parser, so later passes never see a
//! special case. Library names use the qualifier `B'`, which cannot clash with
//! a user's module name and always means `Ghs.Base`.
use std::fmt::Write;
use syntax::ast::*;
use syntax::intern::{Interner, Sym};
use syntax::span::Diag;

pub const BASE_QUAL: &str = "B'";

struct C {
    /// As an expression or pattern head: `Foo` or `(:+:)`.
    head: String,
    /// As shown: `Foo` or `:+:`.
    plain: String,
    n: usize,
    labels: Vec<String>,
    infix: bool,
    prec: u32,
}

fn is_op(s: &str) -> bool {
    !s.starts_with(|c: char| c.is_alphabetic() || c == '_')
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
}

/// Instances for every deriving clause of the module. Newtype-derived classes
/// become `instance {- newtype -}` heads without a body, which the renamer
/// recognises by the marker method `newtype'deriving`.
pub fn instances(a: &Ast, names: &Interner) -> Result<String, Box<Diag>> {
    let mut out = String::new();
    let mut standalone: Vec<(Strategy, TypeId, DataDecl)> = Vec::new();
    for d in &a.decls {
        match a[*d] {
            Decl::Data(i) => {
                let data = a.data[i as usize];
                for c in a.raw(data.deriv).to_vec().chunks(2) {
                    emit(&mut out, a, names, &data, c[0], TypeId(c[1]), None)?;
                }
            }
            Decl::Deriving(s, t) => {
                let head = match a[t] {
                    Type::Qual(_, h) => h,
                    _ => t,
                };
                let data = subject(a, head).and_then(|n| {
                    a.decls.iter().find_map(|d| match a[*d] {
                        Decl::Data(i) if a.data[i as usize].name == n => Some(a.data[i as usize]),
                        _ => None,
                    })
                });
                match data {
                    Some(d) => standalone.push((s, t, d)),
                    None => {
                        let m = "standalone deriving needs a data type from the same module";
                        return Err(Box::new(Diag::new(a.type_span(t), m)));
                    }
                }
            }
            _ => {}
        }
    }
    for (s, t, d) in standalone {
        let (ctx, head) = match a[t] {
            Type::Qual(c, h) => (a.list(c).map(|t| ty(a, names, t)).collect(), h),
            _ => (vec![], t),
        };
        let Type::App(cls, args) = a[head] else { unreachable!() };
        let arg = a.list(args).last().unwrap();
        let ctx = format!("({}) => ", ctx.join(", "));
        emit(&mut out, a, names, &d, s as u32, cls, Some((ctx, ty(a, names, arg))))?;
    }
    Ok(out)
}

/// Data type that a standalone deriving head is about.
fn subject(a: &Ast, head: TypeId) -> Option<Sym> {
    let Type::App(_, args) = a[head] else { return None };
    let mut t = a.list(args).last()?;
    loop {
        match a[t] {
            Type::App(f, _) => t = f,
            Type::Con(n) => return Some(n.n),
            _ => return None,
        }
    }
}

fn ty(a: &Ast, names: &Interner, t: TypeId) -> String {
    let go = |t| ty(a, names, t);
    let many = |l: List<TypeId>, sep: &str| a.list(l).map(go).collect::<Vec<_>>().join(sep);
    match a[t] {
        Type::Var(s) => names.str(s).to_string(),
        Type::Con(n) if n.q == Sym(0) => paren_op(names.str(n.n)),
        Type::Con(n) => format!("{}.{}", names.str(n.q), names.str(n.n)),
        Type::App(f, l) => format!("({} {})", go(f), many(l, " ")),
        Type::Fun(x, y) => format!("({} -> {})", go(x), go(y)),
        Type::List(x) => format!("[{}]", go(x)),
        Type::Tuple(l) => format!("({})", many(l, ", ")),
        Type::ListCon => "[]".into(),
        Type::FunCon => "(->)".into(),
        Type::TupleCon(n) => format!("({})", ",".repeat(n.saturating_sub(1) as usize)),
        Type::Kinded(t, _) | Type::Bang(t) => go(t),
        Type::Forall(vs, t) => format!("(forall {}. {})", many(vs, " "), go(t)),
        Type::Qual(c, t) => format!("(({}) => {})", many(c, ", "), go(t)),
        Type::Equal(x, y) => format!("({} ~ {})", go(x), go(y)),
        Type::Star => "*".into(),
    }
}

fn emit(
    out: &mut String,
    a: &Ast,
    names: &Interner,
    d: &DataDecl,
    strategy: u32,
    class: TypeId,
    head: Option<(String, String)>,
) -> Result<(), Box<Diag>> {
    let Type::Con(cn) = a[class] else {
        return Err(Box::new(Diag::new(a.type_span(class), "cannot derive this class")));
    };
    let cname = names.str(cn.n);
    let cons: Vec<C> = a
        .list(d.cons)
        .map(|c| {
            let c = a[c];
            let plain = names.str(c.name).to_string();
            let prec = a.decls.iter().find_map(|d| match a[*d] {
                Decl::Fixity(_, p, ops) if a.list(ops).any(|o| o == c.name) => Some(p),
                _ => None,
            });
            C {
                head: paren_op(&plain),
                n: c.args.len as usize,
                labels: a.list(c.labels).map(|l| names.str(l).to_string()).collect(),
                infix: c.infix,
                prec: prec.unwrap_or(9),
                plain,
            }
        })
        .collect();
    let tyvars: Vec<String> = a.list(d.vars).map(|v| ty(a, names, v)).collect();
    let functor = matches!(cname, "Functor" | "Foldable" | "Traversable");
    let shown = if functor && !tyvars.is_empty() { &tyvars[..tyvars.len() - 1] } else { &tyvars[..] };
    let t = format!("({} {})", paren_op(names.str(d.name)), shown.join(" "));
    let (ctx, t) = head.unwrap_or_else(|| (String::new(), t));
    let class_text = ty(a, names, class);
    let stock = strategy != Strategy::Newtype as u32;
    let _ = writeln!(out, "instance {ctx}{class_text} {t} where {{");
    match cname {
        "Eq" if stock => eq(out, &cons),
        "Ord" if stock => ord(out, &cons),
        "Show" if stock => show(out, &cons),
        "Read" if stock => read(out, &cons),
        "Enum" if stock && cons.iter().all(|c| c.n == 0) => enum_(out, &cons),
        "Bounded" if stock => bounded(out, &cons),
        "Ix" if stock => ix(out, &cons),
        _ if d.newtype && strategy != Strategy::Anyclass as u32 && !functor => {
            let _ = writeln!(out, "newtype'deriving = ()");
        }
        _ if strategy == Strategy::Anyclass as u32 => {}
        _ => {
            let m = format!("deriving `{cname}' is not supported yet");
            return Err(Box::new(Diag::new(a.type_span(class), m)));
        }
    }
    out.push_str("}\n");
    Ok(())
}

fn eq(o: &mut String, cons: &[C]) {
    let mut o2 = String::new();
    let mut nullary = 0;
    for c in cons {
        if c.n == 0 {
            nullary += 1;
            continue;
        }
        let e: Vec<String> = (0..c.n).map(|i| format!("(a{i} B'.== b{i})")).collect();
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
        let mut e = format!("B'.compare a{0} b{0}", c.n - 1);
        for i in (0..c.n - 1).rev() {
            e = format!("B'.thenCmp (B'.compare a{i} b{i}) ({e})");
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
                let _ = writeln!(o, "; {} {op} {} = a0 B'.{op} b0", c.pat("a"), c.pat("b"));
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
                    format!("B'.showString {:?} B'.. B'.showsPrec 0 a{i}", format!("{l} = "))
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
                "B'.showsPrec {p} a0 B'.. B'.showString {:?} B'.. B'.showsPrec {p} a1",
                format!(" {op} "),
                p = c.prec + 1
            );
        } else {
            let args: Vec<String> = (0..c.n).map(|i| format!("B'.showsPrec 11 a{i}")).collect();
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
