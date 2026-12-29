//! From clang's syntax tree to Haskell.
use crate::json::{Loc, Node};
use crate::types::{decay, parse, Type};
use crate::{CModule, Item, Macro, CONSTANT};
use std::collections::{HashMap, HashSet};
use std::fmt::Write;

/// A struct, union or enum.
struct Tag {
    kind: &'static str,
    /// How C calls it. Empty for an enum without any name.
    c: String,
    hs: String,
    /// Not hidden behind an underscore.
    public: bool,
    fields: Vec<(String, Type, bool)>,
    complete: bool,
    node: usize,
    /// Can Haskell hold a value of it?
    concrete: Option<bool>,
    size: Option<(i128, i128)>,
}

pub struct Gen {
    nodes: Vec<Node>,
    macros: Vec<Macro>,
    prefix: String,
    tags: Vec<Tag>,
    tag_of: HashMap<(bool, String), usize>,
    typedefs: HashMap<String, Type>,
    /// Haskell names of typedefs that are not just the name of a struct.
    alias: HashMap<String, String>,
    sources: HashMap<String, Option<String>>,
}

/// Where a type stands.
#[derive(Clone, Copy, PartialEq)]
enum At {
    Arg,
    Value,
    /// Behind a pointer.
    Inside,
}

/// Names of standard types that say less in Haskell than what they mean.
const PLAIN: [&str; 22] = [
    "size_t", "ssize_t", "ptrdiff_t", "wchar_t", "bool", "int8_t", "int16_t", "int32_t", "int64_t", "uint8_t", "uint16_t",
    "uint32_t", "uint64_t", "intptr_t", "uintptr_t", "intmax_t", "uintmax_t", "va_list", "u_int8_t", "u_int16_t", "u_int32_t", "u_int64_t",
];

fn hidden(n: &str) -> bool {
    n.starts_with('_') || n.is_empty()
}
fn upper(n: &str) -> String {
    let n = n.trim_start_matches('_');
    let mut cs = n.chars();
    match cs.next() {
        Some(c) if c.is_ascii_digit() => format!("T{n}"),
        Some(c) => c.to_ascii_uppercase().to_string() + cs.as_str(),
        None => "T".into(),
    }
}
fn lower(n: &str) -> String {
    let mut cs = n.chars();
    let s = cs.next().map(|c| c.to_ascii_lowercase().to_string() + cs.as_str()).unwrap_or_default();
    let taken = [
        "case", "class", "data", "default", "deriving", "do", "else", "foreign", "if", "import", "in", "infix", "infixl", "infixr", "instance",
        "let", "module", "newtype", "of", "then", "type", "where", "forall", "mdo", "rec", "proc", "pureC",
    ];
    if taken.contains(&s.as_str()) { s + "_" } else { s }
}
fn unique(seen: &mut HashSet<String>, mut n: String) -> String {
    while !seen.insert(n.clone()) {
        n.push('\'');
    }
    n
}
fn atom(t: String) -> String {
    if t.contains(' ') && !t.starts_with(['[', '(']) || t.starts_with('(') && t != "()" && !whole(&t) { format!("({t})") } else { t }
}
/// Is it all in one pair of parentheses?
fn whole(t: &str) -> bool {
    let mut d = 0;
    t.char_indices().all(|(i, c)| {
        d += (c == '(') as i32 - (c == ')') as i32;
        d > 0 || i + 1 == t.len()
    })
}

impl Gen {
    pub fn new(nodes: Vec<Node>, macros: Vec<Macro>, prefix: String) -> Gen {
        let mut g = Gen {
            nodes,
            macros,
            prefix,
            tags: Vec::new(),
            tag_of: HashMap::new(),
            typedefs: HashMap::new(),
            alias: HashMap::new(),
            sources: HashMap::new(),
        };
        g.collect();
        g.name_types();
        g
    }

    fn collect(&mut self) {
        // Structs without a name have the one of the typedef around them.
        let mut names: HashMap<&str, &str> = HashMap::new();
        for (i, n) in self.nodes.iter().enumerate().filter(|n| n.1.kind == "TypedefDecl") {
            if let Some(o) = n.inner.first().filter(|e| !e.owns.is_empty()) {
                names.entry(&o.owns).or_insert(&n.name);
            } else if let Some(p) = i.checked_sub(1).map(|p| &self.nodes[p]).filter(|p| p.name.is_empty() && p.kind != "TypedefDecl") {
                if n.ty.split(' ').next_back() == Some(&n.name) || n.ty.contains("(unnamed") {
                    names.entry(&p.id).or_insert(&n.name);
                }
            }
        }
        for (i, n) in self.nodes.iter().enumerate() {
            let is_enum = match n.kind.as_str() {
                "RecordDecl" => false,
                "EnumDecl" => true,
                _ => continue,
            };
            let kind = if is_enum { "enum" } else if n.tag == "union" { "union" } else { "struct" };
            let (name, c) = match (n.name.is_empty(), names.get(n.id.as_str())) {
                (false, _) => (n.name.clone(), format!("{kind} {}", n.name)),
                (true, Some(t)) => (t.to_string(), t.to_string()),
                (true, None) => (String::new(), String::new()),
            };
            let complete = n.complete || is_enum;
            let key = (is_enum, name.clone());
            let at = match self.tag_of.get(&key).filter(|_| !name.is_empty()) {
                Some(t) if self.tags[*t].complete || !complete => continue,
                Some(t) => *t,
                None => self.tags.len(),
            };
            let fields = n.inner.iter().filter(|f| f.kind == "FieldDecl");
            let t = Tag {
                kind,
                c,
                hs: String::new(),
                public: false,
                fields: fields.map(|f| (f.name.clone(), parse(&f.ty), f.bitfield)).collect(),
                complete,
                node: i,
                concrete: (is_enum || !complete || kind == "union").then_some(false),
                size: None,
            };
            if at == self.tags.len() {
                self.tags.push(t);
                self.tag_of.insert(key, at);
            } else {
                self.tags[at] = t;
            }
        }
        for n in self.nodes.iter().filter(|n| n.kind == "TypedefDecl") {
            let t = match parse(&n.ty) {
                // Named after itself, or without a name in newer versions of clang.
                Type::Named(m) if m == n.name => self.own_tag(&n.name),
                Type::Other(_) if n.ty.contains("(unnamed") => self.own_tag(&n.name),
                t => t,
            };
            self.typedefs.insert(n.name.clone(), t);
        }
    }
    fn own_tag(&self, name: &str) -> Type {
        for is_enum in [false, true] {
            if let Some(t) = self.tag_of.get(&(is_enum, name.to_string())) {
                return Type::Tag(self.tags[*t].kind, name.into());
            }
        }
        Type::Other(name.into())
    }

    fn name_types(&mut self) {
        let mut seen = HashSet::new();
        // A tag that is hidden or missing gets the name of a typedef.
        let mut better: HashMap<usize, String> = HashMap::new();
        for n in self.nodes.iter().filter(|n| n.kind == "TypedefDecl" && !hidden(&n.name)) {
            if let Some(Type::Tag(k, t)) = self.typedefs.get(&n.name) {
                if let Some(i) = self.tag_of.get(&(*k == "enum", t.clone())) {
                    if hidden(t) || upper(t) == upper(&n.name) {
                        better.entry(*i).or_insert(n.name.clone());
                    }
                }
            }
        }
        let mut by_c: Vec<(String, usize)> = self.tag_of.iter().map(|(k, i)| (k.1.clone(), *i)).collect();
        by_c.sort_by_key(|k| (hidden(&k.0) && !better.contains_key(&k.1), k.1));
        for (c, i) in by_c {
            if c.is_empty() {
                continue;
            }
            let n = better.get(&i).unwrap_or(&c);
            self.tags[i].public = !hidden(n);
            self.tags[i].hs = unique(&mut seen, upper(n));
        }
        for n in self.nodes.iter().filter(|n| n.kind == "TypedefDecl" && !hidden(&n.name)) {
            if PLAIN.contains(&n.name.as_str()) || self.alias.contains_key(&n.name) {
                continue;
            }
            if let Some(i) = self.tag(&self.typedefs[&n.name]) {
                if self.tags[i].hs.trim_end_matches('\'') == upper(&n.name) {
                    continue;
                }
            }
            let hs = unique(&mut seen, upper(&n.name));
            self.alias.insert(n.name.clone(), hs);
        }
    }

    // ----- types -----

    fn tag(&self, t: &Type) -> Option<usize> {
        let Type::Tag(k, n) = t else { return None };
        self.tag_of.get(&(*k == "enum", n.clone())).copied()
    }
    /// Without typedefs around it.
    fn resolve(&self, t: &Type) -> Type {
        let mut t = t.clone();
        for _ in 0..100 {
            let Type::Named(n) = &t else { break };
            t = match self.typedefs.get(n) {
                Some(t) => t.clone(),
                None => Type::Other(n.clone()),
            };
        }
        t
    }
    fn concrete(&mut self, i: usize) -> bool {
        if let Some(c) = self.tags[i].concrete {
            return c;
        }
        self.tags[i].concrete = Some(false);
        let fields = self.tags[i].fields.clone();
        let ok = !fields.is_empty() && fields.iter().all(|(n, t, bits)| !bits && !n.is_empty() && self.holds(t));
        self.tags[i].concrete = Some(ok);
        ok
    }
    fn holds(&mut self, t: &Type) -> bool {
        match self.resolve(t) {
            Type::Bool | Type::Num(_) | Type::Ptr(..) => true,
            Type::Array(t, Some(_)) => match self.resolve(&t) {
                Type::Bool => false,
                Type::Array(t, Some(_)) => !matches!(self.resolve(&t), Type::Bool | Type::Array(..)) && self.holds(&t),
                t => self.holds(&t),
            },
            t => self.tag(&t).is_some_and(|i| self.tags[i].kind == "enum" || self.concrete(i)),
        }
    }
    /// The struct that a value of this type is.
    fn record(&mut self, t: &Type) -> Option<usize> {
        let r = self.resolve(t);
        self.tag(&r).filter(|i| self.tags[*i].kind != "enum")
    }
    fn is_string(&self, t: &Type) -> bool {
        matches!(self.resolve(t), Type::Ptr(p, true) if self.resolve(&p) == Type::Num("CChar"))
    }

    /// In Haskell, or what stands in the way.
    fn hs(&mut self, t: &Type, at: At, vars: &mut u32) -> Result<String, String> {
        let r = self.resolve(t);
        if let Type::Named(n) = t {
            let alias = self.alias.get(n).cloned();
            if let (Some(a), false) = (alias, matches!(r, Type::Bool | Type::Void | Type::Other(_) | Type::Array(..))) {
                // It must have a meaning itself.
                let target = self.typedefs[n].clone();
                self.hs(&target, At::Inside, &mut 0)?;
                if self.record(t).is_none_or(|i| at == At::Inside || self.concrete(i)) {
                    return Ok(a);
                }
            }
        }
        Ok(match r {
            Type::Void => "()".into(),
            Type::Bool if at == At::Inside => "H.CBool".into(),
            Type::Bool => "H.Bool".into(),
            Type::Num(n) => format!("H.{n}"),
            Type::Ptr(p, _) => match self.resolve(&p) {
                Type::Void if at == At::Arg => {
                    *vars += 1;
                    format!("H.Ptr {}", (b'a' + (*vars as u8 - 1) % 26) as char)
                }
                // Still a pointer to pass on if it takes something strange.
                Type::Fun(..) => format!("H.FunPtr {}", atom(self.hs(&p, At::Inside, vars).unwrap_or("()".into()))),
                Type::Array(e, _) => format!("H.Ptr {}", atom(self.hs(&e, At::Inside, vars)?)),
                Type::Other(_) => "H.Ptr ()".into(),
                // Only ever mentioned.
                t @ Type::Tag(..) if self.tag(&t).is_none() => "H.Ptr ()".into(),
                _ => format!("H.Ptr {}", atom(self.hs(&p, At::Inside, vars)?)),
            },
            Type::Array(e, _) => format!("[{}]", self.hs(&e, At::Value, vars)?),
            Type::Fun(r, args, _) => {
                let mut s = String::new();
                for a in args {
                    let a = self.hs(&decay(a), At::Value, vars)?;
                    write!(s, "{} -> ", if a.contains("->") { atom(a) } else { a }).unwrap();
                }
                format!("{s}H.IO {}", atom(self.hs(&r, At::Value, vars)?))
            }
            Type::Tag(k, n) => {
                let i = self.tag(&Type::Tag(k, n.clone())).ok_or_else(|| format!("clang does not say what `{k} {n}' is"))?;
                if at != At::Inside && k != "enum" && !self.concrete(i) {
                    return Err(format!("`{k} {n}' cannot be passed by value"));
                }
                self.tags[i].public = true;
                self.tags[i].hs.clone()
            }
            Type::Named(n) | Type::Other(n) => return Err(format!("there is no Haskell type for `{n}'")),
        })
    }
    /// May a function with this type be called back by C?
    fn callback(&mut self, t: &Type) -> bool {
        let Type::Fun(r, args, more) = self.resolve(t) else { return false };
        let mut ok = |t: &Type| !matches!(self.resolve(t), Type::Other(_) | Type::Fun(..)) && self.record(t).is_none();
        !more && ok(&r) && args.iter().all(|a| ok(&decay(a.clone())))
    }

    // ----- asking clang for values -----

    /// C code in which enums called `shsc_...` have the values that are needed:
    /// `t` is the sort of a macro, `v` its value; `s`, `a` and `o` are for structs.
    pub fn probe(&mut self, include: &str) -> String {
        let all: Vec<usize> = (0..self.tags.len()).filter(|i| self.tags[*i].kind != "enum" && self.tags[*i].complete && !self.tags[*i].c.is_empty()).collect();
        let mut s = include.to_string();
        let mut structs = String::new();
        for i in all {
            let concrete = self.concrete(i);
            let t = &self.tags[i];
            write!(s, "enum : long long {{ shsc_s_{i} = sizeof({0}), shsc_a_{i} = _Alignof({0}) }};\n", t.c).unwrap();
            if concrete {
                for (j, f) in t.fields.iter().enumerate() {
                    writeln!(s, "enum : long long {{ shsc_o_{i}_{j} = __builtin_offsetof({}, {}) }};", t.c, f.0).unwrap();
                }
                write!(structs, "{}: {}, ", t.c, 100 + i).unwrap();
            }
        }
        let declared: HashSet<&str> = self.nodes.iter().filter(|n| matches!(n.kind.as_str(), "FunctionDecl" | "VarDecl")).map(|n| n.name.as_str()).collect();
        self.macros.retain(|m| !declared.contains(m.name.as_str()));
        let ints = "char: 1, signed char: 1, unsigned char: 1, short: 1, unsigned short: 1, int: 1, unsigned: 1, long: 1, unsigned long: 2, long long: 1, unsigned long long: 2, _Bool: 1";
        for (i, m) in self.macros.iter().enumerate() {
            let structs = if m.body.contains('{') { structs.as_str() } else { "" };
            let n = &m.name;
            writeln!(s, "enum {{ shsc_t_{i} = _Generic(({n}), {ints}, float: 3, double: 3, char *: 4, const char *: 4, {structs}default: 9 - 4 * (__builtin_classify_type({n}) == 5)) }};").unwrap();
            writeln!(s, "enum : long long {{ shsc_v_{i} = (long long)({n}) }};").unwrap();
            writeln!(s, "enum {{ shsc_c_{i} = 1 / __builtin_constant_p({n}) }};").unwrap();
        }
        s
    }

    // ----- text -----

    /// The declaration as it is written, with a comment behind it.
    fn source(&mut self, from: &Loc, to: &Loc) -> Option<String> {
        if from.file != to.file || from.offset > to.offset {
            return None;
        }
        let text = self.sources.entry(from.file.to_string()).or_insert_with(|| {
            let b = std::fs::read(&*from.file).ok()?;
            String::from_utf8(b).ok()
        });
        let text = text.as_ref()?;
        let end = to.offset + to.len;
        let s = text.get(from.offset..end)?;
        let mut s = if s.starts_with("typedef struct") || s.contains('{') { s.to_string() } else { s.split_whitespace().collect::<Vec<_>>().join(" ") };
        if s.lines().count() > 40 {
            s = s.lines().take(40).collect::<Vec<_>>().join("\n") + "\n...";
        }
        let rest = text[end..].lines().next().unwrap_or("").trim_start_matches(';').trim();
        if rest.starts_with("//") || rest.starts_with("/*") && rest.ends_with("*/") {
            write!(s, ";  {rest}").unwrap();
        }
        Some(s)
    }

    pub fn module(&mut self, values: &HashMap<String, i128>, m: &mut CModule) {
        let mut seen: HashSet<String> = HashSet::new();
        let mut exports: Vec<String> = vec!["H.pureC".into()];
        let mut body = String::new();
        let nodes = std::mem::take(&mut self.nodes);
        let item = |g: &mut Gen, m: &mut CModule, name: &str, is_type: bool, n: &Node, other: String| {
            let decl = g.source(&n.begin, &n.end).unwrap_or(other);
            m.items.push(Item { name: name.into(), is_type, symbol: String::new(), file: n.loc.file.to_string(), line: n.loc.line, col: n.loc.col, decl });
        };
        for i in 0..self.tags.len() {
            let get = |k: &str| values.get(&format!("shsc_{k}_{i}")).copied();
            self.tags[i].size = get("s").zip(get("a"));
            if self.tags[i].size.is_none() {
                self.tags[i].concrete = Some(false);
            }
        }

        // What a C file keeps to itself.
        let own = m.files.first().filter(|_| crate::is_source(&m.header)).cloned();
        let private = |n: &Node| n.storage == "static" && own.as_ref().is_some_and(|f| std::path::Path::new(&*n.loc.file) == f);
        // Functions, those whose name needs no change first.
        let mut functions: Vec<&Node> = nodes.iter().filter(|n| n.kind == "FunctionDecl" && !hidden(&n.name) && !n.implicit && !private(n)).collect();
        functions.sort_by_key(|n| lower(&n.name) != n.name);
        let mut done = HashSet::new();
        let mut callbacks: Vec<(String, Type, &Node)> = Vec::new();
        for n in functions {
            if !done.insert(&n.name) {
                continue;
            }
            let name = lower(&n.name);
            match self.function(n, &name, &mut m.shim) {
                Ok(text) => {
                    let name = unique(&mut seen, name.clone());
                    // Two C names that only differ in the case of the first letter.
                    let text = if name == lower(&n.name) { text } else { self.function(n, &name, &mut String::new()).unwrap() };
                    body.push_str(&text);
                    exports.push(name.clone());
                    item(self, m, &name, false, n, format!("{}: {}", n.name, n.ty));
                    if !n.inline && n.storage != "static" {
                        m.items.last_mut().unwrap().symbol = n.name.clone();
                    }
                }
                Err(e) => m.skipped.push((n.name.clone(), e)),
            }
            let Type::Fun(_, args, _) = parse(&n.ty) else { continue };
            let ps = n.inner.iter().filter(|p| p.kind == "ParmVarDecl");
            for (j, (a, p)) in args.into_iter().zip(ps).enumerate() {
                if let Type::Ptr(f, _) = &a {
                    if matches!(**f, Type::Fun(..)) {
                        let p = if p.name.is_empty() { format!("arg{}", j + 1) } else { p.name.clone() };
                        callbacks.push((format!("mk{}_{p}", upper(&n.name)), (**f).clone(), n));
                    }
                }
            }
        }
        for n in nodes.iter().filter(|n| n.kind == "VarDecl" && (n.storage == "extern" || own.is_some() && !private(n)) && !hidden(&n.name)) {
            if !done.insert(&n.name) {
                continue;
            }
            let t = parse(&n.ty);
            let t = if let Type::Array(e, _) = self.resolve(&t) { *e } else { t };
            if let Ok(t) = self.hs(&t, At::Inside, &mut 0) {
                let name = unique(&mut seen, lower(&n.name));
                writeln!(body, "foreign import ccall \"&{}\" {name} :: H.Ptr {}", n.name, atom(t)).unwrap();
                exports.push(name.clone());
                item(self, m, &name, false, n, format!("{} {}", n.ty, n.name));
            }
        }

        // Other names for types.
        for n in nodes.iter().filter(|n| n.kind == "TypedefDecl") {
            let Some(hs) = self.alias.get(&n.name).cloned() else { continue };
            if m.items.iter().any(|i| i.is_type && i.name == hs) {
                continue;
            }
            let t = self.typedefs[&n.name].clone();
            let r = self.resolve(&t);
            let Ok(is) = self.hs(&t, At::Inside, &mut 0) else { continue };
            if matches!(r, Type::Bool | Type::Void | Type::Array(..)) {
                continue;
            }
            writeln!(body, "type {hs} = {is}").unwrap();
            exports.push(hs.clone());
            item(self, m, &hs, true, n, format!("typedef {} {}", n.ty, n.name));
            let f = match r {
                Type::Ptr(f, _) if matches!(self.resolve(&f), Type::Fun(..)) => *f,
                f @ Type::Fun(..) => f,
                _ => continue,
            };
            callbacks.push((format!("mk{hs}"), f, n));
        }
        for (name, f, n) in callbacks {
            let Ok(t) = self.hs(&f, At::Inside, &mut 0) else { continue };
            if self.callback(&f) {
                let name = unique(&mut seen, name);
                let t = atom(t);
                writeln!(body, "foreign import ccall \"wrapper\" {name} :: {t} -> H.IO (H.FunPtr {t})").unwrap();
                exports.push(name.clone());
                item(self, m, &name, false, n, n.ty.clone());
            }
        }

        // Structs mention others, so go on until there are no new ones.
        let mut made = vec![false; self.tags.len()];
        let mut constants: Vec<(String, i128, &Node)> = Vec::new();
        while let Some(i) = (0..self.tags.len()).find(|i| !made[*i] && (self.tags[*i].public || self.tags[*i].kind == "enum")) {
            made[i] = true;
            let n = &nodes[self.tags[i].node];
            let hs = self.tags[i].hs.clone();
            if self.tags[i].kind == "enum" {
                let (mut next, mut small, mut big) = (0, 0, 0);
                for c in n.inner.iter().filter(|c| c.kind == "EnumConstantDecl") {
                    let v = c.inner.iter().find_map(crate::find_value).unwrap_or(next);
                    next = v + 1;
                    (small, big) = (small.min(v), big.max(v));
                    if !hidden(&c.name) {
                        constants.push((c.name.clone(), v, c));
                    }
                }
                if hs.is_empty() {
                    continue;
                }
                let t = match parse(&n.fixed) {
                    Type::Num(t) => t,
                    _ if small >= 0 && big < 1 << 32 => "CUInt",
                    _ if small >= -(1 << 31) && big < 1 << 31 => "CInt",
                    _ if small >= 0 => "Word",
                    _ => "Int",
                };
                writeln!(body, "type {hs} = H.{t}").unwrap();
                exports.push(hs.clone());
                item(self, m, &hs, true, n, self.tags[i].c.clone());
                continue;
            }
            let data = self.data(i, values, &mut seen, m, n);
            body.push_str(&data);
            exports.push(format!("{hs}(..)"));
            item(self, m, &hs, true, n, self.tags[i].c.clone());
            if self.tags[i].concrete == Some(true) {
                item(self, m, &hs, false, n, self.tags[i].c.clone());
            }
        }

        // Constants. Constructors of structs have the first right to a name.
        let mut taken: HashSet<String> = self.tags.iter().filter(|t| t.concrete == Some(true)).map(|t| t.hs.clone()).collect();
        let mut name = |c: &str| {
            if c.starts_with(|c: char| c.is_ascii_uppercase()) { format!("{CONSTANT}{}", unique(&mut taken, c.into())) } else { unique(&mut seen, lower(c)) }
        };
        let mut known = HashSet::new();
        let number = |body: &mut String, n: &str, v: i128| {
            let v = if v < 0 { format!("({v})") } else { v.to_string() };
            writeln!(body, "{n} :: H.Num a => a\n{n} = {v}").unwrap();
        };
        for (c, v, n) in constants {
            if known.insert(c.clone()) {
                let hs = name(&c);
                number(&mut body, &hs, v);
                exports.push(hs.clone());
                m.items.push(Item { name: hs.trim_start_matches(CONSTANT).into(), is_type: false, symbol: String::new(), file: n.loc.file.to_string(), line: n.loc.line, col: n.loc.col, decl: format!("{c} = {v}") });
            }
        }
        let macros = std::mem::take(&mut self.macros);
        for (i, d) in macros.iter().enumerate() {
            let get = |k: &str| values.get(&format!("shsc_{k}_{i}")).copied();
            let Some(sort) = get("t") else { continue };
            if known.contains(&d.name) {
                continue;
            }
            let (c, p) = (&d.name, &self.prefix);
            let hs;
            match sort {
                1 | 2 => {
                    let Some(v) = get("v") else { continue };
                    hs = name(c);
                    number(&mut body, &hs, if sort == 2 { v as i64 as u64 as i128 } else { v });
                }
                // Special addresses such as `((destructor)-1)`.
                5 => {
                    let Some(v) = get("v") else { continue };
                    hs = name(c);
                    writeln!(body, "{hs} :: H.Address p => p\n{hs} = H.address ({v})").unwrap();
                }
                3 | 4 if get("c").is_some() => {
                    hs = name(c);
                    let (t, raw, get, ct) = match sort {
                        3 => ("H.Fractional a => a", "H.Double", "H.realToFrac", "double"),
                        _ => ("H.String", "H.Ptr H.CChar", "H.text", "const char *"),
                    };
                    writeln!(body, "foreign import ccall \"{p}{c}\" c'{c} :: {raw}\n{hs} :: {t}\n{hs} = {get} c'{c}").unwrap();
                    writeln!(m.shim, "{ct} {p}{c}(void) {{ return {c}; }}").unwrap();
                }
                100.. => {
                    hs = name(c);
                    let t = &self.tags[sort as usize - 100];
                    writeln!(body, "foreign import ccall \"{p}{c}\" c'{c} :: H.Ptr {0} -> H.IO ()\n{hs} :: {0}\n{hs} = H.pureC (H.result c'{c})", t.hs).unwrap();
                    writeln!(m.shim, "void {p}{c}({} *r) {{ *r = {c}; }}", t.c).unwrap();
                }
                _ => continue,
            }
            known.insert(c.clone());
            exports.push(hs.clone());
            m.items.push(Item { name: hs.trim_start_matches(CONSTANT).into(), is_type: false, symbol: String::new(), file: d.file.clone(), line: d.line, col: 9, decl: format!("#define {c} {}", d.body) });
        }
        m.text = format!(
            "{{-# LANGUAGE NoImplicitPrelude #-}}\nmodule C_ ({}) where\nimport qualified Shsc.C as H\n{body}",
            exports.join(", ")
        );
    }

    fn data(&mut self, i: usize, values: &HashMap<String, i128>, seen: &mut HashSet<String>, m: &mut CModule, n: &Node) -> String {
        let hs = self.tags[i].hs.clone();
        let Some((size, align)) = self.tags[i].size else { return format!("data {hs}\n") };
        let head = format!("instance H.Storable {hs} where\n  sizeOf _ = {size}\n  alignment _ = {align}\n");
        if !self.concrete(i) {
            return format!("data {hs}\n{head}  peek _ = H.noValue \"{hs}\"\n  poke _ _ = H.noValue \"{hs}\"\n");
        }
        let fields = self.tags[i].fields.clone();
        let nodes: Vec<&Node> = n.inner.iter().filter(|f| f.kind == "FieldDecl").collect();
        let (mut fs, mut peek, mut poke, mut vars) = (Vec::new(), String::new(), Vec::new(), String::new());
        for (j, (f, t, _)) in fields.iter().enumerate() {
            let at = values.get(&format!("shsc_o_{i}_{j}")).copied().unwrap_or(0);
            let name = unique(seen, format!("{}_{f}", lower(&hs)));
            let ty = self.hs(t, At::Value, &mut 0).unwrap_or("()".into());
            fs.push(format!("{name} :: {ty}"));
            let (get, put, arg) = match self.resolve(t) {
                Type::Bool => ("H.peekBool", "H.pokeBool", String::new()),
                Type::Array(t, k) => match self.resolve(&t) {
                    Type::Array(_, m) => ("H.peekRows", "H.pokeRows", format!(" {} {}", k.unwrap_or(0), m.unwrap_or(0))),
                    _ => ("H.peekMany", "H.pokeMany", format!(" {}", k.unwrap_or(0))),
                },
                _ => ("H.peekByteOff", "H.pokeByteOff", String::new()),
            };
            write!(peek, "{get}{arg} p {at} H.>>= \\a{j} -> ").unwrap();
            poke.push(format!("{put}{arg} p {at} a{j}"));
            write!(vars, " a{j}").unwrap();
            let l = &nodes[j].loc;
            m.items.push(Item { name, is_type: false, symbol: String::new(), file: l.file.to_string(), line: l.line, col: l.col, decl: format!("{}: {}", self.tags[i].c, declare(&nodes[j].ty, f)) });
        }
        format!(
            "data {hs} = {hs} {{ {} }} deriving (H.Eq, H.Show)\n{head}  peek p = {peek}H.return ({hs}{vars})\n  poke p ({hs}{vars}) = {}\n",
            fs.join(", "),
            poke.join(" H.>> ")
        )
    }

    fn function(&mut self, n: &Node, name: &str, shim: &mut String) -> Result<String, String> {
        let Type::Fun(ret, args, more) = parse(&n.ty) else {
            return Err(format!("its type `{}' has something that Haskell cannot pass", n.ty));
        };
        let mut vars = 0;
        let (mut wraps, mut ctx) = (Vec::new(), Vec::new());
        let (mut raws, mut types) = (Vec::new(), Vec::new());
        let (mut c_params, mut c_args) = (Vec::new(), Vec::new());
        let written: Vec<&str> = n.inner.iter().filter(|p| p.kind == "ParmVarDecl").map(|p| p.ty.as_str()).collect();
        let mut by_value = false;
        for (i, a) in args.into_iter().map(decay).enumerate() {
            let k = i + 1;
            // clang writes the type of a parameter after decay.
            let c = written.get(i).copied().unwrap_or("int");
            let t = self.hs(&a, At::Arg, &mut vars)?;
            if self.is_string(&a) {
                ctx.push(format!("H.CStr s{k}"));
                wraps.push(format!("H.withCStr a{k} (\\a{k} -> "));
                raws.push("H.Ptr H.CChar".to_string());
                types.push(format!("s{k}"));
            } else if self.record(&a).is_some() {
                by_value = true;
                wraps.push(format!("H.with a{k} (\\a{k} -> "));
                raws.push(format!("H.Ptr {}", atom(t.clone())));
                types.push(t);
                c_params.push(format!("__typeof__({c}) *a{k}"));
                c_args.push(format!("*a{k}"));
                continue;
            } else {
                raws.push(t.clone());
                types.push(t);
            }
            c_params.push(format!("__typeof__({c}) a{k}"));
            c_args.push(format!("a{k}"));
        }
        let r = self.hs(&ret, At::Value, &mut vars)?;
        let r = atom(r);
        let struct_result = self.record(&ret).is_some();
        let direct = !(more || by_value || struct_result || n.inline || n.storage == "static");
        let entity = if direct { n.name.clone() } else { format!("{}{}", self.prefix, n.name) };
        let sig = |l: &[String], r: &str| l.iter().map(|a| format!("{a} -> ")).collect::<String>() + r;
        if !direct {
            // The type in front of the parameters, which may hold nested ones.
            let call = format!("{}({})", n.name, c_args.join(", "));
            let rt = format!("__typeof__({})", result_text(&n.ty));
            let head = |l: &[String]| if l.is_empty() { "void".into() } else { l.join(", ") };
            if struct_result {
                c_params.insert(0, format!("{rt} *r"));
                writeln!(shim, "void {entity}({}) {{ *r = {call}; }}", head(&c_params)).unwrap();
            } else if *ret == Type::Void {
                writeln!(shim, "void {entity}({}) {{ {call}; }}", head(&c_params)).unwrap();
            } else {
                writeln!(shim, "{rt} {entity}({}) {{ return {call}; }}", head(&c_params)).unwrap();
            }
        }
        if wraps.is_empty() && !struct_result {
            return Ok(format!("foreign import ccall \"{entity}\" {name} :: {}\n", sig(&raws, &format!("H.IO {r}"))));
        }
        let ps: String = (1..=types.len()).map(|k| format!(" a{k}")).collect();
        let raw = format!("c'{}", n.name);
        let mut call = format!("{raw}{}{ps}", if struct_result { " r" } else { "" });
        for w in wraps.iter().rev() {
            call = format!("{w}{call})");
        }
        if struct_result {
            raws.insert(0, format!("H.Ptr {r}"));
            call = format!("H.result (\\r -> {call})");
        }
        let raw_result = if struct_result { "H.IO ()".to_string() } else { format!("H.IO {r}") };
        let ctx = match &ctx[..] {
            [] => String::new(),
            [c] => format!("{c} => "),
            l => format!("({}) => ", l.join(", ")),
        };
        Ok(format!(
            "foreign import ccall \"{entity}\" {raw} :: {}\n{name} :: {ctx}{}\n{name}{ps} = {call}\n",
            sig(&raws, &raw_result),
            sig(&types, &format!("H.IO {r}"))
        ))
    }
}

/// The type of a function without its parameters, `int (char)` or `void (*(int))(char)`.
fn result_text(t: &str) -> String {
    // The parameters are the first group behind the innermost `(*`, or the first one.
    let b = t.as_bytes();
    let mut i = t.find('(').unwrap_or(t.len());
    while t[i..].starts_with("(*") {
        match t[i + 1..].find('(') {
            Some(n) => i += 1 + n,
            None => return t.to_string(),
        }
    }
    let mut depth = 0;
    let mut end = i;
    while end < b.len() {
        depth += (b[end] == b'(') as i32 - (b[end] == b')') as i32;
        end += 1;
        if depth == 0 {
            break;
        }
    }
    format!("{}{}", &t[..i], &t[end..])
}

/// `int[4]` and `x` make `int x[4]`.
fn declare(t: &str, name: &str) -> String {
    if let Some(i) = t.find("(*)") {
        return format!("{}{name}{}", &t[..i + 2], &t[i + 2..]);
    }
    let i = t.find('[').unwrap_or(t.len());
    let (a, b) = t.split_at(i);
    format!("{a}{}{name}{b}", if a.ends_with('*') { "" } else { " " })
}
