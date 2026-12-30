//! C for clang, for optimized builds. Objects are the same as in `clif`, and so
//! is the runtime.
//!
//! All code has one C type, because `musttail` asks for that: the closure and
//! as many arguments as fit in registers. The rest goes through `hs_more`,
//! which is read before anything else happens.
//!
//! Its calling convention has no registers that functions save for their callers.
//! With those, a register could keep a pointer that its owner no longer needs,
//! like the start of a long lazy list, and the collector would find it on the
//! stack.
//!
//! The collector finds objects through words on the stack that point to or into
//! them. So the address of each object of a group is made opaque (`HIDE`), or
//! clang would compute it from the first one after a call. This is `volatile`, or
//! clang may move it to where the address is used, which is after the call too.
//! Arrays are kept (`KEEP`) until after each access, as addresses of elements may
//! be computed from something that lies outside.
use crate::clif::{header, pap_header, BLACKHOLE, BYTES, CON, FUN, IND, MOST, THUNK, WIDE};
use crate::stg::*;
use mid::core::{AltCon, ConId, Lit, V};
use mid::prim::Op;
use std::collections::{BTreeSet, HashMap, HashSet};
use std::fmt::Write;

/// Words that are passed in registers.
const REGS: usize = 8;

/// Partial applications that lack at least as many arguments as this share their
/// code, which takes the number from the header.
const MANY: u32 = REGS as u32 - 1;
fn pap_name(given: u32, missing: u32) -> String {
    if missing < MANY { format!("hs_pap_{given}_{missing}") } else { format!("hs_pap_{given}_many") }
}

const START: &str = r#"
#if !__has_attribute(preserve_none)
#error shsc needs a newer clang
#endif
#define CC __attribute__((preserve_none))
#pragma GCC visibility push(hidden)
typedef long W;
typedef unsigned long U;
typedef W *P;
#define likely(x) __builtin_expect(!!(x), 1)
#define HIDE(x) __asm__ volatile("" : "+r"(x))
#define KEEP(x) __asm__ volatile("" : : "r"(x))
// No value at all: registers that a call does not use are left as they are.
static inline __attribute__((always_inline)) W any(void) { W x; return x; }
#define ANY any()
#define TAIL __attribute__((musttail)) return
#define KIND(p) (*(unsigned char *)(p))
#define HIGH(p) ((W)((unsigned *)(p))[1])
#define AT(p, i) (((P)(p))[i])
#define CODE(p) ((F *)AT(p, 1))
// Of memory that may not be aligned.
#define A(t) typedef t any_##t __attribute__((aligned(1)))
typedef unsigned short ushort;
A(short); A(ushort); A(int); A(unsigned); A(W); A(float); A(char);
#define COLD __attribute__((cold, noinline))
// Frames have words that nothing is written to. What earlier calls left there
// would keep dead objects alive for as long as a thunk is evaluated, so clear
// the place where its first frames will be. For AArch64 there is `frames.rs`.
#if defined(__x86_64__)
#define FRESH __asm__ volatile("xorps %%xmm0, %%xmm0\n\tmovups %%xmm0, -16(%%rsp)\n\t" \
  "movups %%xmm0, -32(%%rsp)\n\tmovups %%xmm0, -48(%%rsp)\n\tmovups %%xmm0, -64(%%rsp)\n\t" \
  "movups %%xmm0, -80(%%rsp)\n\tmovups %%xmm0, -96(%%rsp)\n\tmovups %%xmm0, -112(%%rsp)\n\t" \
  "movups %%xmm0, -128(%%rsp)" : : : "memory", "xmm0")
#else
#define FRESH
#endif
extern struct { W at, limit; } hs_heap;
extern volatile int hs_tick;
W hs_refill(W) COLD;
W hs_loop(W) COLD;
W hs_raise(W, W) COLD;
W hs_catch(W, W);
W hs_new_array(W, W);
W hs_write(W);
W hs_update(W);
W hs_loop_tick(void) COLD;
static inline double D(W x) { double d; __builtin_memcpy(&d, &x, 8); return d; }
static inline W B(double d) { W x; __builtin_memcpy(&x, &d, 8); return x; }
static inline W to_int(double d) {
  if (d != d) return 0;
  if (d >= 0x1p63) return 0x7fffffffffffffff;
  if (d < -0x1p63) return (W)1 << 63;
  return (W)d;
}
CC W hs_fill(W) COLD;
static inline W take(W words) {
  W p = hs_heap.at, end = p + words * 8;
  if (likely((U)end <= (U)hs_heap.limit)) {
    hs_heap.at = end;
    return p;
  }
  return hs_fill(words);
}
// See `rt/os.h`.
#ifdef __APPLE__
#define YOUNG(p) ((U)(p) >> 36 == 257)
#define US "_"
#else
#define YOUNG(p) ((U)(p) >> 36 == 1)
#define US
#endif
#define WROTE(p, slot) do { if (!likely(YOUNG(p))) hs_write((W)(slot)); } while (0)
#define OTHERS do { if (!likely(!hs_tick)) hs_loop_tick(); } while (0)
"#;

/// Files to be compiled at the same time.
pub fn compile(p: &Program) -> Vec<File> {
    let mut o = String::from(START);
    let regs = vec!["W"; REGS].join(", ");
    writeln!(o, "typedef CC W F({regs});").unwrap();
    let any = ", ANY".repeat(REGS - 1);
    let force = format!(
        "static inline W force(W p) {{\n  W k = KIND(p);\n  if (likely(k < {THUNK})) return p;\n  if (k == {IND}) return AT(p, 1);\n  return hs_eval(p{any});\n}}\n"
    );
    let start = std::mem::take(&mut o);
    let mut names: Names = HashMap::new();

    // Declarations.
    let name = |s: &str, i: usize| {
        let s: String = s.chars().map(|c| if c.is_ascii_alphanumeric() { c } else { '_' }).collect();
        format!("{s}_{i}")
    };
    let codes: Vec<String> = p.codes.iter().enumerate().map(|(i, c)| format!("c_{}", name(&c.name, i))).collect();
    for c in &codes {
        names.insert(c.clone(), Name::new(format!("F {c};")));
    }
    for n in 1..=WIDE {
        names.insert(format!("hs_apply{n}"), Name::new(format!("F hs_apply{n};")));
    }
    let mut shapes: Vec<Option<(Vec<Kind>, Kind)>> = vec![None; p.cfuns.len()];
    let mut paps: BTreeSet<(u32, u32)> = BTreeSet::new();
    let mut most = p.codes.iter().filter(|c| !c.thunk).map(|c| c.params.len() as u32).max().unwrap_or(1);
    for c in &p.codes {
        c.body.visit(&mut |s| match s {
            Stg::CCall(f, args, r) => shapes[*f as usize] = Some((args.iter().map(|a| a.1).collect(), *r)),
            Stg::Let(bs, _) => {
                for (_, a) in bs {
                    if let Alloc::Pap(_, n, l) = a {
                        paps.insert((l.len() as u32, *n));
                        most = most.max(*n);
                    }
                }
            }
            _ => {}
        });
    }
    for given in 1..=WIDE as u32 {
        for missing in 1..=most.saturating_sub(given).min(MANY) {
            paps.insert((given, missing));
        }
    }
    let paps: BTreeSet<(u32, u32)> = paps.into_iter().map(|(g, k)| (g, k.min(MANY))).collect();
    for (g, k) in &paps {
        let n = pap_name(*g, *k);
        names.insert(n.clone(), Name::new(format!("F {n};")));
    }
    names.insert("hs_eval".into(), Name::new("F hs_eval;".into()));
    let mut data = vec![Piece::data("hs_more".into(), format!("W hs_more[{}]", most as usize + 16), "0".into())];
    for (i, (n, s)) in p.cfuns.iter().zip(&shapes).enumerate() {
        if let Some((args, r)) = s {
            let d = match n.strip_prefix('&') {
                Some(n) => format!("__attribute__((visibility(\"default\"))) extern char x_{i}[] __asm__(US \"{n}\");"),
                None if n == "*" => continue,
                None => format!("__attribute__((visibility(\"default\"))) {} x_{i}({}) __asm__(US \"{n}\");", c_type(*r), c_types(args)),
            };
            names.insert(format!("x_{i}"), Name { decl: d, fixed: true, users: BTreeSet::new() });
        }
    }

    // Data.
    let mut statics = HashMap::new();
    for (i, (v, _)) in p.statics.iter().enumerate() {
        let n = format!("d_{}", name(&p.names[v.0 as usize], i));
        statics.insert(*v, n);
    }
    for (i, k) in p.cons.iter().enumerate().filter(|k| k.1.fields == 0) {
        data.push(Piece::data(format!("k_{i}"), format!("const W k_{i}[1] __attribute__((aligned(16)))"), word(header(CON, k.tag, 0, 0))));
    }
    for (i, s) in p.strs.iter().enumerate() {
        let bytes: Vec<String> = s.iter().chain(&[0]).map(|b| b.to_string()).collect();
        data.push(Piece::data(format!("s_{i}"), format!("const unsigned char s_{i}[{}]", s.len() + 1), bytes.join(",")));
    }
    let mut g = Gen {
        p,
        codes: &codes,
        statics: &statics,
        o,
        temps: 0,
        labels: 0,
        vars: BTreeSet::new(),
        joins: HashMap::new(),
        code: None,
        me: false,
    };
    for (v, s) in &p.statics {
        let l = match s {
            Static::Fun(c) => vec![
                word(header(FUN, p.codes[*c as usize].params.len() as u32, 0, 0)),
                format!("(W){}", codes[*c as usize]),
            ],
            Static::Caf(c) => vec![word(THUNK), format!("(W){}", codes[*c as usize]), "0".into(), "0".into()],
            Static::Con(k, l) => {
                let info = &p.cons[k.0 as usize];
                let mut fields: Vec<_> = l.iter().zip(&info.slots).collect();
                fields.sort_by_key(|f| *f.1);
                let mut b = vec![word(header(CON, info.tag, 0, 0))];
                b.extend(fields.iter().map(|(a, _)| g.atom(**a)));
                b
            }
        };
        // Constants are overwritten with their value.
        let con = if let Static::Caf(_) = s { "" } else { "const " };
        let decl = format!("{con}W {}[{}] __attribute__((aligned(16)))", statics[v], l.len());
        data.push(Piece::data(statics[v].clone(), decl, l.join(", ")));
    }
    writeln!(g.o, "P hs_main = (P){};", statics[&p.main]).unwrap();

    for (i, (at, name, kinds)) in p.exports.iter().enumerate() {
        let f = g.atom(p.keep[*at]);
        export(&mut g.o, i, name, kinds, &f);
    }
    g.helpers(&paps);
    // Data and helpers are in the first file.
    for d in &data {
        names.insert(d.name.clone(), Name::new(format!("{};", d.decl)));
    }
    g.o.push_str(FILL);
    let common = std::mem::take(&mut g.o);
    let functions: Vec<String> = (0..p.codes.len())
        .map(|i| {
            g.function(i);
            std::mem::take(&mut g.o)
        })
        .collect();

    // Functions next to each other stay together: they often call each other.
    let total: usize = functions.iter().map(|f| f.len()).sum();
    let cores = std::thread::available_parallelism().map_or(1, |n| n.get());
    // Very large programs have more files than are compiled at a time, as clang's memory
    // grows with the size of a file.
    let count = (total / PART + 1).min(cores).min(16).max(total / LARGE + 1);
    let mut parts: Vec<Vec<usize>> = vec![Vec::new(); count];
    // The data in the first file counts for as many functions as take clang the same memory.
    let mut at = data.iter().map(|d| d.decl.len() + d.value.len()).sum::<usize>() * DATA_MEMORY / CODE_MEMORY;
    let total = total + at;
    for (i, f) in functions.iter().enumerate() {
        parts[at * count / total.max(1)].push(i);
        at += f.len();
    }
    let owner: HashMap<&str, usize> = codes.iter().enumerate().map(|(i, c)| (c.as_str(), i)).collect();
    let mut made = Vec::new();
    for (n, part) in parts.iter().enumerate() {
        let own: HashSet<usize> = part.iter().copied().collect();
        let mut body = String::new();
        let mut used = BTreeSet::from(["hs_eval"]);
        let mut called = Vec::new();
        if n == 0 {
            data.iter().for_each(|d| mentions(&d.value, &mut used, &mut called));
            // What is defined here has to be declared here.
            used.extend(data.iter().map(|d| d.name.as_str()));
            mentions(&common, &mut used, &mut called);
            body.push_str(&common);
        }
        for i in part {
            mentions(&functions[*i], &mut used, &mut called);
            used.insert(&codes[*i]);
        }
        // Copies of small functions from other files, only for inlining.
        let mut copies = HashSet::new();
        while let Some(f) = called.pop() {
            let Some(&i) = owner.get(f) else { continue };
            if !own.contains(&i) && functions[i].len() < SMALL && copies.insert(i) {
                mentions(&functions[i], &mut used, &mut called);
            }
        }
        let mut copies: Vec<usize> = copies.into_iter().collect();
        copies.sort();
        for i in copies {
            body.push_str("extern inline __attribute__((gnu_inline)) ");
            body.push_str(&functions[i]);
        }
        part.iter().for_each(|i| body.push_str(&functions[*i]));
        for u in &used {
            if let Some(x) = names.get_mut(*u) {
                x.users.insert(n);
            }
        }
        made.push((used, body));
    }
    let mut files = Vec::new();
    for (n, (used, body)) in made.iter().enumerate() {
        let mut o = start.clone();
        for x in used.iter().filter_map(|u| names.get(*u)) {
            // Only what nobody else needs may be left out after inlining.
            let how = if x.fixed {
                ""
            } else if x.users.len() == 1 {
                "static "
            } else {
                "extern "
            };
            writeln!(o, "{how}{}", x.decl).unwrap();
        }
        o.push_str(&force);
        if n == 0 {
            for d in &data {
                let how = if names[&d.name].users.len() == 1 { "static " } else { "" };
                writeln!(o, "{how}{} = {{{}}};", d.decl, d.value).unwrap();
            }
        }
        let data = if n == 0 { o.len() } else { 0 };
        o.push_str(body);
        files.push(File { memory: BASE_MEMORY + data * DATA_MEMORY + (o.len() - data) * CODE_MEMORY, text: o });
    }
    files
}

/// C code, and about how many bytes of memory clang needs for it.
pub struct File {
    pub text: String,
    pub memory: usize,
}
/// Measured with clang 20 at -O2: bytes for each byte of functions and of data.
const CODE_MEMORY: usize = 105;
const DATA_MEMORY: usize = 23;
const BASE_MEMORY: usize = 100 << 20;

/// Nothing is in a register that a call may change, so all of them are free here.
/// Those that C functions keep may hold old pointers, which the runtime would
/// put on its stack, where the collector takes them seriously.
const FILL: &str = r#"
CC W hs_fill(W words) {
#if defined(__aarch64__)
  __asm__ volatile("mov x19, xzr\n\tmov x20, xzr\n\tmov x21, xzr\n\tmov x22, xzr\n\tmov x23, xzr\n\t"
    "mov x24, xzr\n\tmov x25, xzr\n\tmov x26, xzr\n\tmov x27, xzr\n\tmov x28, xzr"
    : : : "x19", "x20", "x21", "x22", "x23", "x24", "x25", "x26", "x27", "x28");
#elif defined(__x86_64__)
  __asm__ volatile("xorl %%ebx, %%ebx\n\txorl %%r12d, %%r12d\n\txorl %%r13d, %%r13d\n\t"
    "xorl %%r14d, %%r14d\n\txorl %%r15d, %%r15d" : : : "rbx", "r12", "r13", "r14", "r15");
#endif
  return hs_refill(words);
}
"#;

/// Bytes of C in a file, about. The declarations come on top.
const PART: usize = 20_000;
/// At most this many, however many processors there are.
const LARGE: usize = 6_000_000;
/// Bytes of a function that is worth copying into other files.
const SMALL: usize = 1500;

struct Piece {
    name: String,
    decl: String,
    value: String,
}
impl Piece {
    fn data(name: String, decl: String, value: String) -> Piece {
        Piece { name, decl, value }
    }
}
struct Name {
    decl: String,
    /// Not ours.
    fixed: bool,
    /// Files that mention it.
    users: BTreeSet<usize>,
}
impl Name {
    fn new(decl: String) -> Name {
        Name { decl, fixed: false, users: BTreeSet::new() }
    }
}
type Names = HashMap<String, Name>;

/// Adds the names in a piece of C that may need a declaration, and those of
/// functions that it calls directly.
fn mentions<'a>(text: &'a str, used: &mut BTreeSet<&'a str>, called: &mut Vec<&'a str>) {
    let b = text.as_bytes();
    let mut i = 0;
    while i < b.len() {
        if !(b[i].is_ascii_alphanumeric() || b[i] == b'_') {
            i += 1;
            continue;
        }
        let from = i;
        while i < b.len() && (b[i].is_ascii_alphanumeric() || b[i] == b'_') {
            i += 1;
        }
        let name = &text[from..i];
        if name.starts_with("hs_") || (i - from > 2 && b[from + 1] == b'_' && matches!(b[from], b'c' | b'd' | b'k' | b's' | b'x')) {
            used.insert(name);
            if b[from] == b'c' && b.get(i) == Some(&b'(') {
                called.push(name);
            }
        }
    }
}

/// How values travel in C, where a `W` stands for all but floating numbers.
fn c_type(k: Kind) -> &'static str {
    match k {
        Kind::Int => "W",
        Kind::Double => "double",
        Kind::Float => "float",
    }
}
fn c_types(l: &[Kind]) -> String {
    if l.is_empty() { "void".into() } else { l.iter().map(|k| c_type(*k)).collect::<Vec<_>>().join(", ") }
}

/// See `exports` in `clif`.
fn export(o: &mut String, i: usize, name: &str, letters: &str, f: &str) {
    let kinds: Vec<Kind> = letters.chars().map(Kind::of).collect();
    let (ret, args) = kinds.split_last().unwrap();
    let param = |k: char| match k {
        'w' => "int",
        'h' => "short",
        'b' => "char",
        k => c_type(Kind::of(k)),
    };
    let ps: Vec<String> = letters.chars().take(args.len()).enumerate().map(|(i, k)| format!("{} a{i}", param(k))).collect();
    let ps = if ps.is_empty() { "void".into() } else { ps.join(", ") };
    writeln!(o, "W hs_exported(W, W);\n{0} e_{i}({ps}) __asm__(US \"{name}\");\n{0} e_{i}({ps}) {{\n  W l[{1}];", c_type(*ret), kinds.len()).unwrap();
    for (i, k) in args.iter().enumerate() {
        let x = if *k == Kind::Int { format!("a{i}") } else { format!("B(a{i})") };
        writeln!(o, "  l[{i}] = {x};").unwrap();
    }
    let r = format!("l[{}]", args.len());
    let r = if *ret == Kind::Int { r } else { format!("D({r})") };
    writeln!(o, "  hs_exported({f}, (W)l);\n  return {r};\n}}").unwrap();
}

fn word(n: i64) -> String {
    if (0..1 << 31).contains(&n) { n.to_string() } else { format!("(W)0x{n:x}ul") }
}

/// Where the value of an expression goes.
#[derive(Clone, Copy)]
enum To {
    Return,
    /// A temporary variable, and the label where its use begins.
    Var(usize, usize),
}

struct Gen<'a> {
    p: &'a Program,
    codes: &'a [String],
    statics: &'a HashMap<V, String>,
    o: String,
    temps: usize,
    labels: usize,
    vars: BTreeSet<u32>,
    /// Label, parameters, and whether it is a loop.
    joins: HashMap<V, (usize, Vec<V>, bool)>,
    code: Option<usize>,
    /// Is this the code of a thunk?
    me: bool,
}

macro_rules! put {
    ($g:expr, $($t:tt)*) => { writeln!($g.o, $($t)*).unwrap() };
}

impl Gen<'_> {
    fn temp(&mut self) -> usize {
        self.temps += 1;
        self.temps
    }
    fn label(&mut self) -> usize {
        self.labels += 1;
        self.labels
    }
    /// Puts a value into a temporary, so that it is computed here.
    fn hold(&mut self, x: &str) -> String {
        let t = self.temp();
        put!(self, "t{t} = {x};");
        format!("t{t}")
    }
    fn var(&mut self, v: V) -> String {
        self.vars.insert(v.0);
        format!("v{}", v.0)
    }
    fn set(&mut self, v: V, x: &str) {
        let v = self.var(v);
        put!(self, "{v} = {x};");
    }

    /// Arguments of a call to code; those without a register are stored first.
    fn args(&mut self, l: &[String]) -> String {
        for (i, x) in l.iter().skip(REGS).enumerate() {
            put!(self, "hs_more[{i}] = {x};");
        }
        let regs = (0..REGS).map(|i| l.get(i).map_or("ANY", |x| x));
        regs.collect::<Vec<_>>().join(", ")
    }
    fn call(&mut self, f: &str, l: &[String]) -> String {
        let l = self.args(l);
        self.hold(&format!("{f}({l})"))
    }
    fn tail_call(&mut self, f: &str, l: &[String]) {
        let l = self.args(l);
        put!(self, "TAIL {f}({l});");
    }
    /// Head of a function with these parameters, which it assigns.
    fn head(&mut self, name: &str, params: &[String]) {
        let l: Vec<String> = (0..REGS).map(|i| format!("W a{i}")).collect();
        put!(self, "CC W {name}({}) {{", l.join(", "));
        for (i, x) in params.iter().enumerate() {
            if i < REGS {
                put!(self, "W {x} = a{i};");
            } else {
                put!(self, "W {x} = hs_more[{}];", i - REGS);
            }
        }
    }

    // ----- helpers of every program -----

    fn helpers(&mut self, paps: &BTreeSet<(u32, u32)>) {
        let names = |s: &str, n: usize| (0..n).map(|i| format!("{s}{i}")).collect::<Vec<_>>();
        self.head("hs_eval", &["p".into()]);
        put!(self, "W k = KIND(p);\nif (likely(k == {THUNK})) {{\nFRESH;");
        self.tail_call("CODE(p)", &["p".into()]);
        put!(self, "}}\nif (k == {IND}) return AT(p, 1);\nif (k < {THUNK}) return p;\nreturn hs_loop(p);\n}}");
        for n in 1..=WIDE {
            let xs = names("x", n);
            self.head(&format!("hs_apply{n}"), &[vec!["f".into(), "raw".into()], xs.clone()].concat());
            put!(self, "W r;\nf = force(f);\nswitch (HIGH(f)) {{");
            for i in 1..=n {
                put!(self, "case {i}: {{");
                let l = [vec!["f".into()], xs[..i].to_vec()].concat();
                if i == n {
                    self.tail_call("CODE(f)", &l);
                } else {
                    let l = self.args(&l);
                    put!(self, "r = CODE(f)({l});");
                    let rest = [vec!["r".into(), format!("(W)((U)raw >> {i})")], xs[i..].to_vec()].concat();
                    self.tail_call(&format!("hs_apply{}", n - i), &rest);
                }
                put!(self, "}}");
            }
            for (_, k) in paps.iter().filter(|p| p.0 as usize == n && p.1 < MANY) {
                put!(self, "case {}: {{\nr = take({});", n as u32 + k, n + 4);
                self.fill_pap("r", "f", (n as u32, *k), "raw", &xs);
                put!(self, "return r;\n}}");
            }
            put!(self, "}}");
            if paps.contains(&(n as u32, MANY)) {
                put!(self, "W arity = HIGH(f);\nr = take({});", n + 4);
                self.fill_pap("r", "f", (n as u32, MANY), "raw", &xs);
                put!(self, "AT(r, 0) = {} | (arity - {n}) << 32;\nreturn r;\n}}", word(pap_header(0)));
            } else {
                put!(self, "__builtin_trap();\n}}");
            }
        }
        for (g, _) in paps.iter().copied().filter(|p| p.1 == MANY) {
            // The arguments move up by `g`.
            let regs = REGS - 1;
            let ys = names("y", regs);
            self.head(&pap_name(g, MANY), &[vec!["me".into()], ys.clone()].concat());
            put!(self, "W f = AT(me, 3);");
            put!(self, "__builtin_memmove(hs_more + {g}, hs_more, (HIGH(me) - {regs}) * 8);");
            let mut l: Vec<String> = (0..g).map(|i| format!("AT(me, {})", i + 4)).collect();
            l.extend(ys);
            for (i, x) in l.iter().enumerate().skip(regs) {
                put!(self, "hs_more[{}] = {x};", i - regs);
            }
            put!(self, "TAIL CODE(f)(f, {});\n}}", l[..regs].join(", "));
        }
        for (g, k) in paps.iter().filter(|p| p.1 < MANY) {
            let ys = names("y", *k as usize);
            self.head(&format!("hs_pap_{g}_{k}"), &[vec!["me".into()], ys.clone()].concat());
            put!(self, "W f = AT(me, 3);");
            let mut l = vec!["f".to_string()];
            for i in 0..*g {
                put!(self, "W x{i} = AT(me, {});", i + 4);
                l.push(format!("x{i}"));
            }
            l.extend(ys);
            self.tail_call("CODE(f)", &l);
            put!(self, "}}");
        }
        for n in 0..3 {
            let xs = names("x", n);
            let name = if n == 0 { "hs_enter_eval".into() } else { format!("hs_enter_apply{n}") };
            let ps: Vec<String> = [vec!["f".to_string()], xs.clone()].concat().iter().map(|x| format!("W {x}")).collect();
            put!(self, "W {name}({}) {{", ps.join(", "));
            let (f, l) = if n == 0 {
                ("hs_eval".into(), vec!["f".into()])
            } else {
                (format!("hs_apply{n}"), [vec!["f".into(), "0".into()], xs].concat())
            };
            let l = self.args(&l);
            put!(self, "return {f}({l});\n}}");
        }
        let l = vec!["W"; REGS - 1].join(", ");
        put!(self, "CC W hs_reraise(W p, {l}) {{ return hs_raise(AT(p, 2), 0); }}");
    }
    fn fill_pap(&mut self, p: &str, f: &str, (given, missing): (u32, u32), raw: &str, l: &[String]) {
        put!(self, "AT({p}, 0) = {};", word(pap_header(missing)));
        put!(self, "AT({p}, 1) = (W){};", pap_name(given, missing));
        put!(self, "AT({p}, 2) = {raw} << 16 | {given};\nAT({p}, 3) = {f};");
        for (i, x) in l.iter().enumerate() {
            put!(self, "AT({p}, {}) = {x};", i + 4);
        }
    }

    // ----- code of the program -----

    fn function(&mut self, i: usize) {
        let p = self.p;
        let c = &p.codes[i];
        self.code = Some(i);
        self.me = c.thunk;
        self.temps = 0;
        self.labels = 0;
        self.vars.clear();
        self.joins.clear();
        // The body is made first, to know its variables.
        let before = std::mem::take(&mut self.o);
        for (k, v) in c.captures.iter().enumerate() {
            self.set(*v, &format!("AT(me, {})", k + 2));
        }
        if c.thunk {
            // Being evaluated; what it refers to may be freed meanwhile.
            let ptrs = c.captures.iter().filter(|v| !p.raw[v.0 as usize]).count();
            let shape = header(0, 0, ptrs, c.captures.len() - ptrs);
            put!(self, "AT(me, 0) = {};", word(BLACKHOLE | shape));
            for k in 0..ptrs {
                put!(self, "AT(me, {}) = 0;", k + 2);
            }
            let (t, l) = (self.temp(), self.label());
            self.expr(&c.body, To::Var(t, l));
            put!(self, "l{l}:;\nAT(me, 1) = t{t};\nAT(me, 0) = {};", word(IND | shape));
            put!(self, "if (!likely(YOUNG(me))) hs_update(me);\nreturn t{t};");
        } else {
            put!(self, "again:;");
            self.expr(&c.body, To::Return);
        }
        let body = std::mem::replace(&mut self.o, before);
        let mut params = vec!["me".to_string()];
        params.extend(c.params.iter().map(|v| format!("v{}", v.0)));
        let name = self.codes[i].clone();
        // clang turns `return k + f(..)` in `f` into a loop, and then the other tail
        // calls of `f` are not in tail position any more, which breaks off compilation.
        // It does not if it cannot tell what becomes of the result.
        let own = format!(" = {name}(");
        let body = if body.contains("TAIL ") && body.contains(&own) {
            let mut o = String::with_capacity(body.len() + 64);
            for l in body.split_inclusive('\n') {
                o.push_str(l);
                if let Some((t, _)) = l.split_once(&own) {
                    writeln!(o, "HIDE({});", t.trim()).unwrap();
                }
            }
            o
        } else {
            body
        };
        self.head(&name, &params);
        for v in &c.params {
            self.vars.remove(&v.0);
        }
        self.vars.remove(&c.me.0);
        for v in &self.vars {
            writeln!(self.o, "W v{v};").unwrap();
        }
        for t in 1..=self.temps {
            put!(self, "W t{t};");
        }
        self.o.push_str(&body);
        self.o.push_str("}\n");
    }

    fn atom(&mut self, a: Atom) -> String {
        match a {
            Atom::Var(v) | Atom::Static(v) if self.statics.contains_key(&v) => format!("(W){}", self.statics[&v]),
            Atom::Var(v) if self.code.is_some_and(|c| self.p.codes[c].me == v) => "me".into(),
            Atom::Var(v) => self.var(v),
            Atom::Int(n) => word(n),
            Atom::Double(n) => word(n as i64),
            Atom::Str(i) => format!("(W)s_{i}"),
            Atom::Static(v) => panic!("no object for {}", self.p.names[v.0 as usize]),
            Atom::Nullary(k) => format!("(W)k_{}", k.0),
        }
    }
    fn atoms(&mut self, l: &[Atom]) -> Vec<String> {
        l.iter().map(|a| self.atom(*a)).collect()
    }
    fn double(&mut self, a: Atom) -> String {
        format!("D({})", self.atom(a))
    }
    fn unit(&mut self) -> String {
        self.atom(Atom::Nullary(self.p.unit))
    }
    fn give(&mut self, x: &str, to: To) {
        match to {
            To::Return => put!(self, "return {x};"),
            To::Var(t, l) => put!(self, "t{t} = {x};\ngoto l{l};"),
        }
    }
    fn unreachable(&mut self) {
        put!(self, "__builtin_unreachable();");
    }

    fn expr(&mut self, s: &Stg, to: To) {
        match s {
            Stg::Let(bs, b) => {
                self.lets(bs);
                self.expr(b, to);
            }
            Stg::Case(s, v, alts, d) => self.case(s, *v, alts, d.as_deref(), to),
            Stg::Join(j, vs, r, b, rec) => {
                let l = self.label();
                self.joins.insert(*j, (l, vs.clone(), *rec));
                self.expr(b, to);
                put!(self, "l{l}:;");
                self.expr(r, to);
            }
            Stg::Jump(j, l) => {
                let l = self.atoms(l);
                let (label, vs, rec) = self.joins[j].clone();
                if rec {
                    put!(self, "OTHERS;");
                }
                self.assign(&vs, &l);
                put!(self, "goto l{label};");
            }
            Stg::Prim(Op::Raise, l) => {
                let x = self.atom(l[0]);
                put!(self, "return hs_raise({x}, {});", if self.me { "me" } else { "0" });
            }
            _ => {
                if let To::Return = to {
                    if self.tail(s) {
                        return;
                    }
                }
                let x = self.value(s);
                self.give(&x, to);
            }
        }
    }
    /// All at once: the values may mention the variables.
    fn assign(&mut self, vs: &[V], l: &[String]) {
        let vs: Vec<String> = vs.iter().map(|v| self.var(*v)).collect();
        let moves: Vec<(&String, &String)> = vs.iter().zip(l).filter(|(v, x)| v != x).collect();
        put!(self, "{{");
        for (i, (_, x)) in moves.iter().enumerate() {
            put!(self, "W n{i} = {x};");
        }
        for (i, (v, _)) in moves.iter().enumerate() {
            put!(self, "{v} = n{i};");
        }
        put!(self, "}}");
    }

    /// Calls in tail position.
    fn tail(&mut self, s: &Stg) -> bool {
        match s {
            Stg::Eval(a) => {
                let p = self.atom(*a);
                put!(self, "if (likely(KIND({p}) < {THUNK})) return {p};");
                self.tail_call("hs_eval", &[p]);
            }
            Stg::Call(c, own, l) => {
                let l = self.atoms(l);
                let code = &self.p.codes[*c as usize];
                if self.code == Some(*c as usize) && own.is_none_or(|a| a == Atom::Var(code.me)) {
                    put!(self, "OTHERS;");
                    self.assign(&code.params, &l);
                    put!(self, "goto again;");
                    return true;
                }
                let own = self.own(*own);
                let f = self.codes[*c as usize].clone();
                self.tail_call(&f, &[vec![own], l].concat());
            }
            Stg::Apply(f, l) if l.len() <= WIDE => {
                let raw = self.raw(l);
                let f = self.atom(*f);
                let l = self.atoms(l);
                put!(self, "if (likely(HIGH({f}) == {})) {{", l.len());
                self.tail_call(&format!("CODE({f})"), &[vec![f.clone()], l.clone()].concat());
                put!(self, "}}");
                self.tail_call(&format!("hs_apply{}", l.len()), &[vec![f, raw], l].concat());
            }
            _ => return false,
        }
        true
    }
    fn own(&mut self, a: Option<Atom>) -> String {
        a.map_or("0".into(), |a| self.atom(a))
    }
    /// A bit for each argument that is not a pointer.
    fn raw(&self, l: &[Atom]) -> String {
        word(raw_bits(self.p, l))
    }

    /// Computes the value here, and returns an expression for it.
    fn value(&mut self, s: &Stg) -> String {
        match s {
            Stg::Atom(a) => self.atom(*a),
            Stg::Eval(a) => {
                let p = self.atom(*a);
                self.hold(&format!("force({p})"))
            }
            Stg::Con(k, l) => {
                let t = self.temp();
                put!(self, "t{t} = take({});", l.len() + 1);
                self.fill_con(&format!("t{t}"), *k, l);
                format!("t{t}")
            }
            Stg::Prim(op, l) => {
                let x = self.prim(*op, l);
                self.hold(&x)
            }
            Stg::CCall(f, kinds, ret) => {
                let l: Vec<String> =
                    kinds.iter().map(|(a, k)| if *k == Kind::Int { self.atom(*a) } else { self.double(*a) }).collect();
                let r = match self.p.cfuns[*f as usize].as_str() {
                    "*" => {
                        let ts: Vec<Kind> = kinds[1..].iter().map(|a| a.1).collect();
                        format!("(({} (*)({})){})({})", c_type(*ret), c_types(&ts), l[0], l[1..].join(", "))
                    }
                    n if n.starts_with('&') => format!("(W)x_{f}"),
                    _ => format!("x_{f}({})", l.join(", ")),
                };
                self.hold(&if *ret == Kind::Int { r } else { format!("B({r})") })
            }
            Stg::Call(c, own, l) => {
                let l = [vec![self.own(*own)], self.atoms(l)].concat();
                let f = self.codes[*c as usize].clone();
                self.call(&f, &l)
            }
            Stg::Apply(f, l) => {
                let mut f = self.atom(*f);
                for l in l.chunks(WIDE) {
                    let raw = self.raw(l);
                    let l = self.atoms(l);
                    let r = self.temp();
                    put!(self, "if (likely(HIGH({f}) == {})) {{", l.len());
                    let x = self.args(&[vec![f.clone()], l.clone()].concat());
                    put!(self, "t{r} = CODE({f})({x});\n}} else {{");
                    let x = self.args(&[vec![f, raw], l.clone()].concat());
                    put!(self, "t{r} = hs_apply{}({x});\n}}", l.len());
                    f = format!("t{r}");
                }
                f
            }
            _ => {
                let (t, l) = (self.temp(), self.label());
                self.expr(s, To::Var(t, l));
                put!(self, "l{l}:;");
                format!("t{t}")
            }
        }
    }
    fn fill_con(&mut self, p: &str, k: ConId, l: &[Atom]) {
        let info = &self.p.cons[k.0 as usize];
        let h = header(CON, info.tag, info.ptrs as usize, info.slots.len() - info.ptrs as usize);
        put!(self, "AT({p}, 0) = {};", word(h));
        for (a, slot) in l.iter().zip(&info.slots) {
            let x = self.atom(*a);
            put!(self, "AT({p}, {}) = {x};", slot + 1);
        }
    }

    fn lets(&mut self, bs: &[(V, Alloc)]) {
        let sizes: Vec<usize> = bs.iter().map(|b| b.1.words()).collect();
        let total: usize = sizes.iter().sum();
        let vs: Vec<String> = bs.iter().map(|b| self.var(b.0)).collect();
        if total <= MOST {
            put!(self, "{} = take({total});", vs[0]);
            let mut at = sizes[0];
            for (v, n) in vs.iter().zip(&sizes).skip(1) {
                put!(self, "{v} = {} + {};", vs[0], at * 8);
                at += n;
            }
        } else {
            // One by one: they pass for bytes until all of them are there.
            for (v, n) in vs.iter().zip(&sizes) {
                put!(self, "{v} = take({n});\nAT({v}, 0) = {};", word(BYTES | (*n as i64) << 8));
            }
        }
        for ((_, a), p) in bs.iter().zip(&vs) {
            match a {
                Alloc::Con(k, l) => self.fill_con(p, *k, l),
                Alloc::Fun(c, l) | Alloc::Thunk(c, l) => {
                    let code = &self.p.codes[*c as usize];
                    let ptrs = l.iter().filter(|v| !self.p.raw[v.0 as usize]).count();
                    let kind = if code.thunk { THUNK } else { FUN };
                    let h = header(kind, code.params.len() as u32, ptrs, l.len() - ptrs);
                    put!(self, "AT({p}, 0) = {};\nAT({p}, 1) = (W){};", word(h), self.codes[*c as usize]);
                    for (i, w) in l.iter().enumerate() {
                        let x = self.atom(Atom::Var(*w));
                        put!(self, "AT({p}, {}) = {x};", i + 2);
                    }
                }
                Alloc::Pap(f, missing, l) => {
                    let raw = self.raw(l);
                    let f = self.atom(*f);
                    let x = self.atoms(l);
                    self.fill_pap(p, &f, (l.len() as u32, *missing), &raw, &x);
                }
            }
        }
        if vs.len() > 1 {
            for v in &vs {
                put!(self, "HIDE({v});");
            }
        }
    }

    fn case(&mut self, s: &Stg, v: V, alts: &[Alt], d: Option<&Stg>, to: To) {
        // Comparisons branch directly.
        if let (Stg::Prim(op, l), true) = (s, !alts.is_empty()) {
            if let Some(c) = self.compare(*op, l) {
                put!(self, "if ({c}) {{");
                for n in [1, 0] {
                    self.set(v, &n.to_string());
                    let hit = alts.iter().find(|a| a.con == AltCon::Lit(Lit::Int(n)));
                    match hit.map(|a| &a.body).or(d) {
                        Some(e) => self.expr(e, to),
                        None => self.unreachable(),
                    }
                    put!(self, "{}", if n == 1 { "} else {" } else { "}" });
                }
                return;
            }
        }
        let x = self.value(s);
        self.set(v, &x);
        if alts.is_empty() {
            return self.expr(d.unwrap(), to);
        }
        let x = self.var(v);
        if let AltCon::Lit(Lit::Double(_)) = alts[0].con {
            for a in alts {
                let AltCon::Lit(Lit::Double(n)) = a.con else { unreachable!() };
                put!(self, "if (D({x}) == D({})) {{", word(n as i64));
                self.expr(&a.body, to);
                put!(self, "}}");
            }
            return match d {
                Some(d) => self.expr(d, to),
                None => self.unreachable(),
            };
        }
        let on = match alts[0].con {
            AltCon::Con(k) if self.p.cons[k.0 as usize].family == 1 => return self.alt(&x, &alts[0], to),
            AltCon::Con(_) => format!("HIGH({x})"),
            _ => x.clone(),
        };
        put!(self, "switch ({on}) {{");
        for a in alts {
            match a.con {
                AltCon::Con(k) => put!(self, "case {}: {{", self.p.cons[k.0 as usize].tag),
                AltCon::Lit(Lit::Int(n)) => put!(self, "case {}: {{", word(n)),
                _ => unreachable!(),
            }
            self.alt(&x, a, to);
            put!(self, "}}");
        }
        put!(self, "default: {{");
        match d {
            Some(d) => self.expr(d, to),
            None => self.unreachable(),
        }
        put!(self, "}}\n}}");
    }
    fn alt(&mut self, x: &str, a: &Alt, to: To) {
        if let AltCon::Con(k) = a.con {
            let all = self.p;
            for (slot, v) in all.cons[k.0 as usize].slots.iter().zip(&a.vars) {
                if let Some(v) = v {
                    self.set(*v, &format!("AT({x}, {})", slot + 1));
                }
            }
        }
        self.expr(&a.body, to);
    }

    fn compare(&mut self, op: Op, l: &[Atom]) -> Option<String> {
        let (kind, c) = match op {
            Op::IntEq | Op::PtrEq => ('w', "=="),
            Op::IntNe => ('w', "!="),
            Op::IntLt => ('w', "<"),
            Op::IntLe => ('w', "<="),
            Op::IntGt => ('w', ">"),
            Op::IntGe => ('w', ">="),
            Op::WordLt => ('u', "<"),
            Op::WordLe => ('u', "<="),
            Op::DoubleEq => ('d', "=="),
            Op::DoubleNe => ('d', "!="),
            Op::DoubleLt => ('d', "<"),
            Op::DoubleLe => ('d', "<="),
            Op::DoubleGt => ('d', ">"),
            Op::DoubleGe => ('d', ">="),
            _ => return None,
        };
        let (a, b) = if kind == 'd' {
            (self.double(l[0]), self.double(l[1]))
        } else {
            (self.atom(l[0]), self.atom(l[1]))
        };
        Some(if kind == 'u' { format!("(U){a} {c} (U){b}") } else { format!("{a} {c} {b}") })
    }

    /// An expression, to be used at once.
    fn prim(&mut self, op: Op, l: &[Atom]) -> String {
        if let Some(c) = self.compare(op, l) {
            return c;
        }
        let x: Vec<String> = self.atoms(l);
        let two = |c: &str| format!("{} {c} {}", x[0], x[1]);
        let shift = |t: &str, c: &str| format!("(W)(({t}){} {c} ({} & 63))", x[0], x[1]);
        let real = |c: &str| format!("B(D({}) {c} D({}))", x[0], x[1]);
        match op {
            Op::IntAdd => two("+"),
            Op::IntSub => two("-"),
            Op::IntMul => two("*"),
            Op::IntQuot => two("/"),
            Op::IntRem => two("%"),
            Op::IntAnd => two("&"),
            Op::IntOr => two("|"),
            Op::IntXor => two("^"),
            Op::IntShl => shift("U", "<<"),
            Op::IntSra => shift("W", ">>"),
            Op::IntSrl => shift("U", ">>"),
            Op::WordQuot => format!("(W)((U){} / (U){})", x[0], x[1]),
            Op::WordRem => format!("(W)((U){} % (U){})", x[0], x[1]),
            Op::IntNeg => format!("-{}", x[0]),
            Op::IntNot => format!("~{}", x[0]),
            Op::IntPopcnt => format!("__builtin_popcountl({})", x[0]),
            Op::IntClz => format!("({0} ? __builtin_clzl({0}) : 64)", x[0]),
            Op::IntBswap => format!("(W)__builtin_bswap64({})", x[0]),
            Op::IntBitrev => format!("(W)__builtin_bitreverse64({})", x[0]),
            Op::IntMulHi => format!("(W)((__int128){} * {} >> 64)", x[0], x[1]),
            Op::WordMulHi => format!("(W)((unsigned __int128)(U){} * (U){} >> 64)", x[0], x[1]),
            Op::IntCtz => format!("({0} ? __builtin_ctzl({0}) : 64)", x[0]),
            Op::IntAddOv => format!("({{ W r; __builtin_add_overflow({}, {}, &r); }})", x[0], x[1]),
            Op::IntSubOv => format!("({{ W r; __builtin_sub_overflow({}, {}, &r); }})", x[0], x[1]),
            Op::IntMulOv => format!("({{ W r; __builtin_mul_overflow({}, {}, &r); }})", x[0], x[1]),
            Op::NarrowS8 => format!("(signed char){}", x[0]),
            Op::NarrowS16 => format!("(short){}", x[0]),
            Op::NarrowS32 => format!("(int){}", x[0]),
            Op::NarrowU8 => format!("(unsigned char){}", x[0]),
            Op::NarrowU16 => format!("(unsigned short){}", x[0]),
            Op::NarrowU32 => format!("(unsigned){}", x[0]),
            Op::DoubleAdd => real("+"),
            Op::DoubleSub => real("-"),
            Op::DoubleMul => real("*"),
            Op::DoubleDiv => real("/"),
            Op::DoubleNeg => format!("B(-D({}))", x[0]),
            Op::DoubleAbs => format!("B(__builtin_fabs(D({})))", x[0]),
            Op::DoubleSqrt => format!("B(__builtin_sqrt(D({})))", x[0]),
            Op::IntToDouble => format!("B((double){})", x[0]),
            Op::WordToDouble => format!("B((double)(U){})", x[0]),
            Op::DoubleToInt => format!("to_int(D({}))", x[0]),
            Op::DoubleToFloat => format!("B((double)(float)D({}))", x[0]),
            // Doubles already travel as their bits.
            Op::DoubleBits | Op::DoubleFromBits | Op::Cast | Op::UnsafeCoerce | Op::FloatToDouble => x[0].clone(),
            Op::IndexU8 => format!("((unsigned char *){})[{}]", x[0], x[1]),
            Op::DataToTag => format!("HIGH(force({}))", x[0]),
            Op::World => "0".into(),
            Op::Live(at) => word(at as i64),
            Op::Catch => format!("hs_catch({}, {})", x[0], x[1]),
            Op::NewArray => format!("hs_new_array({}, {})", x[0], x[1]),
            Op::NewMutVar => {
                let p = self.hold("take(2)");
                put!(self, "AT({p}, 0) = {};\nAT({p}, 1) = {};", word(header(CON, 0, 1, 0)), x[0]);
                p
            }
            Op::ReadMutVar | Op::SizeArray | Op::SizeBytes => format!("AT({}, 1)", x[0]),
            Op::WriteMutVar => {
                put!(self, "AT({0}, 1) = {1};\nWROTE({0}, &AT({0}, 1));", x[0], x[1]);
                self.unit()
            }
            Op::ReadArray | Op::IndexArray | Op::BytesReadI64 | Op::BytesReadF64 => {
                let r = self.hold(&format!("AT({}, {} + 2)", x[0], x[1]));
                put!(self, "KEEP({});", x[0]);
                r
            }
            Op::BytesReadU8 => {
                let r = self.hold(&format!("((unsigned char *){})[{} + 16]", x[0], x[1]));
                put!(self, "KEEP({});", x[0]);
                r
            }
            Op::WriteArray => {
                put!(self, "AT({0}, {1} + 2) = {2};\nWROTE({0}, &AT({0}, {1} + 2));\nKEEP({0});", x[0], x[1], x[2]);
                self.unit()
            }
            Op::BytesWriteI64 | Op::BytesWriteF64 => {
                put!(self, "AT({0}, {1} + 2) = {2};\nKEEP({0});", x[0], x[1], x[2]);
                self.unit()
            }
            Op::BytesWriteU8 => {
                put!(self, "((unsigned char *){0})[{1} + 16] = {2};\nKEEP({0});", x[0], x[1], x[2]);
                self.unit()
            }
            Op::AddrReadI8 => format!("*(signed char *)({} + {})", x[0], x[1]),
            Op::AddrReadU8 => format!("*(unsigned char *)({} + {})", x[0], x[1]),
            Op::AddrReadI16 => format!("*(any_short *)({} + {})", x[0], x[1]),
            Op::AddrReadU16 => format!("*(any_ushort *)({} + {})", x[0], x[1]),
            Op::AddrReadI32 => format!("*(any_int *)({} + {})", x[0], x[1]),
            Op::AddrReadU32 => format!("*(any_unsigned *)({} + {})", x[0], x[1]),
            Op::AddrRead64 => format!("*(any_W *)({} + {})", x[0], x[1]),
            Op::AddrReadF32 => format!("B(*(any_float *)({} + {}))", x[0], x[1]),
            Op::AddrWrite8 | Op::AddrWrite16 | Op::AddrWrite32 | Op::AddrWrite64 | Op::AddrWriteF32 => {
                let t = match op {
                    Op::AddrWrite8 => "char",
                    Op::AddrWrite16 => "short",
                    Op::AddrWrite32 => "int",
                    Op::AddrWrite64 => "W",
                    _ => "float",
                };
                let v = if op == Op::AddrWriteF32 { self.double(l[2]) } else { x[2].clone() };
                put!(self, "*(any_{t} *)({} + {}) = {v};", x[0], x[1]);
                self.unit()
            }
            Op::Touch => {
                put!(self, "KEEP({});", x[0]);
                self.unit()
            }
            Op::Raise => {
                self.expr(&Stg::Prim(op, l.to_vec()), To::Return);
                "0".into()
            }
            _ => unreachable!("{op:?}"),
        }
    }
}
