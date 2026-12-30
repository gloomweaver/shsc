//! Machine code through Cranelift, for development builds.
//!
//! Object layout (words): `header, ...` with the kind in the low byte of the
//! header, the constructor tag or arity in its upper half, and the numbers of
//! pointers and other fields between them (see gc.h). Pointers come first.
//!   constructor  header, fields
//!   function     header, code, captured
//!   thunk        header, code, captured (at least three words)
//!   partial application  header, code, arguments' number and kinds, function, arguments
//!   indirection  header, value
//! Code takes the closure itself first and returns an evaluated value. All
//! values travel as 64-bit integers; doubles are reinterpreted.
use crate::stg::*;
use cranelift_codegen::ir::condcodes::{FloatCC, IntCC};
use cranelift_codegen::ir::{
    types::*, AbiParam, Block, BlockArg, ExternalName, FuncRef, GlobalValue, GlobalValueData,
    InstBuilder, MemFlagsData, SigRef, Signature, StackSlotData, StackSlotKind, TrapCode, UserExternalName, UserFuncName, Value,
};
use cranelift_codegen::isa::{CallConv, TargetIsa};
use cranelift_codegen::settings::{self, Configurable};
use cranelift_codegen::Context;
use cranelift_frontend::{FunctionBuilder, FunctionBuilderContext, Switch};
use cranelift_module::{DataDescription, DataId, FuncId, Linkage, Module, ModuleReloc};
use cranelift_object::{ObjectBuilder, ObjectModule};
use cranelift_object::object::{SymbolFlags, SymbolScope};
use mid::core::{AltCon, ConId, Lit, V};
use mid::prim::Op;
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};

pub const CON: i64 = 0;
pub const FUN: i64 = 1;
pub const THUNK: i64 = 3;
pub const IND: i64 = 4;
/// Under evaluation; the upper half makes it easy to recognise on the stack.
pub const BLACKHOLE: i64 = 5 | 0x0b1ac401 << 32;
/// Kinds below this are evaluated.
const EVALUATED: i64 = 3;
/// Unknown calls pass at most this many arguments at once.
pub const WIDE: usize = 6;
/// Words that are allocated at once at most.
pub const MOST: usize = 2000;
/// Objects that hold bytes.
pub const BYTES: i64 = 8;
/// Bits of an address below the ones that tell the kind of memory.
const REGION: i64 = 36;
/// See `FIRST_REGION` in `rt/os.h`.
const NURSERY: i64 = if cfg!(target_os = "macos") { 257 } else { 1 };

pub fn header(kind: i64, hi: u32, ptrs: usize, raws: usize) -> i64 {
    assert!(ptrs < 0xfff && raws < 0x7ff, "object with {ptrs} + {raws} fields");
    kind | (hi as i64) << 32 | (ptrs as i64) << 8 | (raws as i64) << 20
}
/// A partial application, which describes itself.
pub fn pap_header(missing: u32) -> i64 {
    FUN | (missing as i64) << 32 | 0xfff << 8
}

/// Runtime functions, with their numbers of arguments.
const RT: [(&str, usize); 8] = [
    ("hs_refill", 1),
    ("hs_loop", 1),
    ("hs_raise", 2),
    ("hs_catch", 2),
    ("hs_new_array", 2),
    ("hs_write", 1),
    ("hs_loop_tick", 0),
    ("hs_update", 1),
];
const REFILL: usize = 0;
const LOOP: usize = 1;
const RAISE: usize = 2;
const CATCH: usize = 3;
const NEW_ARRAY: usize = 4;
const WRITE: usize = 5;
const TICK: usize = 6;
const UPDATE: usize = 7;

struct Ids {
    codes: Vec<FuncId>,
    rt: Vec<FuncId>,
    cfuns: Vec<CFun>,
    eval: FuncId,
    apply: Vec<FuncId>,
    /// Entry code of partial applications by (given, missing).
    paps: BTreeMap<(u32, u32), FuncId>,
    statics: HashMap<V, DataId>,
    nullary: Vec<Option<DataId>>,
    /// Those that something refers to.
    strs: Vec<Option<DataId>>,
    /// Where the next object goes, and the end of the space for it.
    heap: DataId,
    /// Set by the timer that switches threads.
    tick: DataId,
    /// Set before calls of C functions that are not `QUIET`.
    outside: DataId,
}

/// How to reach a C function.
enum CFun {
    Direct(FuncId),
    /// Declared with another signature, by its number in `shapes`.
    Through(FuncId, Signature),
    Address(FuncId, Signature),
    /// The address comes first among the arguments.
    Dynamic,
}

/// What a piece of generated code is for.
#[derive(Clone, Copy, PartialEq)]
pub enum Use {
    /// A program of its own.
    Program,
    /// The helpers, once for every later `Part`, up to an arity.
    Helpers(u32),
    /// Code that joins other code, which has the helpers already.
    Part,
}
/// Names of string literals start with it.
pub const STRING: &str = "shsc.str.";
/// Arities up to which helpers go at least.
pub const SHARED: u32 = 40;

pub fn target() -> std::sync::Arc<dyn TargetIsa> {
    let mut flags = settings::builder();
    for (k, v) in [
        ("opt_level", "speed"),
        ("is_pic", "true"),
        ("enable_verifier", if cfg!(debug_assertions) { "true" } else { "false" }),
        ("unwind_info", "false"),
        ("enable_probestack", "false"),
        // Tail calls need them on x86-64. AArch64 has them anyway.
        ("preserve_frame_pointers", "true"),
    ] {
        flags.set(k, v).unwrap();
    }
    cranelift_codegen::isa::lookup_by_name(&if cfg!(target_os = "macos") { "aarch64-apple-darwin".into() } else { format!("{}-unknown-linux-gnu", std::env::consts::ARCH) })
        .unwrap()
        .finish(settings::Flags::new(flags))
        .unwrap()
}

pub fn compile(p: &Program) -> Vec<u8> {
    object(|m, isa| {
        let (statics, _) = emit(p, m, isa, Use::Program);
        let exports = p.exports.iter().map(|(at, name, kinds)| {
            let Atom::Static(g) = p.keep[*at] else { panic!("an exported function is not at top level") };
            (statics[&g], &**name, &**kinds)
        });
        start(m, statics[&p.main], exports.collect());
        vec![]
    })
}
/// One part of a program, and the most parameters that it has to do with.
pub fn part(p: &Program) -> (Vec<u8>, u32) {
    let mut most = p.codes.iter().map(|c| c.params.len() as u32).max().unwrap_or(0);
    for c in &p.codes {
        c.body.visit(&mut |s| {
            if let Stg::Let(bs, _) = s {
                bs.iter().for_each(|b| if let Alloc::Pap(_, n, _) = b.1 { most = most.max(n) });
            }
        });
    }
    let code = object(|m, isa| {
        emit(p, m, isa, Use::Part);
        p.also.iter().map(|(s, c)| (s.clone(), code_id(p, *c as usize, m))).collect()
    });
    (code, most)
}
/// What a program of parts needs once: `main` by its symbol, functions for C with symbol,
/// name and types, and helpers for up to `most` parameters.
pub fn glue(main: &str, exported: &[(String, String, String)], most: u32) -> Vec<u8> {
    object(|m, isa| {
        emit(&Program::empty(), m, isa, Use::Helpers(most.max(SHARED)));
        let mut data = |s: &str| m.declare_data(s, Linkage::Import, true, false).unwrap();
        let main = data(main);
        let exported = exported.iter().map(|(s, name, kinds)| (data(s), &**name, &**kinds)).collect();
        start(m, main, exported);
        vec![]
    })
}

/// Gives a module of whichever kind the system needs to `f`, which returns more names for
/// functions that it has defined.
fn object(f: impl FnOnce(&mut dyn Module, &dyn TargetIsa) -> Vec<(String, FuncId)>) -> Vec<u8> {
    let isa = target();
    if cfg!(all(target_os = "linux", target_arch = "aarch64")) {
        let mut m = crate::elf::Module::new(isa.clone());
        let also = f(&mut m, &*isa);
        return m.finish(&also).unwrap();
    }
    let builder = ObjectBuilder::new(isa.clone(), "hs", cranelift_module::default_libcall_names()).unwrap();
    let mut m = ObjectModule::new(builder);
    let also = f(&mut m, &*isa);
    let mut o = m.finish();
    if cfg!(target_os = "macos") {
        // Objects that only this file knows go without a name: there are very many. The linker
        // leaves out names that begin with `l`, where the others have `_`.
        let own: Vec<_> = o.data_objects.values().filter_map(|d| d.filter(|d| d.1)).map(|d| d.0).collect();
        for s in own {
            let s = o.object.symbol_mut(s);
            if s.scope == SymbolScope::Compilation && s.name.first() == Some(&b'_') {
                s.name[0] = b'l';
            }
        }
    }
    for (name, f) in also {
        let s = o.object.symbol(o.function_symbol(f));
        let new = cranelift_object::object::write::Symbol {
            name: name.into_bytes(),
            scope: SymbolScope::Linkage,
            flags: SymbolFlags::None,
            ..*s
        };
        o.object.add_symbol(new);
    }
    o.emit().unwrap()
}
/// The name of code `i` in `emit`.
fn code_id(p: &Program, i: usize, m: &mut (impl Module + ?Sized)) -> FuncId {
    let c = &p.codes[i];
    let f = match &c.symbol {
        None => m.declare_function(&format!("{}.{i}", c.name), Linkage::Local, &tail_sig(c.params.len() + 1)),
        Some(s) => m.declare_function(s, if c.outside { Linkage::Import } else { Linkage::Hidden }, &tail_sig(c.params.len() + 1)),
    };
    f.unwrap()
}

/// What the runtime starts with, and what C calls.
fn start(m: &mut dyn Module, main_is: DataId, exported: Vec<(DataId, &str, &str)>) {
    let main = m.declare_data("hs_main", Linkage::Export, true, false).unwrap();
    let mut d = DataDescription::new();
    d.set_align(8);
    d.define(vec![0; 8].into_boxed_slice());
    let r = m.declare_data_in_data(main_is, &mut d);
    d.write_data_addr(0, r, 0);
    m.define_data(main, &d).unwrap();
    exports(m, exported);
}

fn export_sig(kinds: &str) -> Signature {
    let (args, ret) = kinds.split_at(kinds.len() - 1);
    let mut s = call_sig(args.chars().map(Kind::of), Kind::of(ret.chars().next().unwrap()));
    for (p, k) in s.params.iter_mut().zip(args.chars()) {
        p.value_type = match k {
            'w' => I32,
            'h' => I16,
            'b' => I8,
            _ => p.value_type,
        };
    }
    s
}

/// The functions that C finds by name. Each puts its arguments into an array
/// with room for the result behind them, and lets the runtime call Haskell.
fn exports(m: &mut dyn Module, all: Vec<(DataId, &str, &str)>) {
    let run = c_sig(&[false, false], false);
    let run = m.declare_function("hs_exported", Linkage::Import, &run).unwrap();
    let mut fctx = FunctionBuilderContext::new();
    for (g, name, kinds) in all {
        let (args, ret) = kinds.split_at(kinds.len() - 1);
        let mut ctx = Context::new();
        ctx.func.signature = export_sig(kinds);
        let f = m.declare_function(name, Linkage::Export, &ctx.func.signature).unwrap();
        let mut b = FunctionBuilder::new(&mut ctx.func, &mut fctx);
        let block = b.create_block();
        b.append_block_params_for_function_params(block);
        b.switch_to_block(block);
        b.seal_all_blocks();
        let slot = StackSlotData::new(StackSlotKind::ExplicitSlot, kinds.len() as u32 * 8, 3);
        let slot = b.create_sized_stack_slot(slot);
        for (i, k) in args.chars().enumerate() {
            let mut v = b.block_params(block)[i];
            if k == 'f' {
                v = b.ins().fpromote(F64, v);
            }
            if matches!(k, 'w' | 'h' | 'b') {
                v = b.ins().uextend(I64, v);
            }
            b.ins().stack_store(I64, v, slot, i as i32 * 8);
        }
        let g = m.declare_data_in_func(g, b.func);
        let g = b.ins().symbol_value(I64, g);
        let a = b.ins().stack_addr(I64, slot, 0);
        let run = m.declare_func_in_func(run, b.func);
        b.ins().call(run, &[g, a]);
        let t = if matches!(ret, "f" | "d") { F64 } else { I64 };
        let mut r = b.ins().stack_load(I64, t, slot, args.len() as i32 * 8);
        if ret == "f" {
            r = b.ins().fdemote(F32, r);
        }
        b.ins().return_(&[r]);
        b.finalize(m.target_config());
        m.define_function(f, &mut ctx).unwrap();
    }
}

/// Generates code and data for `p` into `m`. Returns where the top-level
/// objects and the constructors without fields are.
pub fn emit<M: Module + ?Sized>(
    p: &Program,
    m: &mut M,
    isa: &dyn TargetIsa,
    how: Use,
) -> (HashMap<V, DataId>, Vec<Option<DataId>>) {
    // Names first, so that code can be made in any order.
    let sig = |n: usize| tail_sig(n);
    let codes = (0..p.codes.len()).map(|i| code_id(p, i, m)).collect();
    let import = |m: &mut M, name: &str, s: &Signature| m.declare_function(name, Linkage::Import, s).unwrap();
    let rt = RT.iter().map(|(n, k)| import(m, n, &c_sig(&vec![false; *k], false))).collect();
    let mut shapes: Vec<Option<Signature>> = vec![None; p.cfuns.len()];
    for c in &p.codes {
        c.body.visit(&mut |s| {
            if let Stg::CCall(f, args, r) = s {
                shapes[*f as usize] = Some(call_sig(args.iter().map(|a| a.1), *r));
            }
        });
    }
    // One name can be imported with several types, but is declared once.
    let mut declared: HashMap<&str, (FuncId, Signature)> = HashMap::new();
    if how == Use::Program {
        for (_, n, kinds) in &p.exports {
            let s = export_sig(kinds);
            declared.insert(n, (m.declare_function(n, Linkage::Export, &s).unwrap(), s));
        }
    }
    for (n, s) in p.cfuns.iter().zip(&shapes) {
        if let (Some(s), false) = (s, n.starts_with(['&', '*'])) {
            declared.entry(n).or_insert_with(|| (import(m, n, s), s.clone()));
        }
    }
    let cfuns = p
        .cfuns
        .iter()
        .zip(shapes)
        .map(|(n, s)| {
            let Some(s) = s.filter(|_| n != "*") else { return CFun::Dynamic };
            let name = n.strip_prefix('&').unwrap_or(n);
            let (f, t) = declared.entry(name).or_insert_with(|| (import(m, name, &s), s.clone())).clone();
            match name.len() < n.len() {
                true => CFun::Address(f, t),
                false if s == t => CFun::Direct(f),
                false => CFun::Through(f, t),
            }
        })
        .collect();
    let shared = match how {
        Use::Program => Linkage::Local,
        Use::Helpers(_) => Linkage::Export,
        Use::Part => Linkage::Import,
    };
    let eval = m.declare_function("hs_eval", shared, &sig(1)).unwrap();
    let apply = (1..=WIDE)
        .map(|n| m.declare_function(&format!("hs_apply{n}"), shared, &sig(n + 2)).unwrap())
        .collect();
    let mut want: BTreeSet<(u32, u32)> = BTreeSet::new();
    let mut arities: BTreeSet<u32> = p.codes.iter().filter(|c| !c.thunk).map(|c| c.params.len() as u32).collect();
    for c in &p.codes {
        c.body.visit(&mut |s| {
            if let Stg::Let(bs, _) = s {
                for (_, a) in bs {
                    if let Alloc::Pap(_, n, l) = a {
                        want.insert((l.len() as u32, *n));
                        arities.insert(*n);
                    }
                }
            }
        });
    }
    let most = match how {
        Use::Program => arities.last().copied().unwrap_or(1),
        Use::Helpers(n) => n,
        Use::Part => SHARED,
    };
    for given in (1..=WIDE as u32).filter(|_| how != Use::Part) {
        for missing in 1..most {
            // Some arity of at least this size gets us here.
            if given + missing <= most {
                want.insert((given, missing));
            }
        }
    }
    let paps = want
        .into_iter()
        .map(|(g, k)| {
            let l = if g as usize <= WIDE && g + k <= most { shared } else { Linkage::Local };
            let f = m.declare_function(&format!("hs_pap_{g}_{k}"), l, &sig(k as usize + 1)).unwrap();
            ((g, k), f)
        })
        .collect();
    let data = |m: &mut M, n: &str, w: bool| m.declare_data(n, Linkage::Local, w, false).unwrap();
    let mut statics: HashMap<V, DataId> = p
        .statics
        .iter()
        .enumerate()
        .map(|(i, (v, _))| match p.symbols.get(v) {
            None => (*v, data(m, &format!("{}.d{i}", p.names[v.0 as usize]), true)),
            Some(s) => (*v, m.declare_data(s, Linkage::Hidden, true, false).unwrap()),
        })
        .collect();
    statics.extend(p.outside.iter().map(|(v, s)| (*v, m.declare_data(s, Linkage::Import, true, false).unwrap())));
    let mut used = vec![false; p.strs.len()];
    p.each_atom(&mut |a| if let Atom::Str(i) = a { used[*i as usize] = true });
    let strs = used.iter().enumerate().map(|(i, u)| u.then(|| data(m, &format!("{STRING}{i}"), false))).collect();
    let nullary: Vec<Option<DataId>> = p
        .cons
        .iter()
        .enumerate()
        .map(|(i, k)| (k.fields == 0 && p.bare[i]).then(|| data(m, &format!("{}.k{i}", k.name), false)))
        .collect();
    let heap = m.declare_data("hs_heap", Linkage::Import, true, false).unwrap();
    let tick = m.declare_data("hs_tick", Linkage::Import, true, false).unwrap();
    let outside = m.declare_data("hs_outside", Linkage::Import, true, false).unwrap();
    let ids = Ids { codes, rt, cfuns, eval, apply, paps, statics, nullary, strs, heap, tick, outside };

    // Code, on several threads.
    let mut jobs: Vec<(FuncId, Job)> = Vec::new();
    jobs.extend(ids.codes.iter().enumerate().filter(|(i, _)| !p.codes[*i].outside).map(|(i, f)| (*f, Job::Code(i))));
    let ours = |f: &FuncId| m.declarations().get_function_decl(*f).linkage != Linkage::Import;
    jobs.extend(ids.paps.iter().filter(|(_, f)| ours(f)).map(|((g, k), f)| (*f, Job::Pap(*g as usize, *k as usize))));
    if how != Use::Part {
    jobs.push((ids.eval, Job::Eval));
    jobs.extend(ids.apply.iter().enumerate().map(|(i, f)| (*f, Job::Apply(i + 1))));
    for (n, name) in ["hs_enter_eval", "hs_enter_apply1", "hs_enter_apply2"].iter().enumerate() {
        let f = m.declare_function(name, Linkage::Export, &c_sig(&vec![false; n + 1], false)).unwrap();
        jobs.push((f, Job::Enter(n)));
    }
    let f = m.declare_function("hs_reraise", Linkage::Export, &sig(1)).unwrap();
    jobs.push((f, Job::Reraise));
    }
    let threads = std::thread::available_parallelism().map_or(1, |n| n.get()).min(8).min(jobs.len() / 32 + 1);
    let next = std::sync::atomic::AtomicUsize::new(0);
    let done: Vec<Vec<Made>> = std::thread::scope(|s| {
        let work = || {
            let mut out = Vec::new();
            let mut ctx = Context::new();
            let mut fctx = FunctionBuilderContext::new();
            loop {
                let at = next.fetch_add(16, std::sync::atomic::Ordering::Relaxed);
                if at >= jobs.len() {
                    return out;
                }
                for (f, job) in &jobs[at..jobs.len().min(at + 16)] {
                    out.push(make(p, &ids, isa, &mut ctx, &mut fctx, *f, job));
                }
            }
        };
        let hs: Vec<_> = (1..threads).map(|_| std::thread::Builder::new().stack_size(1 << 28).spawn_scoped(s, work).unwrap()).collect();
        let mut all = vec![work()];
        all.extend(hs.into_iter().map(|h| h.join().unwrap()));
        all
    });
    let mut done: Vec<Made> = done.into_iter().flatten().collect();
    done.sort_by_key(|d| d.func);
    for d in done {
        m.define_function_bytes(d.func, d.align, &d.bytes, &d.relocs).unwrap();
    }

    // Data.
    let word = |b: &mut Vec<u8>, n: i64| b.extend(n.to_le_bytes());
    for (v, s) in &p.statics {
        let mut d = DataDescription::new();
        d.set_align(16);
        let mut b = Vec::new();
        let mut refs: Vec<(u32, Result<FuncId, DataId>)> = Vec::new();
        match s {
            Static::Fun(c) => {
                word(&mut b, header(FUN, p.codes[*c as usize].params.len() as u32, 0, 0));
                word(&mut b, 0);
                refs.push((8, Ok(ids.codes[*c as usize])));
            }
            Static::Caf(c) => {
                [THUNK, 0, 0, 0].iter().for_each(|w| word(&mut b, *w));
                refs.push((8, Ok(ids.codes[*c as usize])));
            }
            Static::Con(k, l) => {
                let info = &p.cons[k.0 as usize];
                word(&mut b, header(CON, info.tag, 0, 0));
                let mut fields: Vec<_> = l.iter().zip(&info.slots).collect();
                fields.sort_by_key(|f| *f.1);
                for (a, _) in fields {
                    let at = b.len() as u32;
                    match a {
                        Atom::Int(n) => {
                            word(&mut b, *n);
                            continue;
                        }
                        Atom::Double(n) => {
                            word(&mut b, *n as i64);
                            continue;
                        }
                        Atom::Str(i) => refs.push((at, Err(ids.strs[*i as usize].unwrap()))),
                        Atom::Static(v) => refs.push((at, Err(ids.statics[v]))),
                        Atom::Nullary(k) => refs.push((at, Err(ids.nullary[k.0 as usize].unwrap()))),
                        Atom::Var(_) => unreachable!(),
                    }
                    word(&mut b, 0);
                }
            }
        }
        d.define(b.into_boxed_slice());
        for (at, r) in refs {
            match r {
                Ok(f) => {
                    let f = m.declare_func_in_data(f, &mut d);
                    d.write_function_addr(at, f);
                }
                Err(x) => {
                    let x = m.declare_data_in_data(x, &mut d);
                    d.write_data_addr(at, x, 0);
                }
            }
        }
        m.define_data(ids.statics[v], &d).unwrap();
    }
    for (k, id) in p.cons.iter().zip(&ids.nullary) {
        if let Some(id) = id {
            let mut d = DataDescription::new();
            d.set_align(16);
            d.define(header(CON, k.tag, 0, 0).to_le_bytes().to_vec().into_boxed_slice());
            m.define_data(*id, &d).unwrap();
        }
    }
    for (s, id) in p.strs.iter().zip(&ids.strs) {
        let Some(id) = *id else { continue };
        let mut d = DataDescription::new();
        let mut b = s.clone();
        b.push(0);
        d.define(b.into_boxed_slice());
        m.define_data(id, &d).unwrap();
    }
    (ids.statics, ids.nullary)
}

fn tail_sig(n: usize) -> Signature {
    let mut s = Signature::new(CallConv::Tail);
    s.params = vec![AbiParam::new(I64); n];
    s.returns.push(AbiParam::new(I64));
    s
}
/// C functions whose results depend on nothing but the program and files that it reads,
/// and that change nothing else; `rt.c` looks after files itself. All others are noted in
/// `hs_outside`, so one that is missing here only means that splices run more often.
const QUIET: &[&str] = &[
    "&free", "acos", "acosh", "asin", "asinh", "atan", "atan2", "atanh", "calloc", "cos", "cosh", "exp", "expm1",
    "fma", "free", "hs_add_finalizer", "hs_big_add", "hs_big_and", "hs_big_cmp", "hs_big_fits", "hs_big_from_double",
    "hs_big_from_hex", "hs_big_from_int", "hs_big_from_limbs", "hs_big_from_word", "hs_big_gcd", "hs_big_limbs",
    "hs_big_mul", "hs_big_negative", "hs_big_or", "hs_big_quot", "hs_big_rem", "hs_big_shl", "hs_big_show",
    "hs_big_shr", "hs_big_sub", "hs_big_to_double", "hs_big_to_int", "hs_big_xor", "hs_c_length", "hs_clone_array",
    "hs_close", "hs_compare", "hs_copy_array", "hs_decode", "hs_decoded", "hs_default_text", "hs_deref_stable_ptr",
    "hs_double_digits", "hs_double_exp", "hs_duplicate", "hs_duplicate_to", "hs_encode", "hs_errno", "hs_exit",
    "hs_fd_read", "hs_file", "hs_file_read", "hs_file_write", "hs_finalize", "hs_float_bits", "hs_float_digits",
    "hs_float_exp", "hs_float_from_bits", "hs_flush", "hs_fork", "hs_free_stable_ptr", "hs_gencat", "hs_get_mask",
    "hs_getc", "hs_handle_get", "hs_handle_set", "hs_hold", "hs_is_null", "hs_is_pinned", "hs_iswalnum",
    "hs_iswalpha", "hs_iswlower", "hs_iswprint", "hs_iswspace", "hs_iswupper", "hs_linux_errno", "hs_lock",
    "hs_looked_at", "hs_move", "hs_mvar_full", "hs_my_thread", "hs_new_bytes", "hs_new_mvar", "hs_new_pinned",
    "hs_new_raw", "hs_new_stable_ptr", "hs_open", "hs_open_fd", "hs_out_begin", "hs_out_char", "hs_out_end",
    "hs_pdep", "hs_peekc", "hs_pext", "hs_put_mvar", "hs_putc", "hs_read_double", "hs_read_mvar", "hs_ready",
    "hs_same", "hs_seek", "hs_set_bytes", "hs_set_errno", "hs_set_exception", "hs_set_mask", "hs_set_text",
    "hs_shrink", "hs_std_handle", "hs_stm_lock", "hs_stm_unlock", "hs_strerror", "hs_take_mvar", "hs_tell",
    "hs_thread_died", "hs_thread_id", "hs_thread_status", "hs_throw_to", "hs_towlower", "hs_towupper",
    "hs_try_put_mvar", "hs_unread", "hs_view_get", "hs_view_put", "hs_wide_quot", "hs_wide_rem", "hs_yield", "log",
    "log1p", "malloc", "memcmp", "memcpy", "memmove", "memset", "pow", "realloc", "sin", "sinh", "strlen", "tan",
    "tanh",
];

const C_CALLS: CallConv = if cfg!(target_os = "macos") { CallConv::AppleAarch64 } else { CallConv::SystemV };
fn c_sig(args: &[bool], ret: bool) -> Signature {
    let t = |d: bool| AbiParam::new(if d { F64 } else { I64 });
    let mut s = Signature::new(C_CALLS);
    s.params = args.iter().map(|d| t(*d)).collect();
    s.returns.push(t(ret));
    s
}

fn call_sig(args: impl Iterator<Item = Kind>, ret: Kind) -> Signature {
    let t = |k| AbiParam::new(match k {
        Kind::Int => I64,
        Kind::Double => F64,
        Kind::Float => F32,
    });
    let mut s = Signature::new(C_CALLS);
    s.params = args.map(t).collect();
    s.returns.push(t(ret));
    s
}

enum Job {
    Code(usize),
    Eval,
    Apply(usize),
    Pap(usize, usize),
    /// From C: evaluate, or apply to this many arguments.
    Enter(usize),
    /// Code of a thunk whose evaluation ended in an exception.
    Reraise,
}
struct Made {
    func: FuncId,
    align: u64,
    bytes: Vec<u8>,
    relocs: Vec<ModuleReloc>,
}

/// Returns by a jump, as `frames::RETURN` does and for the same reason.
fn far_returns(mut code: Vec<u8>) -> Vec<u8> {
    /// ldp x29, x30, [sp], #16 and ret.
    const END: [u8; 8] = [0xfd, 0x7b, 0xc1, 0xa8, 0xc0, 0x03, 0x5f, 0xd6];
    /// br x30
    const JUMP: [u8; 4] = [0xc0, 0x03, 0x1f, 0xd6];
    if cfg!(target_arch = "aarch64") {
        for i in (4..code.len().saturating_sub(3)).step_by(4) {
            if code[i - 4..i + 4] == END {
                code[i..i + 4].copy_from_slice(&JUMP);
            }
        }
    }
    code
}

fn make(
    p: &Program,
    ids: &Ids,
    isa: &dyn TargetIsa,
    ctx: &mut Context,
    fctx: &mut FunctionBuilderContext,
    func: FuncId,
    job: &Job,
) -> Made {
    ctx.clear();
    ctx.func.name = UserFuncName::user(0, func.as_u32());
    ctx.func.signature = match job {
        Job::Code(i) => tail_sig(p.codes[*i].params.len() + 1),
        Job::Eval | Job::Reraise => tail_sig(1),
        Job::Apply(n) => tail_sig(n + 2),
        Job::Pap(_, k) => tail_sig(k + 1),
        Job::Enter(n) => c_sig(&vec![false; n + 1], false),
    };
    let mut g = Gen {
        p,
        ids,
        b: FunctionBuilder::new(&mut ctx.func, fctx),
        env: HashMap::new(),
        joins: HashMap::new(),
        loops: HashSet::new(),
        funcs: HashMap::new(),
        datas: HashMap::new(),
        code: None,
        me: None,
        again: None,
    };
    let entry = g.b.create_block();
    g.b.append_block_params_for_function_params(entry);
    g.b.switch_to_block(entry);
    let params = g.b.block_params(entry).to_vec();
    match job {
        Job::Code(i) => g.function(*i, &params),
        Job::Eval => g.eval_code(params[0]),
        Job::Apply(_) => g.apply_code(&params),
        Job::Pap(given, _) => g.pap_code(*given, &params),
        Job::Reraise => {
            let (x, zero) = (g.load(params[0], 2), g.int(0));
            g.rt(RAISE, &[x, zero]);
            g.unreachable();
        }
        Job::Enter(n) => {
            let r = if *n == 0 {
                g.call(ids.eval, &params, tail_sig(1))
            } else {
                let mut l = params.clone();
                l.insert(1, g.b.ins().iconst(I64, 0));
                g.call(ids.apply[n - 1], &l, tail_sig(n + 2))
            };
            g.b.ins().return_(&[r]);
        }
    }
    g.b.seal_all_blocks();
    g.b.finalize(isa.frontend_config());
    if std::env::var_os("SHSC_CLIF").is_some() {
        if let Job::Code(i) = job {
            eprintln!("; {}.{i}\n{}", p.codes[*i].name, ctx.func.display());
        }
    }
    let error = ctx.compile(isa, &mut Default::default()).err().map(|e| format!("{:?}", e.inner));
    if let Some(e) = error {
        panic!("{e}\n{}", ctx.func.display());
    }
    let code = ctx.compiled_code().unwrap();
    let relocs =
        code.buffer.relocs().iter().map(|r| ModuleReloc::from_mach_reloc(r, &ctx.func, func)).collect();
    Made { func, align: code.buffer.min_alignment as u64, bytes: far_returns(code.code_buffer().to_vec()), relocs }
}

/// Where the value of an expression goes.
#[derive(Clone, Copy)]
enum To {
    Return,
    Block(Block),
}

struct Gen<'a> {
    p: &'a Program,
    ids: &'a Ids,
    b: FunctionBuilder<'a>,
    env: HashMap<V, Value>,
    joins: HashMap<V, Block>,
    loops: HashSet<V>,
    funcs: HashMap<FuncId, FuncRef>,
    datas: HashMap<DataId, GlobalValue>,
    code: Option<usize>,
    /// The thunk being evaluated.
    me: Option<Value>,
    /// Start of the function after its prologue, for calls to itself.
    again: Option<Block>,
}

const MEM: MemFlagsData = MemFlagsData::trusted();
/// Memory of C, at addresses that may be anything.
const ANY: MemFlagsData = MemFlagsData::new();

impl Gen<'_> {
    fn int(&mut self, n: i64) -> Value {
        self.b.ins().iconst(I64, n)
    }
    fn load(&mut self, p: Value, word: usize) -> Value {
        self.b.ins().load(I64, MEM, p, word as i32 * 8)
    }
    fn store(&mut self, x: Value, p: Value, word: usize) {
        self.b.ins().store(MEM, x, p, word as i32 * 8);
    }
    fn func(&mut self, f: FuncId, sig: Signature) -> FuncRef {
        if let Some(r) = self.funcs.get(&f) {
            return *r;
        }
        let local = sig.call_conv == CallConv::Tail;
        let sig = self.b.import_signature(sig);
        let n = self.b.func.declare_imported_user_function(UserExternalName::new(0, f.as_u32()));
        let r = self.b.import_function(cranelift_codegen::ir::ExtFuncData {
            name: ExternalName::user(n),
            signature: sig,
            colocated: local,
            patchable: false,
        });
        self.funcs.insert(f, r);
        r
    }
    fn data(&mut self, d: DataId, local: bool) -> Value {
        let g = match self.datas.get(&d) {
            Some(g) => *g,
            None => {
                let n = self.b.func.declare_imported_user_function(UserExternalName::new(1, d.as_u32()));
                let g = self.b.create_global_value(GlobalValueData::Symbol {
                    name: ExternalName::user(n),
                    offset: 0.into(),
                    colocated: local,
                    tls: false,
                });
                self.datas.insert(d, g);
                g
            }
        };
        self.b.ins().symbol_value(I64, g)
    }
    fn call(&mut self, f: FuncId, args: &[Value], sig: Signature) -> Value {
        let f = self.func(f, sig);
        let i = self.b.ins().call(f, args);
        self.b.inst_results(i)[0]
    }
    fn rt(&mut self, f: usize, args: &[Value]) -> Value {
        self.call(self.ids.rt[f], args, c_sig(&vec![false; args.len()], false))
    }
    fn unreachable(&mut self) {
        self.b.ins().trap(TrapCode::unwrap_user(1));
    }
    fn args(l: &[Value]) -> Vec<BlockArg> {
        l.iter().map(|v| BlockArg::Value(*v)).collect()
    }
    fn block(&mut self, params: usize) -> Block {
        let b = self.b.create_block();
        for _ in 0..params {
            self.b.append_block_param(b, I64);
        }
        b
    }
    fn cold(&mut self, params: usize) -> Block {
        let b = self.block(params);
        self.b.set_cold_block(b);
        b
    }
    fn jump(&mut self, b: Block, l: &[Value]) {
        self.b.ins().jump(b, &Self::args(l));
    }
    /// Branches on `c`; continues in the first block.
    fn branch(&mut self, c: Value, yes: Block, no: Block) {
        self.b.ins().brif(c, yes, &[], no, &[]);
        self.b.switch_to_block(yes);
    }
    fn kind(&mut self, p: Value) -> Value {
        self.b.ins().uload8(I64, MEM, p, 0)
    }
    fn high(&mut self, p: Value) -> Value {
        self.b.ins().uload32(MEM, p, 4)
    }

    // ----- helpers of every program -----

    fn eval_code(&mut self, p: Value) {
        let k = self.kind(p);
        let (thunk, not) = (self.block(0), self.block(0));
        let c = self.b.ins().icmp_imm_s(IntCC::Equal, k, THUNK);
        self.branch(c, thunk, not);
        let code = self.load(p, 1);
        let s = self.b.import_signature(tail_sig(1));
        self.b.ins().return_call_indirect(s, code, &[p]);
        self.b.switch_to_block(not);
        let (ind, not) = (self.block(0), self.block(0));
        let c = self.b.ins().icmp_imm_s(IntCC::Equal, k, IND);
        self.branch(c, ind, not);
        let v = self.load(p, 1);
        self.b.ins().return_(&[v]);
        self.b.switch_to_block(not);
        let (value, hole) = (self.block(0), self.cold(0));
        let c = self.b.ins().icmp_imm_s(IntCC::UnsignedLessThan, k, EVALUATED);
        self.branch(c, value, hole);
        self.b.ins().return_(&[p]);
        self.b.switch_to_block(hole);
        let v = self.rt(LOOP, &[p]);
        self.b.ins().return_(&[v]);
    }

    /// `f x1 .. xn` for a function of any arity. The second parameter has a bit
    /// for each argument that is not a pointer.
    fn apply_code(&mut self, params: &[Value]) {
        let n = params.len() - 2;
        let f = self.force(params[0]);
        let (raw, args) = (params[1], &params[2..]);
        let arity = self.high(f);
        let code = self.load(f, 1);
        let mut most = 0;
        for i in 1..=n {
            // Takes `i` of them.
            let (yes, no) = (self.block(0), self.block(0));
            let c = self.b.ins().icmp_imm_s(IntCC::Equal, arity, i as i64);
            self.branch(c, yes, no);
            let s = self.b.import_signature(tail_sig(i + 1));
            let mut l = vec![f];
            l.extend(&args[..i]);
            if i == n {
                self.b.ins().return_call_indirect(s, code, &l);
            } else {
                let r = self.b.ins().call_indirect(s, code, &l);
                let r = self.b.inst_results(r)[0];
                let rest = self.b.ins().ushr_imm_s(raw, i as i64);
                let mut l = vec![r, rest];
                l.extend(&args[i..]);
                let g = self.func(self.ids.apply[n - i - 1], tail_sig(l.len()));
                self.b.ins().return_call(g, &l);
            }
            self.b.switch_to_block(no);
        }
        // Too few arguments: remember them.
        let mut sw = Switch::new();
        let mut blocks = Vec::new();
        for ((g, k), id) in &self.ids.paps {
            if *g as usize == n {
                let b = self.block(0);
                sw.set_entry((g + k) as u128, b);
                blocks.push((b, *id, *k));
                most += 1;
            }
        }
        let bad = self.cold(0);
        if most == 0 {
            self.jump(bad, &[]);
        } else {
            sw.emit(&mut self.b, arity, bad);
        }
        for (b, id, k) in blocks {
            self.b.switch_to_block(b);
            let v = self.pap(f, id, k, raw, args);
            self.b.ins().return_(&[v]);
        }
        self.b.switch_to_block(bad);
        self.unreachable();
    }
    fn pap(&mut self, f: Value, entry: FuncId, missing: u32, raw: Value, args: &[Value]) -> Value {
        let p = self.alloc(args.len() + 4);
        let e = self.func(entry, tail_sig(missing as usize + 1));
        self.fill_pap(p, f, e, missing, raw, args);
        p
    }
    fn fill_pap(&mut self, p: Value, f: Value, entry: FuncRef, missing: u32, raw: Value, args: &[Value]) {
        let h = self.int(pap_header(missing));
        self.store(h, p, 0);
        let e = self.b.ins().func_addr(I64, entry);
        self.store(e, p, 1);
        let kinds = self.b.ins().ishl_imm_s(raw, 16);
        let kinds = self.b.ins().bor_imm_s(kinds, args.len() as i64);
        self.store(kinds, p, 2);
        self.store(f, p, 3);
        for (i, a) in args.iter().enumerate() {
            self.store(*a, p, i + 4);
        }
    }
    /// A bit for each argument that is not a pointer.
    fn raw(&self, l: &[Atom]) -> i64 {
        raw_bits(self.p, l)
    }
    fn pap_code(&mut self, given: usize, params: &[Value]) {
        let me = params[0];
        let mut l = vec![self.load(me, 3)];
        for i in 0..given {
            l.push(self.load(me, i + 4));
        }
        l.extend(&params[1..]);
        let code = self.load(l[0], 1);
        let s = self.b.import_signature(tail_sig(l.len()));
        self.b.ins().return_call_indirect(s, code, &l);
    }

    /// Space for objects, which must all be written before anything else is
    /// allocated.
    fn alloc(&mut self, words: usize) -> Value {
        self.alloc_all(&[words])[0]
    }
    /// The same for several objects next to each other. Their addresses are
    /// parameters of a block, because Cranelift computes sums with a constant
    /// again where they are used: only the first object would be on the stack
    /// for the collector to see.
    fn alloc_all(&mut self, sizes: &[usize]) -> Vec<Value> {
        let words: usize = sizes.iter().sum();
        assert!(words <= MOST, "object of {words} words");
        let heap = self.data(self.ids.heap, false);
        let p = self.load(heap, 0);
        let end = self.b.ins().iadd_imm_s(p, words as i64 * 8);
        let limit = self.load(heap, 1);
        let (some, none, done) = (self.block(0), self.cold(0), self.block(sizes.len()));
        let c = self.b.ins().icmp(IntCC::UnsignedGreaterThan, end, limit);
        self.branch(c, none, some);
        self.b.switch_to_block(none);
        let n = self.int(words as i64);
        let q = self.rt(REFILL, &[n]);
        let l = self.places(q, sizes);
        self.jump(done, &l);
        self.b.switch_to_block(some);
        self.store(end, heap, 0);
        let l = self.places(p, sizes);
        self.jump(done, &l);
        self.b.switch_to_block(done);
        self.b.block_params(done).to_vec()
    }
    fn places(&mut self, mut p: Value, sizes: &[usize]) -> Vec<Value> {
        let mut l = vec![p];
        for n in &sizes[..sizes.len() - 1] {
            p = self.b.ins().iadd_imm_s(p, *n as i64 * 8);
            l.push(p);
        }
        l
    }
    /// Tells the collector when an object outside the nursery has changed, by
    /// a call of `f` with the place.
    fn barrier(&mut self, p: Value, f: usize, place: impl FnOnce(&mut Self) -> Value) {
        let r = self.b.ins().ushr_imm_s(p, REGION);
        let (old, done) = (self.cold(0), self.block(0));
        let c = self.b.ins().icmp_imm_s(IntCC::Equal, r, NURSERY);
        self.branch(c, done, old);
        self.b.switch_to_block(old);
        let at = place(self);
        self.rt(f, &[at]);
        self.jump(done, &[]);
        self.b.switch_to_block(done);
    }

    fn force(&mut self, p: Value) -> Value {
        let k = self.kind(p);
        let (slow, done) = (self.block(0), self.block(1));
        let c = self.b.ins().icmp_imm_s(IntCC::UnsignedLessThan, k, EVALUATED);
        self.b.ins().brif(c, done, &Self::args(&[p]), slow, &[]);
        self.b.switch_to_block(slow);
        let v = self.call(self.ids.eval, &[p], tail_sig(1));
        self.jump(done, &[v]);
        self.b.switch_to_block(done);
        self.b.block_params(done)[0]
    }

    // ----- code of the program -----

    fn function(&mut self, i: usize, params: &[Value]) {
        let p = self.p;
        let c = &p.codes[i];
        self.code = Some(i);
        let me = params[0];
        self.env.insert(c.me, me);
        for (k, v) in c.captures.iter().enumerate() {
            let x = self.load(me, k + 2);
            self.env.insert(*v, x);
        }
        if c.thunk {
            // Being evaluated; what it refers to may be freed meanwhile.
            let ptrs = c.captures.iter().filter(|v| !p.raw[v.0 as usize]).count();
            let shape = header(0, 0, ptrs, c.captures.len() - ptrs);
            let h = self.int(BLACKHOLE | shape);
            self.store(h, me, 0);
            let zero = self.int(0);
            for k in 0..ptrs {
                self.store(zero, me, k + 2);
            }
            self.me = Some(me);
            let done = self.block(1);
            self.expr(&c.body, To::Block(done));
            self.b.switch_to_block(done);
            let v = self.b.block_params(done)[0];
            self.store(v, me, 1);
            let h = self.int(IND | shape);
            self.store(h, me, 0);
            self.barrier(me, UPDATE, |_| me);
            self.b.ins().return_(&[v]);
            return;
        }
        let again = self.block(c.params.len());
        self.jump(again, &params[1..]);
        self.b.switch_to_block(again);
        self.again = Some(again);
        for (v, x) in c.params.iter().zip(self.b.block_params(again).to_vec()) {
            self.env.insert(*v, x);
        }
        self.expr(&c.body, To::Return);
    }

    fn atom(&mut self, a: Atom) -> Value {
        match a {
            // A function without captures that names itself: direct calls do not
            // pass it.
            Atom::Var(v) if self.ids.statics.contains_key(&v) => self.data(self.ids.statics[&v], true),
            Atom::Var(v) => match self.env.get(&v) {
                Some(x) => *x,
                None => panic!("{}: no value for {}", self.p.codes[self.code.unwrap()].name, self.p.names[v.0 as usize]),
            },
            Atom::Int(n) => self.int(n),
            Atom::Double(n) => self.int(n as i64),
            Atom::Str(i) => self.data(self.ids.strs[i as usize].unwrap(), true),
            Atom::Static(v) => self.data(self.ids.statics[&v], true),
            Atom::Nullary(k) => self.data(self.ids.nullary[k.0 as usize].unwrap(), true),
        }
    }
    fn atoms(&mut self, l: &[Atom]) -> Vec<Value> {
        l.iter().map(|a| self.atom(*a)).collect()
    }
    fn double(&mut self, a: Atom) -> Value {
        if let Atom::Double(n) = a {
            return self.b.ins().f64const(f64::from_bits(n));
        }
        let x = self.atom(a);
        self.b.ins().bitcast(F64, cranelift_codegen::ir::MemFlagsData::new(), x)
    }
    fn bits(&mut self, x: Value) -> Value {
        self.b.ins().bitcast(I64, cranelift_codegen::ir::MemFlagsData::new(), x)
    }

    fn give(&mut self, v: Value, to: To) {
        match to {
            To::Return => {
                self.b.ins().return_(&[v]);
            }
            To::Block(b) => self.jump(b, &[v]),
        }
    }

    fn expr(&mut self, mut s: &Stg, to: To) {
        // Tables written as lists have thousands of these inside of each other.
        while let Stg::Let(bs, b) = s {
            self.lets(bs);
            s = b;
        }
        match s {
            Stg::Case(s, v, alts, d) => self.case(s, *v, alts, d.as_deref(), to),
            Stg::Join(j, vs, r, b, rec) => {
                let blk = self.block(vs.len());
                self.joins.insert(*j, blk);
                // The body comes first in the usual order of execution.
                if *rec {
                    self.loops.insert(*j);
                    self.expr(b, to);
                    self.join(vs, blk, r, to);
                } else {
                    self.expr(b, to);
                    self.join(vs, blk, r, to);
                }
            }
            Stg::Jump(j, l) => {
                let l = self.atoms(l);
                let b = self.joins[j];
                if self.loops.contains(j) {
                    self.let_others_run();
                }
                self.jump(b, &l);
            }
            Stg::Prim(Op::Raise, l) => {
                let x = self.atom(l[0]);
                let me = self.me.unwrap_or_else(|| self.b.ins().iconst(I64, 0));
                self.rt(RAISE, &[x, me]);
                self.unreachable();
            }
            _ => {
                if let To::Return = to {
                    if self.tail(s) {
                        return;
                    }
                }
                let v = self.value(s);
                self.give(v, to);
            }
        }
    }
    fn join(&mut self, vs: &[V], blk: Block, r: &Stg, to: To) {
        self.b.switch_to_block(blk);
        for (v, x) in vs.iter().zip(self.b.block_params(blk).to_vec()) {
            self.env.insert(*v, x);
        }
        self.expr(r, to);
    }

    /// On the way back to the start of a loop, which may allocate nothing.
    fn let_others_run(&mut self) {
        let p = self.data(self.ids.tick, false);
        let t = self.b.ins().load(cranelift_codegen::ir::types::I32, MEM, p, 0);
        let (yes, no) = (self.cold(0), self.block(0));
        self.b.ins().brif(t, yes, &[], no, &[]);
        self.b.switch_to_block(yes);
        self.rt(TICK, &[]);
        self.jump(no, &[]);
        self.b.switch_to_block(no);
    }
    /// Calls in tail position.
    fn tail(&mut self, s: &Stg) -> bool {
        match s {
            Stg::Eval(a) => {
                let p = self.atom(*a);
                let k = self.kind(p);
                let (yes, no) = (self.block(0), self.block(0));
                let c = self.b.ins().icmp_imm_s(IntCC::UnsignedLessThan, k, EVALUATED);
                self.branch(c, yes, no);
                self.b.ins().return_(&[p]);
                self.b.switch_to_block(no);
                let f = self.func(self.ids.eval, tail_sig(1));
                self.b.ins().return_call(f, &[p]);
            }
            Stg::Call(c, own, l) => {
                let l2 = self.atoms(l);
                let me = self.p.codes[*c as usize].me;
                if self.code == Some(*c as usize) && own.is_none_or(|a| a == Atom::Var(me)) {
                    let b = self.again.unwrap();
                    self.let_others_run();
                    self.jump(b, &l2);
                    return true;
                }
                let mut args = vec![self.own(*own)];
                args.extend(l2);
                let f = self.func(self.ids.codes[*c as usize], tail_sig(args.len()));
                self.b.ins().return_call(f, &args);
            }
            Stg::Apply(f, l) if l.len() <= WIDE => {
                let raw = self.raw(l);
                let f = self.atom(*f);
                let l = self.atoms(l);
                let (s, code, slow) = self.direct(f, &l);
                let mut args = vec![f];
                args.extend(&l);
                self.b.ins().return_call_indirect(s, code, &args);
                self.b.switch_to_block(slow);
                args.insert(1, self.b.ins().iconst(I64, raw));
                let g = self.func(self.ids.apply[l.len() - 1], tail_sig(args.len()));
                self.b.ins().return_call(g, &args);
            }
            _ => return false,
        }
        true
    }
    fn own(&mut self, a: Option<Atom>) -> Value {
        match a {
            Some(a) => self.atom(a),
            None => self.int(0),
        }
    }
    /// Is `f` a function of exactly these arguments? Continues where it is.
    fn direct(&mut self, f: Value, l: &[Value]) -> (SigRef, Value, Block) {
        // Zero for thunks and indirections, and odd for ones under evaluation.
        let arity = self.high(f);
        let (yes, slow) = (self.block(0), self.block(0));
        let c = self.b.ins().icmp_imm_s(IntCC::Equal, arity, l.len() as i64);
        self.branch(c, yes, slow);
        let code = self.load(f, 1);
        (self.b.import_signature(tail_sig(l.len() + 1)), code, slow)
    }

    /// Expressions without inner control flow of their own.
    fn value(&mut self, s: &Stg) -> Value {
        match s {
            Stg::Atom(a) => self.atom(*a),
            Stg::Eval(a) => {
                let p = self.atom(*a);
                self.force(p)
            }
            Stg::Con(k, l) => self.con(*k, l),
            Stg::Prim(op, l) => self.prim(*op, l),
            Stg::CCall(f, l, ret) => self.c_call(*f, l, *ret),
            Stg::Call(c, own, l) => {
                let mut args = vec![self.own(*own)];
                args.extend(self.atoms(l));
                let n = args.len();
                self.call(self.ids.codes[*c as usize], &args, tail_sig(n))
            }
            Stg::Apply(f, l) => {
                let mut f = self.atom(*f);
                let all = self.atoms(l);
                for (l, atoms) in all.chunks(WIDE).zip(l.chunks(WIDE)) {
                    let done = self.block(1);
                    let (s, code, slow) = self.direct(f, l);
                    let mut args = vec![f];
                    args.extend(l);
                    let r = self.b.ins().call_indirect(s, code, &args);
                    let r = self.b.inst_results(r)[0];
                    self.jump(done, &[r]);
                    self.b.switch_to_block(slow);
                    let raw = self.raw(atoms);
                    args.insert(1, self.b.ins().iconst(I64, raw));
                    let r = self.call(self.ids.apply[l.len() - 1], &args, tail_sig(args.len()));
                    self.jump(done, &[r]);
                    self.b.switch_to_block(done);
                    f = self.b.block_params(done)[0];
                }
                f
            }
            _ => {
                let done = self.block(1);
                self.expr(s, To::Block(done));
                self.b.switch_to_block(done);
                self.b.block_params(done)[0]
            }
        }
    }
    fn c_call(&mut self, f: u32, l: &[(Atom, Kind)], ret: Kind) -> Value {
        let mut args = Vec::new();
        for (a, k) in l {
            args.push(match k {
                Kind::Int => self.atom(*a),
                Kind::Double => self.double(*a),
                Kind::Float => {
                    let x = self.double(*a);
                    self.b.ins().fdemote(F32, x)
                }
            });
        }
        let kinds = l.iter().map(|a| a.1);
        let all = self.ids;
        if !QUIET.contains(&self.p.cfuns[f as usize].as_str()) {
            let at = self.data(all.outside, false);
            let one = self.b.ins().iconst(I8, 1);
            self.b.ins().store(MEM, one, at, 0);
        }
        let i = match &all.cfuns[f as usize] {
            CFun::Direct(f) => {
                let f = self.func(*f, call_sig(kinds, ret));
                self.b.ins().call(f, &args)
            }
            CFun::Address(f, s) => {
                let f = self.func(*f, s.clone());
                return self.b.ins().func_addr(I64, f);
            }
            CFun::Through(f, s) => {
                let f = self.func(*f, s.clone());
                let f = self.b.ins().func_addr(I64, f);
                let s = self.b.import_signature(call_sig(kinds, ret));
                self.b.ins().call_indirect(s, f, &args)
            }
            CFun::Dynamic => {
                let s = self.b.import_signature(call_sig(kinds.skip(1), ret));
                self.b.ins().call_indirect(s, args[0], &args[1..])
            }
        };
        let r = self.b.inst_results(i)[0];
        match ret {
            Kind::Int => r,
            Kind::Double => self.bits(r),
            Kind::Float => {
                let r = self.b.ins().fpromote(F64, r);
                self.bits(r)
            }
        }
    }
    fn con_header(&self, k: ConId) -> i64 {
        let info = &self.p.cons[k.0 as usize];
        header(CON, info.tag, info.ptrs as usize, info.slots.len() - info.ptrs as usize)
    }
    fn con(&mut self, k: ConId, l: &[Atom]) -> Value {
        let p = self.alloc(l.len() + 1);
        self.fill_con(p, k, l);
        p
    }
    fn fill_con(&mut self, p: Value, k: ConId, l: &[Atom]) {
        let h = self.int(self.con_header(k));
        self.store(h, p, 0);
        let all = self.p;
        for (a, slot) in l.iter().zip(&all.cons[k.0 as usize].slots) {
            let x = self.atom(*a);
            self.store(x, p, *slot as usize + 1);
        }
    }

    fn lets(&mut self, bs: &[(V, Alloc)]) {
        let sizes: Vec<usize> = bs.iter().map(|b| b.1.words()).collect();
        if sizes.iter().sum::<usize>() <= MOST {
            let l = self.alloc_all(&sizes);
            self.env.extend(bs.iter().map(|b| b.0).zip(l));
        } else {
            // One by one: they pass for bytes until all of them are there.
            for (v, a) in bs {
                let p = self.alloc(a.words());
                let h = self.int(BYTES | (a.words() as i64) << 8);
                self.store(h, p, 0);
                self.env.insert(*v, p);
            }
        }
        for (v, a) in bs {
            let p = self.env[v];
            match a {
                Alloc::Con(k, l) => self.fill_con(p, *k, l),
                Alloc::Fun(c, l) | Alloc::Thunk(c, l) => {
                    let code = &self.p.codes[*c as usize];
                    let n = code.params.len();
                    let ptrs = l.iter().filter(|v| !self.p.raw[v.0 as usize]).count();
                    let kind = if code.thunk { THUNK } else { FUN };
                    let h = self.int(header(kind, n as u32, ptrs, l.len() - ptrs));
                    self.store(h, p, 0);
                    let f = self.func(self.ids.codes[*c as usize], tail_sig(n + 1));
                    let f = self.b.ins().func_addr(I64, f);
                    self.store(f, p, 1);
                    for (i, w) in l.iter().enumerate() {
                        let x = self.atom(Atom::Var(*w));
                        self.store(x, p, i + 2);
                    }
                }
                Alloc::Pap(f, missing, l) => {
                    let raw = self.raw(l);
                    let raw = self.int(raw);
                    let f = self.atom(*f);
                    let e = self.ids.paps[&(l.len() as u32, *missing)];
                    let e = self.func(e, tail_sig(*missing as usize + 1));
                    let l = self.atoms(l);
                    self.fill_pap(p, f, e, *missing, raw, &l);
                }
            }
        }
    }

    fn case(&mut self, s: &Stg, v: V, alts: &[Alt], d: Option<&Stg>, to: To) {
        // Comparisons branch directly.
        if let (Stg::Prim(op, l), true) = (s, !alts.is_empty()) {
            if let Some(c) = self.compare(*op, l) {
                let pick = |n: i64| {
                    let hit = alts.iter().find(|a| a.con == AltCon::Lit(Lit::Int(n)));
                    hit.map(|a| &a.body).or(d)
                };
                let (yes, no) = (self.block(0), self.block(0));
                self.b.ins().brif(c, yes, &[], no, &[]);
                for (blk, n) in [(no, 0), (yes, 1)] {
                    self.b.switch_to_block(blk);
                    let x = self.int(n);
                    self.env.insert(v, x);
                    match pick(n) {
                        Some(e) => self.expr(e, to),
                        None => self.unreachable(),
                    }
                }
                return;
            }
        }
        let x = self.value(s);
        self.env.insert(v, x);
        if alts.is_empty() {
            return self.expr(d.unwrap(), to);
        }
        if let AltCon::Lit(Lit::Double(_)) = alts[0].con {
            let y = self.b.ins().bitcast(F64, cranelift_codegen::ir::MemFlagsData::new(), x);
            for a in alts {
                let AltCon::Lit(Lit::Double(n)) = a.con else { unreachable!() };
                let k = self.b.ins().f64const(f64::from_bits(n));
                let c = self.b.ins().fcmp(FloatCC::Equal, y, k);
                let (yes, no) = (self.block(0), self.block(0));
                self.branch(c, yes, no);
                self.expr(&a.body, to);
                self.b.switch_to_block(no);
            }
            return match d {
                Some(d) => self.expr(d, to),
                None => self.unreachable(),
            };
        }
        if let AltCon::Con(k) = alts[0].con {
            if self.p.cons[k.0 as usize].family == 1 {
                return self.alt(x, &alts[0], to);
            }
        }
        let on = match alts[0].con {
            AltCon::Con(_) => self.high(x),
            _ => x,
        };
        let key = |a: &Alt| match a.con {
            AltCon::Con(k) => self.p.cons[k.0 as usize].tag as i64,
            AltCon::Lit(Lit::Int(n)) => n,
            _ => unreachable!(),
        };
        let keys: Vec<i64> = alts.iter().map(key).collect();
        let blocks: Vec<Block> = alts.iter().map(|_| self.block(0)).collect();
        // The last constructor needs no test if there is nothing else.
        let other = match (d, alts[0].con) {
            (None, AltCon::Con(_)) => *blocks.last().unwrap(),
            _ => self.block(0),
        };
        let tested = if other == *blocks.last().unwrap() { alts.len() - 1 } else { alts.len() };
        if tested == 0 {
            self.jump(other, &[]);
        } else if tested == 1 {
            let c = self.b.ins().icmp_imm_s(IntCC::Equal, on, keys[0]);
            self.b.ins().brif(c, blocks[0], &[], other, &[]);
        } else {
            let mut sw = Switch::new();
            for i in 0..tested {
                sw.set_entry(keys[i] as u64 as u128, blocks[i]);
            }
            sw.emit(&mut self.b, on, other);
        }
        for (a, b) in alts.iter().zip(&blocks) {
            self.b.switch_to_block(*b);
            self.alt(x, a, to);
        }
        if tested == alts.len() {
            self.b.switch_to_block(other);
            match d {
                Some(d) => self.expr(d, to),
                None => self.unreachable(),
            }
        }
    }
    fn alt(&mut self, x: Value, a: &Alt, to: To) {
        let AltCon::Con(k) = a.con else { return self.expr(&a.body, to) };
        let all = self.p;
        for (slot, v) in all.cons[k.0 as usize].slots.iter().zip(&a.vars) {
            if let Some(v) = v {
                let f = self.load(x, *slot as usize + 1);
                self.env.insert(*v, f);
            }
        }
        self.expr(&a.body, to);
    }

    fn compare(&mut self, op: Op, l: &[Atom]) -> Option<Value> {
        let int = match op {
            Op::IntEq | Op::PtrEq => IntCC::Equal,
            Op::IntNe => IntCC::NotEqual,
            Op::IntLt => IntCC::SignedLessThan,
            Op::IntLe => IntCC::SignedLessThanOrEqual,
            Op::IntGt => IntCC::SignedGreaterThan,
            Op::IntGe => IntCC::SignedGreaterThanOrEqual,
            Op::WordLt => IntCC::UnsignedLessThan,
            Op::WordLe => IntCC::UnsignedLessThanOrEqual,
            _ => {
                let cc = match op {
                    Op::DoubleEq => FloatCC::Equal,
                    Op::DoubleNe => FloatCC::NotEqual,
                    Op::DoubleLt => FloatCC::LessThan,
                    Op::DoubleLe => FloatCC::LessThanOrEqual,
                    Op::DoubleGt => FloatCC::GreaterThan,
                    Op::DoubleGe => FloatCC::GreaterThanOrEqual,
                    _ => return None,
                };
                let (a, b) = (self.double(l[0]), self.double(l[1]));
                return Some(self.b.ins().fcmp(cc, a, b));
            }
        };
        let (a, b) = (self.atom(l[0]), self.atom(l[1]));
        Some(self.b.ins().icmp(int, a, b))
    }

    fn prim(&mut self, op: Op, l: &[Atom]) -> Value {
        if let Some(c) = self.compare(op, l) {
            return self.b.ins().uextend(I64, c);
        }
        let narrow = |s: &mut Self, t, signed| {
            let x = s.atom(l[0]);
            let y = s.b.ins().ireduce(t, x);
            if signed { s.b.ins().sextend(I64, y) } else { s.b.ins().uextend(I64, y) }
        };
        // Element `i` of an array: header, size, elements.
        let slot = |s: &mut Self, shift: i64| {
            let (p, i) = (s.atom(l[0]), s.atom(l[1]));
            let o = s.b.ins().ishl_imm_s(i, shift);
            s.b.ins().iadd(p, o)
        };
        match op {
            Op::IntAdd | Op::IntSub | Op::IntMul | Op::IntQuot | Op::IntRem | Op::IntAnd | Op::IntOr
            | Op::IntXor | Op::IntShl | Op::IntSra | Op::IntSrl | Op::WordQuot | Op::WordRem => {
                let (a, b) = (self.atom(l[0]), self.atom(l[1]));
                let i = self.b.ins();
                match op {
                    Op::IntAdd => i.iadd(a, b),
                    Op::IntSub => i.isub(a, b),
                    Op::IntMul => i.imul(a, b),
                    Op::IntQuot => i.sdiv(a, b),
                    Op::IntRem => i.srem(a, b),
                    Op::IntAnd => i.band(a, b),
                    Op::IntOr => i.bor(a, b),
                    Op::IntXor => i.bxor(a, b),
                    Op::IntShl => i.ishl(a, b),
                    Op::IntSra => i.sshr(a, b),
                    Op::IntSrl => i.ushr(a, b),
                    Op::WordQuot => i.udiv(a, b),
                    _ => i.urem(a, b),
                }
            }
            Op::IntMulHi | Op::WordMulHi => {
                let (a, b) = (self.atom(l[0]), self.atom(l[1]));
                if op == Op::IntMulHi { self.b.ins().smulhi(a, b) } else { self.b.ins().umulhi(a, b) }
            }
            Op::IntNeg | Op::IntNot | Op::IntPopcnt | Op::IntClz | Op::IntCtz | Op::IntBswap | Op::IntBitrev => {
                let a = self.atom(l[0]);
                let i = self.b.ins();
                match op {
                    Op::IntNeg => i.ineg(a),
                    Op::IntNot => i.bnot(a),
                    Op::IntPopcnt => i.popcnt(a),
                    Op::IntClz => i.clz(a),
                    Op::IntBswap => i.bswap(a),
                    Op::IntBitrev => i.bitrev(a),
                    _ => i.ctz(a),
                }
            }
            Op::IntAddOv | Op::IntSubOv => {
                let (a, b) = (self.atom(l[0]), self.atom(l[1]));
                // The sign of the result is wrong for its operands.
                let (r, y) = if op == Op::IntAddOv {
                    let r = self.b.ins().iadd(a, b);
                    (r, self.b.ins().bxor(r, b))
                } else {
                    let r = self.b.ins().isub(a, b);
                    (r, self.b.ins().bxor(a, b))
                };
                let x = self.b.ins().bxor(r, a);
                let x = self.b.ins().band(x, y);
                self.b.ins().ushr_imm_s(x, 63)
            }
            Op::IntMulOv => {
                let (a, b) = (self.atom(l[0]), self.atom(l[1]));
                let lo = self.b.ins().imul(a, b);
                let hi = self.b.ins().smulhi(a, b);
                let s = self.b.ins().sshr_imm_s(lo, 63);
                let c = self.b.ins().icmp(IntCC::NotEqual, hi, s);
                self.b.ins().uextend(I64, c)
            }
            Op::NarrowS8 => narrow(self, I8, true),
            Op::NarrowS16 => narrow(self, I16, true),
            Op::NarrowS32 => narrow(self, I32, true),
            Op::NarrowU8 => narrow(self, I8, false),
            Op::NarrowU16 => narrow(self, I16, false),
            Op::NarrowU32 => narrow(self, I32, false),
            Op::DoubleAdd | Op::DoubleSub | Op::DoubleMul | Op::DoubleDiv => {
                let (a, b) = (self.double(l[0]), self.double(l[1]));
                let i = self.b.ins();
                let r = match op {
                    Op::DoubleAdd => i.fadd(a, b),
                    Op::DoubleSub => i.fsub(a, b),
                    Op::DoubleMul => i.fmul(a, b),
                    _ => i.fdiv(a, b),
                };
                self.bits(r)
            }
            Op::DoubleNeg | Op::DoubleAbs | Op::DoubleSqrt => {
                let a = self.double(l[0]);
                let i = self.b.ins();
                let r = match op {
                    Op::DoubleNeg => i.fneg(a),
                    Op::DoubleAbs => i.fabs(a),
                    _ => i.sqrt(a),
                };
                self.bits(r)
            }
            Op::IntToDouble => {
                let a = self.atom(l[0]);
                let r = self.b.ins().fcvt_from_sint(F64, a);
                self.bits(r)
            }
            Op::WordToDouble => {
                let a = self.atom(l[0]);
                let r = self.b.ins().fcvt_from_uint(F64, a);
                self.bits(r)
            }
            Op::DoubleToInt => {
                let a = self.double(l[0]);
                self.b.ins().fcvt_to_sint_sat(I64, a)
            }
            Op::DoubleToFloat => {
                let a = self.double(l[0]);
                let a = self.b.ins().fdemote(F32, a);
                let a = self.b.ins().fpromote(F64, a);
                self.bits(a)
            }
            // Doubles already travel as their bits.
            Op::DoubleBits | Op::DoubleFromBits | Op::Cast | Op::UnsafeCoerce | Op::FloatToDouble => {
                self.atom(l[0])
            }
            Op::IndexU8 => {
                let (p, i) = (self.atom(l[0]), self.atom(l[1]));
                let p = self.b.ins().iadd(p, i);
                self.b.ins().uload8(I64, MEM, p, 0)
            }
            Op::DataToTag => {
                let x = self.atom(l[0]);
                let x = self.force(x);
                self.high(x)
            }
            Op::World => self.int(0),
            Op::Live(at) => self.int(at as i64),
            Op::Catch => {
                let (a, b) = (self.atom(l[0]), self.atom(l[1]));
                self.rt(CATCH, &[a, b])
            }
            Op::NewMutVar => {
                let x = self.atom(l[0]);
                let p = self.alloc(2);
                let h = self.int(header(CON, 0, 1, 0));
                self.store(h, p, 0);
                self.store(x, p, 1);
                p
            }
            Op::ReadMutVar | Op::SizeArray | Op::SizeBytes => {
                let p = self.atom(l[0]);
                self.load(p, 1)
            }
            Op::WriteMutVar => {
                let (p, x) = (self.atom(l[0]), self.atom(l[1]));
                self.store(x, p, 1);
                self.barrier(p, WRITE, |s| s.b.ins().iadd_imm_s(p, 8));
                self.atom(Atom::Nullary(self.p.unit))
            }
            Op::NewArray => {
                let (n, x) = (self.atom(l[0]), self.atom(l[1]));
                self.rt(NEW_ARRAY, &[n, x])
            }
            Op::ReadArray | Op::IndexArray | Op::BytesReadI64 | Op::BytesReadF64 => {
                let p = slot(self, 3);
                self.load(p, 2)
            }
            Op::WriteArray => {
                let p = slot(self, 3);
                let x = self.atom(l[2]);
                self.store(x, p, 2);
                // Never an address outside the nursery for an array in it.
                self.barrier(p, WRITE, |s| s.b.ins().iadd_imm_s(p, 16));
                self.atom(Atom::Nullary(self.p.unit))
            }
            Op::BytesWriteI64 | Op::BytesWriteF64 => {
                let p = slot(self, 3);
                let x = self.atom(l[2]);
                self.store(x, p, 2);
                self.atom(Atom::Nullary(self.p.unit))
            }
            Op::BytesReadU8 => {
                let p = slot(self, 0);
                self.b.ins().uload8(I64, MEM, p, 16)
            }
            Op::BytesWriteU8 => {
                let p = slot(self, 0);
                let x = self.atom(l[2]);
                self.b.ins().istore8(MEM, x, p, 16);
                self.atom(Atom::Nullary(self.p.unit))
            }
            Op::AddrReadI8 | Op::AddrReadU8 | Op::AddrReadI16 | Op::AddrReadU16 | Op::AddrReadI32
            | Op::AddrReadU32 | Op::AddrRead64 | Op::AddrReadF32 => {
                let (p, i) = (self.atom(l[0]), self.atom(l[1]));
                let p = self.b.ins().iadd(p, i);
                let i = self.b.ins();
                match op {
                    Op::AddrReadI8 => i.sload8(I64, ANY, p, 0),
                    Op::AddrReadU8 => i.uload8(I64, ANY, p, 0),
                    Op::AddrReadI16 => i.sload16(I64, ANY, p, 0),
                    Op::AddrReadU16 => i.uload16(I64, ANY, p, 0),
                    Op::AddrReadI32 => i.sload32(ANY, p, 0),
                    Op::AddrReadU32 => i.uload32(ANY, p, 0),
                    Op::AddrRead64 => i.load(I64, ANY, p, 0),
                    _ => {
                        let x = i.load(F32, ANY, p, 0);
                        let x = self.b.ins().fpromote(F64, x);
                        self.bits(x)
                    }
                }
            }
            Op::AddrWrite8 | Op::AddrWrite16 | Op::AddrWrite32 | Op::AddrWrite64 | Op::AddrWriteF32 => {
                let (p, i) = (self.atom(l[0]), self.atom(l[1]));
                let p = self.b.ins().iadd(p, i);
                if op == Op::AddrWriteF32 {
                    let x = self.double(l[2]);
                    let x = self.b.ins().fdemote(F32, x);
                    self.b.ins().store(ANY, x, p, 0);
                } else {
                    let x = self.atom(l[2]);
                    match op {
                        Op::AddrWrite8 => self.b.ins().istore8(ANY, x, p, 0),
                        Op::AddrWrite16 => self.b.ins().istore16(ANY, x, p, 0),
                        Op::AddrWrite32 => self.b.ins().istore32(ANY, x, p, 0),
                        _ => self.b.ins().store(ANY, x, p, 0),
                    };
                }
                self.atom(Atom::Nullary(self.p.unit))
            }
            Op::Touch => {
                // Any use will do that is not removed.
                let p = self.atom(l[0]);
                self.b.ins().trapz(p, TrapCode::unwrap_user(1));
                self.atom(Atom::Nullary(self.p.unit))
            }
            Op::Raise => {
                self.expr(&Stg::Prim(op, l.to_vec()), To::Return);
                let b = self.cold(0);
                self.b.switch_to_block(b);
                self.int(0)
            }
            _ => unreachable!("{op:?}"),
        }
    }
}
