//! Code for a running evaluator: a small linker that places what `clif` emits
//! at known addresses. The evaluator (`rt/repl.c`) copies the bytes there.
use crate::clif::{self, Use};
use crate::stg::{Atom, Program};
use cranelift_codegen::binemit::Reloc;
use cranelift_codegen::ir::Signature;
use cranelift_codegen::isa::TargetIsa;
use cranelift_codegen::Context;
use cranelift_module::*;
use std::collections::HashMap;
use std::sync::Arc;

/// Code and data to copy into the evaluator.
pub struct Image {
    pub code: (u64, Vec<u8>),
    pub data: (u64, Vec<u8>),
    /// Addresses of `Program::main` and `Program::keep`.
    pub main: u64,
    pub keep: Vec<Option<u64>>,
}

/// What a session has loaded so far.
pub struct Linker {
    isa: Arc<dyn TargetIsa>,
    /// Next free address of each region, and where the regions end.
    code: u64,
    data: u64,
    ends: [u64; 2],
    known: HashMap<String, u64>,
}

/// Helpers that the runtime itself calls.
pub const ENTRIES: [&str; 4] = ["hs_enter_eval", "hs_enter_apply1", "hs_enter_apply2", "hs_reraise"];

impl Linker {
    pub fn new(code: u64, data: u64, size: u64) -> Linker {
        Linker { isa: clif::target(), code, data, ends: [code + size, data + size], known: HashMap::new() }
    }
    pub fn address(&self, name: &str) -> u64 {
        self.known.get(name).copied().unwrap_or(0)
    }

    /// Links `p`. `find` gives the addresses of C functions, 0 for unknown ones.
    pub fn link(
        &mut self,
        p: &Program,
        how: Use,
        find: &mut dyn FnMut(&[String]) -> Result<Vec<u64>, String>,
    ) -> Result<Image, String> {
        let isa = self.isa.clone();
        let mut m = Part {
            isa: isa.clone(),
            decls: ModuleDeclarations::default(),
            code: Vec::new(),
            data: Vec::new(),
            funcs: HashMap::new(),
            datas: HashMap::new(),
            fixes: Vec::new(),
        };
        let (statics, nullary) = clif::emit(p, &mut m, &*isa, how);

        // Names that something else defines.
        let mut want: Vec<String> = Vec::new();
        for (id, d) in m.decls.get_functions().filter(|(_, d)| d.linkage == Linkage::Import) {
            let n = d.linkage_name(id).into_owned();
            want.extend((!self.known.contains_key(&n)).then_some(n));
        }
        for (id, d) in m.decls.get_data_objects().filter(|(_, d)| d.linkage == Linkage::Import) {
            let n = d.linkage_name(id).into_owned();
            want.extend((!self.known.contains_key(&n)).then_some(n));
        }
        let lib = default_libcall_names();
        for f in &m.fixes {
            if let ModuleRelocTarget::LibCall(l) = &f.reloc.name {
                want.push(lib(*l));
            }
        }
        want.sort_unstable();
        want.dedup();
        want.retain(|n| !self.known.contains_key(n));
        if !want.is_empty() {
            let found = find(&want)?;
            let missing: Vec<&str> =
                want.iter().zip(&found).filter(|(_, a)| **a == 0).map(|(n, _)| n.as_str()).collect();
            if !missing.is_empty() {
                return Err(format!("unknown C function: {}", missing.join(", ")));
            }
            self.known.extend(want.into_iter().zip(found));
        }

        let func = |m: &Part, id: FuncId| match m.funcs.get(&id) {
            Some(o) => self.code + o,
            None => self.known[&*m.decls.get_function_decl(id).linkage_name(id)],
        };
        let data = |m: &Part, id: DataId| match m.datas.get(&id) {
            Some(o) => self.data + o,
            None => self.known[&*m.decls.get_data_decl(id).linkage_name(id)],
        };
        // Tables of far addresses follow the code: words that code loads, and
        // jumps to functions out of reach of a call.
        let mut words: HashMap<u64, usize> = HashMap::new();
        let mut jumps: HashMap<u64, usize> = HashMap::new();
        m.code.resize(m.code.len().next_multiple_of(16), 0);
        for f in std::mem::take(&mut m.fixes) {
            let to = match &f.reloc.name {
                ModuleRelocTarget::User { namespace: 0, index } => func(&m, FuncId::from_u32(*index)),
                ModuleRelocTarget::User { index, .. } => data(&m, DataId::from_u32(*index)),
                ModuleRelocTarget::FunctionOffset(id, o) => func(&m, *id) + *o as u64,
                ModuleRelocTarget::LibCall(l) => self.known[&lib(*l)],
                ModuleRelocTarget::KnownSymbol(s) => return Err(format!("unexpected symbol {s:?}")),
            };
            let at = f.at + f.reloc.offset as usize;
            if f.in_data {
                let v = to.wrapping_add_signed(f.reloc.addend);
                m.data[at..at + 8].copy_from_slice(&v.to_le_bytes());
                continue;
            }
            let here = self.code + at as u64;
            let mut slot = |m: &mut Part, to: u64| {
                let base = self.code;
                base + *words.entry(to).or_insert_with(|| {
                    m.code.extend(to.to_le_bytes());
                    m.code.len() - 8
                }) as u64
            };
            let add = f.reloc.addend;
            let near = to.wrapping_add_signed(add);
            let pages = |t: u64| ((t >> 12) as i64 - (here >> 12) as i64) as u32;
            // The immediate of `adrp`, and the 12 low bits of an address.
            let adrp = |old: u32, n: u32| old | (n & 3) << 29 | (n >> 2 & 0x7ffff) << 5;
            let word = |m: &Part| u32::from_le_bytes(m.code[at..at + 4].try_into().unwrap());
            let new = match f.reloc.kind {
                Reloc::Abs8 => {
                    m.code[at..at + 8].copy_from_slice(&near.to_le_bytes());
                    continue;
                }
                Reloc::Arm64Call => {
                    let mut d = near.wrapping_sub(here) as i64;
                    if d.abs() >= 1 << 27 {
                        let base = self.code;
                        let j = *jumps.entry(near).or_insert_with(|| {
                            m.code.resize(m.code.len().next_multiple_of(8), 0);
                            // ldr x16, #8; br x16
                            m.code.extend(0x5800_0050u32.to_le_bytes());
                            m.code.extend(0xd61f_0200u32.to_le_bytes());
                            m.code.extend(near.to_le_bytes());
                            m.code.len() - 16
                        });
                        d = (base + j as u64).wrapping_sub(here) as i64;
                    }
                    word(&m) | (d >> 2) as u32 & 0x03ff_ffff
                }
                Reloc::Aarch64AdrPrelPgHi21 => adrp(word(&m), pages(near)),
                Reloc::Aarch64AddAbsLo12Nc => word(&m) | (near as u32 & 0xfff) << 10,
                Reloc::Aarch64Ldst64AbsLo12Nc => word(&m) | (near as u32 & 0xfff) >> 3 << 10,
                Reloc::Aarch64Ldst128AbsLo12Nc => word(&m) | (near as u32 & 0xfff) >> 4 << 10,
                Reloc::Aarch64AdrGotPage21 => {
                    let s = slot(&mut m, to);
                    adrp(word(&m), pages(s))
                }
                Reloc::Aarch64Ld64GotLo12Nc => {
                    let s = slot(&mut m, to);
                    word(&m) | (s as u32 & 0xfff) >> 3 << 10
                }
                Reloc::X86PCRel4 | Reloc::X86CallPCRel4 => near.wrapping_sub(here) as u32,
                Reloc::X86GOTPCRel4 => {
                    slot(&mut m, to).wrapping_add_signed(add).wrapping_sub(here) as u32
                }
                k => return Err(format!("unexpected relocation {k:?}")),
            };
            m.code[at..at + 4].copy_from_slice(&new.to_le_bytes());
        }

        let atom = |a: &Atom| match a {
            Atom::Static(v) => statics.get(v).map(|d| data(&m, *d)),
            Atom::Nullary(k) => nullary[k.0 as usize].map(|d| data(&m, d)),
            _ => None,
        };
        let keep = p.keep.iter().map(atom).collect();
        let main = statics.get(&p.main).map_or(0, |d| data(&m, *d));
        let ours = m.decls.get_functions().filter(|(_, d)| d.linkage == Linkage::Export);
        let ours: Vec<(String, u64)> = ours.map(|(id, d)| (d.linkage_name(id).into_owned(), func(&m, id))).collect();
        self.known.extend(ours);
        let out = Image { code: (self.code, m.code), data: (self.data, m.data), main, keep };
        self.code = (self.code + out.code.1.len() as u64).next_multiple_of(64);
        self.data = (self.data + out.data.1.len() as u64).next_multiple_of(64);
        if self.code > self.ends[0] || self.data > self.ends[1] {
            return Err("the session has no room for more code; use :load to start afresh".into());
        }
        Ok(out)
    }
}

/// One batch of code while it is being emitted; offsets are from its start.
struct Part {
    isa: Arc<dyn TargetIsa>,
    decls: ModuleDeclarations,
    code: Vec<u8>,
    data: Vec<u8>,
    funcs: HashMap<FuncId, u64>,
    datas: HashMap<DataId, u64>,
    fixes: Vec<Fix>,
}
struct Fix {
    in_data: bool,
    /// Where the function or object starts.
    at: usize,
    reloc: ModuleReloc,
}

impl Module for Part {
    fn isa(&self) -> &dyn TargetIsa {
        &*self.isa
    }
    fn declarations(&self) -> &ModuleDeclarations {
        &self.decls
    }
    fn declare_function(&mut self, name: &str, l: Linkage, s: &Signature) -> ModuleResult<FuncId> {
        Ok(self.decls.declare_function(name, l, s)?.0)
    }
    fn declare_anonymous_function(&mut self, s: &Signature) -> ModuleResult<FuncId> {
        self.decls.declare_anonymous_function(s)
    }
    fn declare_data(&mut self, name: &str, l: Linkage, writable: bool, tls: bool) -> ModuleResult<DataId> {
        Ok(self.decls.declare_data(name, l, writable, tls)?.0)
    }
    fn declare_anonymous_data(&mut self, writable: bool, tls: bool) -> ModuleResult<DataId> {
        self.decls.declare_anonymous_data(writable, tls)
    }
    fn define_function_with_control_plane(
        &mut self,
        _: FuncId,
        _: &mut Context,
        _: &mut cranelift_codegen::control::ControlPlane,
    ) -> ModuleResult<()> {
        unreachable!("functions arrive as bytes")
    }
    fn define_function_bytes(&mut self, f: FuncId, align: u64, bytes: &[u8], relocs: &[ModuleReloc]) -> ModuleResult<()> {
        self.code.resize(self.code.len().next_multiple_of(align.max(16) as usize), 0);
        let at = self.code.len();
        self.code.extend_from_slice(bytes);
        self.funcs.insert(f, at as u64);
        self.fixes.extend(relocs.iter().map(|r| Fix { in_data: false, at, reloc: r.clone() }));
        Ok(())
    }
    fn define_data(&mut self, id: DataId, d: &DataDescription) -> ModuleResult<()> {
        self.data.resize(self.data.len().next_multiple_of(d.align.unwrap_or(8).max(8) as usize), 0);
        let at = self.data.len();
        match &d.init {
            Init::Bytes { contents } => self.data.extend_from_slice(contents),
            i => self.data.resize(at + i.size(), 0),
        }
        self.datas.insert(id, at as u64);
        self.fixes.extend(d.all_relocs(Reloc::Abs8).map(|reloc| Fix { in_data: true, at, reloc }));
        Ok(())
    }
}
