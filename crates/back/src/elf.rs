//! Object files for Linux on ARM. A call reaches 128 MB there. The linker makes
//! longer ones, but only puts them between sections, so the code of a large
//! program has to be in several; and one per function is more than linkers can
//! take. Here, a section takes functions until it is full.
use cranelift_codegen::binemit::Reloc;
use cranelift_codegen::ir::Signature;
use cranelift_codegen::isa::TargetIsa;
use cranelift_codegen::Context;
use cranelift_module::*;
use cranelift_object::object::write::{Object, Relocation, SectionId, Symbol, SymbolId, SymbolSection};
use cranelift_object::object::{elf, Architecture, BinaryFormat, Endianness, RelocationFlags, SectionKind, SymbolFlags, SymbolKind, SymbolScope};
use std::sync::Arc;

const FULL: usize = 32 << 20;

struct Section {
    bytes: Vec<u8>,
    align: u64,
    kind: SectionKind,
    name: &'static str,
    /// The function or object starts at the number.
    fixes: Vec<(u64, ModuleReloc)>,
}
/// Section, offset and size.
type Place = (u32, u64, u64);

pub struct Module {
    isa: Arc<dyn TargetIsa>,
    decls: ModuleDeclarations,
    /// Constants, constants with addresses, data, strings, and then code.
    parts: Vec<Section>,
    funcs: Vec<Option<Place>>,
    datas: Vec<Option<Place>>,
}

impl Module {
    pub fn new(isa: Arc<dyn TargetIsa>) -> Module {
        let part = |name, kind| Section { bytes: vec![], align: 16, kind, name, fixes: vec![] };
        // Linkers keep one of equal strings, also from different files. Programs that compare
        // addresses of literals can tell.
        let strings = Section { align: 1, ..part(".rodata.str1.1", SectionKind::ReadOnlyString) };
        let parts = vec![
            part(".rodata", SectionKind::ReadOnlyData),
            part(".data.rel.ro", SectionKind::ReadOnlyDataWithRel),
            part(".data", SectionKind::Data),
            strings,
            part(".text", SectionKind::Text),
        ];
        Module { isa, decls: ModuleDeclarations::default(), parts, funcs: vec![], datas: vec![] }
    }
    fn put(&mut self, part: usize, align: u64, bytes: &[u8], fixes: impl Iterator<Item = ModuleReloc>) -> Place {
        let p = &mut self.parts[part];
        p.align = p.align.max(align);
        p.bytes.resize(p.bytes.len().next_multiple_of(align as usize), 0);
        let at = p.bytes.len() as u64;
        p.bytes.extend_from_slice(bytes);
        p.fixes.extend(fixes.map(|f| (at, f)));
        (part as u32, at, bytes.len() as u64)
    }

    /// `also` has more names for functions.
    pub fn finish(self, also: &[(String, FuncId)]) -> Result<Vec<u8>, String> {
        let mut o = Object::new(BinaryFormat::Elf, Architecture::Aarch64, Endianness::Little);
        // Also stands for what is declared and not used.
        let none = o.add_file_symbol(b"hs".to_vec());
        let mut used: std::collections::HashSet<(u32, u32)> = Default::default();
        for f in self.parts.iter().flat_map(|p| &p.fixes) {
            match f.1.name {
                ModuleRelocTarget::User { namespace, index } => used.insert((namespace, index)),
                ModuleRelocTarget::FunctionOffset(id, _) => used.insert((0, id.as_u32())),
                _ => false,
            };
        }
        let mut ids: Vec<SectionId> = Vec::new();
        let mut fixes = Vec::new();
        for p in self.parts {
            let id = o.add_section(vec![], p.name.into(), p.kind);
            o.set_section_data(id, p.bytes, p.align);
            ids.push(id);
            fixes.push(p.fixes);
        }
        // The stack holds no code.
        o.add_section(vec![], b".note.GNU-stack".to_vec(), SectionKind::Linker);
        let symbol = |o: &mut Object, name: &str, link: Linkage, kind: SymbolKind, at: Option<Place>| {
            o.add_symbol(Symbol {
                name: name.into(),
                value: at.map_or(0, |p| p.1),
                size: at.map_or(0, |p| p.2),
                kind,
                scope: match link {
                    Linkage::Local => SymbolScope::Compilation,
                    Linkage::Hidden => SymbolScope::Linkage,
                    _ => SymbolScope::Dynamic,
                },
                weak: false,
                section: at.map_or(SymbolSection::Undefined, |p| SymbolSection::Section(ids[p.0 as usize])),
                flags: SymbolFlags::None,
            })
        };
        let mut funcs: Vec<SymbolId> = Vec::new();
        for (id, d) in self.decls.get_functions() {
            let at = self.funcs.get(id.as_u32() as usize).copied().flatten();
            let unused = at.is_none() && !used.contains(&(0, id.as_u32()));
            funcs.push(if unused { none } else { symbol(&mut o, &d.linkage_name(id), d.linkage, SymbolKind::Text, at) });
        }
        for (name, id) in also {
            symbol(&mut o, name, Linkage::Hidden, SymbolKind::Text, self.funcs[id.as_u32() as usize]);
        }
        let mut datas: Vec<SymbolId> = Vec::new();
        for (id, d) in self.decls.get_data_objects() {
            let at = self.datas.get(id.as_u32() as usize).copied().flatten();
            let unused = at.is_none() && !used.contains(&(1, id.as_u32()));
            datas.push(if unused { none } else { symbol(&mut o, &d.linkage_name(id), d.linkage, SymbolKind::Data, at) });
        }
        let lib = default_libcall_names();
        let mut calls: std::collections::HashMap<String, SymbolId> = Default::default();
        for (i, l) in fixes.into_iter().enumerate() {
            for (at, f) in l {
                let (symbol, more) = match f.name {
                    ModuleRelocTarget::User { namespace: 0, index } => (funcs[index as usize], 0),
                    ModuleRelocTarget::User { index, .. } => (datas[index as usize], 0),
                    ModuleRelocTarget::FunctionOffset(id, n) => (funcs[id.as_u32() as usize], n as i64),
                    ModuleRelocTarget::LibCall(l) => {
                        let name = lib(l);
                        let s = *calls.entry(name.clone()).or_insert_with(|| symbol(&mut o, &name, Linkage::Import, SymbolKind::Text, None));
                        (s, 0)
                    }
                    ModuleRelocTarget::KnownSymbol(s) => return Err(format!("unexpected symbol {s:?}")),
                };
                let r_type = match f.kind {
                    Reloc::Abs8 => elf::R_AARCH64_ABS64,
                    Reloc::Arm64Call => elf::R_AARCH64_CALL26,
                    Reloc::Aarch64AdrGotPage21 => elf::R_AARCH64_ADR_GOT_PAGE,
                    Reloc::Aarch64Ld64GotLo12Nc => elf::R_AARCH64_LD64_GOT_LO12_NC,
                    Reloc::Aarch64AdrPrelPgHi21 => elf::R_AARCH64_ADR_PREL_PG_HI21,
                    Reloc::Aarch64AddAbsLo12Nc => elf::R_AARCH64_ADD_ABS_LO12_NC,
                    Reloc::Aarch64Ldst64AbsLo12Nc => elf::R_AARCH64_LDST64_ABS_LO12_NC,
                    Reloc::Aarch64Ldst128AbsLo12Nc => elf::R_AARCH64_LDST128_ABS_LO12_NC,
                    k => return Err(format!("unexpected relocation {k:?}")),
                };
                let r = Relocation { offset: at + f.offset as u64, symbol, addend: f.addend + more, flags: RelocationFlags::Elf { r_type } };
                o.add_relocation(ids[i], r).map_err(|e| e.to_string())?;
            }
        }
        o.write().map_err(|e| e.to_string())
    }
}

fn set(l: &mut Vec<Option<Place>>, i: u32, p: Place) {
    if l.len() <= i as usize {
        l.resize(i as usize + 1, None);
    }
    l[i as usize] = Some(p);
}

impl cranelift_module::Module for Module {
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
        f: FuncId,
        ctx: &mut Context,
        plane: &mut cranelift_codegen::control::ControlPlane,
    ) -> ModuleResult<()> {
        ctx.compile(&*self.isa, plane)?;
        let b = &ctx.compiled_code().unwrap().buffer;
        let relocs: Vec<ModuleReloc> = b.relocs().iter().map(|r| ModuleReloc::from_mach_reloc(r, &ctx.func, f)).collect();
        self.define_function_bytes(f, b.min_alignment as u64, b.data(), &relocs)
    }
    fn define_function_bytes(&mut self, f: FuncId, align: u64, bytes: &[u8], relocs: &[ModuleReloc]) -> ModuleResult<()> {
        if self.parts.last().unwrap().bytes.len() + bytes.len() > FULL {
            self.parts.push(Section { bytes: vec![], align: 16, kind: SectionKind::Text, name: ".text", fixes: vec![] });
        }
        let p = self.put(self.parts.len() - 1, align.max(4), bytes, relocs.iter().cloned());
        set(&mut self.funcs, f.as_u32(), p);
        Ok(())
    }
    fn define_data(&mut self, id: DataId, d: &DataDescription) -> ModuleResult<()> {
        let zeros;
        let bytes = match &d.init {
            Init::Bytes { contents } => &contents[..],
            i => {
                zeros = vec![0; i.size()];
                &zeros[..]
            }
        };
        let relocs: Vec<ModuleReloc> = d.all_relocs(Reloc::Abs8).collect();
        let decl = self.decls.get_data_decl(id);
        let string = || decl.name.as_ref().is_some_and(|n| n.starts_with(crate::clif::STRING)) && bytes.iter().position(|b| *b == 0) == Some(bytes.len() - 1);
        let part = match decl.writable {
            true => 2,
            false if relocs.is_empty() => if string() { 3 } else { 0 },
            false => 1,
        };
        let p = self.put(part, d.align.unwrap_or(1).max(1), bytes, relocs.into_iter());
        set(&mut self.datas, id.as_u32(), p);
        Ok(())
    }
}
