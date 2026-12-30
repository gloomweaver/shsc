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
    /// Alignment of each function or object, in the order of their places.
    aligns: Vec<(u64, u64)>,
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
        let part = |name, kind| Section { bytes: vec![], align: 16, kind, name, fixes: vec![], aligns: vec![] };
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
        p.aligns.push((at, align));
        p.bytes.extend_from_slice(bytes);
        p.fixes.extend(fixes.map(|f| (at, f)));
        (part as u32, at, bytes.len() as u64)
    }

    /// Puts what only one of the visible definitions needs into sections with it, so that the
    /// linker can leave out what the program does not use.
    fn divide(&mut self) {
        // Functions first, then objects.
        let nf = self.funcs.len();
        let place = |i: usize| if i < nf { self.funcs[i] } else { self.datas[i - nf] };
        let n = nf + self.datas.len();
        let at: std::collections::HashMap<(u32, u64), u32> = (0..n).filter_map(|i| place(i).map(|p| ((p.0, p.1), i as u32))).collect();
        let mut uses = vec![vec![]; n];
        for (k, p) in self.parts.iter().enumerate() {
            for (start, f) in &p.fixes {
                let to = match f.name {
                    ModuleRelocTarget::User { namespace: 0, index } => index as usize,
                    ModuleRelocTarget::User { index, .. } => nf + index as usize,
                    ModuleRelocTarget::FunctionOffset(id, _) => id.as_u32() as usize,
                    _ => continue,
                };
                uses[at[&(k as u32, *start)] as usize].push(to as u32);
            }
        }
        const NOBODY: u32 = u32::MAX;
        const MANY: u32 = 0;
        // An object and its code go together, `name` and `name.c`.
        let mut groups: std::collections::HashMap<String, u32> = Default::default();
        let mut owner = vec![NOBODY; n];
        let mut roots = vec![];
        let names = self.decls.get_functions().map(|(id, d)| (id.as_u32() as usize, d.linkage_name(id), d.linkage));
        let names = names.chain(self.decls.get_data_objects().map(|(id, d)| (nf + id.as_u32() as usize, d.linkage_name(id), d.linkage)));
        for (i, name, link) in names {
            if i < n && link != Linkage::Local && place(i).is_some() {
                let new = groups.len() as u32 + 1;
                owner[i] = *groups.entry(name.strip_suffix(".c").unwrap_or(&name).to_string()).or_insert(new);
                roots.push(i);
            }
        }
        let own = owner.clone();
        for r in roots {
            let mut todo = vec![(r, own[r])];
            while let Some((i, by)) = todo.pop() {
                for u in &uses[i] {
                    let u = *u as usize;
                    if own.get(u).is_none_or(|o| *o != NOBODY) || owner[u] == by || owner[u] == MANY || place(u).is_none() {
                        continue;
                    }
                    owner[u] = if owner[u] == NOBODY { by } else { MANY };
                    todo.push((u, owner[u]));
                }
            }
        }
        // Constants without addresses stay together.
        let mut new: Vec<Section> = Vec::new();
        let mut moved: std::collections::HashMap<(u32, u64), Option<(u32, u64)>> = Default::default();
        let mut section: std::collections::HashMap<(u32, u32), usize> = Default::default();
        for (k, p) in std::mem::take(&mut self.parts).into_iter().enumerate() {
            if k == 0 || k == 3 {
                moved.extend(p.aligns.iter().map(|a| ((k as u32, a.0), Some((new.len() as u32, a.0)))));
                new.push(p);
                continue;
            }
            for (start, align) in &p.aligns {
                let i = at[&(k as u32, *start)] as usize;
                if owner[i] == NOBODY {
                    moved.insert((k as u32, *start), None);
                    continue;
                }
                let t = *section.entry((k as u32, owner[i])).or_insert_with(|| {
                    new.push(Section { bytes: vec![], align: 4, kind: p.kind, name: p.name, fixes: vec![], aligns: vec![] });
                    new.len() - 1
                });
                let q = &mut new[t];
                q.align = q.align.max(*align);
                q.bytes.resize(q.bytes.len().next_multiple_of(*align as usize), 0);
                moved.insert((k as u32, *start), Some((t as u32, q.bytes.len() as u64)));
                let size = if i < nf { self.funcs[i] } else { self.datas[i - nf] }.unwrap().2;
                q.bytes.extend_from_slice(&p.bytes[*start as usize..(*start + size) as usize]);
            }
            for (start, f) in p.fixes {
                if let Some((t, at)) = moved[&(k as u32, start)] {
                    new[t as usize].fixes.push((at, f));
                }
            }
        }
        self.parts = new;
        for p in self.funcs.iter_mut().chain(&mut self.datas) {
            if let Some((k, start, size)) = *p {
                *p = moved[&(k, start)].map(|(t, at)| (t, at, size));
            }
        }
    }

    /// `also` has more names for functions.
    pub fn finish(mut self, also: &[(String, FuncId)]) -> Result<Vec<u8>, String> {
        self.divide();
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
        // What is in this file is not far: its address needs no entry in the table of addresses.
        // The load from there becomes an addition.
        let here = |n: &ModuleRelocTarget| match n {
            ModuleRelocTarget::User { namespace: 0, index } => self.funcs.get(*index as usize).is_some_and(|p| p.is_some()),
            ModuleRelocTarget::User { index, .. } => self.datas.get(*index as usize).is_some_and(|p| p.is_some()),
            _ => false,
        };
        for p in &mut self.parts {
            for (at, f) in &mut p.fixes {
                match f.kind {
                    Reloc::Aarch64AdrGotPage21 if here(&f.name) => f.kind = Reloc::Aarch64AdrPrelPgHi21,
                    Reloc::Aarch64Ld64GotLo12Nc if here(&f.name) => {
                        f.kind = Reloc::Aarch64AddAbsLo12Nc;
                        let i = (*at + f.offset as u64) as usize;
                        let code: &mut [u8; 4] = (&mut p.bytes[i..i + 4]).try_into().unwrap();
                        let load = u32::from_le_bytes(*code);
                        assert_eq!(load & !0x3ff, 0xf940_0000, "not a load from the table of addresses");
                        *code = (load & 0x3ff | 0x9100_0000).to_le_bytes();
                    }
                    _ => {}
                }
            }
        }
        let mut ids: Vec<SectionId> = Vec::new();
        let mut fixes = Vec::new();
        let strings = self.parts.iter().position(|p| p.kind == SectionKind::ReadOnlyString).unwrap() as u32;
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
        // Objects that only this file knows go without a name: there are very many.
        let mut datas: Vec<(SymbolId, i64)> = Vec::new();
        for (id, d) in self.decls.get_data_objects() {
            let at = self.datas.get(id.as_u32() as usize).copied().flatten();
            let unused = at.is_none() && !used.contains(&(1, id.as_u32()));
            datas.push(match at {
                _ if unused => (none, 0),
                // Equal strings are merged by their symbols. Linkers leave out names like this.
                Some(p) if p.0 == strings => (symbol(&mut o, ".L", d.linkage, SymbolKind::Data, at), 0),
                Some(p) if d.linkage == Linkage::Local => (o.section_symbol(ids[p.0 as usize]), p.1 as i64),
                _ => (symbol(&mut o, &d.linkage_name(id), d.linkage, SymbolKind::Data, at), 0),
            });
        }
        let lib = default_libcall_names();
        let mut calls: std::collections::HashMap<String, SymbolId> = Default::default();
        for (i, l) in fixes.into_iter().enumerate() {
            for (at, f) in l {
                let (symbol, more) = match f.name {
                    ModuleRelocTarget::User { namespace: 0, index } => (funcs[index as usize], 0),
                    ModuleRelocTarget::User { index, .. } => datas[index as usize],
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
            self.parts.push(Section { bytes: vec![], align: 16, kind: SectionKind::Text, name: ".text", fixes: vec![], aligns: vec![] });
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
