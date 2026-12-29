//! Calls of C functions, and Haskell functions that C can call. A foreign import
//! becomes a function that unpacks its arguments, calls, and packs the result.
use super::*;
use front::foreign::{CTy, Reader, Signature};

/// Evaluations to do first, outermost first: scrutinee, name, alternatives.
/// The body of the last alternative is still to come.
type Steps = Vec<(E, V, Vec<Alt>)>;

/// macOS gives arguments on the stack no more room than they need, where Linux
/// gives each 8 bytes. This many are in registers, of integers and of floats.
const PACKED: bool = cfg!(target_os = "macos");
const IN_REGISTERS: usize = 8;

/// Bytes of an integer in C.
fn width(c: &CTy) -> i64 {
    match c {
        CTy::Bool => 1,
        CTy::Boxed { narrow: Some(n), .. } => n.trim_start_matches(|c: char| !c.is_ascii_digit()).parse::<i64>().unwrap() / 8,
        _ => 8,
    }
}

impl Ds<'_> {
    fn c_signature(&mut self, ty: Ty) -> Signature {
        let mut r = Reader { h: self.h, cons: &self.t.cons, tys: &mut self.c.tys, names: self.c.names };
        match r.signature(ty) {
            Ok(s) => s,
            Err(t) => panic!("C type not checked: {:?} in {:?} {:?}", self.c.tys.node(t), self.c.tys.node(ty), self.h.tycons.len()),
        }
    }

    /// The definition of an import that is not a primitive.
    pub(super) fn foreign_c(&mut self, entity: &str, ty: Ty) -> E {
        if entity == "wrapper" {
            return self.c_wrapper(ty);
        }
        let s = self.c_signature(ty);
        if let Some(name) = entity.strip_prefix('&').filter(|_| s.args.is_empty()) {
            let addr = self.c.tys.con(self.h.known.addr_h, &[]);
            let op = self.cfun(&format!("&{name}"));
            let a = self.prim(op, &[], addr, &[]);
            let CTy::Boxed { con, args, .. } = &s.result.1 else { unreachable!("an address") };
            let e = self.con_with(*con, args, a);
            return self.c.ty_lam(&s.tvs, e);
        }
        let between;
        let entity = match entity.strip_prefix("capi:").and_then(|e| e.split_once(':')) {
            Some((header, name)) => {
                between = self.capi(header, name, &s);
                &between[..]
            }
            None => entity,
        };
        let op = self.cfun(entity);
        let mut params = Vec::new();
        let mut steps = Vec::new();
        let (mut raws, mut types) = (Vec::new(), Vec::new());
        for (t, c) in &s.args {
            let v = self.c.fresh("a", *t);
            params.push(v);
            let (e, t) = self.unpack(v, c, &mut steps);
            raws.push(e);
            types.push(t);
        }
        // The first argument of a call through a pointer is the pointer.
        let from = (entity == "dynamic" || entity == "*") as usize;
        if PACKED {
            self.pack_stack(&s.args, from, &mut raws, &mut types);
        }
        let raw = self.raw_type(&s.result.1);
        let e = if s.io {
            let w = self.world();
            let wv = self.c.fresh("w", w);
            params.push(wv);
            raws.push(self.c.var(wv));
            types.push(w);
            let rt = self.ret_type(raw);
            let call = self.prim(op, &types, rt, &raws);
            let (r, step) = self.returned(call, raw);
            steps.push(step);
            let x = self.pack(r, &s.result, &mut steps);
            let e = self.ret(x, s.result.0);
            let t = self.ret_type(s.result.0);
            self.finish(steps, e, t)
        } else {
            let call = self.prim(op, &types, raw, &raws);
            let r = self.c.fresh("r", raw);
            steps.push(self.named(call, r));
            let x = self.pack(r, &s.result, &mut steps);
            self.finish(steps, x, s.result.0)
        };
        let e = self.c.lam(&params, e);
        self.c.ty_lam(&s.tvs, e)
    }

    /// The type in C of what is passed, as wide as `width` says.
    fn c_type(&self, c: &CTy) -> &'static str {
        let raw = match c {
            CTy::Unit => return "void",
            CTy::Bool => return "_Bool",
            CTy::Boxed { narrow: Some(n), .. } => {
                return match *n {
                    "narrow_s8" => "signed char",
                    "narrow_s16" => "short",
                    "narrow_s32" => "int",
                    "narrow_u8" => "unsigned char",
                    "narrow_u16" => "unsigned short",
                    _ => "unsigned int",
                };
            }
            CTy::Raw(t) => *t,
            CTy::Boxed { raw, .. } => *raw,
        };
        let k = &self.h.known;
        match self.c.tys.node(raw) {
            TyNode::Con(c, _) if c == k.float_h => "float",
            TyNode::Con(c, _) if c == k.double_h => "double",
            TyNode::Con(c, _) if c == k.int_h => "long",
            TyNode::Con(c, _) if c == k.word_h || c == k.char_h => "unsigned long",
            _ => "void *",
        }
    }

    /// Writes a C function that calls `name`, or reads it for `=name`, and gives its name.
    fn capi(&mut self, header: &str, name: &str, s: &Signature) -> String {
        let args: Vec<&str> = s.args.iter().map(|a| self.c_type(&a.1)).collect();
        let result = self.c_type(&s.result.1);
        let params: Vec<String> = args.iter().enumerate().map(|(i, t)| format!("{t} a{i}")).collect();
        let e = match name.strip_prefix('=') {
            Some(v) => v.to_string(),
            None => format!("{name}({})", (0..args.len()).map(|i| format!("a{i}")).collect::<Vec<_>>().join(", ")),
        };
        let body = if result == "void" { e } else { format!("return ({result})({e})") };
        let rest = format!("({}) {{ {body}; }}", if params.is_empty() { "void".into() } else { params.join(", ") });
        let mut h = std::hash::DefaultHasher::new();
        std::hash::Hash::hash(&(header, result, &rest), &mut h);
        let f = format!("shsc_capi_{:016x}", std::hash::Hasher::finish(&h));
        let text = format!("{result} {f}{rest}");
        if !self.c.capi.iter().any(|c| c.2 == text) {
            self.c.capi.push((self.module, header.into(), text));
        }
        f
    }

    /// `\f w -> hs_new_callback (adapter f) "kinds" w`. C calls the adapter with
    /// the address of the arguments, and of room for the result behind them.
    fn c_wrapper(&mut self, ty: Ty) -> E {
        let (tvs, t) = match self.c.tys.node(ty) {
            TyNode::Forall(vs, _, b) => (self.c.tys.vec(vs), b),
            _ => (vec![], ty),
        };
        let (ft, io) = self.c.tys.as_fun(t).unwrap();
        let TyNode::Con(_, l) = self.c.tys.node(io) else { unreachable!() };
        let ptr = self.c.tys.vec(l)[0];
        let f = self.c.fresh("f", ft);
        let (adapter, kinds) = self.adapter(f, ft);
        let (world, addr) = (self.world(), self.c.tys.con(self.h.known.addr_h, &[]));
        let w = self.c.fresh("w", world);
        let at = self.c.type_of(adapter);
        let kinds = Lit::Str(self.c.str_lit(kinds.as_bytes()));
        let kinds = self.c.e(CE::Lit(kinds, addr));
        let we = self.c.var(w);
        let op = self.cfun("hs_new_callback");
        let rt = self.ret_type(addr);
        let call = self.prim(op, &[at, addr, world], rt, &[adapter, kinds, we]);
        let (r, step) = self.returned(call, addr);
        let mut steps = vec![step];
        let c = Reader { h: self.h, cons: &self.t.cons, tys: &mut self.c.tys, names: self.c.names }.value(ptr).unwrap();
        let x = self.pack(r, &(ptr, c), &mut steps);
        let e = self.ret(x, ptr);
        let t = self.ret_type(ptr);
        let e = self.finish(steps, e, t);
        let e = self.c.lam(&[f, w], e);
        self.c.ty_lam(&tvs, e)
    }

    /// `\p w -> callback# (\w -> ...) w`, and a letter for how each argument
    /// and the result travel.
    pub(super) fn adapter(&mut self, f: V, ft: Ty) -> (E, String) {
        let s = self.c_signature(ft);
        let mut kinds = String::new();
        let (world, addr) = (self.world(), self.c.tys.con(self.h.known.addr_h, &[]));
        let int = self.c.tys.con(self.h.known.int_h, &[]);
        let unit = self.c.tys.con(self.h.known.t_unit, &[]);
        let (p, w, w2) = (self.c.fresh("p", addr), self.c.fresh("w", world), self.c.fresh("w", world));
        let mut steps = Vec::new();
        let mut args = Vec::new();
        for (i, a) in s.args.iter().enumerate() {
            let raw = self.raw_type(&a.1);
            kinds.push(match (self.letter(raw), width(&a.1)) {
                ('i', 1) if PACKED => 'b',
                ('i', 2) if PACKED => 'h',
                ('i', 4) if PACKED => 'w',
                (k, _) => k,
            });
            let rt = self.ret_type(raw);
            let l = [self.c.var(p), self.c.int(i as i64 * 8, int), self.c.var(w2)];
            let read = self.prim(Op::AddrRead64, &[addr, int, world], rt, &l);
            let (r, step) = self.returned(read, raw);
            steps.push(step);
            args.push(self.pack(r, a, &mut steps));
        }
        let mut call = self.c.var(f);
        if s.io {
            args.push(self.c.var(w2));
        }
        call = self.c.app(call, &args);
        let r = self.c.fresh("r", s.result.0);
        if s.io {
            let rt = self.ret_type(s.result.0);
            let b = self.c.fresh("b", rt);
            let alt = self.ret_alt(r);
            steps.push((call, b, vec![alt]));
        } else {
            steps.push(self.named(call, r));
        }
        let rt = self.ret_type(unit);
        let done = if s.result.1 == CTy::Unit {
            kinds.push('v');
            let u = self.unit();
            self.ret(u, unit)
        } else {
            let (x, t) = self.unpack(r, &s.result.1, &mut steps);
            kinds.push(self.letter(t));
            let l = [self.c.var(p), self.c.int(s.args.len() as i64 * 8, int), x, self.c.var(w2)];
            self.prim(Op::AddrWrite64, &[addr, int, t, world], rt, &l)
        };
        let body = self.finish(steps, done, rt);
        let body = self.c.lam(&[w2], body);
        let run = self.global(self.h.known.callback);
        let run = self.c.var(run);
        let we = self.c.var(w);
        let e = self.c.app(run, &[body, we]);
        (self.c.lam(&[p, w], e), kinds)
    }

    /// What C can call by name, see `adapter`.
    pub(super) fn exports(&mut self) {
        let h = self.h;
        for f in &h.foreigns {
            let Some(name) = f.entity.strip_prefix("export ") else { continue };
            let g = self.global(f.var);
            let t = self.c.vars[g.0 as usize].ty;
            let (e, kinds) = self.adapter(g, t);
            let t = self.c.type_of(e);
            let v = self.c.fresh("export", t);
            self.c.vars[v.0 as usize].global = true;
            self.c.tops.push((v, e));
            self.c.exports.push((self.c.keep.len(), name.to_string(), kinds));
            self.c.keep.push(v);
        }
    }

    /// Puts integers that share a word of the stack into one argument.
    fn pack_stack(&mut self, args: &[(Ty, CTy)], from: usize, raws: &mut Vec<E>, types: &mut Vec<Ty>) {
        let is_int = |s: &Self, t: &Ty| s.letter(*t) == 'i';
        let ints: Vec<usize> = (from..args.len()).filter(|i| is_int(self, &types[*i])).collect();
        let Some(rest) = ints.get(IN_REGISTERS..).filter(|r| r.iter().any(|i| width(&args[*i].1) < 8)) else { return };
        let floats = args.len() - from - ints.len();
        assert!(floats <= IN_REGISTERS, "a C function with so many arguments, integers and floats, is not supported on macOS");
        let int = self.c.tys.con(self.h.known.int_h, &[]);
        let mut words: Vec<E> = Vec::new();
        let mut end = 0;
        for i in rest {
            let n = width(&args[*i].1);
            let at = (end + n - 1) / n * n;
            end = at + n;
            let mut x = raws[*i];
            if n < 8 {
                let op = Op::named(&format!("narrow_u{}", n * 8)).unwrap();
                x = self.prim(op, &[types[*i]], int, &[x]);
            }
            if at % 8 == 0 {
                words.push(x);
                continue;
            }
            let by = self.c.int(at % 8 * 8, int);
            let x = self.prim(Op::named("int_shl").unwrap(), &[int, int], int, &[x, by]);
            let last = words.pop().unwrap();
            words.push(self.prim(Op::named("int_or").unwrap(), &[int, int], int, &[last, x]));
        }
        // Floats are in registers, so their place among the integers does not matter.
        for i in rest.iter().rev() {
            raws.remove(*i);
            types.remove(*i);
        }
        types.extend(words.iter().map(|_| int));
        raws.extend(words);
    }

    // ----- pieces -----

    fn letter(&self, raw: Ty) -> char {
        match self.c.tys.node(raw) {
            TyNode::Con(c, _) if c == self.h.known.float_h => 'f',
            TyNode::Con(c, _) if c == self.h.known.double_h => 'd',
            _ => 'i',
        }
    }
    fn world(&mut self) -> Ty {
        self.c.tys.con(self.h.known.world, &[])
    }
    fn unit(&mut self) -> E {
        self.con_with(self.h.known.unit, &[], None)
    }
    fn ret_type(&mut self, t: Ty) -> Ty {
        let ret = self.h.cons[self.c.ret_con.0 as usize].tycon;
        self.c.tys.con(ret, &[t])
    }
    fn ret(&mut self, x: E, t: Ty) -> E {
        self.con_with(DConId(self.c.ret_con.0), &[t], x)
    }
    pub(super) fn con_with(&mut self, k: DConId, tys: &[Ty], x: impl Into<Option<E>>) -> E {
        let x: Option<E> = x.into();
        let (tys, args) = (self.c.mk_tys(tys), self.c.mk(x.as_slice()));
        self.c.e(CE::Con(Core::dcon(k), tys, args))
    }
    fn prim(&mut self, op: Op, args: &[Ty], res: Ty, l: &[E]) -> E {
        let ty = self.c.tys.funcs(args, res);
        let name = self.c.names.intern("foreign");
        self.c.prims.push(Prim { op, name, ty });
        let p = PrimId(self.c.prims.len() as u32 - 1);
        let (tys, l) = (self.c.mk_tys(&[]), self.c.mk(l));
        self.c.e(CE::Prim(p, tys, l))
    }
    /// The type of the unlifted value that stands for one in C.
    fn raw_type(&mut self, c: &CTy) -> Ty {
        match c {
            CTy::Raw(t) => *t,
            CTy::Boxed { raw, .. } => *raw,
            CTy::Unit | CTy::Bool => self.c.tys.con(self.h.known.int_h, &[]),
        }
    }
    /// Evaluate and give a name.
    fn named(&mut self, e: E, v: V) -> (E, V, Vec<Alt>) {
        (e, v, vec![Alt { con: AltCon::Default, tvs: List::new(0, 0), vars: List::new(0, 0), body: E(0) }])
    }
    fn ret_alt(&mut self, r: V) -> Alt {
        let vars = self.c.mk(&[r]);
        Alt { con: AltCon::Con(self.c.ret_con), tvs: List::new(0, 0), vars, body: E(0) }
    }
    /// Runs an effect and names what `Ret#` holds.
    fn returned(&mut self, e: E, t: Ty) -> (V, (E, V, Vec<Alt>)) {
        let rt = self.ret_type(t);
        let (b, r) = (self.c.fresh("b", rt), self.c.fresh("r", t));
        let alt = self.ret_alt(r);
        (r, (e, b, vec![alt]))
    }
    fn unpack(&mut self, v: V, c: &CTy, steps: &mut Steps) -> (E, Ty) {
        let t = self.raw_type(c);
        let e = self.c.var(v);
        match c {
            CTy::Raw(_) if matches!(self.c.tys.node(t), TyNode::Con(c, _) if c == self.h.known.bytes_h || c == self.h.known.mut_bytes_h) => {
                // C gets the bytes, which come after the header. They never move.
                let (addr, int) = (self.c.tys.con(self.h.known.addr_h, &[]), self.c.tys.con(self.h.known.int_h, &[]));
                let object = self.prim(Op::UnsafeCoerce, &[t], addr, &[e]);
                let header = self.c.int(16, int);
                (self.prim(Op::IntAdd, &[addr, int], addr, &[object, header]), addr)
            }
            CTy::Unit | CTy::Raw(_) => (e, t),
            CTy::Bool => {
                let x = self.c.fresh("x", self.c.vars[v.0 as usize].ty);
                steps.push(self.named(e, x));
                let bool = self.c.tys.con(self.h.known.bool, &[]);
                let x = self.c.var(x);
                (self.prim(Op::DataToTag, &[bool], t, &[x]), t)
            }
            CTy::Boxed { con, .. } => {
                let b = self.c.fresh("b", self.c.vars[v.0 as usize].ty);
                let r = self.c.fresh("r", t);
                let vars = self.c.mk(&[r]);
                steps.push((e, b, vec![Alt { con: AltCon::Con(Core::dcon(*con)), tvs: List::new(0, 0), vars, body: E(0) }]));
                (self.c.var(r), t)
            }
        }
    }
    /// The Haskell value for `r`, evaluated.
    fn pack(&mut self, r: V, (ty, c): &(Ty, CTy), steps: &mut Steps) -> E {
        let raw = self.raw_type(c);
        let mut e = self.c.var(r);
        let narrow = match c {
            CTy::Unit => return self.unit(),
            CTy::Raw(_) => return e,
            CTy::Bool => Some("narrow_u8"),
            CTy::Boxed { narrow, .. } => *narrow,
        };
        if let Some(op) = narrow {
            let op = Op::named(op).unwrap();
            let n = self.c.fresh("r", raw);
            let p = self.prim(op, &[raw], raw, &[e]);
            steps.push(self.named(p, n));
            e = self.c.var(n);
        }
        let x = match c {
            CTy::Boxed { con, args, .. } => self.con_with(*con, args, e),
            _ => {
                let (no, yes) = (self.con_with(self.h.known.false_, &[], None), self.con_with(self.h.known.true_, &[], None));
                let b = self.c.fresh("b", raw);
                let alt = |con, body| Alt { con, tvs: List::new(0, 0), vars: List::new(0, 0), body };
                self.c.case(e, b, *ty, &[alt(AltCon::Lit(Lit::Int(0)), no), alt(AltCon::Default, yes)])
            }
        };
        let v = self.c.fresh("x", *ty);
        steps.push(self.named(x, v));
        self.c.var(v)
    }
    fn finish(&mut self, steps: Steps, mut e: E, ty: Ty) -> E {
        for (s, b, mut alts) in steps.into_iter().rev() {
            alts.last_mut().unwrap().body = e;
            e = self.c.case(s, b, ty, &alts);
        }
        e
    }
}
