//! Which types can go to C and back, for `foreign import` and `foreign export`.
use crate::hir::{DConId, Hir};
use crate::typecheck::ConTy;
use crate::types::{TvId, Ty, TyNode, Types};
use syntax::intern::Interner;

/// How a value is passed to C.
#[derive(Clone, Debug, PartialEq)]
pub enum CTy {
    /// `()`, only as a result.
    Unit,
    Bool,
    /// An unlifted value, passed as it is.
    Raw(Ty),
    /// The only field of a constructor at these type arguments. C may leave
    /// rubbish above the bits it returns; `narrow` names the primitive that
    /// removes it.
    Boxed { con: DConId, args: Vec<Ty>, raw: Ty, narrow: Option<&'static str> },
}

#[derive(Debug)]
pub struct Signature {
    pub tvs: Vec<TvId>,
    pub args: Vec<(Ty, CTy)>,
    pub io: bool,
    pub result: (Ty, CTy),
}

/// Read-only view of what the type checker found out about data types.
pub struct Reader<'a> {
    pub h: &'a Hir,
    pub cons: &'a [ConTy],
    pub tys: &'a mut Types,
    pub names: &'a Interner,
}

fn narrow(con: &str) -> Option<&'static str> {
    Some(match con {
        "I8#" => "narrow_s8",
        "I16#" => "narrow_s16",
        "I32#" => "narrow_s32",
        "W8#" => "narrow_u8",
        "W16#" => "narrow_u16",
        "W32#" => "narrow_u32",
        _ => return None,
    })
}

impl Reader<'_> {
    /// Takes one newtype off the head of a type.
    fn unwrap(&mut self, t: Ty) -> Option<Ty> {
        let TyNode::Con(c, l) = self.tys.node(t) else { return None };
        let tc = self.h.tycon(c);
        if !tc.newtype {
            return None;
        }
        let con = &self.cons[tc.cons[0].0 as usize];
        let args = self.tys.vec(l);
        let n = con.univ.len();
        if args.len() < n {
            return None;
        }
        let s: Vec<(TvId, Ty)> = con.univ.iter().copied().zip(args.iter().copied()).collect();
        let f = self.tys.subst(con.fields[0], &s);
        Some(self.tys.apps(f, &args[n..]))
    }

    pub fn value(&mut self, mut t: Ty) -> Option<CTy> {
        let k = &self.h.known;
        let raws = [k.int_h, k.word_h, k.char_h, k.double_h, k.float_h, k.addr_h];
        for _ in 0..50 {
            let TyNode::Con(c, l) = self.tys.node(t) else { return None };
            // Unlifted types all live in the base module.
            let tc = self.h.tycon(c);
            if c == k.t_unit {
                return Some(CTy::Unit);
            }
            if c == k.bool {
                return Some(CTy::Bool);
            }
            if tc.module.0 == 0 && tc.cons.is_empty() {
                return Some(CTy::Raw(t));
            }
            if let Some(u) = self.unwrap(t) {
                t = u;
                continue;
            }
            let [con] = tc.cons[..] else { return None };
            let ct = &self.cons[con.0 as usize];
            let [field] = ct.fields[..] else { return None };
            let TyNode::Con(r, _) = self.tys.node(field) else { return None };
            if !raws.contains(&r) || !ct.ctx.is_empty() {
                return None;
            }
            // The library's integers of fixed size are all held in 64 bits.
            let module = &self.h.modules[tc.module.0 as usize].file;
            let narrow = match self.h.con(con).name {
                _ if c == k.char => Some("narrow_u32"),
                n if module.ends_with("Shsc/Sized.hs") => narrow(self.names.str(n)),
                _ => None,
            };
            return Some(CTy::Boxed { con, args: self.tys.vec(l), raw: field, narrow });
        }
        None
    }

    /// The type of the functions that a "wrapper" import turns into pointers.
    pub fn wrapper(&mut self, ty: Ty) -> Option<Ty> {
        let t = match self.tys.node(ty) {
            TyNode::Forall(_, ps, b) if ps.len == 0 => b,
            _ => ty,
        };
        let (f, r) = self.tys.as_fun(t)?;
        match self.tys.node(r) {
            TyNode::Con(c, l) if c == self.h.known.io => {
                let p = *self.tys.vec(l).first()?;
                matches!(self.value(p), Some(CTy::Boxed { .. })).then_some(f)
            }
            _ => None,
        }
    }

    /// Splits the type of a foreign function, or gives the part of it that C
    /// does not understand.
    pub fn signature(&mut self, ty: Ty) -> Result<Signature, Ty> {
        let (tvs, mut t) = match self.tys.node(ty) {
            TyNode::Forall(vs, ps, b) if ps.len == 0 => (self.tys.vec(vs), b),
            _ => (vec![], ty),
        };
        let mut args = Vec::new();
        let mut io = false;
        loop {
            if let Some((a, r)) = self.tys.as_fun(t) {
                match self.value(a) {
                    None | Some(CTy::Unit) => return Err(a),
                    Some(c) => args.push((a, c)),
                }
                t = r;
                continue;
            }
            match self.tys.node(t) {
                TyNode::Con(c, l) if c == self.h.known.io => {
                    io = true;
                    t = *self.tys.vec(l).first().ok_or(t)?;
                    break;
                }
                _ => {}
            }
            if self.value(t).is_some() {
                break;
            }
            // A newtype around an action or a function.
            t = self.unwrap(t).ok_or(t)?;
        }
        match self.value(t) {
            Some(c) => Ok(Signature { tvs, args, io, result: (t, c) }),
            None => Err(t),
        }
    }
}
