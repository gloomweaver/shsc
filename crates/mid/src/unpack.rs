//! Strict fields of a type with a single constructor hold what is in that constructor
//! instead of a pointer to it: `data P = P !Int` has a machine integer in it. This is so
//! where it takes no more room, which is that of one field, and where an UNPACK pragma
//! asks for it.
//!
//! What builds such a value takes the field apart first, and what matches on it puts the
//! field together again, which goes away wherever the field is only looked at.
use crate::core::*;
use front::types::*;
use syntax::ast::List;

/// Most fields that take the place of one.
const MOST: usize = 6;

pub fn unpack(c: &mut Core) {
    let n = c.cons.len();
    let mut u = Unpack { c, plans: vec![None; n], busy: vec![false; n] };
    for k in 0..n {
        u.plan(ConId(k as u32));
    }
    if u.plans.iter().flatten().flatten().next().is_none() {
        return;
    }
    // Every expression is looked at where it is; what is made here has its final form.
    let alts = u.c.alts.len();
    for i in 0..u.c.exprs.len() {
        if let CE::Con(k, tys, l) = u.c.exprs[i] {
            if u.works(k) {
                let e = u.build(E(i as u32), k, tys, l);
                u.c.exprs[i] = e;
            }
        }
    }
    for i in 0..alts {
        let a = u.c.alts[i];
        if let AltCon::Con(k) = a.con {
            if u.works(k) {
                u.c.alts[i] = u.take(a, k);
            }
        }
    }
    let new: Vec<_> = (0..n).map(|k| u.works(ConId(k as u32)).then(|| u.fields(ConId(k as u32)))).collect();
    for (k, f) in new.into_iter().enumerate() {
        if let Some(f) = f {
            (u.c.cons[k].fields, u.c.cons[k].strict) = f.into_iter().unzip();
        }
    }
}

struct Unpack<'a, 'b> {
    c: &'a mut Core<'b>,
    /// For every constructor and field, the constructor that goes away.
    plans: Vec<Option<Vec<Option<ConId>>>>,
    busy: Vec<bool>,
}

impl Unpack<'_, '_> {
    fn works(&self, k: ConId) -> bool {
        self.plans[k.0 as usize].iter().flatten().any(|p| p.is_some())
    }
    fn plan(&mut self, k: ConId) {
        let i = k.0 as usize;
        if self.plans[i].is_some() || self.busy[i] {
            return;
        }
        self.busy[i] = true;
        let con = &self.c.cons[i];
        let n = con.fields.len();
        let mut plan = vec![None; n];
        if !con.newtype && !con.dict && !con.gadt {
            for (j, p) in plan.iter_mut().enumerate() {
                if self.c.cons[i].strict[j] {
                    let t = self.c.cons[i].fields[j];
                    let asked = self.c.cons[i].unpack.get(j) == Some(&true);
                    *p = self.single(t, asked);
                }
            }
        }
        self.plans[i] = Some(plan);
        self.busy[i] = false;
    }
    /// The constructor of a type that has only one, with one field that is not a pointer
    /// to something lazy, or with a few of any kind if that was asked for.
    fn single(&mut self, t: Ty, asked: bool) -> Option<ConId> {
        let t = self.c.expose(t);
        let TyNode::Con(tc, l) = self.c.tys.node(t) else { return None };
        let tc = self.c.h.tycon(tc);
        if tc.cons.len() != 1 || self.c.rep(t) != Rep::Lifted {
            return None;
        }
        let k = ConId(tc.cons[0].0);
        self.plan(k);
        self.plans[k.0 as usize].as_ref()?;
        let c = self.c.con_of(k);
        if !c.ex.is_empty() || c.gadt || c.newtype || c.univ.len() != l.len as usize {
            return None;
        }
        let f = self.fields(k);
        let small = matches!(f.len(), 1..=MOST);
        (asked && small || f.len() == 1 && matches!(self.c.rep(f[0].0), Rep::Int | Rep::Double | Rep::Ptr)).then_some(k)
    }
    /// The fields that a constructor will have, and which are strict.
    fn fields(&mut self, k: ConId) -> Vec<(Ty, bool)> {
        let i = k.0 as usize;
        let plan = self.plans[i].clone().unwrap();
        let mut out = Vec::new();
        for (j, p) in plan.into_iter().enumerate() {
            let t = self.c.cons[i].fields[j];
            match p {
                None => out.push((t, self.c.cons[i].strict[j])),
                Some(q) => out.extend(self.inner(q, t).1),
            }
        }
        out
    }
    /// Type arguments and fields of `k` in a value of type `t`.
    fn inner(&mut self, k: ConId, t: Ty) -> (Vec<Ty>, Vec<(Ty, bool)>) {
        let t = self.c.expose(t);
        let TyNode::Con(_, l) = self.c.tys.node(t) else { unreachable!() };
        let tys = self.c.tys.vec(l);
        let s = self.c.con_subst(k, &tys);
        let fs = self.fields(k);
        (tys, fs.into_iter().map(|(f, s1)| (self.c.tys.subst(f, &s), s1)).collect())
    }

    fn build(&mut self, e: E, k: ConId, tys: List<Ty>, l: List<E>) -> CE {
        let plan = self.plans[k.0 as usize].clone().unwrap();
        let t = self.c.type_of(e);
        let mut args = Vec::new();
        let mut open = Vec::new();
        for (a, p) in self.c.vec(l).into_iter().zip(plan) {
            let Some(q) = p else {
                args.push(a);
                continue;
            };
            let at = self.c.type_of(a);
            let vs = self.vars(q, at).1;
            args.extend(vs.iter().map(|v| self.c.var(*v)).collect::<Vec<E>>());
            open.push((a, q, at, vs));
        }
        let args = self.c.mk(&args);
        let mut r = self.c.e(CE::Con(k, tys, args));
        for (a, q, at, vs) in open.into_iter().rev() {
            let b = self.c.fresh("u", at);
            let vars = self.c.mk(&vs);
            r = self.c.case(a, b, t, &[Alt { con: AltCon::Con(q), tvs: List::new(0, 0), vars, body: r }]);
        }
        self.c.at(r)
    }
    fn vars(&mut self, k: ConId, t: Ty) -> (Vec<Ty>, Vec<V>) {
        let (tys, fs) = self.inner(k, t);
        (tys, fs.into_iter().map(|(f, _)| self.c.fresh("u", f)).collect())
    }
    fn take(&mut self, a: Alt, k: ConId) -> Alt {
        let plan = self.plans[k.0 as usize].clone().unwrap();
        let mut vars = Vec::new();
        let mut body = a.body;
        for (v, p) in self.c.vec(a.vars).into_iter().zip(plan) {
            let Some(q) = p else {
                vars.push(v);
                continue;
            };
            let (tys, vs) = self.vars(q, self.c.vars[v.0 as usize].ty);
            let es: Vec<E> = vs.iter().map(|v| self.c.var(*v)).collect();
            let (tys, es) = (self.c.mk_tys(&tys), self.c.mk(&es));
            let x = self.c.e(CE::Con(q, tys, es));
            body = self.c.e(CE::Let(v, x, body));
            vars.extend(vs);
        }
        Alt { vars: self.c.mk(&vars), body, ..a }
    }
}
