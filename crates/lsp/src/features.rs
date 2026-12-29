//! What the editor asks about a file: types, places, completions, hints.
use crate::analysis::{header, name_of, Analysis, Engine};
use crate::json::Json;
use crate::obj;
use crate::text::*;
use front::hir::*;
use front::rename::{Filter, Names, Ref, Ty as Named, Val};
use front::typecheck::{zonk, NO_TY};
use front::types::{Ty, TyNode};
use repl::Show;
use std::path::Path;
use syntax::docs::Doc;
use syntax::ast::{Ast, Decl, DeclId, Import, Pat};
use syntax::intern::{FxMap, FxSet, Interner, Sym};
use syntax::span::Span;

pub const KEYWORDS: &[&str] = &[
    "case", "class", "data", "deriving", "do", "else", "forall", "foreign", "if", "import", "in", "infix", "infixl",
    "infixr", "instance", "let", "module", "newtype", "of", "qualified", "then", "type", "where",
];

/// What a library module offers, for completions that add an import.
pub struct Offer {
    pub name: &'static str,
    pub module: &'static str,
    pub detail: String,
    pub kind: usize,
    /// The type or class to import it with.
    pub under: Option<&'static str>,
}

pub fn show<'a>(a: &'a mut Analysis, e: &'a Engine) -> Show<'a> {
    Show { f: &mut a.f, names: &e.names, lib: e.lib.display().to_string() }
}
/// A type for reading: unknown parts print as `_`.
pub fn type_text(a: &mut Analysis, e: &mut Engine, t: Ty) -> Option<String> {
    if t.0 == NO_TY {
        return None;
    }
    let ty = &mut a.f.typed;
    let z = zonk(&mut ty.tys, &mut ty.metas, t);
    let mut open = Vec::new();
    metas(&a.f.typed, z, &mut open);
    if !open.is_empty() {
        let hole = e.names.intern("_");
        for m in open {
            let ty = &mut a.f.typed;
            let v = ty.tys.new_tv(hole);
            ty.metas[m as usize].sol = Some(ty.tys.var(v));
        }
    }
    Some(show(a, e).typed(z).replace("_1", "_"))
}
fn metas(t: &front::typecheck::Typed, x: Ty, out: &mut Vec<u32>) {
    if !t.tys.has_meta(x) {
        return;
    }
    match t.tys.node(x) {
        TyNode::Meta(m) => {
            if !out.contains(&m) {
                out.push(m)
            }
        }
        TyNode::Con(_, l) | TyNode::Dict(_, l) | TyNode::Fam(_, l) => t.tys.list(l).for_each(|y| metas(t, y, out)),
        TyNode::App(a, b) | TyNode::Eq(a, b) => {
            metas(t, a, out);
            metas(t, b, out);
        }
        TyNode::Forall(_, ps, b) => {
            t.tys.list(ps).for_each(|y| metas(t, y, out));
            metas(t, b, out);
        }
        TyNode::Var(_) | TyNode::Lit(_) => {}
    }
}
/// The type of a variable or constructor as written, or as inferred.
pub fn val_type(a: &mut Analysis, e: &mut Engine, v: Val) -> Option<String> {
    if let Val::Var(v) = v {
        let declared = a.f.out.hir.sigs.contains_key(&v) || !matches!(a.f.out.hir.var(v).kind, VarKind::Local | VarKind::Top);
        if !declared {
            let t = a.f.typed.var_ty[v.0 as usize];
            return type_text(a, e, t);
        }
    }
    Some(show(a, e).val_type(v))
}

impl Analysis {
    pub fn src(&self) -> &str {
        &self.f.out.hir.modules[self.m].src
    }
    pub fn ast(&self) -> Option<&Ast> {
        self.tail.get(self.m.checked_sub(self.first)?).map(|s| &s.ast)
    }
    /// The name at an offset; the end of a name counts too.
    pub fn name_at(&self, at: u32) -> Option<(Span, Ref)> {
        let hits = self.refs.iter().filter(|(s, _)| s.lo <= at && at <= s.hi);
        // At `f|(x)` or `x|+y` the later one wins only if it starts here.
        let best = hits.clone().filter(|(s, _)| at < s.hi).map(|(s, _)| *s).next();
        let span = best.or_else(|| hits.clone().map(|(s, _)| *s).next())?;
        // The qualifier belongs to the name too, but is not in `refs`.
        self.refs.iter().filter(|(s, _)| *s == span).max_by_key(|(_, r)| rank(&self.f.out.hir, *r)).copied()
    }
    /// All that is written for the name at `s`, with the `M.` before it.
    pub fn written(&self, s: Span) -> Span {
        let w = self.words.iter().find(|w| w.span == s);
        w.map_or(s, |w| Span::new(w.start, w.span.hi))
    }
    /// Like `name_at`, also on the `M.` of a qualified name.
    pub fn name_near(&self, at: u32) -> Option<(Span, Ref)> {
        self.name_at(at).or_else(|| {
            let w = self.words.iter().find(|w| w.start <= at && at <= w.span.hi)?;
            self.name_at(w.span.lo)
        })
    }
    fn own_exprs(&self) -> std::ops::Range<u32> {
        self.f.out.index.own[self.m].exprs.clone()
    }
    /// Type of the use of `v` that is written at `name`.
    fn used_at(&self, name: Span, v: Val) -> Option<Ty> {
        let h = &self.f.out.hir;
        let mut best: Option<(u32, Ty)> = None;
        for i in self.own_exprs() {
            let same = match h.exprs[i as usize] {
                HExpr::Var(w) => Val::Var(w) == v,
                HExpr::Con(c) => Val::Con(c) == v,
                _ => false,
            };
            let s = h.espans[i as usize];
            if same && s.lo <= name.lo && name.hi <= s.hi && best.is_none_or(|b| s.hi - s.lo < b.0) {
                best = Some((s.hi - s.lo, self.f.typed.expr_ty[i as usize]));
            }
        }
        best.map(|b| b.1).filter(|t| t.0 != NO_TY)
    }
}
/// Of two meanings at one place, such as a field pun, the local one counts.
fn rank(h: &Hir, r: Ref) -> u32 {
    match r {
        Ref::Val(Val::Var(v)) if h.var(v).kind == VarKind::Local => 3,
        Ref::Val(Val::Var(v)) if h.var(v).kind == VarKind::Top => 2,
        Ref::Mod(_) => 0,
        _ => 1,
    }
}

fn prefix(s: &str) -> String {
    if is_op(s) { format!("({s})") } else { s.into() }
}
fn code(s: &str) -> String {
    format!("```haskell\n{s}\n```")
}

// ----- hover -----

pub fn hover(a: &mut Analysis, e: &mut Engine, at: u32) -> Option<(String, Span)> {
    let Some((span, r)) = a.name_near(at) else {
        // Something without a name: a literal or a bracket.
        let h = &a.f.out.hir;
        let c = *a.src().as_bytes().get(at as usize)?;
        if c.is_ascii_whitespace() || c.is_ascii_alphabetic() || c == b'-' {
            return None;
        }
        let fits = |i: &u32| {
            let s = h.espans[*i as usize];
            s.lo <= at && at < s.hi && a.f.typed.expr_ty[*i as usize].0 != NO_TY
        };
        let i = a.own_exprs().filter(fits).min_by_key(|i| h.espans[*i as usize].hi - h.espans[*i as usize].lo)?;
        let (mut s, t) = (h.espans[i as usize], a.f.typed.expr_ty[i as usize]);
        // A string that is not closed may seem to go past the end.
        s.hi = s.hi.min(a.src().len() as u32);
        let text = a.src()[s.lo as usize..s.hi as usize].lines().next()?.to_string();
        let text = if text.chars().count() > 60 { text.chars().take(57).collect::<String>() + "..." } else { text };
        let t = type_text(a, e, t)?;
        return Some((code(&format!("{text} :: {t}")), s));
    };
    let name = name_of(&a.f.out, r).map(|n| e.names.str(n)).unwrap_or_default();
    let mut s = match r {
        Ref::Mod(m) => {
            let m = &a.f.out.hir.modules[m];
            if let Some(c) = &m.c {
                let mut s = format!("```c\n#include \"{}\"\n```\n\n`{}`", c.header, c.files.first().map(|f| f.display().to_string()).unwrap_or_default());
                if !c.skipped.is_empty() {
                    s += "\n\nNot available in Haskell:";
                    for (n, why) in c.skipped.iter().take(20) {
                        s += &format!("\n- `{n}`: {}", why.replace('`', "").replace('\'', ""));
                    }
                    if c.skipped.len() > 20 {
                        s += &format!("\n- and {} more", c.skipped.len() - 20);
                    }
                }
                return Some((s, span));
            }
            let text = code(&format!("module {}", e.names.str(m.name)));
            let docs = e.docs(&m.file, &m.src);
            return Some((text + &rendered(&docs.module), span));
        }
        Ref::Val(v) => {
            let t = val_type(a, e, v)?;
            let mut s = format!("{} :: {t}", prefix(name));
            let general = match v {
                Val::Var(v) => a.f.typed.var_ty[v.0 as usize],
                Val::Con(c) => a.f.typed.cons[c.0 as usize].sigma,
            };
            // At a use of something polymorphic, also what it stands for here.
            if general.0 != NO_TY && a.f.typed.tys.has_forall(general) {
                if let Some(u) = a.used_at(span, v).and_then(|u| type_text(a, e, u)) {
                    if u != t.rsplit_once(" => ").map_or(t.as_str(), |x| x.1) {
                        s += &format!("\n-- here: {u}");
                    }
                }
            }
            code(&s)
        }
        Ref::Ty(Named::Con(c)) => code(&show(a, e).tycon(c)),
        Ref::Ty(Named::Class(c)) => code(&show(a, e).class(c, None)),
    };
    if let Some((c, Some(i))) = header(&a.f.out, r, &e.names) {
        s += &format!("\n\n```c\n{}\n```", i.decl);
        let text = e.text(Path::new(&i.file)).unwrap_or_default();
        // The declaration may bring its comment along.
        let doc = c_docs(&text, i.line as usize, &i.decl).filter(|d| !i.decl.contains(&d[..]));
        s += &doc.map(|d| format!("\n\n{d}")).unwrap_or_default();
        s += &format!("\n\n*Declared in `{}`, line {}*", if i.file == *c.files[0] { c.header.as_str() } else { &i.file }, i.line);
    } else if let Some(d) = e.def(&a.f.out, r) {
        let h = &a.f.out.hir;
        if let Some(m) = h.modules.iter().find(|m| m.file == d.file) {
            let local = matches!(r, Ref::Val(Val::Var(v)) if h.var(v).kind == VarKind::Local);
            s += &if local {
                rendered(&above(&m.src, d.span.lo as usize, name))
            } else {
                let docs = e.docs(&m.file, &m.src);
                let doc = if matches!(r, Ref::Ty(_)) { docs.ty(name) } else { docs.val(name) };
                doc.map(rendered).unwrap_or_default()
            };
            if d.file != h.modules[a.m].file {
                s += &format!("\n\n*Defined in `{}`*", e.names.str(m.name));
            }
        }
    }
    Some((s, a.written(span)))
}

fn rendered(doc: &str) -> String {
    let text = Doc::new(doc).markdown();
    if text.is_empty() { text } else { format!("\n\n{text}") }
}

/// The comment of an item that was offered as a completion.
pub fn item_docs(e: &mut Engine, file: &str, name: &str, ty: bool) -> Option<String> {
    let src = e.text(Path::new(file))?;
    let docs = e.docs(file, &src);
    let doc = if ty { docs.ty(name) } else { docs.val(name) }?;
    Some(Doc::new(doc).markdown())
}

/// The comment of a declaration in a header: behind it, or right above.
fn c_docs(src: &str, line: usize, decl: &str) -> Option<String> {
    let lines: Vec<&str> = src.lines().collect();
    let clean = |s: &str| s.trim().trim_start_matches(['/', '*', '!', '<']).trim_end_matches("*/").trim().to_string();
    let first = line.checked_sub(1)?;
    // `decl` may start above the line of the name.
    let start = (first.saturating_sub(4)..=first).find(|i| lines.get(*i).is_some_and(|l| decl.lines().next().is_some_and(|d| l.contains(d.trim())))).unwrap_or(first);
    let last = lines.get(first)?;
    if let Some(i) = last.find("//").or_else(|| last.find("/*")).filter(|i| last[..*i].contains([';', ',', '}']) || last.trim_start().starts_with('#')) {
        return Some(clean(&last[i..])).filter(|s| !s.is_empty());
    }
    let mut out = Vec::new();
    let mut i = start;
    let block = i > 0 && lines[i - 1].trim_end().ends_with("*/");
    while i > 0 {
        i -= 1;
        let l = lines[i].trim();
        // Behind other code, it is about that.
        if block && !l.starts_with("/*") && l.contains("/*") || !block && !l.starts_with("//") {
            break;
        }
        out.push(clean(l));
        if block && l.starts_with("/*") {
            break;
        }
    }
    // A comment that goes on forever is not about one function.
    if out.len() > 60 || block && !lines[i].trim().starts_with("/*") {
        return None;
    }
    out.reverse();
    let text = out.join("\n").trim().to_string();
    (text.contains(char::is_alphabetic)).then_some(text)
}

/// The comment above a local definition, or above its type signature.
fn above(src: &str, at: usize, name: &str) -> String {
    let lines: Vec<&str> = src[..src[..at].rfind('\n').map_or(0, |i| i + 1)].lines().collect();
    let mut n = lines.len();
    let sig = [format!("{} ::", prefix(name)), format!("{} ::", name)];
    let mut k = n;
    while !name.is_empty() && k > 0 && !lines[k - 1].trim().is_empty() && !lines[k - 1].starts_with("--") {
        k -= 1;
        if sig.iter().any(|s| lines[k].trim_start().starts_with(s.as_str())) {
            n = k;
            break;
        }
    }
    let mut out: Vec<&str> = Vec::new();
    if n > 0 && lines[n - 1].trim_end().ends_with("-}") {
        while n > 0 {
            n -= 1;
            let l = lines[n].trim();
            let start = l.starts_with("{-");
            if l.starts_with("{-#") {
                return String::new();
            }
            out.push(l.trim_start_matches("{-").trim_end_matches("-}").trim());
            if start {
                break;
            }
        }
    } else {
        while n > 0 && lines[n - 1].trim_start().starts_with("--") {
            n -= 1;
            out.push(lines[n].trim_start().trim_start_matches('-').trim());
        }
    }
    out.reverse();
    if let Some(l) = out.first_mut() {
        *l = l.trim_start_matches(['|', '^']).trim_start();
    }
    out.join("\n").trim_matches(['-', ' ', '\n']).into()
}

// ----- hints -----

/// Arguments, their ends and the binding of every function in the file.
struct Fun {
    var: VarId,
    args: u32,
    /// End of the left side.
    end: u32,
}
fn functions(a: &Analysis) -> Vec<Fun> {
    let h = &a.f.out.hir;
    let id = ModId(a.m as u32);
    let own = a.f.out.index.own[a.m].vars.clone();
    let mut out = Vec::new();
    for b in h.binds.iter().filter(|b| b.module == id) {
        let BindKind::Fun(v, ms) = b.kind else { continue };
        if !own.contains(&v.0) || ms.is_empty() {
            continue;
        }
        let m = h.matches[h.nth(ms, 0).0 as usize];
        let x = h.var(v);
        // Made-up functions have no name in the text.
        let Some(name) = narrow(&a.words, x.span, x.name) else { continue };
        if !a.refs.iter().any(|(s, r)| *s == name && *r == Ref::Val(Val::Var(v))) {
            continue;
        }
        let end = h.list(m.pats).map(|p| h.pspans[p.0 as usize].hi).max().unwrap_or(0).max(name.hi);
        out.push(Fun { var: v, args: m.pats.len, end: close(a.src(), end) });
    }
    out
}
/// Past the closing parentheses that follow.
fn close(src: &str, at: u32) -> u32 {
    let n = src[at as usize..].find(|c| c != ')').unwrap_or(0);
    at + n as u32
}

pub fn hints(a: &mut Analysis, e: &mut Engine, within: Span) -> Vec<(u32, String)> {
    let mut want: Vec<(u32, Ty)> = Vec::new();
    let near = |at: u32| within.lo <= at && at <= within.hi;
    for f in functions(a) {
        let h = &a.f.out.hir;
        if h.sigs.contains_key(&f.var) || !near(f.end) || !matches!(h.var(f.var).kind, VarKind::Local | VarKind::Top) {
            continue;
        }
        let ty = &mut a.f.typed;
        let mut t = ty.var_ty[f.var.0 as usize];
        if t.0 == NO_TY {
            continue;
        }
        t = zonk(&mut ty.tys, &mut ty.metas, t);
        // With arguments, what follows them is the type of the result.
        if f.args > 0 {
            while let TyNode::Forall(_, _, b) = ty.tys.node(t) {
                t = b;
            }
            for _ in 0..f.args {
                match ty.tys.as_fun(t) {
                    Some((_, r)) => t = r,
                    None => break,
                }
            }
        }
        want.push((f.end, t));
    }
    // Variables of lambdas, `<-` and pattern bindings.
    let h = &a.f.out.hir;
    let mut pats: Vec<PId> = Vec::new();
    for i in a.own_exprs() {
        if let HExpr::Lam(ps, _) = h.exprs[i as usize] {
            pats.extend(h.list(ps));
        }
    }
    for s in &h.stmts {
        if let HStmt::Bind(p, _) = s {
            pats.push(*p);
        }
    }
    for b in h.binds.iter().filter(|b| b.module.0 == a.m as u32) {
        if let BindKind::Pat(p, _) = b.kind {
            pats.push(p);
        }
    }
    let own = a.f.out.index.own[a.m].pats.clone();
    while let Some(p) = pats.pop() {
        if !own.contains(&p.0) {
            continue;
        }
        match h.pats[p.0 as usize] {
            HPat::Var(v) => {
                let x = h.var(v);
                let named = a.refs.iter().any(|(s, r)| *s == h.pspans[p.0 as usize] && *r == Ref::Val(Val::Var(v)));
                if named && near(x.span.hi) && !h.sigs.contains_key(&v) {
                    want.push((x.span.hi, a.f.typed.pat_ty[p.0 as usize]));
                }
            }
            HPat::As(_, p) | HPat::Lazy(p) | HPat::Bang(p) | HPat::View(_, p) => pats.push(p),
            HPat::Con(_, l) => pats.extend(h.list(l)),
            // The type is already written there.
            HPat::Sig(..) | HPat::Wild | HPat::Lit(..) => {}
        }
    }
    let mut out: Vec<(u32, String)> =
        want.into_iter().filter_map(|(at, t)| type_text(a, e, t).map(|s| (at, s))).collect();
    out.sort();
    out.dedup();
    out
}

/// Top-level bindings without a signature: where it goes, and its text.
pub fn missing_signatures(a: &mut Analysis, e: &mut Engine) -> Vec<(Span, u32, String)> {
    let mut out = Vec::new();
    for f in functions(a) {
        let x = a.f.out.hir.var(f.var);
        if x.kind != VarKind::Top || a.f.out.hir.sigs.contains_key(&f.var) || e.names.str(x.name).starts_with('$') {
            continue;
        }
        let (span, name) = (x.span, x.name);
        // One whose code has errors would get a wrong signature.
        let file = &a.f.out.hir.modules[a.m].file;
        if a.errors.iter().any(|(g, d)| g == file && span.lo <= d.span.lo && d.span.lo <= span.hi) {
            continue;
        }
        let Some(at) = narrow(&a.words, span, name) else { continue };
        let t = a.f.typed.var_ty[f.var.0 as usize];
        let Some(t) = type_text(a, e, t) else { continue };
        let Some(t) = as_imported(a, e, &t) else { continue };
        if !t.contains('_') {
            out.push((at, span.lo, format!("{} :: {t}", prefix(e.names.str(name)))));
        }
    }
    out.sort_by_key(|x| x.1);
    out
}

/// A type with its names as the file can write them, `M.Map` for `Map`.
/// Nothing if one of them has not been imported.
fn as_imported(a: &Analysis, e: &mut Engine, t: &str) -> Option<String> {
    let mut out = String::new();
    let mut rest = t;
    while let Some(c) = rest.chars().next() {
        let end = rest.find(|c| is_word(c) != is_word(rest.chars().next().unwrap())).unwrap_or(rest.len());
        let (word, after) = rest.split_at(end);
        if c.is_uppercase() {
            let q = qualifier(a, e.names.intern(word))?;
            if q != Sym(0) {
                out += e.names.str(q);
                out.push('.');
            }
        }
        out += word;
        rest = after;
    }
    Some(out)
}
/// What has to stand before the name of a type or class; `Sym(0)` for nothing.
fn qualifier(a: &Analysis, name: Sym) -> Option<Sym> {
    let sc = &a.f.out.scopes[a.m];
    if sc.tops.types.contains_key(&name) {
        return Some(Sym(0));
    }
    let has = |i: &&front::rename::Imp| match &i.filter {
        Filter::All => a.f.out.scopes[i.dep].exports.types.contains_key(&name),
        Filter::Only(n) => n.types.contains_key(&name),
        Filter::Hiding(_, t) => !t.contains(&name) && a.f.out.scopes[i.dep].exports.types.contains_key(&name),
    };
    if sc.imports.iter().filter(|i| !i.qualified).any(|i| has(&i)) {
        return Some(Sym(0));
    }
    sc.imports.iter().find(has).map(|i| i.qual)
}

// ----- signature help -----

pub fn signature(a: &mut Analysis, e: &mut Engine, at: u32) -> Option<Json> {
    let h = &a.f.out.hir;
    let gap = |hi: u32| hi <= at && a.src()[hi as usize..at as usize].chars().all(|c| c == ' ');
    let mut best: Option<(Span, Val, u32)> = None;
    // In `f g |` the next argument is for `f`.
    let mut done: FxSet<EId> = FxSet::default();
    for i in a.own_exprs() {
        if let HExpr::App(_, args) = h.exprs[i as usize] {
            done.extend(h.list(args).filter(|x| h.espans[x.0 as usize].hi < at));
        }
    }
    for i in a.own_exprs() {
        let s = h.espans[i as usize];
        if s.lo > at || at > s.hi && !gap(s.hi) {
            continue;
        }
        let (f, n) = match h.exprs[i as usize] {
            HExpr::App(f, args) => {
                let done = h.list(args).filter(|x| h.espans[x.0 as usize].hi < at).count() as u32;
                (f, done)
            }
            HExpr::Var(_) | HExpr::Con(_) if s.hi < at && !done.contains(&EId(i)) => (EId(i), 0),
            _ => continue,
        };
        let v = match h.exprs[f.0 as usize] {
            HExpr::Var(v) if v != VarId::NONE => Val::Var(v),
            HExpr::Con(c) => Val::Con(c),
            _ => continue,
        };
        let fs = h.espans[f.0 as usize];
        // Operators and functions that the text does not name are no help.
        let named = a.refs.iter().any(|(s, r)| s.lo >= fs.lo && s.hi <= fs.hi && *r == Ref::Val(v));
        if !named || fs.lo != s.lo || fs.hi >= at {
            continue;
        }
        if best.is_none_or(|(b, ..)| s.lo > b.lo || s.lo == b.lo && n > 0) {
            best = Some((s, v, n));
        }
    }
    let (_, v, n) = best?;
    let name = name_of(&a.f.out, Ref::Val(v)).map(|n| e.names.str(n))?;
    let t = val_type(a, e, v)?;
    let label = format!("{} :: {t}", prefix(name));
    let body = label.len() - t.len() + t.rfind("=> ").map_or(0, |i| i + 3);
    let parts = arrows(&label[body..]);
    if parts.len() < 2 {
        return None;
    }
    let u16s = |i: usize| label[..i].encode_utf16().count();
    let params: Vec<Json> = parts[..parts.len() - 1]
        .iter()
        .map(|(lo, hi)| obj! { "label": vec![u16s(body + lo), u16s(body + hi)] })
        .collect();
    let sig = obj! { "label": label.clone(), "parameters": params };
    Some(obj! { "signatures": vec![sig], "activeSignature": 0, "activeParameter": n })
}
/// The parts of `a -> (b -> c) -> d`.
fn arrows(t: &str) -> Vec<(usize, usize)> {
    let (mut depth, mut lo) = (0, 0);
    let mut out = Vec::new();
    let b = t.as_bytes();
    for i in 0..b.len() {
        match b[i] {
            b'(' | b'[' | b'{' => depth += 1,
            b')' | b']' | b'}' => depth -= 1,
            b'-' if depth == 0 && b.get(i + 1) == Some(&b'>') => {
                out.push((lo, i.saturating_sub(1)));
                lo = i + 3;
            }
            _ => {}
        }
    }
    out.push((lo.min(t.len()), t.len()));
    out
}

// ----- symbols -----

pub struct Symbol {
    pub name: String,
    pub kind: usize,
    pub whole: Span,
    pub at: Span,
    pub children: Vec<Symbol>,
}

pub fn symbols(a: &Ast, src: &str, ws: &[Word], names: &Interner) -> Vec<Symbol> {
    let mut out: Vec<Symbol> = Vec::new();
    let sym = |name: Sym, kind: usize, whole: Span| Symbol {
        name: names.str(name).into(),
        kind,
        whole,
        at: narrow(ws, whole, name).unwrap_or(whole),
        children: Vec::new(),
    };
    for d in &a.decls {
        let s = a.decl_span(*d);
        match a[*d] {
            Decl::Clause(f, ..) => match out.last_mut() {
                // Later equations of the same function.
                Some(l) if l.kind == 12 && l.name == names.str(f) => l.whole = l.whole.to(s),
                _ => out.push(sym(f, 12, s)),
            },
            Decl::PatBind(p, _) => {
                let mut vs = Vec::new();
                pat_names(a, p, &mut vs);
                out.extend(vs.into_iter().map(|v| Symbol { whole: s, ..sym(v, 13, a.pat_span(p)) }));
            }
            Decl::Data(i) => {
                let d = a.data[i as usize];
                let mut x = sym(d.name, if d.newtype { 23 } else { 10 }, s);
                for c in a.list(d.cons) {
                    let cs = a.con_span(c);
                    let mut y = sym(a[c].name, 22, cs);
                    y.children = a.list(a[c].labels).map(|l| sym(l, 8, cs)).collect();
                    x.children.push(y);
                }
                out.push(x);
            }
            Decl::TypeSyn(n, ..) => out.push(sym(n, 26, s)),
            Decl::Class(i) => {
                let c = a.class[i as usize];
                let mut x = sym(c.name, 11, s);
                for d in a.list(c.decls) {
                    if let Decl::Sig(vs, _) = a[d] {
                        x.children.extend(a.list(vs).map(|v| sym(v, 6, a.decl_span(d))));
                    }
                }
                out.push(x);
            }
            Decl::Instance(i) => {
                let inst = a.inst[i as usize];
                let at = a.type_span(inst.head);
                let mut x = Symbol {
                    name: "instance ".to_string() + src[at.lo as usize..at.hi as usize].trim(),
                    kind: 19,
                    whole: s,
                    at,
                    children: vec![],
                };
                let ds: Vec<DeclId> = a.list(inst.decls).collect();
                for d in ds {
                    if let Decl::Clause(f, ..) = a[d] {
                        if x.children.last().is_none_or(|l| l.name != names.str(f)) {
                            x.children.push(sym(f, 6, a.decl_span(d)));
                        }
                    }
                }
                out.push(x);
            }
            Decl::Foreign(n, ..) => out.push(sym(n, 12, s)),
            _ => {}
        }
    }
    out
}
fn pat_names(a: &Ast, p: syntax::ast::PatId, out: &mut Vec<Sym>) {
    match a[p] {
        Pat::Var(s) => out.push(s),
        Pat::As(s, p) => {
            out.push(s);
            pat_names(a, p, out);
        }
        Pat::Con(_, l) | Pat::Ops(l) | Pat::Tuple(l) | Pat::Unboxed(l) | Pat::List(l) => a.list(l).for_each(|p| pat_names(a, p, out)),
        Pat::Lazy(p) | Pat::Bang(p) | Pat::Sig(p, _) | Pat::View(_, p) | Pat::Paren(p) => pat_names(a, p, out),
        Pat::TyArg(_) => {}
        Pat::Rec(..) | Pat::Wild | Pat::Lit(_) | Pat::NegLit(_) => {}
    }
}

// ----- completion -----

pub struct Item {
    pub label: String,
    pub kind: usize,
    pub detail: Option<String>,
    pub sort: u32,
    /// Module to import it from, with the text of the import item.
    pub import: Option<(String, String)>,
}

/// What stands before the cursor: qualifier, start of the name, the name so far.
pub fn before(src: &str, at: usize) -> (String, usize) {
    let line = src[..at].rfind('\n').map_or(0, |i| i + 1);
    let text = &src[line..at];
    let mut lo = text.len();
    for (i, c) in text.char_indices().rev() {
        if !is_word(c) {
            break;
        }
        lo = i;
    }
    let mut start = lo;
    while text[..start].ends_with('.') {
        let end = start - 1;
        let s = text[..end].rfind(|c| !is_word(c)).map_or(0, |i| i + text[i..].chars().next().unwrap().len_utf8());
        if !text[s..end].starts_with(char::is_uppercase) {
            break;
        }
        start = s;
    }
    (text[start..lo].trim_end_matches('.').to_string(), line + lo)
}

fn kind_of(h: &Hir, v: Val, ty: Option<&str>) -> usize {
    match v {
        Val::Con(_) => 20,
        Val::Var(v) => match h.var(v).kind {
            VarKind::Method(..) => 2,
            VarKind::Selector(_) => 5,
            _ if ty.is_some_and(|t| t.contains("->")) => 3,
            _ => 6,
        },
    }
}

pub fn complete(a: &mut Analysis, e: &mut Engine, offers: &[Offer], at: usize) -> Vec<Item> {
    let src = a.src().to_string();
    let (qual, lo) = before(&src, at);
    let word = &src[lo..at];
    let head = &src[src[..at].rfind('\n').map_or(0, |i| i + 1)..at];
    // In a comment or a string there is nothing to complete.
    let in_text = a.words.iter().all(|w| !(w.start as usize <= lo && lo <= w.span.hi as usize));
    if !word.is_empty() && in_text && !KEYWORDS.iter().any(|k| k.starts_with(word)) {
        return Vec::new();
    }
    if let Some(items) = import_items(a, e, head, &qual, word) {
        return items;
    }
    let fits = |s: &str| matches(s, word);
    let mut found: Vec<(u32, &'static str, Ref)> = Vec::new();
    let mut have: FxSet<Sym> = FxSet::default();
    let out = &a.f.out;
    let q = e.names.intern(&qual);
    if qual.is_empty() {
        for v in &out.index.locals {
            let n = out.hir.var(*v).name;
            if fits(e.names.str(n)) && have.insert(n) {
                found.push((0, e.names.str(n), Ref::Val(Val::Var(*v))));
            }
        }
    }
    let mut add = |sort: u32, ns: &Names, hide: Option<(&FxSet<Sym>, &FxSet<Sym>)>| {
        for (n, v) in &ns.vals {
            let s = e.names.str(*n);
            if fits(s) && usable(s) && hide.is_none_or(|h| !h.0.contains(n)) && have.insert(*n) {
                found.push((sort, s, Ref::Val(*v)));
            }
        }
        for (n, t) in &ns.types {
            let s = e.names.str(*n);
            if fits(s) && usable(s) && hide.is_none_or(|h| !h.1.contains(n)) {
                found.push((sort, s, Ref::Ty(*t)));
            }
        }
    };
    let sc = &out.scopes[a.m];
    if qual.is_empty() || q == out.hir.modules[a.m].name {
        add(1, &sc.tops, None);
    }
    let mut known = qual.is_empty();
    for i in &sc.imports {
        if if qual.is_empty() { i.qualified } else { i.qual != q } {
            continue;
        }
        known = true;
        match &i.filter {
            Filter::All => add(2, &out.scopes[i.dep].exports, None),
            Filter::Only(n) => add(2, n, None),
            Filter::Hiding(v, t) => add(2, &out.scopes[i.dep].exports, Some((v, t))),
        }
    }
    // The best ones only; more come as the name gets longer.
    found.sort_by_key(|(k, s, _)| (*k, !s.starts_with(word), s.len(), *s));
    found.truncate(300);
    let mut items: Vec<Item> = Vec::new();
    for (sort, s, r) in found {
        let (detail, kind) = match r {
            Ref::Val(v) => {
                let t = val_type(a, e, v);
                let k = kind_of(&a.f.out.hir, v, t.as_deref());
                (t, k)
            }
            Ref::Ty(Named::Class(_)) => (Some("class".into()), 8),
            _ => (Some("type".into()), 7),
        };
        items.push(Item { label: s.into(), kind, detail, sort, import: None });
    }
    let taken: FxSet<&str> = items.iter().map(|i| i.label.as_str()).collect();
    let mut extra: Vec<Item> = Vec::new();
    if known && qual.is_empty() && word.chars().count() >= 2 {
        for o in offers.iter().filter(|o| fits(o.name) && !taken.contains(o.name)) {
            extra.push(Item {
                label: o.name.into(),
                kind: o.kind,
                detail: Some(o.detail.clone()),
                sort: 5,
                import: Some((o.module.into(), import_text(o))),
            });
        }
        extra.truncate(100);
    } else if !known {
        // `Map.lookup` before `Map` has been imported.
        for o in offers.iter().filter(|o| fits(o.name) && stands_for(o.module, &qual)) {
            extra.push(Item {
                label: o.name.into(),
                kind: o.kind,
                detail: Some(o.detail.clone()),
                sort: 5,
                import: Some((o.module.into(), format!("qualified {qual}"))),
            });
        }
    }
    drop(taken);
    items.extend(extra);
    if qual.is_empty() && !word.is_empty() {
        for k in KEYWORDS.iter().filter(|k| k.starts_with(word)) {
            items.push(Item { label: k.to_string(), kind: 14, detail: None, sort: 3, import: None });
        }
    }
    items
}
fn usable(s: &str) -> bool {
    !s.contains('$') && !s.starts_with('(') && !s.starts_with('[') && !is_op(s)
}
/// Case matters only when the pattern has capitals.
fn matches(s: &str, word: &str) -> bool {
    if s.starts_with(word) {
        return true;
    }
    let w = word.to_lowercase();
    let mut want = w.chars().peekable();
    for c in s.to_lowercase().chars() {
        if want.peek() == Some(&c) {
            want.next();
        }
    }
    want.peek().is_none() && s.to_lowercase().starts_with(w.chars().next().unwrap())
}
/// Would someone write `alias` for `module`?
pub fn stands_for(module: &str, alias: &str) -> bool {
    module == alias
        || module.rsplit('.').next() == Some(alias)
        || matches!((alias, module), ("M" | "Map", "Data.Map" | "Data.Map.Strict") | ("S", "Data.Set") | ("IM", "Data.IntMap"))
}
pub fn import_text(o: &Offer) -> String {
    let n = prefix(o.name);
    match o.under {
        Some(t) => format!("{}({n})", prefix(t)),
        None => n,
    }
}

/// Inside an import declaration: modules, or what a module exports.
fn import_items(a: &mut Analysis, e: &mut Engine, head: &str, qual: &str, word: &str) -> Option<Vec<Item>> {
    let rest = head.trim_start().strip_prefix("import ")?;
    let mut items = Vec::new();
    if !rest.contains('(') {
        let part = if qual.is_empty() { word.to_string() } else { format!("{qual}.{word}") };
        for m in modules(a, e) {
            if !m.to_lowercase().starts_with(&part.to_lowercase()) {
                continue;
            }
            // The editor replaces only the last component.
            let cut = part.len() - word.len();
            items.push(Item { label: m[cut..].into(), kind: 9, detail: Some(m.clone()), sort: 0, import: None });
        }
        return Some(items);
    }
    let name = rest.trim_start().trim_start_matches("qualified ").trim_start();
    let end = name.find(|c: char| !is_word(c) && c != '.').unwrap_or(name.len());
    // The name of a header stands in quotes.
    let quoted = name.strip_prefix("C ").and_then(|n| n.trim_start().strip_prefix('"')?.split('"').next());
    let name = e.names.intern(quoted.unwrap_or(&name[..end]));
    let k = a.tail[a.m - a.first].ast.imports.iter().position(|i| i.module == name)?;
    let dep = a.tail[a.m - a.first].deps[k];
    let mut found: Vec<(&'static str, Ref)> = Vec::new();
    // `deps` of the file still index the whole program.
    let ex = &a.f.out.scopes[dep].exports;
    found.extend(ex.vals.iter().filter(|(_, v)| matches!(v, Val::Var(_))).map(|(n, v)| (e.names.str(*n), Ref::Val(*v))));
    found.extend(ex.types.iter().map(|(n, t)| (e.names.str(*n), Ref::Ty(*t))));
    found.retain(|(s, _)| usable(s) && matches(s, word));
    found.sort_by_key(|x| x.0);
    for (s, r) in found {
        let (detail, kind) = match r {
            Ref::Val(v) => {
                let t = val_type(a, e, v);
                let k = kind_of(&a.f.out.hir, v, t.as_deref());
                (t, k)
            }
            _ => (Some("type".into()), 7),
        };
        items.push(Item { label: s.into(), kind, detail, sort: 0, import: None });
    }
    Some(items)
}

/// Every module that an import could name.
fn modules(a: &Analysis, e: &mut Engine) -> Vec<String> {
    let mut out: Vec<String> = Vec::new();
    let (units, unit) = e.project(&a.file);
    for d in &units[unit as usize].deps {
        out.extend(units[*d as usize].exposed.iter().flatten().cloned());
    }
    let mut dirs = e.roots(&a.file);
    dirs.extend(units[unit as usize].dirs.iter().cloned());
    dirs.push(e.lib.clone());
    for d in dirs {
        for f in haskell_files(&d) {
            let Ok(rel) = f.strip_prefix(&d) else { continue };
            let parts: Vec<String> =
                rel.with_extension("").iter().map(|p| p.to_string_lossy().into_owned()).collect();
            if parts.iter().all(|p| p.starts_with(char::is_uppercase)) && f != a.file {
                out.push(parts.join("."));
            }
        }
    }
    out.retain(|m| !m.starts_with("Shsc."));
    out.sort();
    out.dedup();
    out
}

/// Haskell files below `dir`, without build output and hidden folders.
pub fn haskell_files(dir: &Path) -> Vec<std::path::PathBuf> {
    let mut out = Vec::new();
    let mut todo = vec![(dir.to_path_buf(), 0)];
    let mut looked = 0;
    while let Some((d, depth)) = todo.pop() {
        looked += 1;
        if looked > 5000 || depth > 12 {
            continue;
        }
        let Ok(entries) = std::fs::read_dir(&d) else { continue };
        for x in entries.flatten() {
            let name = x.file_name().to_string_lossy().into_owned();
            let Ok(t) = x.file_type() else { continue };
            if t.is_dir() {
                if !name.starts_with('.') && !name.starts_with("dist") && !matches!(&name[..], "target" | "node_modules") {
                    todo.push((x.path(), depth + 1));
                }
            } else if name.ends_with(".hs") || name.ends_with(".lhs") {
                out.push(x.path());
            }
        }
    }
    out.sort();
    out
}

/// Everything the library's public modules export.
pub fn offers(e: &mut Engine) -> Vec<Offer> {
    let lib = e.lib.clone();
    let names: Vec<String> = haskell_files(&lib)
        .iter()
        .filter_map(|f| f.strip_prefix(&lib).ok())
        .map(|f| f.with_extension("").iter().map(|p| p.to_string_lossy()).collect::<Vec<_>>().join("."))
        .filter(|m| !m.starts_with("Shsc.") && !m.starts_with("GHC.") && m != "Prelude")
        .collect();
    let text: String = names.iter().map(|m| format!("import qualified {m}\n")).collect();
    // A file that is not there, next to nothing.
    let file = Path::new("/shsc-offers/Offers.hs").to_path_buf();
    e.open.insert(file.clone(), text);
    let a = e.analyse(&file, None);
    e.open.remove(&file);
    let Ok(mut a) = a else { return Vec::new() };
    let mut best: FxMap<(Sym, bool), Vec<(usize, Ref)>> = FxMap::default();
    let deps: Vec<usize> = a.f.out.scopes[a.m].imports.iter().map(|i| i.dep).collect();
    for d in deps {
        let ex = &a.f.out.scopes[d].exports;
        let vals = ex.vals.iter().map(|(n, v)| ((*n, false), Ref::Val(*v)));
        for (k, r) in vals.chain(ex.types.iter().map(|(n, t)| ((*n, true), Ref::Ty(*t)))) {
            if !usable(e.names.str(k.0)) {
                continue;
            }
            let v = best.entry(k).or_default();
            // The same thing from several modules: the shortest name wins.
            let len = |m: usize| e.names.str(a.f.out.hir.modules[m].name).len();
            match v.iter_mut().find(|x| x.1 == r) {
                Some(x) if len(d) < len(x.0) => x.0 = d,
                Some(_) => {}
                None => v.push((d, r)),
            }
        }
    }
    let mut out = Vec::new();
    for ((n, _), v) in best {
        for (d, r) in v {
            let h = &a.f.out.hir;
            let module = e.names.str(h.modules[d].name);
            let under = match r {
                Ref::Val(Val::Con(c)) => Some(e.names.str(h.tycon(h.con(c).tycon).name)),
                _ => None,
            };
            let (detail, kind) = match r {
                Ref::Val(v) => {
                    let t = val_type(&mut a, e, v);
                    let k = kind_of(&a.f.out.hir, v, t.as_deref());
                    (t.unwrap_or_default(), k)
                }
                Ref::Ty(Named::Class(_)) => ("class".into(), 8),
                _ => ("type".into(), 7),
            };
            out.push(Offer { name: e.names.str(n), module, detail, kind, under });
        }
    }
    out.sort_by_key(|o| (o.name.len(), o.name, o.module.len(), o.module));
    out
}

/// The edit that imports `what` (an import item, or `qualified Alias`).
pub fn import_edit(a: &Analysis, names: &Interner, module: &str, what: &str) -> (u32, String) {
    let src = a.src();
    let empty = Vec::new();
    let imports: &Vec<Import> = a.ast().map_or(&empty, |x| &x.imports);
    if let Some(alias) = what.strip_prefix("qualified ") {
        let name = if alias == module { String::new() } else { format!(" as {alias}") };
        return new_import(a, src, imports, format!("import qualified {module}{name}"));
    }
    for i in imports {
        let list = i.items.is_some() && !i.hiding && !i.qualified;
        let end = i.span.hi as usize;
        if names.str(i.module) == module && list && src[..end].ends_with(')') {
            let inside = src[..end - 1].trim_end();
            let sep = if inside.ends_with(['(', ',']) { "" } else { ", " };
            return (inside.len() as u32, format!("{sep}{what}"));
        }
    }
    new_import(a, src, imports, format!("import {module} ({what})"))
}
fn new_import(a: &Analysis, src: &str, imports: &[Import], line: String) -> (u32, String) {
    let after = |at: usize| src[at..].find('\n').map(|i| at + i + 1);
    if let Some(i) = imports.last() {
        return match after(i.span.hi as usize) {
            Some(p) => (p as u32, line + "\n"),
            None => (src.len() as u32, format!("\n{line}\n")),
        };
    }
    // After the header's `where`, or before the first declaration.
    let first = a.ast().and_then(|x| x.decls.first().map(|d| x.decl_span(*d).lo as usize));
    if crate::analysis::module_name(src).is_some() {
        let limit = first.unwrap_or(src.len());
        if let Some(p) = src[..limit].rfind("where").and_then(after) {
            return (p as u32, format!("\n{line}\n"));
        }
    }
    let mut at = first.unwrap_or(src.len());
    at = src[..at].rfind('\n').map_or(0, |i| i + 1);
    // Above the comment that belongs to the declaration.
    while at > 0 && src[..at - 1].rsplit('\n').next().is_some_and(|l| l.starts_with("--")) {
        at = src[..at - 1].rfind('\n').map_or(0, |i| i + 1);
    }
    (at as u32, line + "\n\n")
}

/// Names in scope that look like `wrong`.
pub fn similar(a: &Analysis, e: &Engine, wrong: &str, types: bool) -> Vec<String> {
    let out = &a.f.out;
    let mut all: Vec<&'static str> = Vec::new();
    let mut take = |ns: &Names| {
        if types {
            all.extend(ns.types.keys().map(|n| e.names.str(*n)));
        } else {
            all.extend(ns.vals.keys().map(|n| e.names.str(*n)));
        }
    };
    let sc = &out.scopes[a.m];
    take(&sc.tops);
    for i in sc.imports.iter().filter(|i| !i.qualified) {
        match &i.filter {
            Filter::Only(n) => take(n),
            _ => take(&out.scopes[i.dep].exports),
        }
    }
    all.extend(out.index.locals.iter().map(|v| e.names.str(out.hir.var(*v).name)));
    let limit = match wrong.chars().count() {
        0..=2 => return Vec::new(),
        3..=4 => 1,
        _ => 2,
    };
    let mut v: Vec<(usize, &str)> =
        all.into_iter().filter(|s| usable(s)).map(|s| (distance(s, wrong), s)).filter(|x| x.0 <= limit).collect();
    v.sort();
    v.dedup();
    v.into_iter().take(3).map(|x| x.1.to_string()).collect()
}
fn distance(a: &str, b: &str) -> usize {
    let (a, b): (Vec<char>, Vec<char>) = (a.chars().collect(), b.chars().collect());
    if a.len().abs_diff(b.len()) > 2 {
        return 9;
    }
    let mut old: Vec<usize> = Vec::new();
    let mut row: Vec<usize> = (0..=b.len()).collect();
    for i in 1..=a.len() {
        let mut next = vec![i];
        for j in 1..=b.len() {
            let mut d = (row[j] + 1).min(next[j - 1] + 1).min(row[j - 1] + (a[i - 1] != b[j - 1]) as usize);
            if i > 1 && j > 1 && a[i - 1] == b[j - 2] && a[i - 2] == b[j - 1] {
                d = d.min(old[j - 2] + 1);
            }
            next.push(d);
        }
        old = std::mem::replace(&mut row, next);
    }
    row[b.len()]
}

/// The type a value's type is about, for "go to type definition".
pub fn type_def(a: &mut Analysis, r: Ref, at: Span) -> Option<Ref> {
    let Ref::Val(v) = r else { return Some(r) };
    let t = a.used_at(at, v).or_else(|| match v {
        Val::Var(v) => Some(a.f.typed.var_ty[v.0 as usize]),
        Val::Con(c) => Some(a.f.typed.cons[c.0 as usize].result),
    })?;
    if t.0 == NO_TY {
        return None;
    }
    let ty = &mut a.f.typed;
    let mut t = zonk(&mut ty.tys, &mut ty.metas, t);
    loop {
        t = match ty.tys.node(t) {
            TyNode::Forall(_, _, b) => b,
            // Of a function, the result.
            TyNode::Con(..) if ty.tys.as_fun(t).is_some() => ty.tys.as_fun(t).unwrap().1,
            TyNode::Con(c, _) => return Some(Ref::Ty(Named::Con(c))),
            TyNode::App(f, _) => f,
            _ => return None,
        }
    }
}
