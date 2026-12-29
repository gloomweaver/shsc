//! Names that are not in scope yet: which modules have them, and the edit that
//! imports them.
//!
//! What modules export is looked up once for the library, once for the packages of a
//! project, and again for the project's own modules when one of them changes.
use crate::analysis::{OFFERS, module_name, Analysis, Def, Engine};
use crate::features::{haskell_files, kind_of, val_type};
use crate::text::*;
use front::hir::Hir;
use front::hir::VarKind;
use front::load::{Source, Unit};
use front::rename::{Ref, Ty as Named, Val};
use std::collections::{HashMap, HashSet};
use std::hash::{Hash, Hasher};
use std::path::{Path, PathBuf};
use std::rc::Rc;
use syntax::ast::{Import, Subs};
use syntax::intern::{FxMap, Interner, Sym};
use syntax::span::Span;

/// How likely a module is the one that was meant, the best first.
const OWN: u32 = 0;
const COMMON: u32 = 1;
const OTHER: u32 = 2;
/// Mostly imported qualified, as its names are also in other modules.
const APART: u32 = 3;
pub const INTERNAL: u32 = 4;

/// Something that modules export.
pub struct Offer {
    pub name: &'static str,
    pub is_type: bool,
    pub detail: String,
    pub kind: usize,
    /// The type to import a constructor with.
    pub under: Option<&'static str>,
    /// A type with constructors, or a class with methods.
    pub more: bool,
    pub home: Home,
    /// The modules that have it, the best first.
    from: Vec<(u32, &'static str)>,
}

/// The module that defines a name, and its file.
#[derive(Clone)]
pub struct Home {
    pub module: &'static str,
    pub name: &'static str,
    pub file: String,
}

#[derive(Default)]
struct Index {
    offers: Vec<Offer>,
    /// The files that a module needs, its own first.
    needs: HashMap<&'static str, HashSet<String>>,
}

/// All that is known, for one server.
#[derive(Default)]
pub struct Known {
    lib: Option<Rc<Index>>,
    packages: HashMap<String, Rc<Index>>,
    own: Option<(PathBuf, Vec<(PathBuf, u64)>, Rc<Index>)>,
}

/// What a file can import.
#[derive(Default)]
pub struct Offers {
    lists: Vec<Rc<Index>>,
    file: String,
    /// Modules of the library that packages replace.
    hidden: Vec<String>,
}

impl Offers {
    /// Every offer, with the modules that this file can import it from.
    pub fn all(&self) -> impl Iterator<Item = (&Offer, Vec<(u32, &'static str)>)> {
        self.lists.iter().enumerate().flat_map(move |(k, l)| {
            let ok = move |m: &str| {
                // An import back to this file would go in a circle.
                l.needs.get(m).is_none_or(|n| !n.contains(&self.file))
                    && !(k == 0 && front::load::hides(&self.hidden, m))
            };
            l.offers.iter().filter_map(move |o| {
                let from: Vec<_> = o.from.iter().filter(|(_, m)| ok(m)).copied().collect();
                (!from.is_empty()).then_some((o, from))
            })
        })
    }
}

pub fn home(h: &Hir, names: &Interner, r: Ref) -> Option<Home> {
    let (module, name) = match r {
        Ref::Val(Val::Var(v)) if h.var(v).kind == VarKind::Local => return None,
        Ref::Val(Val::Var(v)) => (h.var(v).module, h.var(v).name),
        Ref::Val(Val::Con(c)) => (h.con(c).module, h.con(c).name),
        Ref::Ty(Named::Con(c)) => (h.tycon(c).module, h.tycon(c).name),
        Ref::Ty(Named::Class(c)) => (h.class(c).module, h.class(c).name),
        Ref::Mod(_) => return None,
    };
    let m = &h.modules[module.0 as usize];
    (m.c.is_none() && !m.file.is_empty()).then(|| Home { module: names.str(m.name), name: names.str(name), file: m.file.clone() })
}

impl Known {
    /// Is there nothing left to look up before a file can be completed quickly?
    pub fn ready(&self, e: &mut Engine, file: &Path) -> bool {
        let (units, unit) = e.project(file);
        self.lib.is_some() && (unit != 0 || (units[0].deps.is_empty() || self.packages.contains_key(&key(&units))) && self.own.as_ref().is_some_and(|o| o.0 == file.parent().unwrap_or(file)))
    }

    pub fn offers(&mut self, e: &mut Engine, file: &Path) -> Offers {
        let lib = self.lib.get_or_insert_with(|| {
            // For a crash in the middle: not again.
            Rc::default()
        });
        if lib.offers.is_empty() {
            *lib = Rc::new(library(e));
        }
        let mut lists = vec![lib.clone()];
        let (units, unit) = e.project(file);
        if unit != 0 {
            return Offers { lists, ..Default::default() };
        }
        let near = beside(e, file);
        if !units[0].deps.is_empty() {
            let k = key(&units);
            if !self.packages.contains_key(&k) {
                self.packages.insert(k.clone(), Rc::default());
                let modules = units[0].deps.iter().map(|d| &units[*d as usize]);
                let modules = modules.flat_map(|u| u.exposed.iter().flatten().chain(u.reexported.iter().map(|r| &r.0)).cloned()).collect();
                let found = collect(e, &near, modules, |m| if apart(m) { APART } else { OTHER });
                self.packages.insert(k.clone(), Rc::new(found));
            }
            lists.push(self.packages[&k].clone());
        }
        let own = own_modules(e, file, &units[0]);
        let dir = file.parent().unwrap_or(file).to_path_buf();
        let stamps: Vec<(PathBuf, u64)> = own.iter().map(|(f, _)| (f.clone(), stamp(e, f))).collect();
        // The file that is being written does not offer anything to itself.
        let same = |a: &[(PathBuf, u64)]| a.len() == stamps.len() && a.iter().zip(&stamps).all(|(a, b)| a.0 == b.0 && (a.1 == b.1 || a.0 == file));
        if self.own.as_ref().is_none_or(|o| o.0 != dir || !same(&o.1)) {
            self.own = Some((dir.clone(), stamps.clone(), Rc::default()));
            let modules: Vec<String> = own.into_iter().map(|o| o.1).collect();
            let found = if modules.is_empty() { Index::default() } else { collect(e, &near, modules, |_| OWN) };
            self.own = Some((dir, stamps, Rc::new(found)));
        }
        lists.push(self.own.as_ref().unwrap().2.clone());
        let hidden = units[0].deps.iter().flat_map(|d| units[*d as usize].hidden.clone()).chain(units[0].hidden.clone()).collect();
        Offers { lists, file: file.display().to_string(), hidden }
    }
}

fn key(units: &[Unit]) -> String {
    let deps = units[0].deps.iter().map(|d| &units[*d as usize]);
    deps.flat_map(|u| u.dirs.iter()).map(|d| d.display().to_string() + "\n").collect()
}

/// Changes when the text of a file does.
fn stamp(e: &Engine, f: &Path) -> u64 {
    let mut h = std::collections::hash_map::DefaultHasher::new();
    match e.open.get(f) {
        Some(t) => t.hash(&mut h),
        None => {
            let m = std::fs::metadata(f).ok();
            m.map(|m| (m.len(), m.modified().ok())).hash(&mut h);
        }
    }
    h.finish()
}

/// A file that is not there, next to `file` and with the same source folders. It
/// comes with the start of its text.
fn beside(e: &Engine, file: &Path) -> (PathBuf, String) {
    let name = module_name(&e.text(file).unwrap_or_default()).unwrap_or_default();
    let name = name.rsplit_once('.').map_or(String::new(), |n| format!("{}.", n.0));
    (file.with_file_name("ShscOffers.hs"), format!("module {name}ShscOffers where\n"))
}

/// Modules in the source folders of `file`, without programs.
fn own_modules(e: &Engine, file: &Path, unit: &Unit) -> Vec<(PathBuf, String)> {
    let mut dirs = e.roots(file);
    dirs.extend(unit.dirs.iter().cloned());
    let mut out: Vec<(PathBuf, String)> = Vec::new();
    let mut seen = HashSet::new();
    for d in dirs {
        let mut todo = vec![(d, String::new())];
        while let Some((d, prefix)) = todo.pop() {
            if !seen.insert((d.clone(), prefix.clone())) || out.len() > 2000 {
                continue;
            }
            for x in std::fs::read_dir(&d).into_iter().flatten().flatten() {
                let name = x.file_name().to_string_lossy().into_owned();
                if !name.starts_with(char::is_uppercase) {
                    continue;
                }
                if x.file_type().is_ok_and(|t| t.is_dir()) {
                    todo.push((x.path(), format!("{prefix}{name}.")));
                } else if let Some(n) = name.strip_suffix(".hs").or(name.strip_suffix(".lhs")) {
                    if n != "Setup" && n.chars().all(is_word) {
                        out.push((x.path(), format!("{prefix}{n}")));
                    }
                }
            }
        }
    }
    out.sort();
    // `A/B.hs` is only the module `A.B` if it says so.
    out.retain(|(f, m)| e.text(f).and_then(|t| module_name(&t)).as_ref() == Some(m));
    let mut names = HashSet::new();
    out.retain(|(_, m)| names.insert(m.clone()));
    out
}

fn apart(m: &str) -> bool {
    let starts = |l: &[&str]| l.iter().any(|p| m == *p || m.strip_prefix(p).is_some_and(|r| r.starts_with('.')));
    starts(&[
        "Data.Map", "Data.Set", "Data.IntMap", "Data.IntSet", "Data.Sequence", "Data.List.NonEmpty", "Data.Text", "Data.ByteString",
        "Data.Vector", "Data.HashMap", "Data.HashSet", "Data.Tree", "Data.Foldable1", "Data.Array", "Data.STRef.Lazy", "Data.Functor.Product", "Data.Functor.Sum",
    ])
}

/// Everything the library's public modules export.
fn library(e: &mut Engine) -> Index {
    let lib = e.lib.clone();
    let modules = haskell_files(&lib)
        .iter()
        .filter_map(|f| f.strip_prefix(&lib).ok())
        .map(|f| f.with_extension("").iter().map(|p| p.to_string_lossy()).collect::<Vec<_>>().join("."))
        .filter(|m| !m.starts_with("Shsc.") && m != "Prelude")
        .collect();
    let common = [
        "Control.Applicative", "Control.Concurrent", "Control.Concurrent.MVar", "Control.Exception", "Control.Monad", "Data.Bits", "Data.Char",
        "Data.Coerce", "Data.Either", "Data.Foldable", "Data.Function", "Data.Functor", "Data.IORef", "Data.Int", "Data.Kind", "Data.List",
        "Data.Maybe", "Data.Monoid", "Data.Ord", "Data.Proxy", "Data.Ratio", "Data.Semigroup", "Data.String", "Data.Traversable", "Data.Tuple",
        "Data.Void", "Data.Word", "Debug.Trace", "Numeric", "System.Environment", "System.Exit", "System.IO", "Text.Printf", "Text.Read",
    ];
    let tier = |m: &str| match m {
        _ if m.starts_with("GHC.") => INTERNAL,
        _ if common.contains(&m) => COMMON,
        _ if apart(m) => APART,
        _ => OTHER,
    };
    collect(e, &(Path::new(OFFERS).join("Offers.hs"), String::new()), modules, tier)
}

fn collect(e: &mut Engine, (file, head): &(PathBuf, String), modules: Vec<String>, tier: impl Fn(&str) -> u32) -> Index {
    let text = modules.iter().map(|m| format!("import qualified {m}\n"));
    e.open.insert(file.clone(), text.fold(head.clone(), |a, b| a + &b));
    // Of the library all types are known. To check all packages would take too long
    // for something that is only shown, so there the signatures have to do.
    let known = if head.is_empty() {
        let a = e.analyse(file, None).ok();
        a.map(|mut a| {
            let types = types(&mut a, e);
            (types, a.f.out, a.m, a.first, a.tail)
        })
    } else {
        e.names_of(file).map(|(out, m, first, tail)| (HashMap::new(), out, m, first, tail))
    };
    e.open.remove(file);
    let mut index = Index::default();
    let Some((types, out, m, first, tail)) = known else { return index };
    let h = &out.hir;
    let mut written: HashMap<u32, HashMap<&str, String>> = HashMap::new();
    let deps: Vec<usize> = out.scopes[m].imports.iter().map(|i| i.dep).collect();
    let wanted: HashSet<&str> = modules.iter().map(String::as_str).collect();
    let mut found: FxMap<(Sym, Kind), Vec<usize>> = FxMap::default();
    let mut order: Vec<(Sym, Kind, Ref)> = Vec::new();
    let mut all: HashSet<usize> = HashSet::new();
    for d in deps {
        let module = e.names.str(h.modules[d].name);
        if !wanted.contains(module) || !all.insert(d) {
            continue;
        }
        index.needs.insert(module, needs(first, &tail, d));
        let ex = &out.scopes[d].exports;
        let vals = ex.vals.iter().map(|(n, v)| (*n, Ref::Val(*v)));
        for (n, r) in vals.chain(ex.types.iter().map(|(n, t)| (*n, Ref::Ty(*t)))) {
            let s = e.names.str(n);
            if s.contains('$') || s.starts_with(['(', '[']) {
                continue;
            }
            let k = (n, kind(r));
            found.entry(k).or_insert_with(|| {
                order.push((n, k.1, r));
                Vec::new()
            }).push(d);
        }
    }
    for (n, k, r) in order {
        let mut from: Vec<(u32, &'static str)> = found[&(n, k)].iter().map(|d| e.names.str(h.modules[*d].name)).map(|m| (tier(m), m)).collect();
        from.sort_by_key(|(t, m)| (*t, m.len(), *m));
        let Some(home) = home(h, &e.names, r) else { continue };
        let under = match r {
            Ref::Val(Val::Con(c)) => Some(e.names.str(h.tycon(h.con(c).tycon).name)),
            _ => None,
        };
        // Only what the best module passes on.
        let best = found[&(n, k)].iter().find(|d| e.names.str(h.modules[**d].name) == from[0].1);
        let passed = |v: Val| best.is_some_and(|d| out.scopes[*d].exports.vals.values().any(|x| *x == v));
        let (more, is_type) = match r {
            Ref::Ty(Named::Con(c)) => (h.tycon(c).cons.iter().any(|c| passed(Val::Con(*c))), true),
            Ref::Ty(Named::Class(c)) => (h.class(c).methods.iter().any(|m| passed(Val::Var(*m))), true),
            _ => (false, false),
        };
        let (detail, kind) = match r {
            Ref::Val(v) => {
                let of = match v {
                    Val::Var(v) => h.var(v).module,
                    Val::Con(c) => h.con(c).module,
                };
                let known = types.get(&k).cloned();
                let t = known.or_else(|| written.entry(of.0).or_insert_with(|| signatures(&h.modules[of.0 as usize].src)).get(home.name).cloned());
                let k = kind_of(h, v, t.as_deref());
                (t.unwrap_or_default(), k)
            }
            Ref::Ty(Named::Class(_)) => ("class".into(), 8),
            _ => ("type".into(), 7),
        };
        index.offers.push(Offer { name: e.names.str(n), is_type, detail, kind, under, more, home, from });
    }
    index.offers.sort_by_key(|o| (o.name.len(), o.name, o.from[0].0, o.from[0].1.len(), o.from[0].1));
    index
}

/// The types of all that the file's imports export.
fn types(a: &mut Analysis, e: &mut Engine) -> HashMap<Kind, String> {
    let deps: Vec<usize> = a.f.out.scopes[a.m].imports.iter().map(|i| i.dep).collect();
    let all: HashSet<Kind> = deps.iter().flat_map(|d| a.f.out.scopes[*d].exports.vals.values().map(|v| kind(Ref::Val(*v)))).collect();
    let of = |k: Kind| if k.0 == 0 { Val::Var(front::hir::VarId(k.1)) } else { Val::Con(front::hir::DConId(k.1)) };
    all.into_iter().filter_map(|k| Some((k, val_type(a, e, of(k))?))).collect()
}

/// The type signatures in a module, on one line each.
fn signatures(src: &str) -> HashMap<&str, String> {
    let mut out = HashMap::new();
    let mut lines = src.lines().peekable();
    while let Some(l) = lines.next() {
        let indent = |l: &str| l.len() - l.trim_start().len();
        let Some((names, t)) = l.split_once("::") else { continue };
        let names: Vec<&str> = names.split(',').map(|n| n.trim().trim_start_matches('(').trim_end_matches(')')).collect();
        if names.iter().any(|n| n.is_empty() || n.contains(|c: char| c.is_whitespace() || matches!(c, '{' | '"' | '('))) {
            continue;
        }
        let bare = |t: &str| t.split("--").next().unwrap_or("").trim().to_string();
        let mut text = bare(t);
        while let Some(n) = lines.next_if(|n| indent(n) > indent(l) && !n.trim().is_empty()) {
            text = format!("{text} {}", bare(n));
        }
        let text = text.split_whitespace().collect::<Vec<_>>().join(" ");
        for n in names {
            out.entry(n).or_insert(text.clone());
        }
    }
    out
}

/// `Ref` as a key.
type Kind = (u8, u32);
fn kind(r: Ref) -> Kind {
    match r {
        Ref::Val(Val::Var(v)) => (0, v.0),
        Ref::Val(Val::Con(c)) => (1, c.0),
        Ref::Ty(Named::Con(c)) => (2, c.0),
        Ref::Ty(Named::Class(c)) => (3, c.0),
        Ref::Mod(m) => (4, m as u32),
    }
}

/// The files of module `d` and all it imports, without the library's.
fn needs(first: usize, tail: &[Source], d: usize) -> HashSet<String> {
    let mut out = HashSet::new();
    let mut todo = vec![d];
    while let Some(d) = todo.pop() {
        let Some(s) = d.checked_sub(first).and_then(|i| tail.get(i)) else { continue };
        if out.insert(s.file.clone()) {
            todo.extend(&s.deps);
        }
    }
    out
}

/// Would someone write `alias` for `module`?
pub fn stands_for(module: &str, alias: &str) -> bool {
    let short: &[&str] = match module {
        "Data.Map" | "Data.Map.Strict" => &["M", "Map"],
        "Data.IntMap" | "Data.IntMap.Strict" => &["IM", "IntMap"],
        "Data.Set" => &["S"],
        "Data.IntSet" => &["IS"],
        "Data.Sequence" => &["Seq"],
        "Data.List" => &["L"],
        "Data.List.NonEmpty" => &["NE", "N"],
        "Data.Char" => &["C"],
        "Data.Foldable" => &["F"],
        "Data.Traversable" => &["T"],
        "Control.Exception" => &["E", "Ex"],
        "Data.Text" => &["T"],
        "Data.Text.IO" => &["T", "TIO"],
        "Data.Text.Encoding" => &["T", "TE"],
        "Data.Text.Lazy" => &["TL", "LT"],
        "Data.Text.Lazy.IO" => &["TL", "TLIO"],
        "Data.Text.Lazy.Builder" => &["TB", "B"],
        "Data.ByteString" => &["B", "BS"],
        "Data.ByteString.Char8" => &["B", "BS", "BC", "B8", "BS8", "C8"],
        "Data.ByteString.Lazy" => &["BL", "LBS", "BSL"],
        "Data.ByteString.Lazy.Char8" => &["BL", "BLC", "BL8", "LBS", "L8"],
        "Data.ByteString.Builder" => &["B", "BB"],
        "Data.Vector" => &["V"],
        "Data.Vector.Unboxed" => &["VU", "U", "UV"],
        "Data.Vector.Mutable" => &["VM", "MV"],
        "Data.HashMap.Strict" => &["HM", "HashMap"],
        "Data.HashSet" => &["HS"],
        "Data.Aeson" => &["A", "J"],
        _ => &[],
    };
    module == alias || module.rsplit('.').next() == Some(alias) || short.contains(&alias)
}

/// `M.lookup` and `Map.!` without the qualifier, which comes first.
pub fn split(full: &str) -> (&str, &str) {
    let mut at = 0;
    while let Some(n) = full[at..].find(|c| !is_word(c)) {
        let part = &full[at..at + n];
        if !part.starts_with(char::is_uppercase) || !full[at + n..].starts_with('.') || at + n + 1 == full.len() {
            break;
        }
        at += n + 1;
    }
    (full[..at].trim_end_matches('.'), &full[at..])
}

/// Something to import.
#[derive(Clone, PartialEq, Debug)]
pub struct Want {
    pub module: String,
    /// `import C "module"`
    pub c: bool,
    pub qualified: Option<String>,
    /// As it is written in a list, and the type that it goes under.
    pub name: String,
    pub under: Option<String>,
}

fn paren(s: &str) -> String {
    if is_op(s) { format!("({s})") } else { s.into() }
}

impl Want {
    pub fn new(o: &Offer, module: &str, qual: &str) -> Want {
        let name = match o.name {
            // A type operator looks like any other in a list.
            n if is_op(n) && o.is_type => format!("type ({n})"),
            // The builder of a pattern synonym.
            n if !o.is_type && o.under.is_none() && n.starts_with(|c: char| c.is_uppercase() || c == ':') => format!("pattern {}", paren(n)),
            n => paren(n),
        };
        Want { module: module.into(), c: false, qualified: (!qual.is_empty()).then(|| qual.into()), name, under: o.under.map(paren) }
    }
    /// With all constructors or methods.
    pub fn whole(mut self) -> Want {
        self.under = Some(self.under.unwrap_or(self.name));
        self.name = "..".into();
        self
    }
    /// An entry in an import list.
    pub fn item(&self) -> String {
        match &self.under {
            Some(t) => format!("{t} ({})", self.name),
            None => self.name.clone(),
        }
    }
    fn line(&self, imports: &[Import], src: &str) -> String {
        let m = &self.module;
        let Some(q) = &self.qualified else { return format!("import {m} ({})", self.item()) };
        if self.c {
            return format!("import C \"{m}\" as {q}");
        }
        let name = if q == m { String::new() } else { format!(" as {q}") };
        // As the file does it, else in the newer way.
        let old = imports.iter().any(|i| i.qualified && src[i.span.lo as usize..].trim_start_matches("import").trim_start().starts_with("qualified"));
        if old { format!("import qualified {m}{name}") } else { format!("import {m} qualified{name}") }
    }
}

/// The edit that imports something, which `shsc fmt` has nothing to add to if the
/// imports are in its style already. Without `style`, as for a file with lines that
/// `src` does not show, it changes nothing around.
pub fn import_edit(a: &Analysis, names: &Interner, w: &Want, style: bool) -> Def {
    let src = a.src();
    let empty = Vec::new();
    let imports: &Vec<Import> = a.ast().map_or(&empty, |x| &x.imports);
    let (at, text) = plain_edit(a, names, imports, w);
    let made = |span: Span, text: String| Def { file: text, span };
    let Some(last) = imports.iter().map(|i| i.span.hi as usize).max() else { return made(at, text) };
    let end = src[last..].find('\n').map_or(src.len(), |i| last + i + 1);
    let head = &src[..end];
    if style && at.hi as usize <= end && syntax::fmt::format(head).is_ok_and(|t| t == head) {
        let new = format!("{}{text}{}", &src[..at.lo as usize], &src[at.hi as usize..end]);
        if let Ok(new) = syntax::fmt::format(&new) {
            let (span, text) = difference(head, &new);
            return made(span, text);
        }
    }
    made(at, text)
}

/// The lines that differ, or the part that does if it is only one.
pub fn difference(old: &str, new: &str) -> (Span, String) {
    let (a, b): (Vec<&str>, Vec<&str>) = (old.split_inclusive('\n').collect(), new.split_inclusive('\n').collect());
    let head = a.iter().zip(&b).take_while(|(a, b)| a == b).count();
    let tail = a[head..].iter().rev().zip(b[head..].iter().rev()).take_while(|(a, b)| a == b).count();
    let size = |l: &[&str]| l.iter().map(|l| l.len()).sum::<usize>();
    let (mut lo, mut hi) = (size(&a[..head]), size(&a[..a.len() - tail]));
    let mut text = b[head..b.len() - tail].concat();
    if a.len() == head + tail + 1 && b.len() == head + tail + 1 {
        let same: usize = old[lo..hi].chars().zip(text.chars()).take_while(|(a, b)| a == b).map(|c| c.0.len_utf8()).sum();
        lo += same;
        text.drain(..same);
        let same: usize = old[lo..hi].chars().rev().zip(text.chars().rev()).take_while(|(a, b)| a == b).map(|c| c.0.len_utf8()).sum();
        hi -= same;
        text.truncate(text.len() - same);
    }
    (Span::new(lo as u32, hi as u32), text)
}

fn plain_edit(a: &Analysis, names: &Interner, imports: &[Import], w: &Want) -> (Span, String) {
    let src = a.src();
    let insert = |at: usize, text: String| (Span::new(at as u32, at as u32), text);
    for i in imports {
        let Some(items) = i.items.as_ref().filter(|_| !i.hiding && i.c == w.c && names.str(i.module) == w.module) else { continue };
        let alias = i.alias.unwrap_or(i.module);
        let fits = match &w.qualified {
            Some(q) => names.str(alias) == q,
            None => !i.qualified,
        };
        let end = i.span.hi as usize;
        if !fits || !src[..end].ends_with(')') {
            continue;
        }
        // The type may be there without what is under it.
        let of = |s: Span| &src[s.lo as usize..s.hi as usize];
        let parent = items.iter().find(|x| w.under.as_ref().is_some_and(|u| paren(names.str(x.name.n)) == *u));
        if let Some(p) = parent {
            let hi = p.span.hi as usize;
            return match p.subs {
                Subs::None => insert(hi, format!(" ({})", w.name)),
                _ if of(p.span).ends_with(')') => {
                    let inside = src[..hi - 1].trim_end();
                    insert(inside.len(), format!("{}{}", if inside.ends_with('(') { "" } else { ", " }, w.name))
                }
                _ => insert(hi, String::new()),
            };
        }
        let text = w.item();
        if items.is_empty() {
            return insert(src[..end - 1].trim_end().len(), text);
        }
        // Between them as they are, in order if they are.
        let order = |s: &str| {
            let s = s.trim_start_matches("type ").trim_start_matches("pattern ").trim_start_matches('(');
            (!s.starts_with(char::is_alphanumeric), s.to_string())
        };
        let gap = items.get(1).map_or(", ", |x| &src[items[0].span.hi as usize..x.span.lo as usize]);
        let gap = if gap.contains("--") || gap.contains("{-") { ", " } else { gap };
        let sorted = items.windows(2).all(|x| order(of(x[0].span)) <= order(of(x[1].span)));
        let k = if sorted { items.iter().position(|x| order(of(x.span)) > order(&text)).unwrap_or(items.len()) } else { items.len() };
        return match k {
            0 => insert(items[0].span.lo as usize, format!("{text}{gap}")),
            _ => insert(items[k - 1].span.hi as usize, format!("{gap}{text}")),
        };
    }
    let line = w.line(imports, src);
    let after = |at: usize| match src[at..].find('\n') {
        Some(i) => (at + i + 1, false),
        None => (src.len(), true),
    };
    if let (Some(first), Some(last)) = (imports.first(), imports.last()) {
        let key = |i: &Import| (i.c, names.str(i.module).to_string());
        let sorted = imports.windows(2).all(|x| key(&x[0]) <= key(&x[1]));
        let before = imports.iter().take_while(|i| !sorted || key(i) <= (w.c, w.module.clone())).last();
        let Some(i) = before else { return insert(first.span.lo as usize, line + "\n") };
        debug_assert!(i.span.hi <= last.span.hi);
        let (at, open) = after(i.span.hi as usize);
        return insert(at, if open { format!("\n{line}\n") } else { line + "\n" });
    }
    if let Some(end) = header_end(src) {
        let (at, open) = after(end);
        return insert(at, if open { format!("\n\n{line}\n") } else { format!("\n{line}\n") });
    }
    // Before the first declaration, and above the comment that belongs to it.
    let mut at = a.ast().and_then(|x| x.decls.first().map(|d| x.decl_span(*d).lo as usize)).unwrap_or(src.len());
    at = src[..at].rfind('\n').map_or(0, |i| i + 1);
    while at > 0 && src[..at - 1].rsplit('\n').next().is_some_and(|l| l.starts_with("--")) {
        at = src[..at - 1].rfind('\n').map_or(0, |i| i + 1);
    }
    insert(at, line + "\n\n")
}

/// Behind the `where` of `module M where`.
fn header_end(src: &str) -> Option<usize> {
    module_name(src)?;
    let (mut i, mut depth) = (0, 0);
    while i < src.len() {
        let s = &src[i..];
        if s.starts_with("{-") {
            depth += 1;
            i += 2;
        } else if depth > 0 && s.starts_with("-}") {
            depth -= 1;
            i += 2;
        } else if depth == 0 && s.starts_with("--") {
            i += s.find('\n')?;
        } else if depth == 0 && s.starts_with(is_word) {
            let n = s.find(|c| !is_word(c)).unwrap_or(s.len());
            i += n;
            if &s[..n] == "where" {
                return Some(i);
            }
        } else {
            i += s.chars().next()?.len_utf8();
        }
    }
    None
}

/// Headers that `import C` could read for a qualifier like `RL`, the likely ones
/// first: those that other files of the project use, then those of its libraries.
pub fn headers(e: &mut Engine, file: &Path, alias: &str, name: &str) -> Vec<(String, String)> {
    if e.project(file).1 != 0 {
        return Vec::new();
    }
    let u = &e.c_unit(file);
    let mut dirs: Vec<PathBuf> = u.c_dirs.clone();
    let flags = u.cflags.iter().enumerate().filter_map(|(k, f)| match f.strip_prefix("-I")? {
        "" => u.cflags.get(k + 1).map(PathBuf::from),
        d => Some(d.into()),
    });
    dirs.extend(flags);
    let mut out: Vec<(String, String)> = Vec::new();
    let mut add = |h: String| {
        if !out.iter().any(|x| x.0 == h) {
            out.push((h, String::new()));
        }
    };
    for (f, _) in own_modules(e, file, u) {
        for l in e.text(&f).unwrap_or_default().lines().filter(|l| l.starts_with("import C ")) {
            let mut w = l["import C ".len()..].trim_start().trim_start_matches('"').splitn(2, '"');
            if let (Some(h), Some(rest)) = (w.next(), w.next()) {
                if rest.trim_start().strip_prefix("as ").is_some_and(|a| a.trim() == alias) {
                    add(h.into());
                }
            }
        }
    }
    let fits = |h: &str| {
        let (stem, alias) = (cimport::stem(h).to_lowercase(), alias.to_lowercase());
        let mut rest = alias.chars().peekable();
        stem.chars().for_each(|c| {
            rest.next_if_eq(&c);
        });
        rest.peek().is_none() && stem.starts_with(&alias[..1])
    };
    let mut near: Vec<String> = Vec::new();
    for d in &dirs {
        let l = std::fs::read_dir(d).into_iter().flatten().flatten().map(|x| x.file_name().to_string_lossy().into_owned());
        near.extend(l.filter(|n| n.ends_with(".h")));
    }
    near.extend(u.libs.iter().filter_map(|l| Some(format!("{}.h", l.strip_prefix("-l")?))));
    near.retain(|h| alias.is_ascii() && !alias.is_empty() && fits(h));
    near.sort_by_key(|h| (h.len(), h.clone()));
    near.into_iter().for_each(&mut add);
    // Only those that have the name.
    out.truncate(4);
    out.retain_mut(|(h, m)| {
        let system = PathBuf::from("/usr/include");
        let texts = dirs.iter().chain([&system]).filter_map(|d| std::fs::read(d.join(&*h)).ok());
        let rest = name.get(1..).unwrap_or(name).as_bytes();
        let may = |t: Vec<u8>| rest.is_empty() || t.windows(rest.len()).any(|w| w == rest);
        let gone = !texts.map(may).any(|x| x);
        *m = format!("Import C \"{h}\"");
        if gone && dirs.iter().any(|d| d.join(&*h).is_file()) {
            return false;
        }
        cimport::module(h, &u.cflags, &[]).is_ok_and(|c| c.item(name, false).or(c.item(name, true)).is_some())
    });
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn qualifiers() {
        for (s, q, n) in [("M.lookup", "M", "lookup"), ("Map.!", "Map", "!"), ("A.B.c", "A.B", "c"), ("<&>", "", "<&>"), (".:", "", ".:"), ("A..:", "A", ".:"), ("f'", "", "f'"), ("Foo", "", "Foo")] {
            assert_eq!(split(s), (q, n), "{s}");
        }
    }

    #[test]
    fn written_types() {
        let s = signatures("a, b :: Int -- one\n  -> Int\na = c\n\nclass C a where\n  (<+>) :: a\n    -> a\n  d :: a\nx = (y :: Int)\n");
        let v = |n| s.get(n).map(String::as_str);
        assert_eq!((v("a"), v("b"), v("<+>"), v("d"), v("x")), (Some("Int -> Int"), Some("Int -> Int"), Some("a -> a"), Some("a"), None));
    }

    #[test]
    fn differences() {
        let (s, t) = difference("a\nimport X (b)\nc\n", "a\nimport X (a, b)\nc\n");
        assert_eq!(((s.lo, s.hi), &t[..]), ((12, 12), "a, "));
        let (s, t) = difference("a\nc\n", "a\nb\nc\n");
        assert_eq!(((s.lo, s.hi), &t[..]), ((2, 2), "b\n"));
        assert_eq!(header_end("-- where\nmodule X ( -- * where\n  x) where\n"), Some(41));
    }
}
