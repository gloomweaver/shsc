//! Chooses one version of every package a project needs.
//!
//! Go takes the lowest version that satisfies everyone, which needs no search.
//! That cannot work for Hackage: its packages also have upper bounds, so the
//! lowest version one package accepts can be too high for another, and lower
//! bounds are rarely tested. So this is a search, newest versions first, and the
//! lockfile gives the stability that Go gets from its rule.
//!
//! It is depth-first with conflict-directed backjumping: a failure is explained by
//! the set of packages that caused it, and the search goes straight back to the
//! latest of them. Automatic flags are part of a choice, as in cabal.
use crate::cabal::{Cabal, Component, Env};
use crate::version::{Range, Version};
use std::cell::RefCell;
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::rc::Rc;

pub type Flags = BTreeMap<String, bool>;

/// What a package can be, from the best version to the worst.
pub struct Offer {
    pub version: Version,
    pub cabal: Result<Rc<Cabal>, String>,
}

pub trait Source {
    fn offers(&self, name: &str) -> Result<Option<Rc<Vec<Offer>>>, String>;
}

#[derive(Clone, Debug)]
pub struct Pick {
    pub version: Version,
    pub flags: Flags,
    pub libs: BTreeMap<String, Component>,
}

/// A dependency of the project itself.
#[derive(Clone, Debug)]
pub struct Want {
    pub name: String,
    pub libs: Vec<String>,
    pub range: Range,
}

type Conflict = BTreeSet<String>;
/// Stands for the project in conflicts and messages.
pub const ROOT: &str = "the project";

struct Choice {
    version: Version,
    cabal: Rc<Cabal>,
    flags: Flags,
    libs: RefCell<HashMap<String, Rc<Result<Component, String>>>>,
}

impl Choice {
    fn lib(&self, name: &str) -> Rc<Result<Component, String>> {
        let key = if name == self.cabal.name { "" } else { name };
        let make = || {
            let l = self.cabal.lib(key).ok_or_else(|| match key {
                "" => "it has no library".to_string(),
                _ => format!("it has no library `{key}'"),
            })?;
            let mut c = l.component(&Env { flags: &self.flags })?;
            for d in &mut c.deps {
                d.range = self.cabal.newer.range(&self.cabal.name, &d.name, &d.range);
            }
            if c.buildable { Ok(c) } else { Err("it says that it cannot be built here".into()) }
        };
        self.libs.borrow_mut().entry(key.to_string()).or_insert_with(|| Rc::new(make())).clone()
    }
}

#[derive(Clone, Default)]
struct State {
    picks: BTreeMap<String, Rc<Choice>>,
    /// Who wants which versions of a package.
    wants: BTreeMap<String, Vec<(String, Range)>>,
    /// Libraries needed, and those whose dependencies were added already.
    libs: BTreeSet<(String, String)>,
    done: BTreeSet<(String, String)>,
}

pub struct Solver<'a> {
    source: &'a dyn Source,
    /// Versions to try first, from the lockfile.
    prefer: HashMap<String, Version>,
    flags: HashMap<String, Flags>,
    choices: RefCell<HashMap<(String, usize), Rc<Vec<Rc<Choice>>>>>,
    steps: u32,
    most: u32,
    /// How often a package was part of a conflict.
    trouble: HashMap<String, u32>,
    /// The deepest failure so far, for the message.
    worst: (usize, String),
}

const MAX_STEPS: u32 = 200_000;

pub fn solve(
    source: &dyn Source,
    wants: &[Want],
    prefer: HashMap<String, Version>,
    flags: HashMap<String, Flags>,
    tries: Option<u32>,
) -> Result<BTreeMap<String, Pick>, String> {
    let mut s = Solver { source, prefer, flags, choices: RefCell::default(), steps: 0, most: tries.unwrap_or(MAX_STEPS), trouble: HashMap::new(), worst: (0, String::new()) };
    let mut st = State::default();
    for w in wants {
        st.wants.entry(w.name.clone()).or_default().push((ROOT.into(), w.range.clone()));
        st.libs.extend(w.libs.iter().map(|l| (w.name.clone(), l.clone())));
    }
    match s.go(&st)? {
        Ok(st) => Ok(st
            .picks
            .iter()
            .map(|(n, c)| {
                let libs = st.done.iter().filter(|d| d.0 == *n);
                let libs = libs.map(|d| (d.1.clone(), (*c.lib(&d.1)).clone().unwrap())).collect();
                (n.clone(), Pick { version: c.version.clone(), flags: c.flags.clone(), libs })
            })
            .collect()),
        Err(_) => Err(format!("no versions of the packages fit together\n{}", s.worst.1)),
    }
}

impl Solver<'_> {
    /// Every way to set the automatic flags of an offer, the default first.
    fn choices(&self, name: &str, i: usize, o: &Offer) -> Rc<Vec<Rc<Choice>>> {
        let key = (name.to_string(), i);
        if let Some(c) = self.choices.borrow().get(&key) {
            return c.clone();
        }
        let mut out: Vec<Rc<Choice>> = Vec::new();
        if let Ok(cabal) = &o.cabal {
            let mut base: Flags = cabal.flags.iter().map(|f| (f.name.clone(), f.default)).collect();
            let set = self.flags.get(name);
            base.extend(set.into_iter().flatten().map(|(k, v)| (k.clone(), *v)));
            let mut free: Vec<String> = Vec::new();
            for f in cabal.libs.iter().flat_map(|l| l.flags_used()) {
                let auto = cabal.flags.iter().any(|x| x.name == f && !x.manual);
                if auto && !set.is_some_and(|s| s.contains_key(&f)) && !free.contains(&f) {
                    free.push(f);
                }
            }
            free.truncate(6);
            // Fewer changes come first.
            let mut masks: Vec<u32> = (0..1 << free.len()).collect();
            masks.sort_by_key(|m| m.count_ones());
            let mut seen: Vec<String> = Vec::new();
            for m in masks {
                let mut flags = base.clone();
                for (i, f) in free.iter().enumerate() {
                    if m >> i & 1 == 1 {
                        *flags.get_mut(f).unwrap() ^= true;
                    }
                }
                let c = Choice { version: o.version.clone(), cabal: cabal.clone(), flags, libs: RefCell::default() };
                // Settings that need the same packages are the same to the search.
                let sig = |l: &crate::cabal::Library| match &*c.lib(&l.name) {
                    Ok(k) => format!("{:?}", k.deps),
                    Err(e) => e.clone(),
                };
                let sig = cabal.libs.iter().map(sig).collect::<String>();
                if !seen.contains(&sig) {
                    seen.push(sig);
                    out.push(Rc::new(c));
                }
            }
        }
        let out = Rc::new(out);
        self.choices.borrow_mut().insert(key, out.clone());
        out
    }

    fn go(&mut self, st: &State) -> Result<Result<State, Conflict>, String> {
        // Next is a package without a choice, then what was in most conflicts so far,
        // then the one with the fewest versions left.
        let mut best: Option<((bool, std::cmp::Reverse<u32>, usize), &String, Rc<Vec<Offer>>)> = None;
        for (name, wants) in &st.wants {
            if st.picks.contains_key(name) {
                continue;
            }
            let Some(offers) = self.source.offers(name)? else {
                let who: Vec<&str> = wants.iter().map(|w| w.0.as_str()).collect();
                self.fail(st, format!("  there is no package `{name}', but {} needs it", who.join(", ")));
                return Ok(Err([wants[0].0.clone()].into()));
            };
            let n = offers.iter().filter(|o| wants.iter().all(|w| w.1.has(&o.version))).count();
            let key = (n > 1, std::cmp::Reverse(self.trouble.get(name).copied().unwrap_or(0)), n);
            if best.as_ref().is_none_or(|b| key < b.0) {
                best = Some((key, name, offers));
            }
        }
        let Some((_, name, offers)) = best else { return Ok(Ok(st.clone())) };
        let wants = &st.wants[name];
        let mut order: Vec<usize> = (0..offers.len()).filter(|i| wants.iter().all(|w| w.1.has(&offers[*i].version))).collect();
        if let Some(v) = self.prefer.get(name) {
            order.sort_by_key(|i| offers[*i].version != *v);
        }
        // Someone has to rule out every version not tried. Naming few packages makes
        // for long jumps back, so take the earliest, and only if still needed.
        let mut blame = Conflict::new();
        for o in offers.iter() {
            let out = |w: &&(String, Range)| !w.1.has(&o.version);
            if wants.iter().any(|w| out(&w)) && !wants.iter().filter(out).any(|w| blame.contains(&w.0)) {
                blame.insert(wants.iter().find(out).unwrap().0.clone());
            }
        }
        if !wants.iter().any(|w| blame.contains(&w.0)) {
            blame.insert(wants[0].0.clone());
        }
        let mut why = String::new();
        for i in order.iter().copied() {
            let o = &offers[i];
            if let Err(e) = &o.cabal {
                why.push_str(&format!("    {name}-{}: its .cabal file cannot be read: {e}\n", o.version));
            }
            for c in self.choices(name, i, o).iter() {
                self.steps += 1;
                if self.steps > self.most {
                    return Err(format!("gave up choosing package versions after {} tries; ask for exact versions of some packages\n{}", self.most, self.worst.1));
                }
                let mut next = st.clone();
                next.picks.insert(name.clone(), c.clone());
                match expand(&mut next) {
                    Err((set, e)) => {
                        if why.lines().count() < 4 {
                            why.push_str(&format!("    {name}-{}: {e}\n", c.version));
                        }
                        for p in &set {
                            *self.trouble.entry(p.clone()).or_default() += 1;
                        }
                        blame.extend(set);
                    }
                    Ok(()) => match self.go(&next)? {
                        Ok(done) => return Ok(Ok(done)),
                        // This package had no part in it, so other versions of it fail too.
                        Err(set) if !set.contains(name) => return Ok(Err(set)),
                        Err(set) => blame.extend(set),
                    },
                }
            }
        }
        blame.remove(name);
        let mut m = String::new();
        for (who, r) in wants {
            m.push_str(&format!("  {who} needs {name} {r}\n"));
        }
        if order.is_empty() {
            let have: Vec<String> = offers.iter().take(6).map(|o| o.version.to_string()).collect();
            let have = if have.is_empty() { vec!["nothing that may be used".into()] } else { have };
            m.push_str(&format!("    {name} exists as {}{}\n", have.join(", "), if offers.len() > 6 { ", ..." } else { "" }));
        }
        self.fail(st, m + &why);
        Ok(Err(blame))
    }

    fn fail(&mut self, st: &State, m: String) {
        if self.worst.1.is_empty() || st.picks.len() > self.worst.0 {
            self.worst = (st.picks.len(), m.trim_end().to_string());
        }
    }
}

/// Adds what the chosen packages need. Fails when that contradicts a choice, with
/// the packages to blame.
fn expand(st: &mut State) -> Result<(), (Conflict, String)> {
    loop {
        let todo: Vec<_> = st.libs.iter().filter(|l| !st.done.contains(*l) && st.picks.contains_key(&l.0)).cloned().collect();
        if todo.is_empty() {
            return Ok(());
        }
        for (name, lib) in todo {
            let pick = st.picks[&name].clone();
            st.done.insert((name.clone(), lib.clone()));
            let comp = pick.lib(&lib);
            let comp = match &*comp {
                Ok(c) => c,
                Err(e) => return Err(([name.clone()].into(), e.clone())),
            };
            for d in &comp.deps {
                if let Some(inner) = internal(&pick.cabal, d) {
                    st.libs.extend(inner.into_iter().map(|l| (name.clone(), l)));
                    continue;
                }
                if let Some(p) = st.picks.get(&d.name).filter(|p| !d.range.has(&p.version)) {
                    let e = format!("needs {} {}, but {} was chosen", d.name, d.range, p.version);
                    return Err(([name.clone(), d.name.clone()].into(), e));
                }
                st.wants.entry(d.name.clone()).or_default().push((format!("{name}"), d.range.clone()));
                st.libs.extend(d.libs.iter().map(|l| (d.name.clone(), l.clone())));
            }
        }
    }
}

/// The libraries of the package itself that a dependency means, if it does.
pub fn internal(c: &Cabal, d: &crate::cabal::Dep) -> Option<Vec<String>> {
    if d.name == c.name {
        return Some(d.libs.clone());
    }
    // The old way to write it: just the library's name.
    (d.libs == [""] && c.libs.iter().any(|l| l.name == d.name)).then(|| vec![d.name.clone()])
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Packages as `name version: dependencies`.
    struct Fake(HashMap<String, Rc<Vec<Offer>>>);
    impl Source for Fake {
        fn offers(&self, n: &str) -> Result<Option<Rc<Vec<Offer>>>, String> {
            Ok(self.0.get(n).cloned())
        }
    }
    fn fake(src: &str) -> Fake {
        let mut m: HashMap<String, Vec<Offer>> = HashMap::new();
        for l in src.lines().filter(|l| !l.trim().is_empty()) {
            let (head, body) = l.split_once(':').unwrap();
            let (n, v) = head.trim().split_once(' ').unwrap();
            let text = if body.contains('|') { body.replace('|', "\n") } else { format!("library\n  build-depends: {body}\n") };
            let c = Cabal::parse(&format!("name: {n}\nversion: {v}\n{text}")).unwrap();
            m.entry(n.into()).or_default().push(Offer { version: Version::parse(v).unwrap(), cabal: Ok(Rc::new(c)) });
        }
        for v in m.values_mut() {
            v.sort_by(|a, b| b.version.cmp(&a.version));
        }
        Fake(m.into_iter().map(|(k, v)| (k, Rc::new(v))).collect())
    }
    fn run(src: &str, wants: &str, prefer: &[(&str, &str)]) -> Result<String, String> {
        let wants: Vec<Want> =
            crate::cabal::deps(wants).unwrap().into_iter().map(|d| Want { name: d.name, libs: d.libs, range: d.range }).collect();
        let prefer = prefer.iter().map(|(k, v)| (k.to_string(), Version::parse(v).unwrap())).collect();
        let r = solve(&fake(src), &wants, prefer, HashMap::new(), None)?;
        Ok(r.iter().map(|(n, p)| format!("{n}-{}", p.version)).collect::<Vec<_>>().join(" "))
    }

    #[test]
    fn newest_that_fits() {
        let db = "a 1: b <2\na 2: b >=2 && <3\nb 1:\nb 2:\nb 3:";
        assert_eq!(run(db, "a", &[]).unwrap(), "a-2 b-2");
        assert_eq!(run(db, "a, b <2", &[]).unwrap(), "a-1 b-1");
        assert_eq!(run(db, "a", &[("a", "1")]).unwrap(), "a-1 b-1");
        assert_eq!(run(db, "a >=2", &[("a", "1")]).unwrap(), "a-2 b-2");
        let e = run(db, "a >=2, b >=3", &[]).unwrap_err();
        assert!(e.contains("b"), "{e}");
        assert!(run(db, "nope", &[]).unwrap_err().contains("no package `nope'"));
    }

    #[test]
    fn jumps_back() {
        // Without backjumping, 12 packages of 9 versions each would be tried in full.
        let mut db = String::from("x 1: z ==1\nx 2: z ==2\ny 1: z ==1\nz 1:\nz 2:\n");
        for p in 0..12 {
            for v in 1..10 {
                db += &format!("p{p} {v}:\n");
            }
        }
        let all: String = (0..12).map(|p| format!("p{p}, ")).collect();
        assert!(run(&db, &format!("{all} x, y"), &[]).unwrap().ends_with("x-1 y-1 z-1"));
        assert!(run(&db, &format!("{all} x ==2, y"), &[]).is_err());
    }

    #[test]
    fn flags_and_inner_libraries() {
        let db = "a 1: |flag new|library|  if flag(new)|    build-depends: b >=2|  else|    build-depends: b <2, old|\nb 1:\nb 2:\nold 1:";
        assert_eq!(run(db, "a", &[]).unwrap(), "a-1 b-2");
        assert_eq!(run(db, "a, b ==1", &[]).unwrap(), "a-1 b-1 old-1");
        let db = "a 1: |library|  build-depends: a-in|library a-in|  build-depends: b|library more|  build-depends: c|\nb 1:\nc 1:";
        assert_eq!(run(db, "a", &[]).unwrap(), "a-1 b-1");
        assert_eq!(run(db, "a:{a,more}", &[]).unwrap(), "a-1 b-1 c-1");
        assert!(run(db, "a:none", &[]).unwrap_err().contains("no library `none'"));
    }
}
