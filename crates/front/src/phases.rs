//! The front end for a whole program, in two phases: first the library and packages
//! that never change, then everything else. Every build goes this way, so it makes no
//! difference to the result whether the first phase was done now or before.
use crate::hir::{Hir, ModId};
use crate::load::{Loader, Source, Unit};
use crate::saved::{Place, Reads};
use crate::splice::Progress;
use crate::{rename, typecheck};
use std::collections::BTreeSet;
use std::path::{Path, PathBuf};
use std::cell::RefCell;
use std::rc::Rc;
use std::time::SystemTime;
use syntax::intern::Interner;
use syntax::span::Diag;

/// Modules by unit and name.
pub type Set = BTreeSet<(u32, String)>;

/// Modules that are done.
#[derive(Default)]
pub struct Done {
    pub names: Interner,
    pub mods: Vec<Source>,
    pub out: rename::Output,
    pub checked: Option<typecheck::Checked>,
    /// All files that went into it.
    pub reads: Reads,
}

pub struct Job<'a> {
    pub file: &'a Path,
    pub units: Vec<Unit>,
    pub lib: PathBuf,
    /// Hashes the files that are read, for `Done::reads`.
    pub hash: Option<fn(&[u8]) -> String>,
    /// Where the first phase is kept.
    pub saved: Option<Place>,
    /// Told when a pass is over.
    pub lap: &'a mut dyn FnMut(&str),
    /// Do not go further than renaming.
    pub only_names: bool,
}

pub fn report(h: &Hir, errors: &[(ModId, Diag)]) -> Result<(), String> {
    if errors.is_empty() {
        return Ok(());
    }
    let show = |(m, d): &(ModId, Diag)| {
        let m = &h.modules[m.0 as usize];
        d.show(&m.file, &m.src)
    };
    Err(errors.iter().map(show).collect::<Vec<_>>().join("\n"))
}

impl Job<'_> {
    pub fn run(mut self) -> Result<Done, String> {
        let mut names = Interner::new();
        let mut l = Loader::with_units(&mut names, self.units.clone(), self.lib.clone());
        let guess = l.guess(self.file);
        // Imports for other systems or versions are guessed too, so for many programs the
        // guess is wrong each time. What was right is known from the last build then:
        // going on with the wrong modules would run all splices twice.
        let better = self.saved.as_ref().filter(|_| !self.only_names).and_then(|s| s.better(&guess));
        let start = better.unwrap_or_else(|| guess.clone());
        // What is wrong with the program itself should not wait for its packages. If the
        // first phase cannot be done, the program is, as a whole, what is wrong.
        let Ok(first) = self.first(&start) else { return self.rest(Done::default()).map(|r| r.0) };
        let (done, exact) = self.rest(first)?;
        match exact {
            None => Ok(done),
            Some(set) => {
                let first = self.first(&set)?;
                match self.rest(first)? {
                    (done, None) => {
                        if let Some(s) = self.saved.as_ref().filter(|_| !self.only_names) {
                            s.learn(&guess, &set);
                        }
                        Ok(done)
                    }
                    // Never expected; one phase is always right.
                    _ => self.rest(Done::default()).map(|r| r.0),
                }
            }
        }
    }

    fn loader<'n>(&self, names: &'n mut Interner, reads: &Rc<RefCell<Reads>>) -> Loader<'n> {
        let mut l = Loader::with_units(names, self.units.clone(), self.lib.clone());
        l.kept = self.saved.clone().filter(|_| self.hash.is_some() && !self.only_names).map(|p| (p, reads.clone()));
        let (reads, hash) = (reads.clone(), self.hash);
        let fixed: Vec<PathBuf> = self.units.iter().filter(|u| u.fixed).flat_map(|u| u.dirs.iter().chain(&u.includes).cloned()).collect();
        l.watch = Some(Box::new(move |p, b| {
            if fixed.iter().any(|d| p.starts_with(d)) {
                return;
            }
            let b = b.map(|b| hash.map_or(String::new(), |h| h(b)));
            reads.borrow_mut().push((p.to_path_buf(), b));
        }));
        l
    }

    /// Checks these modules and what they import.
    fn first(&mut self, set: &Set) -> Result<Done, String> {
        let saved = self.saved.clone().filter(|_| !self.only_names);
        if let Some(d) = saved.as_ref().and_then(|s| s.load(set)) {
            (self.lap)("load");
            return Ok(d);
        }
        let start = SystemTime::now();
        let mut names = Interner::new();
        let reads = Rc::default();
        let mut l = self.loader(&mut names, &reads);
        l.all(set)?;
        let mods = std::mem::take(&mut l.mods);
        let Progress { out, checked } = std::mem::take(&mut l.progress);
        drop(l);
        (self.lap)("parse");
        let mut done = self.check(Done { names, mods, out, checked, reads: reads.take() }, false)?;
        done.mods.iter_mut().for_each(Source::shed);
        if let Some(s) = saved {
            s.store(set, &done, start);
            (self.lap)("save");
        }
        Ok(done)
    }

    /// Goes on with the program. If the first phase was not for exactly the modules
    /// that the program needs, this stops and says which these are.
    fn rest(&mut self, first: Done) -> Result<(Done, Option<Set>), String> {
        let Done { mut names, mods, out, checked, reads } = first;
        let reads = Rc::new(RefCell::new(reads));
        let n = mods.len();
        let mut l = self.loader(&mut names, &reads).with_modules(mods);
        l.progress = Progress { out, checked };
        l.program(self.file)?;
        let exact = if n == 0 { None } else { wrong(&l, n) };
        let mods = std::mem::take(&mut l.mods);
        let Progress { out, checked } = std::mem::take(&mut l.progress);
        drop(l);
        (self.lap)("parse");
        let done = Done { names, mods, out, checked, reads: reads.take() };
        if exact.is_some() {
            return Ok((done, exact));
        }
        self.check(done, true).map(|d| (d, None))
    }

    fn check(&mut self, done: Done, last: bool) -> Result<Done, String> {
        let Done { mut names, mods, out, checked, reads } = done;
        let mut out = rename::resume(out, &mods, &mut names, mods.len(), false, None);
        report(&out.hir, &out.errors)?;
        (self.lap)("rename");
        if self.only_names {
            return Ok(Done { names, mods, out, checked, reads });
        }
        if !last {
            out.main = None;
        }
        let c = typecheck::resume(checked, &out.hir, &mut names, out.main, mods.len());
        report(&out.hir, &c.errors)?;
        (self.lap)("typecheck");
        Ok(Done { names, mods, out, checked: Some(c), reads })
    }
}

/// The fixed modules that the program needs, unless they are just the first `n`.
pub fn wrong(l: &Loader, n: usize) -> Option<Set> {
    let own = |i: usize| i >= n && (l.mods[i].c.is_some() || l.mods[i].missing || !l.is_fixed(l.mods[i].unit));
    let mut need = vec![false; l.mods.len()];
    need[0] = true;
    let mut todo: Vec<usize> = (0..l.mods.len()).filter(|i| own(*i)).collect();
    // A module and its `.hs-boot` file belong together.
    let pairs: Vec<(usize, usize)> = l.mods.iter().enumerate().filter_map(|(i, m)| Some((m.of_boot?, i))).collect();
    while let Some(i) = todo.pop() {
        if !std::mem::replace(&mut need[i], true) {
            todo.extend(l.mods[i].deps.iter().chain(&l.mods[i].also).copied());
            todo.extend(pairs.iter().filter_map(|&(b, m)| if b == i { Some(m) } else if m == i { Some(b) } else { None }));
        }
    }
    let right = (0..need.len()).all(|i| need[i] && (i < n || own(i)));
    let set = || (0..need.len()).filter(|i| need[*i] && !own(*i)).map(|i| (l.mods[i].unit, l.names.str(l.mods[i].name).to_string()));
    if right { None } else { Some(set().collect()) }
}
