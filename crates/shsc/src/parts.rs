//! Development builds: one object file for each part of a program, see `mid::parts`. A part
//! that was made before is not made again.
use back::stg::{lower, Atom};
use front::load::{Source, Unit};
use front::saved::{Held, Place};
use mid::core::{Core, Form};
use mid::parts::{show, split, Item, Parts, Shown};
use std::panic::{catch_unwind, AssertUnwindSafe};
use std::path::{Path, PathBuf};
use std::sync::{Condvar, Mutex, RwLock};
use syntax::save::{In, Out, Save};

/// A part that is done: what it shows, the most parameters it has to do with, its object.
struct Made {
    items: Vec<Item>,
    most: u32,
    object: Object,
}
enum Object {
    File(PathBuf),
    Code(Vec<u8>),
}
/// Parts that can be made, how many others each part waits for, and what is done.
struct Work {
    ready: Vec<usize>,
    waits: Vec<usize>,
    left: usize,
    done: Vec<Option<(Object, u32)>>,
    new: usize,
    error: Option<(usize, String)>,
}

/// Object files of a program.
pub struct Objects {
    pub release: bool,
    pub code: Vec<Vec<u8>>,
    pub files: Vec<PathBuf>,
    /// How many parts there are, and how many had to be made.
    pub parts: usize,
    pub new: usize,
    /// Keeps `files` in place until they are linked.
    pub _held: Option<Held>,
}

/// Compiles `c`. Nothing is done if `there` says that the program exists, by what stands for
/// all of `c` but the C that it needs.
pub fn compile(mut c: Core, units: &[Unit], mods: &[Source], place: Option<&Place>, check: bool, there: &mut dyn FnMut(&[u8]) -> bool) -> Result<Option<Objects>, String> {
    let exports = std::mem::take(&mut c.exports);
    let packages: Vec<&str> = mods.iter().map(|m| units.get(m.unit as usize).map_or("", |u| &u.name)).collect();
    // The program as a whole is dropped here: the parts have it as text.
    let (mut parts, names) = (move || (split(&mut c, &packages), c.names))();
    back::memory::give_back();
    if there(format!("{:x} {exports:?}", parts.digest()).as_bytes()) {
        return Ok(None);
    }
    parts.give_names(std::mem::take(names));
    let r = all(&parts, place, check, exports);
    *names = parts.take_names();
    r.map(Some)
}

fn all(parts: &Parts, place: Option<&Place>, check: bool, exports: Vec<(usize, String, String)>) -> Result<Objects, String> {
    let n = parts.parts.len();
    let mut users = vec![vec![]; n];
    for (i, p) in parts.parts.iter().enumerate() {
        p.after.iter().for_each(|a| users[*a].push(i));
    }
    let waits: Vec<usize> = parts.parts.iter().map(|p| p.after.len()).collect();
    let ready = (0..n).filter(|i| waits[*i] == 0).collect();
    let work = Mutex::new(Work { ready, waits, left: n, done: (0..n).map(|_| None).collect(), new: 0, error: None });
    let (more, shown) = (Condvar::new(), RwLock::new(Shown::default()));
    let held = place.map(|p| p.hold());
    // For tests: the module at which the compiler is to crash.
    let crash = std::env::var("SHSC_CRASH").ok();
    let run = || loop {
        let p = {
            let mut w = work.lock().unwrap();
            loop {
                if w.left == 0 || w.error.is_some() {
                    return;
                }
                if let Some(p) = w.ready.pop() {
                    break p;
                }
                w = more.wait(w).unwrap();
            }
        };
        // Others wait for this part: they have to hear of it when the compiler breaks off here.
        let r = catch_unwind(AssertUnwindSafe(|| {
            if crash.as_deref().is_some_and(|m| parts.modules(p).any(|x| x == m)) {
                panic!("SHSC_CRASH");
            }
            one(parts, p, &shown, place.zip(held.as_ref()), check)
        }));
        let r = r.unwrap_or_else(|_| {
            let l: Vec<&str> = parts.modules(p).take(3).collect();
            let of = if l.is_empty() { String::new() } else { format!(" while it worked on {}", l.join(", ")) };
            Err(format!("error: the compiler crashed{of}. This is a fault in shsc, not in the program; the message above says where"))
        });
        let mut w = work.lock().unwrap();
        match r {
            Ok((m, new)) => {
                show(&mut shown.write().unwrap(), p, m.items);
                w.done[p] = Some((m.object, m.most));
                w.new += new as usize;
                w.left -= 1;
                for u in &users[p] {
                    w.waits[*u] -= 1;
                    if w.waits[*u] == 0 {
                        w.ready.push(*u);
                    }
                }
            }
            // The same one every time.
            Err(e) => {
                if w.error.as_ref().is_none_or(|x| p < x.0) {
                    w.error = Some((p, e));
                }
            }
        }
        more.notify_all();
    };
    let threads = std::thread::available_parallelism().map_or(1, |n| n.get()).min(8).min(n);
    std::thread::scope(|s| {
        for _ in 0..threads {
            std::thread::Builder::new().stack_size(1 << 28).spawn_scoped(s, run).unwrap();
        }
    });
    let work = work.into_inner().unwrap();
    if let Some((_, e)) = work.error {
        return Err(e);
    }
    let shown = shown.into_inner().unwrap();
    let symbol = |l: &_| shown.symbol(*l).to_string();
    let exports: Vec<_> = exports.into_iter().map(|(at, name, kinds)| (symbol(&parts.keep[at]), name, kinds)).collect();
    let most = work.done.iter().flatten().map(|d| d.1).max().unwrap_or(0);
    let mut o = Objects { release: false, code: vec![back::clif::glue(&symbol(&parts.main), &exports, most)], files: vec![], parts: n, new: work.new, _held: held };
    for (d, _) in work.done.into_iter().flatten() {
        match d {
            Object::File(f) => o.files.push(f),
            Object::Code(b) => o.code.push(b),
        }
    }
    if let Some(p) = place.filter(|_| o.new > 0) {
        p.tidy();
    }
    Ok(o)
}

/// Makes a part, unless it is there. Also tells whether it had to.
fn one(parts: &Parts, p: usize, shown: &RwLock<Shown>, place: Option<(&Place, &Held)>, check: bool) -> Result<(Made, bool), String> {
    let input = parts.input(p, &shown.read().unwrap());
    let key = input.key;
    if let Some((b, file)) = place.and_then(|x| x.0.part(key)).and_then(|(b, f)| Some((b, place?.1.keep(&f)?))) {
        let mut i = In::new(&b);
        return Ok((Made { items: Save::get(&mut i), most: u32::get(&mut i), object: Object::File(file) }, false));
    }
    let (items, code, most) = parts.make(p, input, check, |c, mut items| {
        let mut l = lower(c);
        back::merge::merge(&mut l);
        let form = |(a, (arity, ready)): (&Atom, &(Option<u32>, bool))| match a {
            Atom::Int(n) => Form::Int(*n as u64),
            Atom::Double(n) => Form::Double(*n),
            Atom::Str(i) => Form::Str(l.strs[*i as usize].clone()),
            Atom::Nullary(k) => Form::Nullary(parts.tags.con(*k)),
            _ => arity.map_or(if *ready { Form::Value } else { Form::Late }, Form::Fun),
        };
        parts.formed(&mut items, l.keep.iter().zip(&l.forms).map(form).collect());
        let (code, most) = back::clif::part(&l);
        (items, code, most)
    })?;
    let mut o = Out::default();
    items.put(&mut o);
    most.put(&mut o);
    let object = match place.and_then(|x| x.1.keep(&x.0.keep_part(key, &o.bytes, &code)?)) {
        Some(f) => Object::File(f),
        None => Object::Code(code),
    };
    Ok((Made { items, most, object }, true))
}

/// Links the objects.
pub fn link(o: &Objects, out: &Path, helpers: &[PathBuf], libs: &[String]) -> Result<(), String> {
    back::link::link(o.release, &o.code, &o.files, out, helpers, libs)
}
