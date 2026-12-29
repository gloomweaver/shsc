//! Results of the first phase that are kept between runs.
//!
//! A file is only used if all of this holds, and otherwise it is as if it were not there:
//! - Its name is a hash of `Place::key` (the compiler, the packages) and of the modules
//!   that were asked for, and it also has these in full.
//! - The files that were read, and those that were looked for and missing, are as they
//!   were. Files of fixed packages never change; for others, which are those of the
//!   library, size, times and inode are compared.
//! - The checksum is right.
use crate::hir::Hir;
use crate::load::Source;
use crate::phases::{Done, Set};
use crate::rename::{More, Output, Scope};
use crate::typecheck::Checked;
use std::os::unix::fs::{FileExt, MetadataExt};
use std::path::{Path, PathBuf};
use std::sync::Mutex;
use std::time::{Duration, SystemTime};
use syntax::intern::Interner;
use syntax::save::{checksum, In, Out, Save};
use syntax::save_struct;

/// Where results are kept, and all that they depend on besides modules.
#[derive(Clone)]
pub struct Place {
    pub dir: PathBuf,
    pub key: String,
    pub hash: fn(&[u8]) -> String,
}

/// Files that were read with a hash of what was in them, and those that were missing.
/// Without those of fixed packages.
pub type Reads = Vec<(PathBuf, Option<String>)>;
/// Size, time of the last change to content and to anything, inode.
type Stamp = Option<Vec<u64>>;

/// Length and checksum of each of the five parts, and a checksum of these.
const HEAD: usize = 88;
const LIMIT: u64 = 400 << 20;
const DAYS: u64 = 30;

/// Files are written while the compiler goes on.
static WRITING: Mutex<Vec<std::thread::JoinHandle<()>>> = Mutex::new(Vec::new());

/// To be called before the program ends.
pub fn finish() {
    let all = std::mem::take(&mut *WRITING.lock().unwrap());
    all.into_iter().for_each(|t| drop(t.join()));
}

fn stamp(p: &Path) -> Stamp {
    let m = std::fs::metadata(p).ok()?;
    let ns = |s: i64, n: i64| (s as u64).wrapping_mul(1_000_000_000).wrapping_add(n as u64);
    Some(vec![m.len(), ns(m.mtime(), m.mtime_nsec()), ns(m.ctime(), m.ctime_nsec()), m.ino()])
}

struct Head {
    key: String,
    reads: Reads,
    stamps: Vec<(PathBuf, Stamp)>,
}
save_struct! { Head { key, reads, stamps } }

impl Place {
    fn full(&self, set: &Set) -> String {
        format!("{}\n{set:?}", self.key)
    }
    fn file(&self, set: &Set) -> PathBuf {
        self.dir.join((self.hash)(self.full(set).as_bytes())).with_extension("mods")
    }

    /// The modules that a program needed the last time these were guessed. They are only
    /// a better guess, so a wrong answer costs time and nothing else.
    pub fn better(&self, guess: &Set) -> Option<Set> {
        let path = self.file(guess).with_extension("set");
        let b = std::fs::read(&path).ok()?;
        let (sum, b) = b.split_first_chunk::<8>()?;
        if u64::from_le_bytes(*sum) != checksum(b) {
            return None;
        }
        let (full, set) = <(String, Vec<(u32, String)>)>::get(&mut In::new(b));
        let _ = std::fs::File::options().append(true).open(&path).and_then(|f| f.set_modified(SystemTime::now()));
        (full == self.full(guess)).then(|| set.into_iter().collect())
    }

    /// Keeps what `better` tells.
    pub fn learn(&self, guess: &Set, set: &Set) {
        let mut o = Out::default();
        (self.full(guess), set.iter().cloned().collect::<Vec<_>>()).put(&mut o);
        let path = self.file(guess).with_extension("set");
        let part = path.with_extension(format!("part{}s", std::process::id()));
        let all = [&checksum(&o.bytes).to_le_bytes()[..], &o.bytes].concat();
        let ok = std::fs::create_dir_all(&self.dir).and_then(|()| std::fs::write(&part, all)).and_then(|()| std::fs::rename(&part, &path));
        if ok.is_err() {
            let _ = std::fs::remove_file(&part);
        }
    }

    pub fn load(&self, set: &Set) -> Option<Done> {
        let path = self.file(set);
        let file = std::fs::File::open(&path).ok()?;
        let mut head = [0; HEAD];
        file.read_exact_at(&mut head, 0).ok()?;
        let nums: Vec<u64> = head.chunks_exact(8).map(|c| u64::from_le_bytes(c.try_into().unwrap())).collect();
        let (sum, parts) = nums.split_last()?;
        if *sum != checksum(&head[..HEAD - 8]) {
            return None;
        }
        // Each part starts where the one before it ends.
        let part = |k: usize| -> Option<Vec<u8>> {
            let at = HEAD as u64 + (0..k).map(|j| parts[2 * j]).fold(0, u64::saturating_add);
            let len = parts[2 * k];
            if at.checked_add(len)? > file.metadata().ok()?.len() {
                return None;
            }
            let mut b = vec![0; len as usize];
            file.read_exact_at(&mut b, at).ok()?;
            (checksum(&b) == parts[2 * k + 1]).then_some(b)
        };
        let first = part(0)?;
        let h = Head::get(&mut In::new(&first));
        if h.key != self.full(set) || h.stamps.iter().any(|(p, s)| stamp(p) != *s) {
            return None;
        }
        // Parts take about the same time to read.
        fn one<T: Save>(b: Option<Vec<u8>>) -> Option<T> {
            Some(T::get(&mut In::new(&b?)))
        }
        let (a, b, c, d) = std::thread::scope(|s| {
            let a = s.spawn(|| one::<(Interner, Vec<Source>)>(part(1)));
            let b = s.spawn(|| one::<Hir>(part(2)));
            let c = s.spawn(|| one::<(Vec<Scope>, More)>(part(3)));
            let d = one::<Checked>(part(4));
            (a.join().ok().flatten(), b.join().ok().flatten(), c.join().ok().flatten(), d)
        });
        let ((names, mods), hir, (scopes, more), checked) = (a?, b?, c?, d?);
        // For `trim`.
        let _ = std::fs::File::options().append(true).open(&path).and_then(|f| f.set_modified(SystemTime::now()));
        let out = Output { hir, scopes, more, ..Output::default() };
        Some(Done { names, mods, out, checked: Some(checked), reads: h.reads })
    }

    /// Keeps `done`, for which files were read from `start` on.
    pub fn store(&self, set: &Set, done: &Done, start: SystemTime) {
        let Some(checked) = &done.checked else { return };
        // What a C header says depends on more than files that are known here.
        if done.mods.iter().any(|m| m.c.is_some() || m.repl.is_some() || m.missing) {
            return;
        }
        // A file that changed just now may have done so after it was read. Clocks of file
        // systems are a little behind.
        let start = start - Duration::from_millis(50);
        let start = start.duration_since(SystemTime::UNIX_EPOCH).map_or(0, |d| d.as_nanos() as u64);
        let mut stamps = Vec::new();
        for (p, was) in &done.reads {
            let Ok(p) = std::path::absolute(p) else { return };
            let s = stamp(&p);
            if s.is_some() != was.is_some() || s.as_ref().is_some_and(|s| s[1] >= start || s[2] >= start) {
                return;
            }
            stamps.push((p, s));
        }
        let mut o = Out::default();
        // Memory that is not used costs nothing.
        o.bytes.reserve(64 << 20);
        o.bytes.extend([0; HEAD]);
        let mut ends = Vec::new();
        Head { key: self.full(set), reads: done.reads.clone(), stamps }.put(&mut o);
        ends.push(o.bytes.len());
        done.names.put(&mut o);
        done.mods.put(&mut o);
        ends.push(o.bytes.len());
        done.out.hir.put(&mut o);
        ends.push(o.bytes.len());
        done.out.scopes.put(&mut o);
        done.out.more.put(&mut o);
        ends.push(o.bytes.len());
        checked.put(&mut o);
        ends.push(o.bytes.len());
        let (path, dir) = (self.file(set), self.dir.clone());
        let write = move || {
            let (mut from, mut head) = (HEAD, Vec::new());
            for end in ends {
                let part = &o.bytes[std::mem::replace(&mut from, end)..end];
                head.extend((part.len() as u64).to_le_bytes());
                head.extend(checksum(part).to_le_bytes());
            }
            head.extend(checksum(&head).to_le_bytes());
            o.bytes[..HEAD].copy_from_slice(&head);
            let part = path.with_extension(format!("part{}", std::process::id()));
            let ok = std::fs::create_dir_all(&dir).and_then(|()| std::fs::write(&part, &o.bytes)).and_then(|()| std::fs::rename(&part, &path));
            // A full disk is no reason for a build to fail.
            if ok.is_err() {
                let _ = std::fs::remove_file(&part);
            }
            trim(&dir, LIMIT);
        };
        WRITING.lock().unwrap().push(std::thread::spawn(write));
    }
}

/// Removes what was not used for long, and the oldest files beyond `limit` bytes.
fn trim(dir: &Path, limit: u64) {
    let files = std::fs::read_dir(dir).into_iter().flatten().flatten().filter_map(|e| {
        let m = e.metadata().ok()?;
        Some((m.modified().ok()?.elapsed().unwrap_or_default(), m.len(), e.path()))
    });
    let mut files: Vec<_> = files.filter(|f| f.2.extension().is_some_and(|e| e.to_string_lossy().starts_with("part") || e == "mods" || e == "set")).collect();
    files.sort();
    let mut sum = 0;
    for (age, len, path) in files {
        sum += len;
        let part = path.extension().is_some_and(|e| e != "mods" && e != "set");
        if age.as_secs() > if part { 3600 } else { DAYS * 86400 } || sum > limit && !part {
            let _ = std::fs::remove_file(path);
        }
    }
}
