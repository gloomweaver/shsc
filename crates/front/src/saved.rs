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
use std::os::unix::fs::{FileExt, MetadataExt, OpenOptionsExt};
use std::path::{Path, PathBuf};
use std::sync::Mutex;
use std::time::{Duration, SystemTime};
use syntax::intern::{FxMap, Interner};
use syntax::save::{checksum, In, Out, Save};
use syntax::save_struct;

/// Where results are kept, and all that they depend on besides modules.
#[derive(Clone)]
pub struct Place {
    pub dir: PathBuf,
    /// Which compiler this is.
    pub maker: String,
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
const DAYS: u64 = 30;
/// A file that changed so shortly before it was read could change again without a trace.
const MARGIN: Duration = Duration::from_millis(50);
/// Seconds in which no part of a program is removed for its size: the object files of one large program
/// can take more than the limit, and the next build of it needs them again.
const IN_USE: u64 = 1200;

/// What splices gave, results of the first phase, better guesses, which program runs the splices of a module,
/// these programs, parts of programs and their object files, and how many bytes to keep of each. With many packages a result takes more than 100 MB.
const KINDS: [(&str, u64); 7] = [("text", 50 << 20), ("mods", 1 << 30), ("set", 16 << 20), ("run", 16 << 20), ("prog", 400 << 20), ("part", 100 << 20), ("o", 400 << 20)];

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
        let b = self.get(&self.file(guess).with_extension("set"))?;
        let (full, set) = <(String, Vec<(u32, String)>)>::get(&mut In::new(&b));
        (full == self.full(guess)).then(|| set.into_iter().collect())
    }

    /// Keeps what `better` tells.
    pub fn learn(&self, guess: &Set, set: &Set) {
        let mut o = Out::default();
        (self.full(guess), set.iter().cloned().collect::<Vec<_>>()).put(&mut o);
        self.put(&self.file(guess).with_extension("set"), &o.bytes);
    }

    /// Reads a file that `put` wrote, and notes for `trim` that it was used.
    fn get(&self, path: &Path) -> Option<Vec<u8>> {
        let mut b = std::fs::read(path).ok()?;
        let (sum, rest) = b.split_first_chunk::<8>()?;
        if u64::from_le_bytes(*sum) != checksum(rest) {
            return None;
        }
        b.drain(..8);
        let _ = std::fs::File::options().append(true).open(path).and_then(|f| f.set_modified(SystemTime::now()));
        Some(b)
    }

    /// Writes the program that was kept for `key` to `out`, if there is one, and gives the
    /// types that were kept with it.
    pub fn program(&self, key: &str, out: &Path) -> Option<FxMap<u32, String>> {
        let b = self.get(&self.dir.join(key).with_extension("run"))?;
        let (types, code) = <(FxMap<u32, String>, String)>::get(&mut In::new(&b));
        self.code(&code, out).then_some(types)
    }
    /// Writes the program that is made of what `key` stands for to `out`, if there is one.
    pub fn code(&self, key: &str, out: &Path) -> bool {
        let Some(b) = self.get(&self.dir.join(key).with_extension("prog")) else { return false };
        let file = std::fs::File::options().write(true).create_new(true).mode(0o755).open(out);
        let done = file.and_then(|mut f| std::io::Write::write_all(&mut f, &b)).is_ok();
        if !done {
            let _ = std::fs::remove_file(out);
        }
        done
    }

    /// Keeps what `program` tells, and the program itself unless it is there already.
    pub fn keep_program(&self, key: &str, types: &FxMap<u32, String>, code: &str, exe: Option<&Path>) {
        if let Some(exe) = exe {
            let Ok(b) = std::fs::read(exe) else { return };
            self.put(&self.dir.join(code).with_extension("prog"), &b);
        }
        let mut o = Out::default();
        types.put(&mut o);
        code.to_string().put(&mut o);
        self.put(&self.dir.join(key).with_extension("run"), &o.bytes);
        trim(&self.dir);
    }

    /// The module that splices have made, and the files that they read or told to watch, if
    /// all that they read are as they were.
    pub fn spliced(&self, key: &str) -> Option<(String, Vec<PathBuf>)> {
        let b = self.get(&self.dir.join(key).with_extension("text"))?;
        let (text, watch, read) = <(String, Vec<PathBuf>, Vec<(PathBuf, Option<String>)>)>::get(&mut In::new(&b));
        let same = read.iter().all(|(p, h)| self.now(p) == *h);
        same.then(|| (text, watch.into_iter().chain(read.into_iter().map(|r| r.0)).collect()))
    }
    fn now(&self, p: &Path) -> Option<String> {
        std::fs::read(p).ok().map(|b| (self.hash)(&b))
    }
    /// Keeps what `spliced` tells. `start` is from before the splices ran: a file that is
    /// newer may have been another one when they read it.
    pub fn keep_spliced(&self, key: &str, text: &str, watch: &[PathBuf], read: &[PathBuf], start: SystemTime) {
        let old = |p: &Path| match std::fs::metadata(p) {
            Ok(m) => m.is_file() && m.modified().is_ok_and(|t| t + MARGIN < start) && SystemTime::UNIX_EPOCH + Duration::new(m.ctime().max(0) as u64, m.ctime_nsec() as u32) + MARGIN < start,
            Err(e) => e.kind() == std::io::ErrorKind::NotFound,
        };
        if read.iter().all(|p| old(p)) {
            let mut o = Out::default();
            let read: Vec<_> = read.iter().map(|p| (p.clone(), self.now(p))).collect();
            (text.to_string(), watch.to_vec(), read).put(&mut o);
            self.put(&self.dir.join(key).with_extension("text"), &o.bytes);
        }
    }

    fn part_file(&self, key: u128) -> PathBuf {
        self.dir.join((self.hash)(format!("{}\n{key:032x}", self.maker).as_bytes()))
    }
    /// What was kept about a part of a program, and its object file.
    pub fn part(&self, key: u128) -> Option<(Vec<u8>, PathBuf)> {
        let file = self.part_file(key);
        let mut b = self.get(&file.with_extension("part"))?;
        let sum = b.split_off(b.len().checked_sub(8)?);
        let o = file.with_extension("o");
        if checksum(&std::fs::read(&o).ok()?).to_le_bytes()[..] != sum {
            return None;
        }
        let _ = std::fs::File::options().append(true).open(&o).and_then(|f| f.set_modified(SystemTime::now()));
        Some((b, o))
    }
    /// Keeps what `part` tells. Without a file, the object could not be written.
    pub fn keep_part(&self, key: u128, about: &[u8], object: &[u8]) -> Option<PathBuf> {
        let file = self.part_file(key);
        let o = file.with_extension("o");
        // Threads write different parts, so the process is enough to tell files apart.
        let part = file.with_extension(format!("part{}o", std::process::id()));
        let ok = std::fs::create_dir_all(&self.dir).and_then(|()| std::fs::write(&part, object)).and_then(|()| std::fs::rename(&part, &o));
        if ok.is_err() {
            let _ = std::fs::remove_file(&part);
            return None;
        }
        self.put(&file.with_extension("part"), &[about, &checksum(object).to_le_bytes()].concat());
        Some(o)
    }
    /// A folder for the files that a build still needs, whatever other compilers remove here.
    pub fn hold(&self) -> Held {
        static NEXT: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);
        let n = NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let dir = self.dir.join(format!("held-{}-{n}", std::process::id()));
        let _ = std::fs::create_dir_all(&dir);
        Held(dir)
    }
    /// Removes what is old, on a thread that `finish` waits for.
    pub fn tidy(&self) {
        let dir = self.dir.clone();
        WRITING.lock().unwrap().push(std::thread::spawn(move || trim(&dir)));
    }

    /// Writes a file with a checksum in front. A full disk is no reason for a build to fail.
    fn put(&self, path: &Path, b: &[u8]) {
        let part = path.with_extension(format!("part{}s", std::process::id()));
        let all = [&checksum(b).to_le_bytes()[..], b].concat();
        let ok = std::fs::create_dir_all(&self.dir).and_then(|()| std::fs::write(&part, all)).and_then(|()| std::fs::rename(&part, path));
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
        let start = start - MARGIN;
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
            trim(&dir);
        };
        WRITING.lock().unwrap().push(std::thread::spawn(write));
    }
}

/// See `Place::hold`. Ends with the value.
pub struct Held(PathBuf);
impl Held {
    /// Another name for `file`, unless it is gone.
    pub fn keep(&self, file: &Path) -> Option<PathBuf> {
        let own = self.0.join(file.file_name()?);
        match std::fs::hard_link(file, &own) {
            Ok(()) => Some(own),
            Err(e) if e.kind() == std::io::ErrorKind::AlreadyExists => Some(own),
            // Not every file system has links.
            Err(_) => file.exists().then(|| file.to_path_buf()),
        }
    }
}
impl Drop for Held {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

/// Removes what was not used for long, and of each kind the oldest files beyond its limit.
fn trim(dir: &Path) {
    let files = std::fs::read_dir(dir).into_iter().flatten().flatten().filter_map(|e| {
        let m = e.metadata().ok()?;
        Some((m.modified().ok()?.elapsed().unwrap_or_default(), m.len(), e.path()))
    });
    let mut files: Vec<_> = files.collect();
    files.sort();
    let mut sums = KINDS.map(|_| 0);
    for (age, len, path) in files {
        // From a build that was stopped.
        if age.as_secs() > 86400 && path.file_name().is_some_and(|n| n.to_string_lossy().starts_with("held-")) {
            let _ = std::fs::remove_dir_all(&path);
            continue;
        }
        let Some(e) = path.extension().map(|e| e.to_string_lossy()) else { continue };
        let old = match KINDS.iter().position(|k| k.0 == e) {
            Some(k) => {
                sums[k] += len;
                let used = age.as_secs() <= IN_USE && matches!(&*e, "o" | "part");
                age.as_secs() > DAYS * 86400 || !used && sums[k] > KINDS[k].1
            }
            None => e.starts_with("part") && age.as_secs() > 3600,
        };
        // Someone may have used it since the list was made.
        let still = || std::fs::metadata(&path).and_then(|m| m.modified()).is_ok_and(|t| t.elapsed().unwrap_or_default() >= age);
        if old && still() {
            let _ = std::fs::remove_file(&path);
        }
    }
}
