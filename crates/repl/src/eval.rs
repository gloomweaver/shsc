//! The process that runs the code typed at the prompt, and the calls into the
//! C library that this needs. `crates/back/rt/repl.c` is the other end.
use std::io::{self, Read, Write};
use std::os::fd::{AsRawFd, IntoRawFd};
use std::os::unix::net::UnixStream;
use std::os::unix::process::{CommandExt, ExitStatusExt};
use std::process::{Child, Command};
use std::sync::atomic::{AtomicU32, Ordering};

use back::clif::{Use, SHARED};
use back::live::{Linker, ENTRIES};
use back::stg::Program;

extern "C" {
    fn signal(sig: i32, handler: usize) -> usize;
    fn poll(fds: *mut PollFd, n: u64, timeout: i32) -> i32;
    fn fcntl(fd: i32, cmd: i32, ...) -> i32;
}
#[repr(C)]
struct PollFd {
    fd: i32,
    events: i16,
    revents: i16,
}
const SIGINT: i32 = 2;
const POLLIN: i16 = 1;

/// How often Ctrl-C was pressed since the last look.
static INTERRUPTS: AtomicU32 = AtomicU32::new(0);
extern "C" fn on_interrupt(_: i32) {
    INTERRUPTS.fetch_add(1, Ordering::Relaxed);
}
/// The prompt survives Ctrl-C; only the evaluation is stopped.
pub fn catch_interrupts() {
    unsafe { signal(SIGINT, on_interrupt as extern "C" fn(i32) as usize) };
}
pub fn interrupted() -> bool {
    INTERRUPTS.swap(0, Ordering::Relaxed) > 0
}

pub enum Outcome {
    Done,
    /// Ended with an exception, which has been printed.
    Failed,
}

pub struct Evaluator {
    child: Child,
    link: UnixStream,
    linker: Linker,
    /// How many C headers its libraries were made for.
    pub headers: usize,
    /// Archives and `capi` functions it has.
    pub given: Vec<String>,
}

impl Evaluator {
    pub fn start() -> Result<Evaluator, String> {
        let exe = back::link::evaluator()?;
        let (ours, theirs) = UnixStream::pair().map_err(|e| e.to_string())?;
        // Rust closes its descriptors on `exec`; this one has to stay open.
        let fd = theirs.into_raw_fd();
        let child = unsafe {
            Command::new(&exe)
                .arg(fd.to_string())
                .pre_exec(move || {
                    fcntl(fd, 2, 0);
                    Ok(())
                })
                .spawn()
        };
        drop(unsafe { <UnixStream as std::os::fd::FromRawFd>::from_raw_fd(fd) });
        let child = child.map_err(|e| format!("cannot run {}: {e}", exe.display()))?;
        let mut ev = Evaluator { child, link: ours, linker: Linker::new(0, 0, 0), headers: usize::MAX, given: Vec::new() };
        let mut at = [0u64; 3];
        for a in &mut at {
            *a = ev.word().map_err(|e| ev.lost(e))?;
        }
        ev.linker = Linker::new(at[0], at[1], at[2]);
        Ok(ev)
    }

    fn word(&mut self) -> io::Result<u64> {
        let mut b = [0; 8];
        self.link.read_exact(&mut b)?;
        Ok(u64::from_le_bytes(b))
    }
    fn send(&mut self, what: u8, parts: &[&[u8]]) -> io::Result<()> {
        let len: usize = parts.iter().map(|p| p.len()).sum();
        self.link.write_all(&(what as u64).to_le_bytes())?;
        self.link.write_all(&(len as u64).to_le_bytes())?;
        parts.iter().try_for_each(|p| self.link.write_all(p))
    }
    /// Why the evaluator does not answer.
    fn lost(&mut self, e: io::Error) -> String {
        let _ = self.child.kill();
        match self.child.wait() {
            Ok(s) => match (s.signal(), s.code()) {
                (Some(9), _) => "the evaluation was killed".into(),
                (Some(n), _) => format!("the evaluation crashed with signal {n}"),
                (_, Some(n)) => format!("the evaluation ended the process with status {n}"),
                _ => e.to_string(),
            },
            Err(_) => e.to_string(),
        }
    }

    /// Copies the code of `p` over. The first program brings the helpers that
    /// all later ones share. Gives the addresses of `main` and of `keep`.
    pub fn load(&mut self, p: &Program) -> Result<(u64, Vec<Option<u64>>), String> {
        let first = self.linker.address(ENTRIES[0]) == 0;
        let how = if first { Use::Helpers(SHARED) } else { Use::Part };
        let link = &mut self.link;
        let mut find = |names: &[String]| -> Result<Vec<u64>, String> {
            let mut b = Vec::new();
            for n in names {
                b.extend(n.bytes());
                b.push(0);
            }
            let mut ask = || -> io::Result<Vec<u64>> {
                link.write_all(&(b'R' as u64).to_le_bytes())?;
                link.write_all(&(b.len() as u64).to_le_bytes())?;
                link.write_all(&b)?;
                let mut r = vec![0; names.len() * 8];
                link.read_exact(&mut r)?;
                Ok(r.chunks(8).map(|c| u64::from_le_bytes(c.try_into().unwrap())).collect())
            };
            ask().map_err(|e| e.to_string())
        };
        let image = self.linker.link(p, how, &mut find)?;
        let mut send = || -> io::Result<()> {
            for (at, bytes) in [&image.code, &image.data] {
                self.send(b'L', &[&at.to_le_bytes(), bytes])?;
            }
            if first {
                let a = ENTRIES.map(|n| self.linker.address(n).to_le_bytes());
                self.send(b'H', &[&a[0], &a[1], &a[2], &a[3]])?;
            }
            Ok(())
        };
        send().map_err(|e| self.lost(e))?;
        Ok((image.main, image.keep))
    }

    /// Brings C functions that later code uses.
    pub fn library(&mut self, file: &std::path::Path) -> Result<(), String> {
        let mut ask = || -> io::Result<String> {
            self.send(b'D', &[file.display().to_string().as_bytes(), &[0]])?;
            let mut b = vec![0; self.word()? as usize];
            self.link.read_exact(&mut b)?;
            Ok(String::from_utf8_lossy(&b).into_owned())
        };
        match ask() {
            Ok(e) if e.is_empty() => Ok(()),
            Ok(e) => Err(format!("cannot load the C libraries: {e}")),
            Err(e) => Err(self.lost(e)),
        }
    }

    /// Runs the action at `main`. An error means that the process is gone.
    pub fn run(&mut self, main: u64) -> Result<Outcome, String> {
        interrupted();
        self.send(b'X', &[&main.to_le_bytes()]).map_err(|e| self.lost(e))?;
        loop {
            let mut p = PollFd { fd: self.link.as_raw_fd(), events: POLLIN, revents: 0 };
            if unsafe { poll(&mut p, 1, 1000) } > 0 {
                break;
            }
            // Code that never allocates or waits in C may not notice Ctrl-C.
            if INTERRUPTS.load(Ordering::Relaxed) >= 3 {
                let _ = self.child.kill();
            }
        }
        let r = self.word().map_err(|e| self.lost(e))?;
        interrupted();
        Ok(if r == 0 { Outcome::Done } else { Outcome::Failed })
    }

    pub fn set_args(&mut self, args: &[String]) -> Result<(), String> {
        let mut b = Vec::new();
        for a in args {
            b.extend(a.bytes());
            b.push(0);
        }
        self.send(b'A', &[&b]).map_err(|e| self.lost(e))
    }
    pub fn chdir(&mut self, dir: &str) -> Result<(), String> {
        self.send(b'C', &[dir.as_bytes(), &[0]]).map_err(|e| self.lost(e))?;
        self.word().map(|_| ()).map_err(|e| self.lost(e))
    }
}

impl Drop for Evaluator {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}
