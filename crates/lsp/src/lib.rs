//! The language server: `shsc lsp`, speaking the Language Server Protocol on
//! stdin and stdout.
mod analysis;
mod features;
mod imports;
#[cfg(test)]
mod fuzz;
pub mod json;
mod text;

use analysis::{Analysis, Def, Engine, FindUnits};
use cimport::view;
use front::hir::VarKind;
use front::rename::{Ref, Val};
use imports::{import_edit, stands_for, Known, Offers, Want};
use json::Json;
use std::collections::{HashMap, HashSet};
use std::io::{BufRead, Write};
use std::panic::{catch_unwind, AssertUnwindSafe};
use std::path::{Path, PathBuf};
use std::process::ExitCode;
use std::sync::mpsc::{channel, Receiver, RecvTimeoutError, Sender};
use std::time::{Duration, SystemTime};
use syntax::span::{Diag, Span};
use text::*;

/// Runs the rules of `shsc lint` over files, one after the other.
pub struct Lint(Engine);

impl Lint {
    pub fn new(lib: PathBuf, units: FindUnits) -> Lint {
        let mut e = Engine::new(lib.canonicalize().unwrap_or(lib), Vec::new());
        e.units = units;
        Lint(e)
    }
    /// The text that was checked and what was found, or the errors in the way.
    pub fn file(&mut self, f: &Path) -> Result<(String, Vec<front::lint::Finding>), Vec<String>> {
        let r = self.0.lint(&f.canonicalize().unwrap_or(f.into()));
        for m in std::mem::take(&mut self.0.notes) {
            eprintln!("{m}");
        }
        r
    }
}

struct Server {
    e: Engine,
    units: Units,
    /// Requests for which the editor takes links instead of plain places.
    links: Vec<&'static str>,
    roots: Vec<PathBuf>,
    versions: HashMap<PathBuf, Json>,
    /// Open files to check again, the one edited last first.
    dirty: Vec<PathBuf>,
    /// The file that was opened or edited last.
    last: Option<PathBuf>,
    /// Results for the text as it is now, the latest last.
    fresh: Vec<Analysis>,
    /// Problems found from each open file, by the file they are in.
    found: HashMap<PathBuf, HashMap<PathBuf, Vec<Json>>>,
    /// Files whose list of problems in the editor is not empty.
    shown: HashSet<PathBuf>,
    known: Known,
    /// Files on disk that each open file was checked with, and when they changed.
    disk: HashMap<PathBuf, Vec<(PathBuf, Option<SystemTime>)>>,
    requests: u32,
    down: bool,
    events: (Sender<Event>, Receiver<Event>),
}

enum Event {
    Message(Json),
    /// The editor has gone.
    End,
    /// `shsc fetch` or `shsc link` has ended, for this address.
    Ran(String, Result<(), String>),
}

/// Gets a C library or packages, because somebody chose that in the editor. The words are arguments
/// of a process and no shell sees them.
fn get_library(verb: &str, address: &str, file: &Path, done: Sender<Event>) -> Result<(), String> {
    let words = command_words(verb, address).ok_or_else(|| format!("`{address}' is neither the address of a C library nor a package"))?;
    let exe = std::env::current_exe().map_err(|e| e.to_string())?;
    let mut c = std::process::Command::new(exe);
    c.arg(verb).args(words).env_remove("SHSC_OFFLINE").stdin(std::process::Stdio::null());
    if let Some(d) = file.parent().filter(|d| d.is_dir()) {
        c.current_dir(d);
    }
    let address = address.to_string();
    std::thread::spawn(move || {
        // It must not write to the output of the server, which the editor reads.
        let r = c.output().map_err(|e| e.to_string()).and_then(|o| match o.status.success() {
            true => Ok(()),
            false => Err(String::from_utf8_lossy(&o.stderr).trim().to_string()),
        });
        let _ = done.send(Event::Ran(address, r));
    });
    Ok(())
}
/// The command in a message that can be run for the user, such as
/// `shsc fetch ADDRESS'.
fn library_command(message: &str) -> Option<(&'static str, &str)> {
    ["fetch", "link", "install"].into_iter().find_map(|v| {
        let rest = message.split_once(&format!("`shsc {v} "))?.1;
        // A range is quoted itself.
        let address = &rest[..["' gets ", "' does ", "' adds "].iter().filter_map(|e| rest.find(e)).min().or(rest.find('\''))?];
        command_words(v, address).map(|_| (v, address))
    })
}
/// What stands behind the verb: one address, or packages such as `split@0.2.5`, each as
/// for a shell. Nothing that could be an option, or a folder.
fn command_words(verb: &str, s: &str) -> Option<Vec<String>> {
    if cimport::is_address(s) && ["fetch", "link"].contains(&verb) && !s.contains(' ') {
        return Some(vec![s.into()]);
    }
    if !["fetch", "install"].contains(&verb) {
        return None;
    }
    let mut out = Vec::new();
    let mut rest = s.trim();
    while !rest.is_empty() {
        let (w, r) = match rest.strip_prefix('\'') {
            Some(r) => r.split_once('\'')?,
            None => rest.split_once(' ').unwrap_or((rest, "")),
        };
        let name = w.split('@').next()?;
        let good = |c: char| c.is_ascii_alphanumeric() || "-._/+@<>=|&*^{}, ".contains(c);
        if !w.chars().all(good) || !w.starts_with(|c: char| c.is_ascii_alphanumeric()) || name.contains('/') && !name.starts_with("github.com/") || name.contains("..") {
            return None;
        }
        out.push(w.to_string());
        rest = r.trim_start();
    }
    (!out.is_empty()).then_some(out)
}

/// A command that quick fixes carry.
const GET_LIBRARY: &str = "shsc.getLibrary";

/// How long typing has to pause before a check.
const PAUSE: Duration = Duration::from_millis(40);

fn read(r: &mut impl BufRead) -> Option<Json> {
    loop {
        let mut len = 0;
        loop {
            let mut l = String::new();
            if r.read_line(&mut l).ok()? == 0 {
                return None;
            }
            let l = l.trim();
            if l.is_empty() {
                break;
            }
            if let Some((k, v)) = l.split_once(':') {
                if k.eq_ignore_ascii_case("content-length") {
                    len = v.trim().parse().ok()?;
                }
            }
        }
        let mut b = vec![0; len];
        r.read_exact(&mut b).ok()?;
        // Something that is not JSON has no id to answer to.
        if let Some(j) = String::from_utf8(b).ok().and_then(|s| Json::parse(&s)) {
            return Some(j);
        }
    }
}
fn send(m: Json) {
    let s = m.to_string();
    let mut out = std::io::stdout().lock();
    // A closed pipe shows up as the end of the input.
    let _ = write!(out, "Content-Length: {}\r\n\r\n{s}", s.len());
    let _ = out.flush();
}
fn notify(method: &str, params: Json) {
    send(obj! { "jsonrpc": "2.0", "method": method, "params": params });
}

/// `units` says what the project in a folder with a `shsc.toml` is made of.
pub fn main(lib: PathBuf, dirs: Vec<PathBuf>, units: FindUnits) -> ExitCode {
    let lib = lib.canonicalize().unwrap_or(lib);
    let dirs = dirs.into_iter().map(|d| d.canonicalize().unwrap_or(d)).collect();
    let mut s = Server {
        e: Engine::new(lib, dirs),
        units: Units::Utf16,
        links: Vec::new(),
        roots: Vec::new(),
        versions: HashMap::new(),
        dirty: Vec::new(),
        last: None,
        fresh: Vec::new(),
        found: HashMap::new(),
        shown: HashSet::new(),
        known: Known::default(),
        disk: HashMap::new(),
        requests: 0,
        down: false,
        events: channel(),
    };
    s.e.units = units;
    let input = s.events.0.clone();
    std::thread::spawn(move || {
        let mut r = std::io::stdin().lock();
        while let Some(m) = read(&mut r) {
            if input.send(Event::Message(m)).is_err() {
                return;
            }
        }
        let _ = input.send(Event::End);
    });
    loop {
        let m = if s.dirty.is_empty() {
            // `shsc link` and `shsc get` change what an open file can import.
            let m = s.events.1.recv_timeout(Duration::from_secs(1));
            if matches!(m, Err(RecvTimeoutError::Timeout)) {
                if s.e.moved() || s.stale() || s.e.arrived() {
                    s.changed(None);
                } else if let Some(f) = s.last.clone().filter(|f| s.e.open.contains_key(f)) {
                    // So that the first completion does not have to wait for it.
                    if !s.known.ready(&mut s.e, &f) {
                        s.offers(&f);
                    }
                }
                continue;
            }
            m
        } else {
            s.events.1.recv_timeout(PAUSE)
        };
        match m {
            Ok(Event::Ran(what, r)) => {
                let (kind, text) = match r {
                    Ok(()) => (3, format!("{what} is ready")),
                    Err(e) => (1, e),
                };
                notify("window/showMessage", obj! { "type": kind, "message": text });
                s.e.retry();
                s.changed(None);
            }
            Ok(Event::Message(m)) => {
                if m["method"].str() == Some("exit") {
                    return ExitCode::from(!s.down as u8);
                }
                s.message(&m);
            }
            Err(RecvTimeoutError::Timeout) => s.check_next(),
            Ok(Event::End) | Err(RecvTimeoutError::Disconnected) => return ExitCode::from(!s.down as u8),
        }
    }
}

impl Server {
    /// Runs `f` so that a bug in the compiler costs one answer, not the server.
    fn guard<T>(&mut self, f: impl FnOnce(&mut Server) -> T) -> Option<T> {
        let open = self.e.open.clone();
        let r = catch_unwind(AssertUnwindSafe(|| f(self)));
        if r.is_err() {
            self.e.open = open;
            self.e.reset();
            self.fresh.clear();
        }
        r.ok()
    }

    fn message(&mut self, m: &Json) {
        let Some(method) = m["method"].str() else { return };
        let p = &m["params"];
        let id = m["id"].clone();
        if id.is_null() {
            self.guard(|s| s.notification(method, p));
            return;
        }
        let answer = self.guard(|s| s.request(method, p));
        let r = obj! { "jsonrpc": "2.0", "id": id };
        send(match answer {
            Some(Ok(v)) => r.with("result", v),
            Some(Err((code, m))) => r.with("error", obj! { "code": Json::Num(code as f64), "message": m }),
            None => r.with("error", obj! { "code": Json::Num(-32603.0), "message": "internal error" }),
        });
    }

    fn notification(&mut self, method: &str, p: &Json) {
        let doc = &p["textDocument"];
        let file = doc["uri"].str().and_then(from_uri);
        match (method, file) {
            ("textDocument/didOpen", Some(f)) => {
                self.e.open.insert(f.clone(), doc["text"].str().unwrap_or("").to_string());
                self.versions.insert(f.clone(), doc["version"].clone());
                self.changed(Some(f));
            }
            ("textDocument/didChange", Some(f)) => {
                let Some(mut t) = self.e.open.remove(&f) else { return };
                for c in p["contentChanges"].items() {
                    let new = c["text"].str().unwrap_or("");
                    if c["range"].is_null() {
                        t = new.to_string();
                    } else {
                        let lo = offset(&t, &c["range"]["start"], self.units);
                        let hi = offset(&t, &c["range"]["end"], self.units);
                        t.replace_range(lo..hi.max(lo), new);
                    }
                }
                self.e.open.insert(f.clone(), t);
                self.versions.insert(f.clone(), doc["version"].clone());
                self.changed(Some(f));
            }
            ("textDocument/didClose", Some(f)) => {
                self.e.open.remove(&f);
                self.versions.remove(&f);
                self.found.remove(&f);
                self.disk.remove(&f);
                self.changed(None);
                self.publish();
            }
            // Something changed on disk that an open file may import.
            ("textDocument/didSave" | "workspace/didChangeWatchedFiles", _) => {
                self.e.retry();
                self.changed(None);
            }
            _ => {}
        }
    }

    fn changed(&mut self, first: Option<PathBuf>) {
        self.fresh.clear();
        self.last = first.clone().or(self.last.take());
        let mut all: Vec<PathBuf> = first.into_iter().collect();
        for f in std::mem::take(&mut self.dirty) {
            if !all.contains(&f) && self.e.open.contains_key(&f) {
                all.push(f);
            }
        }
        let mut rest: Vec<PathBuf> = self.e.open.keys().filter(|f| !all.contains(f)).cloned().collect();
        rest.sort();
        all.extend(rest);
        self.dirty = all;
    }

    fn check_next(&mut self) {
        if self.dirty.is_empty() {
            return;
        }
        let f = self.dirty.remove(0);
        let done = self.guard(|s| s.check(&f)).is_some();
        if !done {
            notify("window/logMessage", obj! { "type": 1, "message": format!("shsc crashed while checking {}", f.display()) });
        }
    }

    fn check(&mut self, f: &Path) {
        let src = self.e.open.get(f).cloned().unwrap_or_default();
        let units = self.units;
        let mut by_file: HashMap<PathBuf, Vec<Json>> = HashMap::new();
        by_file.insert(f.into(), Vec::new());
        if view::opened(f).is_some() {
            self.found.insert(f.into(), by_file);
            return self.publish();
        }
        match self.analysis(f) {
            Err(m) => by_file.get_mut(f).unwrap().push(problem(&src, &Diag::new(Span::default(), m), units)),
            Ok(i) => {
                let used = self.used(i);
                self.disk.insert(f.into(), used);
                let a = &self.fresh[i];
                for (g, d) in &a.errors {
                    let text = a.f.out.hir.modules.iter().find(|m| m.file == *g).map_or("", |m| &m.src);
                    if !g.is_empty() {
                        let raw = self.e.text(Path::new(g)).unwrap_or_default();
                        let disk = Disk::new(text, &raw);
                        let (text, d) = if disk.more() > 0 { (&raw[..], Diag::new(disk.find(d.span), d.msg.clone())) } else { (text, d.clone()) };
                        by_file.entry(g.into()).or_default().push(problem(text, &d, units));
                    }
                }
                by_file.get_mut(f).unwrap().extend(a.lint.iter().map(|l| advice(&src, l, units)));
            }
        }
        self.found.insert(f.into(), by_file);
        for m in std::mem::take(&mut self.e.notes) {
            notify("window/showMessage", obj! { "type": 2, "message": m });
        }
        self.publish();
    }

    /// The modules of an analysis that are read from disk, and where missing ones
    /// would be. Not every editor says when files change.
    fn used(&mut self, i: usize) -> Vec<(PathBuf, Option<SystemTime>)> {
        let file = self.fresh[i].file.clone();
        let (units, unit) = self.e.project(&file);
        let mut dirs = self.e.roots(&file);
        dirs.extend(units.get(unit as usize).into_iter().flat_map(|u| u.dirs.clone()));
        let mut out: Vec<PathBuf> = Vec::new();
        for s in self.fresh[i].tail.iter().filter(|s| s.c.is_none()) {
            if s.missing {
                let name = self.e.names.str(s.name).replace('.', "/") + ".hs";
                out.extend(dirs.iter().map(|d| d.join(&name)));
            } else if !s.file.contains("/.shsc/store/") {
                out.push(s.file.clone().into());
            }
        }
        out.retain(|f| !self.e.open.contains_key(f));
        out.into_iter().map(|f| (f.clone(), changed_at(&f))).collect()
    }
    /// Has one of them changed? Says so once.
    fn stale(&mut self) -> bool {
        let n = self.disk.len();
        self.disk.retain(|_, l| l.iter().all(|(f, t)| changed_at(f) == *t));
        self.disk.len() < n
    }

    /// Where the user's code is: the folders that the editor has open, and the
    /// projects of open files, which may be larger.
    fn folders(&self) -> Vec<PathBuf> {
        let mut out = self.roots.clone();
        for f in self.e.open.keys().filter(|f| !f.starts_with(&self.e.lib) && !f.iter().any(|p| p == ".shsc")) {
            out.extend(f.ancestors().skip(1).find(|d| crate::analysis::is_project(d)).map(Path::to_path_buf));
        }
        out.sort();
        out.dedup();
        // One inside another is looked through with that.
        let all = out.clone();
        out.retain(|d| !all.iter().any(|a| a != d && d.starts_with(a)));
        out
    }

    /// Sends what changed. An open file reports about itself; others are
    /// reported by whichever open file imports them.
    fn publish(&mut self) {
        let mut all: HashMap<&PathBuf, &Vec<Json>> = HashMap::new();
        let mut from: Vec<_> = self.found.iter().collect();
        from.sort_by_key(|x| x.0);
        for (f, by) in &from {
            for (g, v) in by.iter() {
                if g == *f || !self.found.contains_key(g) {
                    all.insert(g, v);
                }
            }
        }
        let mut shown = HashSet::new();
        for (g, v) in &all {
            if v.is_empty() && !self.shown.contains(*g) && !self.e.open.contains_key(*g) {
                continue;
            }
            let mut p = obj! { "uri": to_uri(g), "diagnostics": Json::Arr(v.to_vec()) };
            if let Some(n) = self.versions.get(*g).filter(|v| !v.is_null()) {
                p = p.with("version", n.clone());
            }
            notify("textDocument/publishDiagnostics", p);
            if !v.is_empty() {
                shown.insert((*g).clone());
            }
        }
        for g in self.shown.iter().filter(|g| !all.contains_key(g)) {
            notify("textDocument/publishDiagnostics", obj! { "uri": to_uri(g), "diagnostics": Json::Arr(vec![]) });
        }
        self.shown = shown;
    }

    /// Index in `fresh` of the result for `f`, which is made if needed.
    fn analysis(&mut self, f: &Path) -> Result<usize, String> {
        if let Some(i) = self.fresh.iter().position(|a| a.file == f) {
            return Ok(i);
        }
        let a = self.e.analyse(f, None)?;
        if self.fresh.len() >= 4 {
            self.fresh.remove(0);
        }
        self.fresh.push(a);
        Ok(self.fresh.len() - 1)
    }

    /// What `f` can import. Runs before anything else is kept in `fresh`.
    fn offers(&mut self, f: &Path) -> Offers {
        self.guard(|s| s.known.offers(&mut s.e, f)).unwrap_or_default()
    }

    fn place(&self, d: &Def) -> Option<Json> {
        let p = PathBuf::from(&d.file);
        let text = self.e.text(&p)?;
        Some(obj! { "uri": to_uri(&p), "range": range(&text, d.span, self.units) })
    }

    fn request(&mut self, method: &str, p: &Json) -> Result<Json, (i32, String)> {
        let units = self.units;
        match method {
            "initialize" => return Ok(self.initialize(p)),
            "shutdown" => {
                self.down = true;
                return Ok(Json::Null);
            }
            "workspace/symbol" => return Ok(self.workspace_symbols(p["query"].str().unwrap_or(""))),
            "workspace/executeCommand" if p["command"].str() == Some(GET_LIBRARY) => {
                let a = &p["arguments"];
                let [verb, address, uri] = [0, 1, 2].map(|i| a[i].str().unwrap_or(""));
                let file = from_uri(uri).unwrap_or_default();
                get_library(verb, address, &file, self.events.0.clone()).map_err(|e| (-32602, e))?;
                let c = if cimport::is_address(address) { ". The first time it is built too, which can take a few minutes." } else { "" };
                let m = format!("Getting {address}{c}");
                notify("window/showMessage", obj! { "type": 3, "message": m });
                return Ok(Json::Null);
            }
            "workspace/executeCommand" => {
                // Edits that a code lens carries.
                self.requests += 1;
                let edit = p["arguments"][0].clone();
                send(obj! {
                    "jsonrpc": "2.0", "id": format!("shsc-{}", self.requests), "method": "workspace/applyEdit",
                    "params": obj! { "edit": edit },
                });
                return Ok(Json::Null);
            }
            "completionItem/resolve" => return Ok(self.resolve(p)),
            _ => {}
        }
        let known = method.starts_with("textDocument/");
        let Some(f) = p["textDocument"]["uri"].str().and_then(from_uri).filter(|_| known) else {
            return Err((-32601, format!("shsc does not know the method {method}")));
        };
        let at_json = &p["position"];
        if ["completion", "formatting"].iter().any(|m| method.ends_with(m)) && view::opened(&f).is_some() {
            return Ok(Json::Null);
        }
        if method == "textDocument/completion" {
            return Ok(self.completion(&f, at_json));
        }
        if method == "textDocument/formatting" {
            return Ok(self.format(&f));
        }
        if let Some(v) = view::opened(&f) {
            return Ok(self.in_view(&f, &v, method, at_json));
        }
        let offers = if method == "textDocument/codeAction" { self.offers(&f) } else { Offers::default() };
        let i = self.analysis(&f).map_err(|m| (-32803, m))?;
        let a = &mut self.fresh[i];
        let src = a.src().to_string();
        let at = offset(&src, at_json, units) as u32;
        Ok(match method {
            "textDocument/hover" => features::hover(a, &mut self.e, at).map(|(s, span)| {
                obj! { "contents": obj! { "kind": "markdown", "value": s }, "range": range(&src, span, units) }
            }).into(),
            "textDocument/signatureHelp" => features::signature(a, &mut self.e, at).into(),
            "textDocument/definition" | "textDocument/typeDefinition" | "textDocument/declaration" | "textDocument/implementation" => {
                let r = a.name_near(at).and_then(|(s, r)| {
                    if method.ends_with("typeDefinition") { features::type_def(a, r, s) } else { Some(r) }
                });
                let from = a.name_near(at).map(|(s, _)| range(&src, a.written(s), units));
                let d = r.and_then(|r| {
                    let out = &a.f.out;
                    let here = self.e.def(out, r);
                    // From C to Haskell there are two steps: the use, its binding, the C code.
                    let c = match method.rsplit('/').next() {
                        Some("implementation") => self.e.c_side(&f, out, r, true),
                        Some("declaration") => self.e.c_side(&f, out, r, false),
                        _ if here.as_ref().is_some_and(|d| Path::new(&d.file) == f && d.span.lo <= at && at <= d.span.hi) => self.e.c_side(&f, out, r, true),
                        _ => self.e.binding(&f, out, r),
                    };
                    c.or_else(|| here.map(|d| self.e.on_disk(out, d)))
                });
                let Some(to) = d.and_then(|d| self.place(&d)) else { return Ok(Json::Null) };
                if !self.links.iter().any(|m| method.ends_with(&format!("/{m}"))) {
                    return Ok(to);
                }
                // With the place it starts from, so that the editor does not have to
                // guess how far the name goes.
                let to = obj! {
                    "originSelectionRange": Json::from(from), "targetUri": to["uri"].clone(),
                    "targetRange": to["range"].clone(), "targetSelectionRange": to["range"].clone(),
                };
                vec![to].into()
            }
            "textDocument/documentHighlight" => {
                let Some((_, r)) = a.name_near(at) else { return Ok(Json::Null) };
                let hits = a.refs.iter().filter(|x| x.1 == r);
                hits.map(|(s, _)| obj! { "range": range(&src, *s, units), "kind": 1 }).collect::<Vec<_>>().into()
            }
            "textDocument/documentSymbol" => {
                let Some(ast) = a.ast() else { return Ok(Json::Null) };
                let v = features::symbols(ast, &src, &a.words, &self.e.names);
                v.iter().map(|s| symbol(s, &src, units)).collect::<Vec<_>>().into()
            }
            "textDocument/inlayHint" => {
                let lo = offset(&src, &p["range"]["start"], units) as u32;
                let hi = offset(&src, &p["range"]["end"], units) as u32;
                let hints = features::hints(a, &mut self.e, Span::new(lo, hi));
                let hint = |(at, t): (u32, String)| {
                    let long = t.chars().count() > 60;
                    let short = if long { t.chars().take(57).collect::<String>() + "..." } else { t.clone() };
                    let h = obj! {
                        "position": position(&src, at, units), "label": format!(":: {short}"), "kind": 1,
                        "paddingLeft": true, "paddingRight": true,
                    };
                    if long { h.with("tooltip", t) } else { h }
                };
                hints.into_iter().map(hint).collect::<Vec<_>>().into()
            }
            "textDocument/codeLens" => {
                let mut v = features::missing_signatures(a, &mut self.e);
                let raw = self.e.text(&f).unwrap_or_default();
                v.retain(|x| Disk::new(&src, &raw).editable(Span::new(x.1, x.1)));
                let lens = |(name, at, text): (Span, u32, String)| {
                    let edit = one_edit(&f, &src, at, &format!("{text}\n"), units);
                    let c = obj! { "title": text, "command": "shsc.applyEdit", "arguments": vec![edit] };
                    obj! { "range": range(&src, name, units), "command": c }
                };
                v.into_iter().map(lens).collect::<Vec<_>>().into()
            }
            "textDocument/codeAction" => self.actions(&f, i, p, &offers),
            "textDocument/references" => {
                let Some((_, r)) = a.name_near(at) else { return Ok(Json::Null) };
                let with_def = p["context"]["includeDeclaration"] == Json::Bool(true);
                self.references(i, r)
                    .into_iter()
                    .filter(|(_, _, _, is_def)| with_def || !is_def)
                    .map(|(g, text, s, _)| obj! { "uri": to_uri(&g), "range": range(&text, s, units) })
                    .collect::<Vec<_>>()
                    .into()
            }
            "textDocument/prepareRename" => match a.name_at(at) {
                Some((s, r)) if self.own_name(i, r) => range(&src, s, units),
                _ => Json::Null,
            },
            "textDocument/rename" => {
                let Some((_, r)) = a.name_at(at) else { return Err((-32803, "there is no name here".into())) };
                self.rename(i, r, p["newName"].str().unwrap_or("")).map_err(|m| (-32803, m))?
            }
            _ => return Err((-32601, format!("shsc does not know the method {method}"))),
        })
    }

    /// A file with what `import C` brings into scope is only there to be read.
    fn in_view(&mut self, f: &Path, v: &view::Opened, method: &str, pos: &Json) -> Json {
        let units = self.units;
        let text = self.e.text(f).unwrap_or_default();
        let Some((n, lo, hi)) = view::named(&text, offset(&text, pos, units)) else { return Json::Null };
        let from = range(&text, Span::new(lo as u32, hi as u32), units);
        let item = match &n {
            view::Named::Module => None,
            view::Named::Item(n, is_type) => v.module.item(n, *is_type),
            view::Named::Use(n) => v.module.item(n, true),
        };
        if item.is_none() && n != view::Named::Module {
            return Json::Null;
        }
        let kind = method.rsplit('/').next().unwrap_or("");
        if kind == "hover" {
            let Some(i) = item else { return Json::Null };
            let s = format!("```c\n{}\n```\n\n*Declared in `{}`, line {}*", i.decl, i.file, i.line);
            return obj! { "contents": obj! { "kind": "markdown", "value": s }, "range": from };
        }
        // The project knows where the library's code is.
        let near = v.project.as_deref().unwrap_or(f.parent().unwrap_or(f)).join("Main.hs");
        let d = match (kind, &n) {
            ("definition" | "typeDefinition", view::Named::Use(n)) => {
                let at = v.module.view().find(n, true);
                at.map(|(lo, hi)| Def { file: f.display().to_string(), span: Span::new(lo as u32, hi as u32) })
            }
            ("definition" | "implementation", _) => self.e.c_item(&near, &v.module, item, true),
            ("declaration" | "typeDefinition", _) => self.e.c_item(&near, &v.module, item, false),
            _ => None,
        };
        d.and_then(|d| self.place(&d)).into()
    }

    fn initialize(&mut self, p: &Json) -> Json {
        let utf8 = p["capabilities"]["general"]["positionEncodings"].items().iter().any(|e| e.str() == Some("utf-8"));
        self.units = if utf8 { Units::Utf8 } else { Units::Utf16 };
        let doc = &p["capabilities"]["textDocument"];
        let all = ["definition", "typeDefinition", "declaration", "implementation"];
        self.links = all.into_iter().filter(|m| doc[*m]["linkSupport"] == Json::Bool(true)).collect();
        for w in p["workspaceFolders"].items() {
            self.roots.extend(w["uri"].str().and_then(from_uri));
        }
        if self.roots.is_empty() {
            self.roots.extend(p["rootUri"].str().and_then(from_uri));
        }
        for d in p["initializationOptions"]["sourceDirs"].items() {
            let base = self.roots.first().cloned().unwrap_or_default();
            self.e.dirs.extend(d.str().map(|d| base.join(d)));
        }
        let command = obj! { "commands": vec!["shsc.applyEdit", GET_LIBRARY] };
        obj! {
            "capabilities": obj! {
                "positionEncoding": if utf8 { "utf-8" } else { "utf-16" },
                "textDocumentSync": obj! { "openClose": true, "change": 2, "save": true },
                "hoverProvider": true,
                "definitionProvider": true,
                "typeDefinitionProvider": true,
                "declarationProvider": true,
                "implementationProvider": true,
                "referencesProvider": true,
                "documentHighlightProvider": true,
                "documentSymbolProvider": true,
                "workspaceSymbolProvider": true,
                "inlayHintProvider": true,
                "codeLensProvider": obj! { "resolveProvider": false },
                "codeActionProvider": obj! { "codeActionKinds": vec!["quickfix"] },
                "documentFormattingProvider": true,
                "renameProvider": obj! { "prepareProvider": true },
                "signatureHelpProvider": obj! { "triggerCharacters": vec![" "] },
                "completionProvider": obj! { "triggerCharacters": vec!["."], "resolveProvider": true },
                "executeCommandProvider": command,
            },
            "serverInfo": obj! { "name": "shsc", "version": env!("CARGO_PKG_VERSION") },
        }
    }

    /// Edits that put the file in the style of `shsc fmt`. Without them, the reason
    /// goes to the log only: editors ask on every save, also of unfinished code.
    fn format(&mut self, f: &Path) -> Json {
        let Some(src) = self.e.text(f) else { return Json::Null };
        let new = match syntax::fmt::format(&src) {
            Ok(t) => t,
            Err(e) => {
                let m = format!("not formatted: {}", e.render(&f.display().to_string(), &src));
                notify("window/logMessage", obj! { "type": 3, "message": m });
                return Json::Null;
            }
        };
        // Leaves the lines alone that are the same at the start and at the end.
        let (a, b): (Vec<&str>, Vec<&str>) = (src.split_inclusive('\n').collect(), new.split_inclusive('\n').collect());
        let head = a.iter().zip(&b).take_while(|(a, b)| a == b).count();
        let tail = a[head..].iter().rev().zip(b[head..].iter().rev()).take_while(|(a, b)| a == b).count();
        if head == a.len() && head == b.len() {
            return Json::Arr(vec![]);
        }
        let size = |l: &[&str]| l.iter().map(|l| l.len()).sum::<usize>() as u32;
        let old = Span::new(size(&a[..head]), size(&a[..a.len() - tail]));
        Json::Arr(vec![obj! { "range": range(&src, old, self.units), "newText": b[head..b.len() - tail].concat() }])
    }

    /// Adds its documentation to a completion that the user looks at.
    fn resolve(&mut self, item: &Json) -> Json {
        let (d, ty) = (&item["data"], matches!(item["kind"].num(), Some(7 | 8)));
        if let (Some(file), Some(line), Some(decl)) = (d["header"].str(), d["line"].num(), d["decl"].str()) {
            let c = cimport::Item { file: file.into(), line: line as u32, decl: decl.into(), ..Default::default() };
            let s = features::c_docs(&mut self.e, &c);
            return item.clone().with("documentation", obj! { "kind": "markdown", "value": s });
        }
        let doc = d["file"].str().zip(d["name"].str()).and_then(|(f, n)| features::item_docs(&mut self.e, f, n, ty));
        match doc {
            Some(s) => item.clone().with("documentation", obj! { "kind": "markdown", "value": s }),
            None => item.clone(),
        }
    }

    fn completion(&mut self, f: &Path, pos: &Json) -> Json {
        let offers = self.offers(f);
        let units = self.units;
        let text = self.e.text(f).unwrap_or_default();
        let at = offset(&text, pos, units);
        let Ok(mut a) = self.e.analyse(f, Some(at as u32)) else { return Json::Null };
        // The text the compiler sees may differ from the file's, as with CPP.
        let at = offset(a.src(), pos, units);
        let items = features::complete(&mut a, &mut self.e, &offers, at);
        let src = a.src();
        let disk = Disk::new(src, &text);
        let (_, lo) = features::before(src, at);
        let here = range(src, Span::new(lo as u32, at as u32), units);
        let mut out = Vec::new();
        let mut edits: HashMap<String, Def> = HashMap::new();
        for (n, i) in items.into_iter().enumerate() {
            let mut j = obj! {
                "label": i.label.clone(), "kind": i.kind, "sortText": format!("{}{n:04}", i.sort),
                "textEdit": obj! { "range": here.clone(), "newText": i.label },
            };
            let mut detail = i.detail.unwrap_or_default();
            if let Some(w) = i.import {
                let d = edits.entry(w.item() + &w.module).or_insert_with(|| import_edit(&a, &self.e.names, &w, disk.same()));
                if !disk.editable(d.span) {
                    continue;
                }
                j = j.with("additionalTextEdits", vec![obj! { "range": range(src, d.span, units), "newText": d.file.clone() }]);
                j = j.with("labelDetails", obj! { "description": w.module.clone() });
                detail += &format!("  (import {})", w.module);
            }
            if let Some(h) = i.home {
                j = j.with("data", obj! { "module": h.module, "name": h.name, "file": h.file });
            }
            if let Some(c) = i.c {
                j = j.with("data", obj! { "header": c.file, "line": c.line as usize, "decl": c.decl });
            }
            if !detail.is_empty() {
                j = j.with("detail", detail);
            }
            out.push(j);
        }
        obj! { "isIncomplete": true, "items": out }
    }

    fn actions(&mut self, f: &Path, i: usize, p: &Json, offers: &Offers) -> Json {
        let units = self.units;
        let a = &mut self.fresh[i];
        let src = a.src().to_string();
        let lo = offset(&src, &p["range"]["start"], units) as u32;
        let hi = offset(&src, &p["range"]["end"], units) as u32;
        let raw = self.e.text(f).unwrap_or_default();
        let disk = Disk::new(&src, &raw);
        let mut out = Vec::new();
        for (name, at, text) in features::missing_signatures(a, &mut self.e) {
            if disk.editable(Span::new(at, at)) && name.lo <= hi && lo <= name.hi {
                let edit = one_edit(f, &src, at, &format!("{text}\n"), units);
                out.push(obj! { "title": format!("Add type signature: {text}"), "kind": "quickfix", "edit": edit });
            }
        }
        for l in a.lint.iter().filter(|l| !l.fix.is_empty() && l.fix.iter().all(|x| disk.editable(x.0)) && l.diag.span.lo <= hi && lo <= l.diag.span.hi) {
            let edits = l.fix.iter().map(|(s, t)| obj! { "range": range(&src, *s, units), "newText": t.clone() }).collect();
            let title = match l.rule {
                "unused-import" => "Remove what is not used",
                _ => "Simplify",
            };
            out.push(obj! {
                "title": title, "kind": "quickfix", "diagnostics": vec![advice(&src, l, units)], "edit": file_edit(f, edits),
            });
        }
        let file = a.f.out.hir.modules[a.m].file.clone();
        let near: Vec<Diag> = (a.errors.iter())
            .filter(|(g, d)| *g == file && d.span.lo <= hi && lo <= d.span.hi)
            .map(|x| x.1.clone())
            .collect();
        for d in near {
            if let Some((verb, address)) = library_command(&d.msg) {
                let title = if verb == "fetch" { format!("Fetch {address}") } else { format!("Add {address} to shsc.toml") };
                let args: Vec<Json> = [verb.to_string(), address.to_string(), to_uri(f)].map(Json::from).into();
                out.push(obj! {
                    "title": title.clone(), "kind": "quickfix", "isPreferred": true, "diagnostics": vec![problem(&src, &d, units)],
                    "command": obj! { "title": title, "command": GET_LIBRARY, "arguments": args },
                });
                continue;
            }
            let Some((what, rest)) = d.msg.split_once(" not in scope: `") else { continue };
            // The name itself may end in a quote.
            let full = rest.strip_suffix('\'').unwrap_or(rest);
            let types = what.starts_with("type constructor");
            let (qual, name) = imports::split(full);
            let shown = problem(&src, &d, units);
            let mut add = |title: String, edit: Json| {
                out.push(obj! {
                    "title": title, "kind": "quickfix", "diagnostics": vec![shown.clone()], "edit": edit,
                });
            };
            let a = &self.fresh[i];
            let at = a.words.iter().find(|w| w.start >= d.span.lo && self.e.names.str(w.name) == name);
            if let Some(w) = at.filter(|w| qual.is_empty() && disk.editable(w.span)) {
                for s in features::similar(a, &self.e, name, types) {
                    let e = obj! { "range": range(&src, w.span, units), "newText": s.clone() };
                    add(format!("Change to `{s}`"), file_edit(f, vec![e]));
                }
            }
            // With `M` known, only what an import list leaves out.
            let ast = a.ast().map_or(&[][..], |x| &x.imports[..]);
            let of = |i: &syntax::ast::Import| self.e.names.str(i.alias.unwrap_or(i.module)) == qual;
            let known = !qual.is_empty() && ast.iter().any(of);
            let fits = |m: &str| match known {
                _ if qual.is_empty() => true,
                true => ast.iter().any(|i| of(i) && i.items.is_some() && !i.hiding && self.e.names.str(i.module) == m),
                false => stands_for(m, qual),
            };
            let mut found: Vec<(u32, &'static str, &imports::Offer)> = Vec::new();
            for (o, from) in offers.all().filter(|(o, _)| o.name == name && o.is_type == types) {
                found.extend(from.into_iter().filter(|(_, m)| fits(m)).map(|(t, m)| (t, m, o)));
            }
            found.sort_by_key(|(t, m, _)| (*t, m.len(), *m));
            found.dedup_by_key(|x| x.1);
            if found.iter().any(|x| x.0 != imports::INTERNAL) {
                found.retain(|x| x.0 != imports::INTERNAL);
            }
            found.truncate(6);
            let mut wants: Vec<(String, Want)> = Vec::new();
            for (k, (_, m, o)) in found.into_iter().enumerate() {
                let w = Want::new(o, m, qual);
                wants.push((format!("Import {full} from {m}"), w.clone()));
                if k == 0 && qual.is_empty() && (o.more || o.under.is_some()) {
                    let w = w.whole();
                    wants.push((format!("Import {} from {m}", w.item()), w));
                }
            }
            if !qual.is_empty() && !known {
                for (h, title) in imports::headers(&mut self.e, f, qual, name) {
                    let w = Want { module: h, c: true, qualified: Some(qual.into()), name: String::new(), under: None };
                    wants.push((format!("{title} as {qual}"), w));
                }
            }
            for (k, (title, w)) in wants.into_iter().enumerate() {
                let d = import_edit(&self.fresh[i], &self.e.names, &w, disk.same());
                if !disk.editable(d.span) {
                    continue;
                }
                let edit = obj! { "range": range(&src, d.span, units), "newText": d.file };
                let action = obj! { "title": title, "kind": "quickfix", "diagnostics": vec![shown.clone()], "edit": file_edit(f, vec![edit]) };
                out.push(if k == 0 { action.with("isPreferred", true) } else { action });
            }
        }
        out.into()
    }

    /// Is this defined in the user's code, so that it can be renamed?
    fn own_name(&mut self, i: usize, r: Ref) -> bool {
        let d = self.e.def(&self.fresh[i].f.out, r);
        !matches!(r, Ref::Mod(_)) && analysis::header(&self.fresh[i].f.out, r, &self.e.names).is_none() && d.is_some_and(|d| !Path::new(&d.file).starts_with(&self.e.lib))
    }

    /// Files that may mention `word`.
    fn mentions(&self, word: &str, also: &Path) -> Vec<PathBuf> {
        let mut files: Vec<PathBuf> = self.folders().iter().flat_map(|r| features::haskell_files(r)).collect();
        files.extend(self.e.open.keys().cloned());
        files.push(also.into());
        files.sort();
        files.dedup();
        files.retain(|f| view::opened(f).is_none() && self.e.text(f).is_some_and(|t| t.contains(word)));
        files
    }

    /// Uses everywhere: file, its text, place, and whether it is the definition.
    fn references(&mut self, i: usize, r: Ref) -> Vec<(PathBuf, String, Span, bool)> {
        let a = &self.fresh[i];
        let file = a.file.clone();
        let Some(def) = self.e.def(&a.f.out, r) else { return Vec::new() };
        let local = matches!(r, Ref::Val(Val::Var(v)) if a.f.out.hir.var(v).kind == VarKind::Local);
        let name = analysis::name_of(&a.f.out, r).map(|n| self.e.names.str(n));
        let files = match name {
            _ if local => vec![file],
            Some(n) => self.mentions(n, &file),
            None => {
                let m = a.f.out.hir.modules.iter().find(|m| m.file == def.file);
                let n = m.map_or("", |m| self.e.names.str(m.name));
                self.mentions(n, &file)
            }
        };
        let mut out = Vec::new();
        for f in files {
            let (src, uses) = self.e.uses(&f, &def);
            if uses.is_empty() {
                continue;
            }
            let text = self.e.text(&f).unwrap_or_default();
            let disk = Disk::new(&src, &text);
            // A macro can make several of one.
            let mut found: Vec<(Span, bool)> = uses.into_iter().map(|(s, _)| (disk.find(s), f == Path::new(&def.file) && s == def.span)).collect();
            found.sort_by_key(|(s, d)| (s.lo, s.hi, !d));
            found.dedup_by_key(|x| x.0);
            out.extend(found.into_iter().map(|(s, d)| (f.clone(), text.clone(), s, d)));
        }
        out
    }

    fn rename(&mut self, i: usize, r: Ref, new: &str) -> Result<Json, String> {
        if !self.own_name(i, r) {
            return Err("only names defined in your own code can be renamed".into());
        }
        let old = analysis::name_of(&self.fresh[i].f.out, r).map(|n| self.e.names.str(n)).unwrap_or_default();
        let sort = |s: &str| match s.chars().next() {
            _ if s.is_empty() || features::KEYWORDS.contains(&s) && s != "forall" && s != "qualified" => 0,
            Some(':') if s.len() > 1 && is_op(s) && !s.contains(char::is_whitespace) => 1,
            Some(c) if is_op(s) && c != ':' && s.chars().all(|c| !is_word(c) && !c.is_whitespace() && !"()[]{},;`\"".contains(c)) => 2,
            Some(c) if s.chars().all(is_word) && c.is_uppercase() => 3,
            Some(c) if s.chars().all(is_word) && (c.is_alphabetic() || c == '_') && s != "_" => 4,
            _ => 0,
        };
        if sort(new) == 0 || sort(new) != sort(old) {
            return Err(format!("`{new}' cannot take the place of `{old}'"));
        }
        let uses = self.references(i, r);
        // What the preprocessor leaves out would keep the old name.
        let local = matches!(r, Ref::Val(Val::Var(v)) if self.fresh[i].f.out.hir.var(v).kind == VarKind::Local);
        let of = self.e.def(&self.fresh[i].f.out, r).map(|d| d.file).unwrap_or_default();
        let module = self.fresh[i].f.out.hir.modules.iter().find(|m| m.file == of).map_or("", |m| self.e.names.str(m.name));
        let file = self.fresh[i].file.clone();
        for f in if local { vec![file] } else { self.mentions(old, &file) } {
            let mut text = self.e.text(&f).unwrap_or_default();
            if f.extension().is_some_and(|e| e == "lhs") {
                text = front::source::unlit(&text);
            }
            if f != Path::new(&of) && !text.contains(module) && !uses.iter().any(|u| u.0 == f) {
                continue;
            }
            let src = self.e.seen(&f).unwrap_or_default();
            if Disk::new(&src, &text).hides(old) {
                return Err(format!("cannot rename `{old}': {} also has it where the preprocessor leaves the code out", f.display()));
            }
        }
        let mut texts: Vec<(PathBuf, String, Vec<Span>)> = Vec::new();
        for (f, t, s, _) in uses {
            match texts.last_mut().filter(|x| x.0 == f) {
                Some(x) => x.2.push(s),
                None => texts.push((f, t, vec![s])),
            }
        }
        let field = matches!(r, Ref::Val(Val::Var(v)) if matches!(self.fresh[i].f.out.hir.var(v).kind, VarKind::Selector(_)));
        let mut changes: Vec<(String, Json)> = Vec::new();
        let mut after: Vec<(PathBuf, String, Vec<Span>)> = Vec::new();
        for (f, t, spans) in &texts {
            let a = self.e.analyse(f, None)?;
            let disk = Disk::new(a.src(), t);
            let (mut edits, mut text, mut moved, mut spans2) = (Vec::new(), t.clone(), 0i64, Vec::new());
            for s in spans {
                if t.get(s.lo as usize..s.hi as usize) != Some(old) {
                    return Err(format!("cannot rename in {}: its text goes through a preprocessor", f.display()));
                }
                // `C { x }` means both the field and a variable.
                let both = a.refs.iter().filter(|(q, _)| disk.find(*q) == *s).any(|(_, q)| {
                    let sel = |r: &Ref| matches!(r, Ref::Val(Val::Var(v)) if matches!(a.f.out.hir.var(*v).kind, VarKind::Selector(_)));
                    sel(q) != field && matches!(q, Ref::Val(_))
                });
                let put = match (both, field) {
                    (false, _) => new.to_string(),
                    (true, true) => format!("{new} = {old}"),
                    (true, false) => format!("{old} = {new}"),
                };
                let lo = (s.lo as i64 + moved) as usize;
                text.replace_range(lo..lo + old.len(), &put);
                moved += put.len() as i64 - old.len() as i64;
                let at = if both && !field { lo + old.len() + 3 } else { lo };
                spans2.push(Span::new(at as u32, (at + new.len()) as u32));
                edits.push(obj! { "range": range(t, *s, self.units), "newText": put });
            }
            changes.push((to_uri(f), Json::Arr(edits)));
            after.push((f.clone(), text, spans2));
        }
        self.try_out(old, new, &texts, &after)?;
        Ok(obj! { "changes": Json::Obj(changes) })
    }

    /// Checks the program as it would be after renaming: the same uses must
    /// mean the same thing, and nothing new may be wrong.
    fn try_out(
        &mut self,
        old: &str,
        new: &str,
        before: &[(PathBuf, String, Vec<Span>)],
        after: &[(PathBuf, String, Vec<Span>)],
    ) -> Result<(), String> {
        let mut count = Vec::new();
        for (f, ..) in before {
            count.push(self.e.analyse(f, None)?.errors.len());
        }
        let open = self.e.open.clone();
        for (f, t, _) in after {
            self.e.open.insert(f.clone(), t.clone());
        }
        let mut bad = None;
        for ((f, _, spans), n) in after.iter().zip(count) {
            let Ok(a) = self.e.analyse(f, None) else { continue };
            if a.errors.len() > n {
                bad = Some(a.errors[0].1.msg.clone());
                break;
            }
            let raw = self.e.text(f).unwrap_or_default();
            let disk = Disk::new(a.src(), &raw);
            let Some((_, r)) = spans.first().and_then(|s| a.refs.iter().find(|x| disk.find(x.0) == *s)).copied() else { continue };
            let Some(d) = self.e.def(&a.f.out, r) else { continue };
            let mut now: Vec<Span> = self.e.uses(f, &d).1.into_iter().map(|x| disk.find(x.0)).collect();
            now.sort_by_key(|s| (s.lo, s.hi));
            now.dedup();
            if now != *spans {
                bad = Some(format!("`{new}' already means something else in {}", f.display()));
                break;
            }
        }
        self.e.open = open;
        match bad {
            Some(m) => Err(format!("renaming `{old}' to `{new}' would break the code: {m}")),
            None => Ok(()),
        }
    }

    fn workspace_symbols(&mut self, query: &str) -> Json {
        let q = query.to_lowercase();
        let mut files: Vec<PathBuf> = self.folders().iter().flat_map(|r| features::haskell_files(r)).collect();
        files.extend(self.e.open.keys().cloned());
        files.sort();
        files.dedup();
        let mut out = Vec::new();
        for f in files {
            let Some(text) = self.e.text(&f).filter(|t| t.to_lowercase().contains(&q)) else { continue };
            for s in self.e.outline(&text) {
                for x in std::iter::once(&s).chain(s.children.iter().flat_map(|c| std::iter::once(c).chain(&c.children))) {
                    if x.name.to_lowercase().contains(&q) && out.len() < 500 {
                        let at = obj! { "uri": to_uri(&f), "range": range(&text, x.at, self.units) };
                        out.push(obj! { "name": x.name.clone(), "kind": x.kind, "location": at });
                    }
                }
            }
        }
        out.into()
    }
}

fn changed_at(f: &Path) -> Option<SystemTime> {
    std::fs::metadata(f).and_then(|m| m.modified()).ok()
}
fn problem(src: &str, d: &Diag, u: Units) -> Json {
    diagnostic(src, d, 1, u)
}
fn diagnostic(src: &str, d: &Diag, severity: usize, u: Units) -> Json {
    let mut s = d.span;
    if s.lo >= s.hi {
        // Something to underline.
        let rest = src.get(s.lo as usize..).unwrap_or("");
        s.hi = s.lo + rest.chars().next().filter(|c| *c != '\n').map_or(0, |c| c.len_utf8() as u32);
        if s.lo == s.hi && src[..(s.lo as usize).min(src.len())].ends_with(|c: char| c.is_ascii() && c != '\n') {
            s.lo -= 1;
        }
    }
    obj! { "range": range(src, s, u), "severity": severity, "source": "shsc", "message": d.msg.clone() }
}
/// A finding of `shsc lint`: a warning, or only a remark when it is about style.
fn advice(src: &str, l: &front::lint::Finding, u: Units) -> Json {
    // Editors show the first ones faded.
    let faded = matches!(l.rule, "unused-import" | "unused-definition" | "unreachable");
    let severity = if faded || l.rule == "missing-pattern" { 2 } else { 3 };
    let d = diagnostic(src, &l.diag, severity, u).with("code", l.rule);
    if faded { d.with("tags", vec![1]) } else { d }
}
fn text_edit(src: &str, at: u32, text: &str, u: Units) -> Json {
    obj! { "range": range(src, Span::new(at, at), u), "newText": text }
}
fn file_edit(f: &Path, edits: Vec<Json>) -> Json {
    obj! { "changes": Json::Obj(vec![(to_uri(f), edits.into())]) }
}
fn one_edit(f: &Path, src: &str, at: u32, text: &str, u: Units) -> Json {
    file_edit(f, vec![text_edit(src, at, text, u)])
}
fn symbol(s: &features::Symbol, src: &str, u: Units) -> Json {
    let children: Vec<Json> = s.children.iter().map(|c| symbol(c, src, u)).collect();
    obj! {
        "name": s.name.clone(), "kind": s.kind, "range": range(src, s.whole.to(s.at), u),
        "selectionRange": range(src, s.at, u), "children": children,
    }
}
