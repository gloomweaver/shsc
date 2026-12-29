//! The interactive prompt: `shsci`, or `shsc repl`.
mod edit;
mod eval;
mod session;
mod show;

use edit::{Input, Line};
use front::hir::HTy;
use front::rename::{self, Ty, Val};
pub use session::Front;
use session::{import_name, Open, Ran, Session};
pub use show::Show;
use show::{prefix, Kinds};
use std::io::{IsTerminal, Write};
use std::path::PathBuf;
use std::process::ExitCode;
use std::sync::atomic::{AtomicBool, Ordering::Relaxed};
use std::time::Instant;
use syntax::ast::Name;
use syntax::docs::{Doc, Docs};
use syntax::colour::{paint_code, paint_errors, wanted, Style};

const HELP: &str = " Commands available from the prompt:

   <statement>                 evaluate/run <statement>
   :                           repeat last command
   :{\\n ..lines.. \\n:}\\n       multiline command
   :add [*]<module> ...        add module(s) to the current target set
   :browse[!] [[*]<mod>]       display the names defined by module <mod>
                               (*: all top-level names)
   :cd <dir>                   change directory to <dir>
   :doc <name>                 show the documentation of <name>
   :edit <file>                edit file
   :edit                       edit last module
   :help, :?                   display this list of commands
   :info [<name> ...]          display information about the given names
   :instances <type>           display the class instances available for <type>
   :kind[!] <type>             show the kind of <type>
                               (!: also print the type with synonyms expanded)
   :load [*]<module> ...       load module(s) and their dependents
   :main [<arguments> ...]     run the main function with the given arguments
   :module [+/-] [*]<mod> ...  set the context for expression evaluation
   :quit                       exit
   :reload                     reload the current module set
   :run function [<arguments> ...]  run the function with the given arguments
   :script <file>              run the script <file>
   :type <expr>                show the type of <expr>
   :unadd <module> ...         remove module(s) from the current target set
   :!<command>                 run the shell command <command>

 -- Commands for changing settings:

   :set <option> ...           set options
   :set args <arg> ...         set the arguments returned by System.Environment.getArgs
   :set prog <progname>        set the value returned by System.Environment.getProgName
   :set prompt <prompt>        set the prompt
   :set prompt-cont <prompt>   set the continuation prompt
   :set editor <cmd>           set the command used for :edit
   :set color on|off|auto      colour the output (auto: only on a terminal)
   :unset <option> ...         unset options

  Options for ':set' and ':unset':

    +m            allow multiline commands
    +s            print timing stats after each evaluation
    +t            print type after evaluation
    -X<extension> turn on a language extension
    -i<dir>       look for modules in <dir> as well

 -- Commands for displaying information:

   :show bindings              show the current bindings made at the prompt
   :show imports               show the current imports
   :show modules               show the currently loaded modules
   :show paths                 show the currently active search paths
   :show targets               show the current set of targets
   :show language              show the currently active language flags
   :show <setting>             show value of <setting>, which is one of
                                  [args, prog, editor]
";

fn set_colour(on: bool) {
    COLOUR[0].store(on, Relaxed);
    // Errors may go elsewhere.
    let same = std::io::stdout().is_terminal() == std::io::stderr().is_terminal();
    COLOUR[1].store(on && same, Relaxed);
}

/// The text of `:help`, with the commands standing out.
fn help() -> String {
    let line = |l: &str| {
        if l.ends_with(':') {
            return styled(Style::Bold, l);
        }
        // What to type ends where a gap starts.
        let start = l.len() - l.trim_start().len();
        if start == 0 || start > 4 {
            return l.to_string();
        }
        let end = l[start..].find("  ").map_or(l.len(), |n| start + n);
        l[..start].to_string() + &styled(Style::Name, &l[start..end]) + &l[end..]
    };
    HELP.lines().map(line).collect::<Vec<_>>().join("\n") + "\n"
}

/// Full names; any prefix will do, and earlier entries win.
const COMMANDS: &[&str] = &[
    "add", "browse", "cd", "doc", "edit", "help", "info", "instances", "kind", "load", "module", "main", "quit", "reload",
    "run", "script", "set", "seti", "show", "type", "unadd", "unset", "?", "complete",
];

struct Repl {
    s: Session,
    lib: PathBuf,
    input: Input,
    /// Lines read so far.
    line: usize,
    /// Lines of a script that is being run, last one first.
    script: Vec<String>,
    prompt: String,
    more: String,
    multi: bool,
    types: bool,
    timing: bool,
    editor: String,
    last: String,
}

/// `args` are files, modules and flags as for the compiler.
/// `find_c` finds the C libraries of the project, `find_packages` its packages.
pub fn run(lib: PathBuf, args: &[&str], find_c: session::FindC, find_packages: session::FindPackages) -> ExitCode {
    let mut dirs = Vec::new();
    let mut files = Vec::new();
    let mut exts = Vec::new();
    let mut quiet = false;
    for a in args {
        match a {
            _ if a.starts_with("-i") && a.len() > 2 => dirs.push(PathBuf::from(&a[2..])),
            _ if a.starts_with("-X") && a.len() > 2 => exts.push(a[2..].to_string()),
            &"-v0" => quiet = true,
            _ if a.starts_with('-') => {
                eprintln!("unknown flag {a}");
                return ExitCode::from(2);
            }
            _ => files.push(a.to_string()),
        }
    }
    set_colour(wanted(&std::io::stdout()));
    if !quiet {
        let name = styled(Style::Prompt, "SHSCi");
        let help = styled(Style::Keyword, ":?");
        println!("{name}, version {}: the Slop Haskell Compiler  {help} for help", env!("CARGO_PKG_VERSION"));
    }
    eval::catch_interrupts();
    let mut s = match Session::new(lib.clone(), dirs, find_c, find_packages) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("{e}");
            return ExitCode::FAILURE;
        }
    };
    s.exts = exts;
    let state = std::env::var_os("XDG_STATE_HOME").map(PathBuf::from);
    let state = state.or_else(|| std::env::var_os("HOME").map(|h| PathBuf::from(h).join(".local/state")));
    let mut r = Repl {
        s,
        lib,
        input: Input::new(state.map(|d| d.join("shsc/history"))),
        line: 0,
        script: Vec::new(),
        prompt: "shsci> ".into(),
        more: "shsci| ".into(),
        multi: false,
        types: false,
        timing: false,
        editor: std::env::var("EDITOR").unwrap_or_default(),
        last: String::new(),
    };
    if !files.is_empty() {
        r.load(files, false);
    }
    // Get the evaluator going while the user starts to type.
    let _ = r.s.warm_up();
    r.serve();
    r.input.save();
    if !quiet {
        println!("Leaving SHSCi.");
    }
    ExitCode::SUCCESS
}

/// Whether output and errors are coloured.
static COLOUR: [AtomicBool; 2] = [AtomicBool::new(false), AtomicBool::new(false)];
fn colour() -> bool {
    COLOUR[0].load(Relaxed)
}
fn styled(s: Style, t: &str) -> String {
    if colour() { s.paint(t) } else { t.into() }
}
fn say(s: &str) {
    println!("{s}");
}
/// Shows Haskell.
fn code(s: &str) {
    println!("{}", if colour() { paint_code(s) } else { s.into() });
}
/// Errors are followed by an empty line, as in ghci.
fn complain(s: &str) {
    let _ = std::io::stdout().flush();
    // Only messages about source text have this form.
    if !COLOUR[1].load(Relaxed) {
        eprintln!("{s}\n");
    } else if s.contains(": error: ") {
        eprintln!("{}\n", paint_errors(s));
    } else {
        eprintln!("{}\n", Style::Error.paint(s));
    }
}

impl Repl {
    fn read(&mut self, more: bool) -> Line {
        self.line += 1;
        if let Some(l) = self.script.pop() {
            return Line::Text(l);
        }
        let at = self.s.open.iter().map(|o| match o {
            Open::Inside(m, _) => format!("*{m}"),
            Open::Import(t) => import_name(t).to_string(),
        });
        let prompt = if more { self.more.clone() } else { self.prompt.replace("%s", &at.collect::<Vec<_>>().join(" ")) };
        // One with colours of its own stays as it is.
        let prompt = if prompt.contains('\x1b') { prompt } else { styled(if more { Style::Comment } else { Style::Prompt }, &prompt) };
        self.input.colour = colour();
        let (s, lib) = (&mut self.s, &self.lib);
        self.input.line(&prompt, &mut |t| complete(s, lib, t))
    }

    fn serve(&mut self) {
        loop {
            match self.read(false) {
                Line::End => return,
                Line::Cancelled => {}
                Line::Text(t) => {
                    if !self.one(t) {
                        return;
                    }
                }
            }
        }
    }

    /// Runs one line, and what it takes to complete it. False for `:quit`.
    fn one(&mut self, t: String) -> bool {
        let start = self.line;
        let trimmed = t.trim();
        if trimmed.is_empty() {
            return true;
        }
        if trimmed == ":{" {
            let mut text = String::new();
            loop {
                match self.read(true) {
                    Line::Text(l) if l.trim() == ":}" => break,
                    Line::Text(l) => text = text + &l + "\n",
                    Line::Cancelled => return true,
                    Line::End => {
                        complain("unterminated multiline command");
                        return false;
                    }
                }
            }
            if text.trim_start().starts_with(':') {
                return self.command(text.trim());
            }
            self.statement(text.trim_end(), start + 1);
            return true;
        }
        if trimmed.starts_with(':') {
            return self.command(trimmed);
        }
        let mut text = t.trim_end().to_string();
        if self.multi && unfinished(&text) {
            loop {
                match self.read(true) {
                    Line::Text(l) if l.trim().is_empty() => break,
                    Line::Text(l) => text = text + "\n" + &l,
                    Line::Cancelled => return true,
                    Line::End => break,
                }
            }
        }
        self.statement(&text, start);
        true
    }

    fn statement(&mut self, text: &str, line: usize) {
        if text.trim().is_empty() {
            return;
        }
        let word = text.trim_start();
        if word.strip_prefix("import").is_some_and(|r| r.starts_with([' ', '\n', '\t'])) {
            for l in word.lines().filter(|l| !l.trim().is_empty()) {
                if let Err(e) = self.import(l) {
                    return self.fail(&e);
                }
            }
            return;
        }
        let from = Instant::now();
        let _ = std::io::stdout().flush();
        self.s.colour = colour();
        let r = self.s.input(text, line);
        self.input.reset();
        match r {
            Err(e) => self.fail(&e),
            Ok(Ran::Failed) => {}
            Ok(Ran::Done(names)) => {
                if self.types {
                    self.show_types(&names);
                }
            }
        }
        if self.timing {
            say(&styled(Style::Comment, &format!("({:.2} secs)", from.elapsed().as_secs_f64())));
        }
    }
    fn fail(&mut self, e: &str) {
        complain(e);
    }

    fn show_types(&mut self, names: &[String]) {
        let Ok(vals) = self.s.bindings() else { return };
        let Ok(mut show) = self.s.show() else { return };
        for v in vals {
            let Val::Var(x) = v else { continue };
            let name = show.name(v);
            if names.iter().any(|n| *n == name) {
                code(&format!("{} :: {}", prefix(&name), show.var_type(x)));
            }
        }
    }

    // ----- scope -----

    fn import(&mut self, text: &str) -> Result<(), String> {
        // Tidy it, for `:show imports`.
        let text = text.split_whitespace().collect::<Vec<_>>().join(" ");
        let mut open = self.s.open.clone();
        let new = Open::Import(text);
        open.retain(|o| *o != new);
        open.push(new);
        self.s.reopen(open)
    }

    fn module(&mut self, rest: &str) -> Result<(), String> {
        let mut open = self.s.open.clone();
        let mut mode = None;
        for w in rest.split_whitespace() {
            let w = match w.chars().next() {
                Some(c @ ('+' | '-')) => {
                    mode = Some(c);
                    &w[1..]
                }
                _ => w,
            };
            if mode.is_none() {
                open.clear();
                mode = Some('+');
            }
            if w.is_empty() {
                continue;
            }
            let name = w.trim_start_matches('*');
            let same = |o: &Open| match o {
                Open::Import(t) => import_name(t) == name,
                Open::Inside(m, _) => m == name,
            };
            open.retain(|o| !same(o));
            if mode == Some('+') {
                open.push(if !w.starts_with('*') {
                    Open::Import(format!("import {name}"))
                } else if self.s.find_loaded(name).is_some() {
                    Open::Inside(name.into(), false)
                } else {
                    return Err(format!("module `{name}' is not loaded"));
                });
            }
        }
        if rest.trim().is_empty() {
            open.clear();
        }
        self.s.reopen(open)
    }

    fn load(&mut self, targets: Vec<String>, again: bool) {
        let mut files = Vec::new();
        for t in targets {
            let plain = t.trim_start_matches('*');
            let is_module = plain.split('.').all(|p| p.starts_with(|c: char| c.is_uppercase()));
            if plain.ends_with(".hs") || plain.ends_with(".lhs") {
                if !std::path::Path::new(plain).is_file() {
                    return self.fail(&format!("<no location info>: error: can't find file: {plain}"));
                }
                files.push(t);
            } else if is_module && !plain.contains('/') {
                files.push(t);
            } else if let Some(f) = [".hs", ".lhs"].iter().map(|e| format!("{plain}{e}")).find(|f| std::path::Path::new(f).is_file()) {
                files.push(f);
            } else {
                eprintln!("target ‘{t}’ is not a module name or a source file");
                return;
            }
        }
        let empty = files.is_empty();
        let done = self.s.load(files, &mut |wrong, t| {
            if wrong {
                let _ = std::io::stdout().flush();
                eprintln!("{}", if COLOUR[1].load(Relaxed) { paint_errors(&t) } else { t });
            } else {
                println!("{}", styled(Style::Comment, &t));
            }
        });
        let count = |n: usize| {
            let w = ["no", "one", "two", "three", "four", "five", "six"].get(n).map_or(n.to_string(), |w| w.to_string());
            format!("{w} module{}", if n == 1 { "" } else { "s" })
        };
        let verb = if again { "reloaded" } else { "loaded" };
        let (ok, failed) = (styled(Style::Good, "Ok,"), styled(Style::Error, "Failed,"));
        say(&match done {
            Some(_) if empty => format!("{ok} unloaded all modules."),
            Some(n) => format!("{ok} {} {verb}.", count(n)),
            None => format!("{failed} {} {verb}.", count(self.s.loaded.len())),
        });
    }

    // ----- commands -----

    /// False for `:quit`.
    fn command(&mut self, text: &str) -> bool {
        let text = if text == ":" { std::mem::take(&mut self.last) } else { text.to_string() };
        if text.is_empty() {
            complain("there is no last command to perform");
            return true;
        }
        self.last = text.clone();
        let body = text[1..].trim_start_matches(':');
        if let Some(c) = body.strip_prefix('!') {
            let _ = std::io::stdout().flush();
            if let Err(e) = std::process::Command::new("sh").arg("-c").arg(c).status() {
                complain(&e.to_string());
            }
            return true;
        }
        let (word, rest) = body.split_once(char::is_whitespace).unwrap_or((body, ""));
        let rest = rest.trim();
        let (word, bang) = match word.strip_suffix('!') {
            Some(w) => (w, true),
            None => (word, false),
        };
        let Some(name) = COMMANDS.iter().find(|c| c.starts_with(word)) else {
            say(&format!("unknown command ':{word}'\nuse :? for help."));
            return true;
        };
        let r = match *name {
            "quit" => return false,
            "?" | "help" => {
                say(&help());
                Ok(())
            }
            "load" => {
                self.load(words(rest), false);
                Ok(())
            }
            "reload" => {
                self.load(self.s.targets.clone(), true);
                Ok(())
            }
            "add" => {
                let mut t = self.s.targets.clone();
                t.retain(|t| !words(rest).contains(t));
                t.extend(words(rest));
                self.load(t, false);
                Ok(())
            }
            "unadd" => {
                let mut t = self.s.targets.clone();
                t.retain(|t| !words(rest).contains(t));
                self.load(t, false);
                Ok(())
            }
            "type" => self.type_of(rest),
            "info" => self.info(rest),
            "doc" => self.doc(rest),
            "instances" => self.instances(rest),
            "kind" => self.kind(rest, bang),
            "browse" => self.browse(rest),
            "module" => self.module(rest),
            "cd" => {
                let home = std::env::var("HOME").unwrap_or_default();
                let dir = if rest.is_empty() { home } else { rest.replacen('~', &home, rest.starts_with('~') as usize) };
                self.s.chdir(&dir)
            }
            "set" | "seti" => self.set(rest),
            "unset" => self.unset(rest),
            "show" => self.show(rest),
            "edit" => self.edit(rest),
            "main" => {
                self.run_with("main", &words(rest));
                Ok(())
            }
            "run" => {
                let w = words(rest);
                let (f, args) = w.split_first().map_or(("main", &[][..]), |(f, a)| (&f[..], a));
                self.run_with(f, args);
                Ok(())
            }
            "script" => match std::fs::read_to_string(rest) {
                Ok(t) => {
                    self.script.extend(t.lines().rev().map(String::from));
                    Ok(())
                }
                Err(e) => Err(format!("{rest}: {e}")),
            },
            "complete" => {
                let (_, v) = complete(&mut self.s, &self.lib, rest);
                v.iter().for_each(|v| say(v));
                Ok(())
            }
            _ => unreachable!(),
        };
        if let Err(e) = r {
            complain(&e);
        }
        true
    }

    fn run_with(&mut self, f: &str, args: &[String]) {
        let old = std::mem::replace(&mut self.s.args, args.to_vec());
        let _ = self.s.set_args();
        self.statement(&format!("{f} Prelude.>> Prelude.return ()"), self.line);
        self.s.args = old;
        let _ = self.s.set_args();
    }

    fn type_of(&mut self, text: &str) -> Result<(), String> {
        if text.is_empty() {
            return Err("syntax: ':type <expression>'".into());
        }
        // For a mere name, show what its author wrote.
        let name = !text.contains(|c: char| c.is_whitespace() || matches!(c, '"' | '[' | ','));
        if name {
            let (mut f, vals, _) = self.lookup(text)?;
            if let [v] = vals[..] {
                let t = self.s.show_of(&mut f).val_type(v);
                code(&format!("{text} :: {t}"));
                return Ok(());
            }
        }
        let mut f = self.s.probe("ghci't = ", text, "")?;
        let v = self.s.probed(&f, "ghci't").ok_or("syntax: ':type <expression>'")?;
        let t = self.s.show_of(&mut f).var_type(v);
        let gap = if t.contains('\n') || text.contains('\n') { "\n  " } else { " " };
        code(&format!("{text}{gap}:: {t}"));
        Ok(())
    }

    /// All meanings of a name at the prompt.
    fn lookup(&mut self, text: &str) -> Result<(session::Front, Vec<Val>, Vec<Ty>), String> {
        let t = text.trim_matches('`');
        let t = if t.starts_with('(') && t.ends_with(')') && !t.contains(',') && t != "()" { t[1..t.len() - 1].trim() } else { t };
        let mut cut = 0;
        for (i, _) in t.match_indices('.') {
            let part = &t[cut..i];
            if !part.starts_with(char::is_uppercase) || !part.chars().all(|c| c.is_alphanumeric() || c == '_' || c == '\'') || i + 1 == t.len() {
                break;
            }
            cut = i + 1;
        }
        let f = self.s.probe("{- ", text, " -}")?;
        let q = self.s.names.intern(&t[..cut.saturating_sub(1)]);
        let n = Name { q, n: self.s.names.intern(&t[cut..]) };
        let vals = rename::lookup_val(&f.out.scopes, &self.s.mods, f.at, n);
        let types = rename::lookup_ty(&f.out.scopes, &self.s.mods, f.at, n);
        Ok((f, vals, types))
    }

    fn info(&mut self, rest: &str) -> Result<(), String> {
        if rest.is_empty() {
            return Err("syntax: ':info <things-you-want-info-about>'".into());
        }
        for w in rest.split_whitespace() {
            let (mut f, vals, types) = self.lookup(w)?;
            if vals.is_empty() && types.is_empty() {
                return Err(format!("<interactive>:1:1: error: not in scope: `{w}'"));
            }
            let mut show = self.s.show_of(&mut f);
            let mut out: Vec<String> = types.into_iter().map(|t| show.info_ty(t, true)).collect();
            for v in vals {
                let of_type = matches!(v, Val::Con(_)) && !out.is_empty();
                if !of_type {
                    out.push(show.info_val(v));
                }
            }
            code(&out.join("\n\n"));
        }
        Ok(())
    }
    fn doc(&mut self, rest: &str) -> Result<(), String> {
        if rest.is_empty() || rest.contains(char::is_whitespace) {
            return Err("syntax: ':doc <name>'".into());
        }
        let (mut f, vals, types) = self.lookup(rest)?;
        // A name can also be that of a module.
        let module = self.s.mods.iter().find(|m| self.s.names.str(m.name) == rest);
        if vals.is_empty() && types.is_empty() && module.is_none() {
            return Err(format!("<interactive>:1:1: error: not in scope: `{rest}'"));
        }
        let mut texts = Vec::new();
        let none = "There is no documentation for it.";
        if let Some(m) = module.filter(|_| vals.is_empty() && types.is_empty()) {
            texts.push((format!("module {rest}"), Docs::read(&m.src).module));
        }
        let mut read: Vec<(u32, Docs)> = Vec::new();
        for (name, at, v, t) in self.s.show_of(&mut f).heads(&vals, &types) {
            let k = read.iter().position(|r| r.0 == at.0).unwrap_or_else(|| {
                read.push((at.0, Docs::read(&f.out.hir.modules[at.0 as usize].src)));
                read.len() - 1
            });
            let d = if t { read[k].1.ty(&name) } else { read[k].1.val(&name) };
            texts.push((v, d.unwrap_or("").to_string()));
        }
        for (i, (head, text)) in texts.iter().enumerate() {
            if i > 0 {
                say("");
            }
            code(head);
            say("");
            let text = Doc::new(text).plain();
            say(if text.is_empty() { none } else { &text });
        }
        Ok(())
    }
    fn instances(&mut self, rest: &str) -> Result<(), String> {
        let head = rest.split_whitespace().next().unwrap_or("").trim_matches(['(', ')']);
        let head = if head.starts_with('[') { "[]" } else { head };
        let (mut f, _, types) = self.lookup(head)?;
        let Some(t) = types.first() else {
            return Err(format!("<interactive>:1:1: error: not in scope: type constructor or class `{head}'"));
        };
        self.s.show_of(&mut f).instances(*t).iter().for_each(|i| code(i));
        Ok(())
    }

    fn kind(&mut self, rest: &str, expand: bool) -> Result<(), String> {
        if rest.is_empty() {
            return Err("syntax: ':kind <type>'".into());
        }
        let mut f = self.s.probe("type Ghci't = ", rest, "")?;
        let h = &f.out.hir;
        let c = h.tycons.iter().rposition(|c| c.synonym.is_some() && self.s.names.str(c.name) == "Ghci't");
        let body = h.tycons[c.unwrap()].synonym.unwrap();
        let mut k = Kinds::new(h);
        let kind = k.of(body, &mut Default::default());
        if k.wrong {
            return Err(format!("<interactive>:1:1: error: the kinds in `{rest}' do not match"));
        }
        code(&format!("{rest} :: {}", k.full(&kind).show()));
        if expand {
            let mut show = self.s.show_of(&mut f);
            let t = expand_synonyms(&show, body);
            let _ = &mut show;
            code(&format!("= {t}"));
        }
        Ok(())
    }

    fn browse(&mut self, rest: &str) -> Result<(), String> {
        let name = match (rest, self.s.open.last()) {
            ("", Some(Open::Inside(m, _))) => format!("*{m}"),
            ("", Some(Open::Import(t))) => import_name(t).to_string(),
            ("", None) => "Prelude".into(),
            (n, _) => n.to_string(),
        };
        let m = name.trim_start_matches('*');
        if m.is_empty() || !m.starts_with(char::is_uppercase) {
            return Err("syntax:  :browse <module>".into());
        }
        let mut f = self.s.probe("{- ", &format!("{m}.x"), " -}")?;
        let Some(i) = self.s.mods.iter().position(|s| self.s.names.str(s.name) == m) else {
            return Err(format!("<no location info>: error: could not find module `{m}'"));
        };
        let sc = &f.out.scopes[i];
        let of = if name.starts_with('*') && self.s.find_loaded(m).is_some() { &sc.tops } else { &sc.exports };
        let (v, t) = (of.vals.values().copied().collect(), of.types.values().copied().collect());
        self.s.show_of(&mut f).browse(v, t).iter().for_each(|l| code(l));
        Ok(())
    }

    // ----- settings -----

    fn set(&mut self, rest: &str) -> Result<(), String> {
        let (what, arg) = rest.split_once(char::is_whitespace).unwrap_or((rest, ""));
        let arg = arg.trim();
        let text = || -> Result<String, String> {
            if arg.is_empty() {
                return Err(format!("syntax: :set {what} <string>"));
            }
            Ok(if arg.starts_with('"') { words(arg).concat() } else { arg.to_string() })
        };
        match what {
            "" => {
                let on: Vec<&str> = [(self.multi, "+m"), (self.timing, "+s"), (self.types, "+t")]
                    .iter()
                    .filter(|o| o.0)
                    .map(|o| o.1)
                    .collect();
                say(&format!("options currently set: {}", if on.is_empty() { "none.".into() } else { on.join(" ") }));
                self.show("language")?;
            }
            "args" => {
                self.s.args = words(arg);
                self.s.set_args()?;
            }
            "prog" => {
                self.s.prog = text()?;
                self.s.set_args()?;
            }
            "prompt" => self.prompt = text()?,
            "prompt-cont" => self.more = text()?,
            "editor" => self.editor = text()?,
            "color" | "colour" => match arg {
                "on" | "" => set_colour(true),
                "off" => set_colour(false),
                "auto" => set_colour(wanted(&std::io::stdout())),
                _ => return Err(format!("syntax: :set {what} on|off|auto")),
            },
            _ => {
                for w in rest.split_whitespace() {
                    self.flag(w, true)?;
                }
            }
        }
        Ok(())
    }
    fn unset(&mut self, rest: &str) -> Result<(), String> {
        for w in rest.split_whitespace() {
            match w {
                "prompt" => self.prompt = "shsci> ".into(),
                "color" | "colour" => set_colour(false),
                "prompt-cont" => self.more = "shsci| ".into(),
                "editor" => self.editor = std::env::var("EDITOR").unwrap_or_default(),
                "args" => {
                    self.s.args.clear();
                    self.s.set_args()?;
                }
                "prog" => {
                    self.s.prog = session::INPUT.into();
                    self.s.set_args()?;
                }
                _ => self.flag(w, false)?,
            }
        }
        Ok(())
    }
    fn flag(&mut self, w: &str, on: bool) -> Result<(), String> {
        match w {
            "+m" => self.multi = on,
            "+s" => self.timing = on,
            "+t" => self.types = on,
            _ if w.starts_with("-X") && w.len() > 2 => {
                let x = &w[2..];
                self.s.exts.retain(|e| e != x && Some(&e[..]) != x.strip_prefix("No"));
                if on && !x.starts_with("No") {
                    self.s.exts.push(x.into());
                }
            }
            _ if w.starts_with("-i") && w.len() > 2 => {
                let d = PathBuf::from(&w[2..]);
                self.s.dirs.retain(|e| *e != d);
                if on {
                    self.s.dirs.push(d);
                }
            }
            // Warnings and optimisation flags have no meaning here.
            _ if w.starts_with("-W") || w.starts_with("-w") || w.starts_with("-O") || w.starts_with("-f") => {}
            _ => return Err(format!("unknown option: '{w}'")),
        }
        Ok(())
    }

    fn show(&mut self, rest: &str) -> Result<(), String> {
        match rest {
            "bindings" => {
                let vals = self.s.bindings()?;
                let mut show = self.s.show()?;
                for v in vals {
                    let n = show.name(v);
                    code(&format!("{} :: {}", prefix(&n), show.val_type(v)));
                }
            }
            "imports" => {
                for o in &self.s.open {
                    code(&match o {
                        Open::Import(t) => t.clone(),
                        Open::Inside(m, auto) => format!(":module +*{m}{}", if *auto { " -- added automatically" } else { "" }),
                    });
                }
                if self.s.plain_prelude() {
                    code("import (implicit) Prelude -- implicit");
                }
            }
            "modules" => {
                for i in &self.s.loaded {
                    let m = &self.s.mods[*i];
                    say(&format!("{:<16} ( {}, interpreted )", self.s.names.str(m.name), m.file));
                }
            }
            "targets" => self.s.targets.iter().for_each(|t| say(t)),
            "paths" => {
                let dir = std::env::current_dir().map_err(|e| e.to_string())?;
                say(&format!("current working directory:\n  {}\nmodule import search paths:\n  .", dir.display()));
                self.s.dirs.iter().for_each(|d| say(&format!("  {}", d.display())));
            }
            "language" => {
                say("base language is: GHC2021\nwith the following modifiers:");
                self.s.exts.iter().for_each(|e| say(&format!("  -X{e}")));
            }
            "args" => say(&format!("{:?}", self.s.args)),
            "prog" => say(&format!("{:?}", self.s.prog)),
            "editor" => say(&format!("{:?}", self.editor)),
            _ => {
                return Err("syntax:\n    :show [args | prog | editor | imports | modules | bindings |\n           paths | language | targets]".into())
            }
        }
        Ok(())
    }

    fn edit(&mut self, rest: &str) -> Result<(), String> {
        let last = self.s.loaded.last().map(|i| self.s.mods[*i].file.clone());
        let file = if rest.is_empty() { last.ok_or("No files to edit.")? } else { rest.to_string() };
        if self.editor.is_empty() {
            return Err("editor not set, use :set editor".into());
        }
        let _ = std::io::stdout().flush();
        let quoted = file.replace('\'', "'\\''");
        let r = std::process::Command::new("sh").arg("-c").arg(format!("{} '{quoted}'", self.editor)).status();
        self.input.reset();
        r.map_err(|e| e.to_string())?;
        if !self.s.targets.is_empty() {
            self.load(self.s.targets.clone(), true);
        }
        Ok(())
    }
}

/// Splits at spaces; quoted parts are Haskell strings.
fn words(s: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut it = s.chars().peekable();
    loop {
        while it.next_if(|c| c.is_whitespace()).is_some() {}
        let Some(c) = it.peek() else { return out };
        let mut w = String::new();
        if *c == '"' {
            it.next();
            while let Some(c) = it.next() {
                match c {
                    '"' => break,
                    '\\' => match it.next() {
                        Some('n') => w.push('\n'),
                        Some('t') => w.push('\t'),
                        Some(c) => w.push(c),
                        None => {}
                    },
                    c => w.push(c),
                }
            }
        } else {
            while let Some(c) = it.next_if(|c| !c.is_whitespace()) {
                w.push(c);
            }
        }
        out.push(w);
    }
}

/// With `:set +m`: whether more lines have to follow.
fn unfinished(t: &str) -> bool {
    let last = t.split(|c: char| c.is_whitespace()).next_back().unwrap_or("");
    let count = |a: char, b: char| t.matches(a).count() > t.matches(b).count();
    matches!(last, "do" | "of" | "where" | "let" | "=" | "->" | "then" | "else" | "if")
        || count('(', ')')
        || count('[', ']')
        || count('{', '}')
        || t.trim_start().starts_with("let ") && !t.contains(" in ")
}

/// A type with its synonyms replaced.
fn expand_synonyms(show: &Show, t: front::hir::TId) -> String {
    fn go(show: &Show, t: front::hir::TId, env: &[(syntax::intern::Sym, String)], prec: u32) -> String {
        let h = &show.f.out.hir;
        let par = |s: String, yes: bool| if yes { format!("({s})") } else { s };
        match h.tys[t.0 as usize] {
            HTy::Var(v) => env.iter().find(|e| e.0 == v).map_or(show.ty(t, prec), |e| e.1.clone()),
            HTy::Con(c) if h.tycon(c).synonym.is_some() && h.tycon(c).vars.is_empty() => {
                go(show, h.tycon(c).synonym.unwrap(), &[], prec)
            }
            HTy::App(f, l) => {
                let args: Vec<_> = h.list(l).collect();
                if let HTy::Con(c) = h.tys[f.0 as usize] {
                    let c = h.tycon(c);
                    if let Some(b) = c.synonym.filter(|_| c.vars.len() == args.len()) {
                        let env: Vec<_> = c.vars.iter().zip(&args).map(|(v, a)| (*v, go(show, *a, env, 2))).collect();
                        return go(show, b, &env, prec);
                    }
                }
                let name = show.ty(f, 1);
                if name == "[]" && args.len() == 1 {
                    return format!("[{}]", go(show, args[0], env, 0));
                }
                if name.starts_with("(,") && name.len() == args.len() + 1 {
                    let v: Vec<String> = args.iter().map(|a| go(show, *a, env, 0)).collect();
                    return format!("({})", v.join(", "));
                }
                let v: Vec<String> = args.iter().map(|a| go(show, *a, env, 2)).collect();
                par(format!("{} {}", go(show, f, env, 1), v.join(" ")), prec > 1)
            }
            HTy::Fun(a, b) => par(format!("{} -> {}", go(show, a, env, 1), go(show, b, env, 0)), prec > 0),
            _ => show.ty(t, prec),
        }
    }
    go(show, t, &[], 0)
}

const KEYWORDS: &[&str] = &[
    "case", "class", "data", "deriving", "do", "else", "if", "import", "in", "infix", "infixl", "infixr", "instance",
    "let", "module", "newtype", "of", "then", "type", "where", "qualified", "hiding",
];

/// What may complete the last word of `text`, and where that word starts.
fn complete(s: &mut Session, lib: &PathBuf, text: &str) -> (usize, Vec<String>) {
    let first = text.trim_start();
    let begin = |f: &dyn Fn(char) -> bool| text.rfind(|c: char| !f(c)).map_or(0, |i| i + text[i..].chars().next().unwrap().len_utf8());
    if first.starts_with(':') && !first.contains(char::is_whitespace) {
        let at = text.len() - first.len();
        let v = COMMANDS.iter().filter(|c| c.len() > 1).map(|c| format!(":{c}")).filter(|c| c.starts_with(first));
        return (at, v.collect());
    }
    let command = first.strip_prefix(':').and_then(|f| f.split_whitespace().next()).unwrap_or("");
    let full = COMMANDS.iter().find(|c| !command.is_empty() && c.starts_with(command)).copied().unwrap_or("");
    let quoted = text.matches('"').count() % 2 == 1;
    let files = |from: usize| {
        let word = &text[from..];
        let (dir, _) = word.rsplit_once('/').map_or(("", word), |(d, n)| (&word[..d.len() + 1], n));
        let list = std::fs::read_dir(if dir.is_empty() { "." } else { dir });
        let mut v = Vec::new();
        for e in list.into_iter().flatten().flatten() {
            let name = format!("{dir}{}", e.file_name().to_string_lossy());
            if name.starts_with(word) && (!e.file_name().to_string_lossy().starts_with('.') || word.ends_with('.')) {
                v.push(if e.path().is_dir() { name + "/" } else { name });
            }
        }
        v
    };
    if quoted {
        let at = text.rfind('"').unwrap() + 1;
        return (at, files(at));
    }
    let at = begin(&|c| c.is_alphanumeric() || matches!(c, '_' | '\'' | '.'));
    let word = &text[at..];
    let is_import = first.starts_with("import ") && !first.contains('(');
    if is_import || matches!(full, "module" | "browse" | "load" | "add") {
        let mut v = modules(s, lib);
        v.retain(|m| m.starts_with(word));
        if full == "load" || full == "add" {
            let at = begin(&|c| !c.is_whitespace());
            v.retain(|_| at == text.len() - word.len());
            v.extend(files(at).into_iter().filter(|f| f.ends_with('/') || f.ends_with(".hs") || f.ends_with(".lhs")));
            return (at, v);
        }
        return (at, v);
    }
    if matches!(full, "cd" | "edit" | "script") {
        let at = begin(&|c| !c.is_whitespace());
        return (at, files(at));
    }
    if full == "set" || full == "unset" {
        let at = begin(&|c| !c.is_whitespace());
        let v = ["args", "prog", "prompt", "prompt-cont", "editor", "color", "+m", "+s", "+t", "-X", "-i"];
        return (at, v.iter().filter(|o| o.starts_with(&text[at..])).map(|o| o.to_string()).collect());
    }
    if full == "show" {
        let v = ["bindings", "imports", "modules", "paths", "targets", "language", "args", "prog", "editor"];
        return (at, v.iter().filter(|o| o.starts_with(word)).map(|o| o.to_string()).collect());
    }
    if word.is_empty() {
        return (at, vec![]);
    }
    let mut v = s.visible();
    v.extend(KEYWORDS.iter().map(|k| k.to_string()));
    if word.contains('.') || word.starts_with(char::is_uppercase) {
        v.extend(modules(s, lib));
    }
    v.retain(|n| n.starts_with(word));
    (at, v)
}

/// All modules that can be imported.
fn modules(s: &Session, lib: &PathBuf) -> Vec<String> {
    fn walk(dir: &std::path::Path, name: &str, out: &mut Vec<String>, depth: u32) {
        for e in std::fs::read_dir(dir).into_iter().flatten().flatten() {
            let file = e.file_name().to_string_lossy().into_owned();
            if !file.starts_with(|c: char| c.is_uppercase()) {
                continue;
            }
            if e.path().is_dir() && depth < 6 {
                walk(&e.path(), &format!("{name}{file}."), out, depth + 1);
            } else if let Some(m) = file.strip_suffix(".hs").or(file.strip_suffix(".lhs")) {
                out.push(format!("{name}{m}"));
            }
        }
    }
    let mut out = Vec::new();
    let here = PathBuf::from(".");
    for d in s.dirs.iter().chain([&here, lib]) {
        walk(d, "", &mut out, 0);
    }
    out.retain(|m| !m.starts_with("Shsc."));
    out.extend(s.units[0].deps.iter().flat_map(|d| s.units[*d as usize].exposed.iter().flatten().cloned()));
    out
}
