//! Reading lines: a small line editor on a terminal, plain lines otherwise.
//! Input is taken byte by byte so that what follows a line stays available to
//! the program that it runs.
use std::io::{IsTerminal, Read, Write};
use std::os::fd::AsRawFd;
use std::path::PathBuf;
use syntax::colour::{self, paint_with, Style};

/// `struct termios`, of which only a few fields matter; big enough for both
/// Linux and macOS.
#[repr(C, align(8))]
#[derive(Clone, Copy)]
struct Termios([u8; 128]);
extern "C" {
    fn tcgetattr(fd: i32, t: *mut Termios) -> i32;
    fn tcsetattr(fd: i32, when: i32, t: *const Termios) -> i32;
    fn cfmakeraw(t: *mut Termios);
    fn ioctl(fd: i32, what: u64, ...) -> i32;
}
const TCSADRAIN: i32 = 1;
#[cfg(target_os = "linux")]
const TIOCGWINSZ: u64 = 0x5413;
#[cfg(not(target_os = "linux"))]
const TIOCGWINSZ: u64 = 0x4008_7468;

pub enum Line {
    Text(String),
    /// Ctrl-C.
    Cancelled,
    End,
}

/// Offers completions for the text before the cursor: where the completed
/// word starts, and what may stand there.
pub type Complete<'a> = &'a mut dyn FnMut(&str) -> (usize, Vec<String>);

pub struct Input {
    /// The terminal as we found it.
    cooked: Option<Termios>,
    history: Vec<String>,
    file: Option<PathBuf>,
    pub colour: bool,
}

const HISTORY: usize = 2000;

fn byte() -> Option<u8> {
    let mut b = [0];
    loop {
        // `Stdin` would read ahead, so go through the descriptor.
        let mut f = std::mem::ManuallyDrop::new(unsafe { <std::fs::File as std::os::fd::FromRawFd>::from_raw_fd(0) });
        match f.read(&mut b) {
            Ok(0) => return None,
            Ok(_) => return Some(b[0]),
            Err(e) if e.kind() == std::io::ErrorKind::Interrupted => {}
            Err(_) => return None,
        }
    }
}
fn out(s: &str) {
    let mut o = std::io::stdout().lock();
    let _ = o.write_all(s.as_bytes());
    let _ = o.flush();
}

/// Cells that a character takes: none for combining marks, two for wide ones.
fn width(c: char) -> usize {
    match c as u32 {
        0x300..=0x36f | 0x200b..=0x200f | 0x20d0..=0x20ff | 0xfe00..=0xfe0f => 0,
        0x1100..=0x115f | 0x2e80..=0xa4cf | 0xac00..=0xd7a3 | 0xf900..=0xfaff | 0xfe30..=0xfe6f
        | 0xff00..=0xff60 | 0xffe0..=0xffe6 | 0x1f300..=0x1f64f | 0x1f900..=0x1f9ff | 0x20000..=0x3fffd => 2,
        _ => 1,
    }
}
/// Width of a prompt, without its colour codes.
fn plain_width(s: &str) -> usize {
    let mut n = 0;
    let mut it = s.chars();
    while let Some(c) = it.next() {
        match c {
            '\x1b' => while it.next().is_some_and(|c| !c.is_ascii_alphabetic()) {},
            '\x01' | '\x02' => {}
            c => n += width(c),
        }
    }
    n
}

impl Input {
    pub fn new(file: Option<PathBuf>) -> Input {
        let mut t = Termios([0; 128]);
        let tty = std::io::stdin().is_terminal() && std::io::stdout().is_terminal();
        let tty = tty && std::env::var("TERM").map_or(true, |t| t != "dumb");
        let cooked = (tty && unsafe { tcgetattr(0, &mut t) } == 0).then_some(t);
        let text = file.as_ref().filter(|_| cooked.is_some()).and_then(|f| std::fs::read_to_string(f).ok());
        let history = text.map_or(Vec::new(), |t| t.lines().map(String::from).collect());
        Input { cooked, history, file, colour: false }
    }
    /// Undoes what a program did to the terminal.
    pub fn reset(&self) {
        if let Some(t) = &self.cooked {
            unsafe { tcsetattr(0, TCSADRAIN, t) };
        }
    }

    pub fn save(&self) {
        if let (Some(f), true) = (&self.file, self.cooked.is_some()) {
            let from = self.history.len().saturating_sub(HISTORY);
            let text: String = self.history[from..].iter().map(|l| format!("{l}\n")).collect();
            if let Some(d) = f.parent() {
                let _ = std::fs::create_dir_all(d);
            }
            let _ = std::fs::write(f, text);
        }
    }

    pub fn line(&mut self, prompt: &str, complete: Complete) -> Line {
        out(prompt);
        let Some(cooked) = self.cooked else {
            let mut v = Vec::new();
            loop {
                match byte() {
                    Some(b'\n') => break,
                    Some(b) => v.push(b),
                    None if v.is_empty() => return Line::End,
                    None => break,
                }
            }
            if v.last() == Some(&b'\r') {
                v.pop();
            }
            return Line::Text(String::from_utf8_lossy(&v).into_owned());
        };
        let mut raw = cooked;
        unsafe {
            cfmakeraw(&mut raw);
            // Keep output as it was: other threads may still print.
            raw.0[4..8].copy_from_slice(&cooked.0[4..8]);
            #[cfg(target_os = "macos")]
            raw.0[8..16].copy_from_slice(&cooked.0[8..16]);
            tcsetattr(0, TCSADRAIN, &raw);
        }
        let mut e = Editor {
            prompt: prompt.rsplit('\n').next().unwrap().to_string(),
            text: Vec::new(),
            at: 0,
            row: 0,
            history: &self.history,
            pos: self.history.len(),
            saved: Vec::new(),
            killed: Vec::new(),
            colour: self.colour,
        };
        let r = e.run(complete);
        self.reset();
        if let Line::Text(t) = &r {
            if !t.trim().is_empty() && self.history.last() != Some(t) {
                self.history.push(t.clone());
            }
        }
        r
    }
}

enum Key {
    Char(char),
    Ctrl(u8),
    Alt(char),
    Left,
    Right,
    Up,
    Down,
    Home,
    End,
    Delete,
    WordLeft,
    WordRight,
    Paste(String),
    Other,
}

fn key() -> Option<Key> {
    let b = byte()?;
    Some(match b {
        0x1b => escape()?,
        0..=0x1f | 0x7f => Key::Ctrl(b),
        0..=0x7e => Key::Char(b as char),
        _ => Key::Char(rest_of_char(b)?),
    })
}
fn rest_of_char(b: u8) -> Option<char> {
    let n = if b >= 0xf0 { 3 } else if b >= 0xe0 { 2 } else { 1 };
    let mut v = vec![b];
    for _ in 0..n {
        v.push(byte()?);
    }
    Some(std::str::from_utf8(&v).ok().and_then(|s| s.chars().next()).unwrap_or('\u{fffd}'))
}
fn escape() -> Option<Key> {
    let b = byte()?;
    if b != b'[' && b != b'O' {
        return Some(if b >= 0x80 { Key::Other } else { Key::Alt(b as char) });
    }
    let mut args = String::new();
    let end = loop {
        match byte()? {
            c @ (b'0'..=b'9' | b';' | b'?') => args.push(c as char),
            c => break c,
        }
    };
    let word = args.contains(";5") || args.contains(";3") || args == "5";
    Some(match (end, &args[..]) {
        (b'A', _) => Key::Up,
        (b'B', _) => Key::Down,
        (b'C', _) if word => Key::WordRight,
        (b'D', _) if word => Key::WordLeft,
        (b'C', _) => Key::Right,
        (b'D', _) => Key::Left,
        (b'H', _) | (b'~', "1" | "7") => Key::Home,
        (b'F', _) | (b'~', "4" | "8") => Key::End,
        (b'~', "3") => Key::Delete,
        (b'~', "200") => {
            let mut v = Vec::new();
            while !v.ends_with(b"\x1b[201~") {
                v.push(byte()?);
            }
            v.truncate(v.len() - 6);
            Key::Paste(String::from_utf8_lossy(&v).replace("\r\n", "\n").replace('\r', "\n"))
        }
        _ => Key::Other,
    })
}

struct Editor<'a> {
    prompt: String,
    text: Vec<char>,
    at: usize,
    /// Screen row of the cursor, counted from the prompt.
    row: usize,
    history: &'a [String],
    pos: usize,
    /// What was typed before going up into the history.
    saved: Vec<char>,
    killed: Vec<char>,
    colour: bool,
}

/// Colours for a line of input, which may be a command.
fn input_styles(t: &[char]) -> Vec<Style> {
    let start = t.iter().position(|c| !c.is_whitespace()).unwrap_or(0);
    if t.get(start) != Some(&':') || matches!(t.get(start + 1), Some('{' | '}')) {
        return colour::code(t);
    }
    let end = t[start..].iter().position(|c| c.is_whitespace()).map_or(t.len(), |n| start + n);
    let name: String = t[start..end].iter().collect();
    let mut v = vec![Style::Keyword; end];
    // Only some commands take Haskell.
    if [":t", ":i", ":k", ":m", ":b", ":r"].iter().any(|c| name.starts_with(c)) {
        v.extend(colour::code(&t[end..]));
    } else {
        v.resize(t.len(), Style::Plain);
    }
    v
}

fn word(c: char) -> bool {
    c.is_alphanumeric() || c == '_' || c == '\''
}

impl Editor<'_> {
    fn columns() -> usize {
        let mut w = [0u16; 4];
        let ok = unsafe { ioctl(1, TIOCGWINSZ, w.as_mut_ptr()) } == 0;
        if ok && w[1] > 0 { w[1] as usize } else { 80 }
    }
    fn draw(&mut self) {
        let cols = Self::columns();
        let place = |n: usize| {
            let (mut r, mut c) = (0, plain_width(&self.prompt));
            r += c / cols;
            c %= cols;
            for ch in &self.text[..n] {
                let w = width(*ch);
                if c + w > cols {
                    r += 1;
                    c = 0;
                }
                c += w;
            }
            if c >= cols { (r + 1, 0) } else { (r, c) }
        };
        let (end, _) = place(self.text.len());
        let (row, col) = place(self.at);
        let mut s = String::from("\r");
        if self.row > 0 {
            s += &format!("\x1b[{}A", self.row);
        }
        s += "\x1b[J";
        s += &self.prompt;
        if self.colour && !self.prompt.starts_with('(') {
            s += &paint_with(&self.text, &input_styles(&self.text));
        } else {
            s.extend(&self.text);
        }
        if place(self.text.len()).1 == 0 && !self.text.is_empty() {
            // The terminal wraps only when more follows.
            s += "\r\n";
        }
        if end > row {
            s += &format!("\x1b[{}A", end - row);
        }
        s += "\r";
        if col > 0 {
            s += &format!("\x1b[{col}C");
        }
        self.row = row;
        out(&s);
    }
    fn insert(&mut self, s: &str) {
        for c in s.chars() {
            self.text.insert(self.at, c);
            self.at += 1;
        }
    }
    fn left(&self) -> usize {
        let mut i = self.at;
        while i > 0 && !word(self.text[i - 1]) {
            i -= 1;
        }
        while i > 0 && word(self.text[i - 1]) {
            i -= 1;
        }
        i
    }
    fn right(&self) -> usize {
        let mut i = self.at;
        while i < self.text.len() && !word(self.text[i]) {
            i += 1;
        }
        while i < self.text.len() && word(self.text[i]) {
            i += 1;
        }
        i
    }
    fn cut(&mut self, from: usize, to: usize) {
        self.killed = self.text.drain(from..to).collect();
        self.at = from;
    }
    fn go(&mut self, to: usize) {
        if self.pos == self.history.len() {
            self.saved = std::mem::take(&mut self.text);
        }
        self.pos = to;
        self.text = match self.history.get(to) {
            Some(l) => l.chars().collect(),
            None => std::mem::take(&mut self.saved),
        };
        self.at = self.text.len();
    }

    fn finish(&mut self, r: Line) -> Line {
        self.at = self.text.len();
        self.draw();
        out("\r\n");
        r
    }

    fn run(&mut self, complete: Complete) -> Line {
        out("\x1b[?2004h");
        let r = self.keys(complete);
        out("\x1b[?2004l");
        r
    }
    fn keys(&mut self, complete: Complete) -> Line {
        let mut tabs = 0;
        loop {
            let Some(k) = key() else { return self.finish(Line::End) };
            tabs = if matches!(k, Key::Ctrl(9)) { tabs + 1 } else { 0 };
            match k {
                Key::Char(c) => {
                    self.text.insert(self.at, c);
                    self.at += 1;
                    if !self.colour && self.at == self.text.len() && self.row == 0 && plain_width(&self.prompt) + self.at < 60 && c.is_ascii() {
                        out(c.encode_utf8(&mut [0; 4]));
                        continue;
                    }
                }
                // Pasted lines are typed one after the other.
                Key::Paste(s) => self.insert(s.trim_end_matches('\n')),
                Key::Ctrl(13 | 10) => {
                    let t = self.text.iter().collect();
                    return self.finish(Line::Text(t));
                }
                Key::Ctrl(3) => {
                    self.finish(Line::Cancelled);
                    return Line::Cancelled;
                }
                Key::Ctrl(4) if self.text.is_empty() => return self.finish(Line::End),
                Key::Ctrl(4) | Key::Delete if self.at < self.text.len() => drop(self.text.remove(self.at)),
                Key::Ctrl(8 | 0x7f) if self.at > 0 => {
                    self.at -= 1;
                    self.text.remove(self.at);
                }
                Key::Ctrl(9) => self.complete(complete, tabs > 1),
                Key::Ctrl(1) | Key::Home => self.at = 0,
                Key::Ctrl(5) | Key::End => self.at = self.text.len(),
                Key::Ctrl(2) | Key::Left => self.at = self.at.saturating_sub(1),
                Key::Ctrl(6) | Key::Right => self.at = (self.at + 1).min(self.text.len()),
                Key::WordLeft | Key::Alt('b') => self.at = self.left(),
                Key::WordRight | Key::Alt('f') => self.at = self.right(),
                Key::Ctrl(16) | Key::Up if self.pos > 0 => self.go(self.pos - 1),
                Key::Ctrl(14) | Key::Down if self.pos < self.history.len() => self.go(self.pos + 1),
                Key::Ctrl(11) => self.cut(self.at, self.text.len()),
                Key::Ctrl(21) => self.cut(0, self.at),
                Key::Ctrl(23) => {
                    let mut i = self.at;
                    while i > 0 && self.text[i - 1].is_whitespace() {
                        i -= 1;
                    }
                    while i > 0 && !self.text[i - 1].is_whitespace() {
                        i -= 1;
                    }
                    self.cut(i, self.at);
                }
                Key::Alt('\x7f') => self.cut(self.left(), self.at),
                Key::Alt('d') => self.cut(self.at, self.right()),
                Key::Ctrl(25) => self.insert(&self.killed.iter().collect::<String>()),
                Key::Ctrl(20) if self.at > 0 && self.text.len() > 1 => {
                    self.at = self.at.min(self.text.len() - 1);
                    self.text.swap(self.at - 1, self.at);
                    self.at += 1;
                }
                Key::Ctrl(12) => {
                    out("\x1b[H\x1b[2J");
                    self.row = 0;
                }
                Key::Ctrl(18) => {
                    if let Some(r) = self.search() {
                        return r;
                    }
                }
                _ => continue,
            }
            self.draw();
        }
    }

    /// Ctrl-R: looks backwards in the history while a pattern is typed.
    fn search(&mut self) -> Option<Line> {
        let mut pat = String::new();
        let mut at = self.history.len();
        let prompt = self.prompt.clone();
        let done = loop {
            self.prompt = format!("(reverse-i-search)`{pat}': ");
            self.draw();
            let find = |h: &[String], to: usize| h[..to].iter().rposition(|l| l.contains(&pat));
            let mut from = at;
            match key() {
                Some(Key::Char(c)) => {
                    pat.push(c);
                    from = (at + 1).min(self.history.len());
                    if let Some(i) = self.history[..from].iter().rposition(|l| l.contains(&pat)) {
                        at = i;
                    } else {
                        continue;
                    }
                }
                Some(Key::Ctrl(8 | 0x7f)) => {
                    pat.pop();
                    continue;
                }
                Some(Key::Ctrl(18)) => match find(self.history, from) {
                    Some(i) => at = i,
                    None => continue,
                },
                Some(Key::Ctrl(13 | 10)) => break true,
                Some(Key::Ctrl(3 | 7)) => {
                    self.text.clear();
                    self.at = 0;
                    break false;
                }
                _ => break false,
            }
            self.text = self.history[at].chars().collect();
            self.at = self.text.len();
            self.pos = at;
        };
        self.prompt = prompt;
        if !done {
            return None;
        }
        let t = self.text.iter().collect();
        Some(self.finish(Line::Text(t)))
    }

    fn complete(&mut self, complete: Complete, list: bool) {
        let before: String = self.text[..self.at].iter().collect();
        let (from, mut found) = complete(&before);
        found.sort();
        found.dedup();
        let typed: String = before[from..].into();
        let Some(first) = found.first() else { return };
        let mut common: Vec<char> = first.chars().collect();
        for f in &found {
            let n = common.iter().zip(f.chars()).take_while(|(a, b)| **a == *b).count();
            common.truncate(n);
        }
        let n = typed.chars().count();
        if common.len() > n || found.len() == 1 {
            let s: String = common[n.min(common.len())..].iter().collect();
            self.insert(&s);
            if found.len() == 1 && !found[0].ends_with('/') {
                self.insert(" ");
            }
        } else if list {
            let cols = Self::columns();
            let w = found.iter().map(|f| f.chars().count()).max().unwrap() + 2;
            let per = (cols / w).max(1);
            let rows = found.len().div_ceil(per);
            let mut s = String::from("\r\n");
            for r in 0..rows {
                let row: String = found.iter().skip(r).step_by(rows).map(|f| format!("{f:<w$}")).collect();
                s += row.trim_end();
                s += "\r\n";
            }
            out(&s);
            self.row = 0;
        }
    }
}

impl Drop for Input {
    fn drop(&mut self) {
        let _ = std::io::stdin().as_raw_fd();
        self.reset();
    }
}
