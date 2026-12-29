//! Documentation in comments: `-- |` before a definition and `-- ^` after it.
//!
//! The compiler never comes here. The lexer skips comments, and when somebody asks for
//! documentation this reads the source text once more and looks between the tokens.
//! `Docs` finds the comment of a name, `Doc` understands Haddock's markup in it.
use crate::ast::*;
use crate::intern::{FxMap, Interner, Sym};
use crate::lexer::{lex_with, Reserved, Tok};
use crate::parser::parse_recover;
use crate::span::Span;

/// The comments of a module, without the dashes.
#[derive(Default)]
pub struct Docs {
    pub module: String,
    vals: FxMap<String, String>,
    types: FxMap<String, String>,
}

/// Comments that belong together.
struct Note {
    /// `|`, `^`, or a space for a comment that is not documentation.
    kind: char,
    text: String,
    /// Nothing but white space of a single line break after it.
    close: bool,
}

struct Reader<'a> {
    src: &'a str,
    ast: &'a Ast,
    names: &'a Interner,
    toks: Vec<(Tok, Span)>,
    /// The comments before each token.
    gaps: Vec<Vec<Note>>,
    out: Docs,
}

impl Docs {
    pub fn read(src: &str) -> Docs {
        let mut names = Interner::new();
        let reserved = Reserved::new(&mut names);
        // On without a pragma in some packages. It only makes more names readable.
        let mut lexed = lex_with(src, &mut names, &reserved, &["MagicHash".into()]);
        let (ast, _) = parse_recover(&mut lexed, &mut names);
        let toks: Vec<(Tok, Span)> = lexed.toks.iter().map(|t| (t.kind, t.span)).collect();
        let mut at = 0;
        let gaps = toks.iter().map(|(_, s)| {
            let g = notes(src, at, s.lo as usize);
            at = s.hi as usize;
            g
        });
        let gaps = gaps.collect();
        let mut r = Reader { src, ast: &ast, names: &names, toks, gaps, out: Docs::default() };
        if r.toks[0].0 == Tok::Module {
            r.out.module = without_fields(&r.before(0).unwrap_or_default());
        }
        r.decls(&ast.decls);
        r.out
    }
    /// The comment of a function, method, constructor or field.
    pub fn val(&self, name: &str) -> Option<&str> {
        self.vals.get(name).map(|s| &s[..])
    }
    /// The comment of a type or class.
    pub fn ty(&self, name: &str) -> Option<&str> {
        self.types.get(name).map(|s| &s[..])
    }
    /// All comments with the names they are about.
    pub fn all(&self) -> Vec<(&str, &str)> {
        let mut l: Vec<(&str, &str)> = self.vals.iter().chain(&self.types).map(|(n, t)| (&n[..], &t[..])).collect();
        l.sort();
        l
    }
}

impl Reader<'_> {
    fn tok(&self, at: u32) -> usize {
        self.toks.partition_point(|t| t.1.lo < at)
    }
    /// The comment before a token.
    fn before(&self, t: usize) -> Option<String> {
        let g = self.gaps.get(t)?;
        let plain = || g.last().filter(|n| n.kind == ' ' && n.close && self.starts_line(t));
        g.iter().rev().find(|n| n.kind == '|').or_else(plain).map(|n| n.text.clone())
    }
    fn starts_line(&self, t: usize) -> bool {
        let lo = self.toks[t].1.lo as usize;
        self.src[..lo].rsplit('\n').next().is_some_and(|l| l.trim().is_empty())
    }
    /// The `-- ^` before a token, so after the one in front of it.
    fn after(&self, t: usize) -> Option<&str> {
        self.gaps.get(t)?.iter().find(|n| n.kind == '^').map(|n| &n.text[..])
    }
    /// The `-- ^` in and right behind the tokens `lo..hi`.
    fn inside(&self, lo: usize, hi: usize) -> Option<String> {
        let l: Vec<&str> = (lo + 1..=hi).filter_map(|t| self.after(t)).collect();
        (!l.is_empty()).then(|| l.join("\n\n"))
    }
    fn add(&mut self, ty: bool, name: Sym, doc: Option<String>) {
        let Some(doc) = doc.filter(|d| !d.trim_matches(['-', '=', ' ', '\n']).is_empty()) else { return };
        let to = if ty { &mut self.out.types } else { &mut self.out.vals };
        to.entry(self.names.str(name).to_string()).or_insert(doc);
    }

    fn decls(&mut self, l: &[DeclId]) {
        let ast = self.ast;
        for d in l {
            let s = ast.decl_span(*d);
            let (lo, hi) = (self.tok(s.lo), self.tok(s.hi));
            let doc = self.before(lo);
            match ast[*d] {
                Decl::Sig(l, _) | Decl::PatSig(l, _) => {
                    let doc = self.signature(doc, lo, hi);
                    ast.list(l).for_each(|n| self.add(false, n, doc.clone()));
                }
                Decl::Clause(n, ..) => self.add(false, n, doc),
                Decl::PatBind(p, _) => {
                    if let Pat::Var(n) | Pat::As(n, _) = ast[p] {
                        self.add(false, n, doc);
                    }
                }
                Decl::Foreign(n, ..) => self.add(false, n, doc.or_else(|| self.inside(lo, hi))),
                Decl::PatSyn(p) => self.add(false, ast.patsyn[p as usize].name, doc),
                Decl::TypeSyn(n, ..) => self.add(true, n, doc.or_else(|| self.inside(lo, hi))),
                Decl::Family(f) => self.add(true, ast.family[f as usize].name, doc.or_else(|| self.inside(lo, hi))),
                Decl::Class(c) => {
                    let c = ast.class[c as usize];
                    self.add(true, c.name, doc);
                    let l: Vec<DeclId> = ast.list(c.decls).collect();
                    self.decls(&l);
                }
                Decl::Data(i) | Decl::DataInst(i) => {
                    let x = ast.data[i as usize];
                    if matches!(ast[*d], Decl::Data(_)) {
                        self.add(true, x.name, doc);
                    }
                    ast.list(x.cons).for_each(|c| self.con(c));
                }
                _ => {}
            }
        }
    }

    /// Comments on arguments become a list after the main one.
    fn signature(&self, doc: Option<String>, lo: usize, hi: usize) -> Option<String> {
        let mut args: Vec<(String, String)> = Vec::new();
        let mut start = lo;
        let mut depth = 0;
        for t in lo..hi {
            match self.toks[t].0 {
                Tok::LParen | Tok::LBracket => depth += 1,
                Tok::RParen | Tok::RBracket => depth -= 1,
                Tok::DColon | Tok::RArrow | Tok::DArrow if depth == 0 => start = t + 1,
                _ => {}
            }
            if let Some(a) = self.after(t + 1).filter(|_| start <= t) {
                let ty = &self.src[self.toks[start].1.lo as usize..self.toks[t].1.hi as usize];
                args.push((ty.split_whitespace().collect::<Vec<_>>().join(" "), a.split('\n').map(str::trim).collect::<Vec<_>>().join(" ")));
            }
        }
        match (doc, &args[..]) {
            (doc, []) => doc,
            // `f :: Int -> Int -- ^ What f does`
            (None, [(_, a)]) if self.after(hi).is_some() => Some(a.clone()),
            (doc, l) => {
                let l: Vec<String> = l.iter().map(|(t, a)| format!("* @{t}@: {a}")).collect();
                Some(doc.map_or(String::new(), |d| d + "\n\n") + &l.join("\n"))
            }
        }
    }

    fn con(&mut self, c: ConId) {
        let x = self.ast[c];
        let s = self.ast.con_span(c);
        let (lo, hi) = (self.tok(s.lo), self.tok(s.hi));
        // Some write the comment before the `|`.
        let above = |r: &Self, t: usize| {
            let sep = t > 0 && matches!(r.toks[t - 1].0, Tok::Bar | Tok::Comma);
            r.before(t).or_else(|| r.before(t - 1).filter(|_| sep && r.gaps[t - 1].iter().any(|n| n.kind == '|')))
        };
        let brace = (lo..hi).find(|t| self.toks[*t].0 == Tok::LBrace);
        let doc = above(self, lo).or_else(|| match brace {
            Some(_) => self.after(hi).map(String::from),
            None => self.inside(lo, hi),
        });
        self.add(false, x.name, doc);
        let Some(brace) = brace.filter(|_| !x.labels.is_empty()) else { return };
        // The fields: names, `::` and a type, up to a comma outside of brackets.
        let mut t = brace + 1;
        while t < hi && self.toks[t].0 != Tok::RBrace {
            let start = t;
            let mut depth = 0;
            let mut typed = false;
            while t < hi {
                match self.toks[t].0 {
                    Tok::LParen | Tok::LBracket => depth += 1,
                    Tok::RParen | Tok::RBracket => depth -= 1,
                    Tok::DColon if depth == 0 => typed = true,
                    Tok::Comma if depth == 0 && typed => break,
                    Tok::RBrace => break,
                    _ => {}
                }
                t += 1;
            }
            let comma = self.toks[t].0 == Tok::Comma;
            let doc = above(self, start).or_else(|| self.inside(start, t));
            let doc = doc.or_else(|| self.after(t + 1).filter(|_| comma).map(String::from));
            let end = (start..t).find(|k| self.toks[*k].0 == Tok::DColon).unwrap_or(t);
            for k in start..end {
                let text = &self.src[self.toks[k].1.lo as usize..self.toks[k].1.hi as usize];
                let label = self.ast.list(x.labels).find(|l| self.names.str(*l) == text);
                if let Some(l) = label {
                    self.add(false, l, doc.clone());
                }
            }
            t += 1;
        }
    }
}

/// The comments in `src[lo..hi]`, which holds nothing else.
fn notes(src: &str, lo: usize, hi: usize) -> Vec<Note> {
    let mut out: Vec<Note> = Vec::new();
    let text = &src[lo..hi];
    let mut at = 0;
    // Can the next line go on with the last comment?
    let mut open = false;
    while at < text.len() {
        let rest = &text[at..];
        if rest.starts_with("--") {
            let line = rest.lines().next().unwrap_or("");
            let body = line.trim_start_matches('-');
            let kind = kind(body);
            // A line of dashes is a border, not text.
            let body = if body.trim().is_empty() && line.trim_end().len() > 2 { "" } else { body };
            if kind == ' ' && open {
                let n = out.last_mut().unwrap();
                n.text.push('\n');
                n.text += body.trim_end();
            } else {
                out.push(Note { kind, text: marked(body, kind), close: true });
            }
            open = true;
            at += line.len();
            // Past the line break, so that only empty lines close it.
            at += text[at..].starts_with('\n') as usize;
            continue;
        }
        if rest.starts_with("{-") {
            let mut depth = 0;
            let mut n = 0;
            let b = rest.as_bytes();
            while n < b.len() {
                match &b[n..b.len().min(n + 2)] {
                    b"{-" => (depth, n) = (depth + 1, n + 2),
                    b"-}" => (depth, n) = (depth - 1, n + 2),
                    _ => n += 1,
                }
                if depth == 0 {
                    break;
                }
            }
            if !rest.starts_with("{-#") {
                let body = rest[2..n].trim_end_matches("-}").trim_end();
                let kind = kind(body);
                out.push(Note { kind, text: marked(body, kind), close: true });
            }
            open = false;
            at += n;
            at += text[at..].starts_with('\n') as usize;
            continue;
        }
        let c = rest.chars().next().unwrap();
        if c == '\n' {
            open = false;
            out.iter_mut().for_each(|n| n.close = false);
        }
        at += c.len_utf8();
    }
    out.iter_mut().for_each(|n| n.text = level(&n.text));
    out
}
fn kind(body: &str) -> char {
    match body.trim_start().chars().next() {
        Some(c @ ('|' | '^')) => c,
        // Headings in export lists, and named pieces.
        Some('*' | '$') if body.starts_with(' ') => '*',
        _ => ' ',
    }
}
fn marked(body: &str, kind: char) -> String {
    let s = body.trim_end();
    if kind == ' ' { s.into() } else { s.trim_start()[1..].into() }
}
/// Takes away the indentation that all lines after the first have.
fn level(s: &str) -> String {
    let lead = |l: &str| l.len() - l.trim_start_matches(' ').len();
    let cut = s.lines().skip(1).filter(|l| !l.trim().is_empty()).map(lead).min().unwrap_or(0);
    let mut out: Vec<&str> = s.lines().enumerate().map(|(i, l)| if i == 0 { l.trim() } else { l.get(cut..).unwrap_or("").trim_end() }).collect();
    while out.first().is_some_and(|l| l.is_empty()) {
        out.remove(0);
    }
    out.join("\n").trim_end().into()
}
/// Without the `Maintainer : ...` lines that begin the comment of many modules.
fn without_fields(s: &str) -> String {
    let field = |l: &str| {
        let Some((k, _)) = l.split_once(':') else { return false };
        matches!(k.trim(), "Module" | "Description" | "Copyright" | "License" | "Licence" | "SPDX-License-Identifier" | "Maintainer" | "Stability" | "Portability")
    };
    let mut rest = s;
    let mut any = false;
    while let Some(l) = rest.lines().next() {
        let more = any && (l.trim().is_empty() || l.starts_with(' '));
        if !field(l) && !more {
            break;
        }
        any = true;
        rest = rest[l.len()..].strip_prefix('\n').unwrap_or("");
    }
    rest.trim().into()
}

// ----- markup -----

#[derive(Debug, PartialEq)]
pub enum Block {
    Text(String),
    Head(String),
    /// Mark, text and depth of an entry in a list.
    Item(String, String, usize),
    Code(Vec<String>),
    /// What to type at the prompt, and what that answers.
    Examples(Vec<(String, Vec<String>)>),
}

/// A comment, taken apart.
pub struct Doc(pub Vec<Block>);

impl Doc {
    pub fn new(text: &str) -> Doc {
        let lines: Vec<&str> = text.lines().collect();
        let mut out: Vec<Block> = Vec::new();
        // Does the next line go on with the last block?
        let mut open = false;
        let mut i = 0;
        while i < lines.len() {
            let (l, t) = (lines[i], lines[i].trim());
            i += 1;
            if t.is_empty() || t.starts_with("@since") {
                open = false;
            } else if t.starts_with(">>>") {
                let mut l: Vec<(String, Vec<String>)> = Vec::new();
                i -= 1;
                // Answers may begin with spaces of their own.
                let cut = lines[i].len() - lines[i].trim_start().len();
                while let Some(t) = lines.get(i).map(|l| l.trim()).filter(|t| !t.is_empty()) {
                    match t.strip_prefix(">>>") {
                        Some(e) => l.push((e.trim().into(), vec![])),
                        None => {
                            let own = lines[i].get(cut..).filter(|r| lines[i].trim_start().len() <= r.len()).unwrap_or(t);
                            l.last_mut().unwrap().1.push(if t == "<BLANKLINE>" { String::new() } else { own.trim_end().into() });
                        }
                    }
                    i += 1;
                }
                match out.last_mut() {
                    Some(Block::Examples(o)) => o.append(&mut l),
                    _ => out.push(Block::Examples(l)),
                }
                open = false;
            } else if let Some(c) = t.strip_prefix('>').filter(|c| c.is_empty() || c.starts_with(' ')) {
                let c = c.strip_prefix(' ').unwrap_or(c).to_string();
                match out.last_mut() {
                    Some(Block::Code(l)) if open => l.push(c),
                    _ => out.push(Block::Code(vec![c])),
                }
                open = true;
            } else if t == "@" {
                let n = lines[i..].iter().position(|l| l.trim() == "@").unwrap_or(lines.len() - i);
                let body = level(&format!("\n{}", lines[i..i + n].join("\n")));
                out.push(Block::Code(body.lines().map(|l| inline(l, &mut |s, _| s.into())).collect()));
                i += n + 1;
                open = false;
            } else if t.starts_with('=') && t.trim_start_matches('=').starts_with(' ') {
                out.push(Block::Head(t.trim_start_matches('=').trim().into()));
                open = false;
            } else if let Some((mark, rest)) = item(t) {
                out.push(Block::Item(mark, rest.into(), l.len() - l.trim_start().len()));
                open = true;
            } else {
                match out.last_mut() {
                    Some(Block::Text(s) | Block::Item(_, s, _)) if open => {
                        s.push('\n');
                        s.push_str(t);
                    }
                    _ => out.push(Block::Text(t.into())),
                }
                open = true;
            }
        }
        Doc(out)
    }

    /// For editors.
    pub fn markdown(&self) -> String {
        let fence = |s: String| format!("```haskell\n{s}\n```");
        let show = |s: &str| {
            inline(s, &mut |s, k| match k {
                Kind::Code => format!("`{s}`"),
                Kind::Bold => format!("**{s}**"),
                Kind::Slant => format!("*{s}*"),
                Kind::Link(to) => format!("[{s}]({to})"),
                Kind::Text => s.replace('<', "\\<"),
            })
        };
        self.join(|b| match b {
            Block::Text(s) => show(s),
            Block::Head(s) => format!("**{}**", show(s)),
            Block::Item(m, s, d) => {
                let m = if m.ends_with('.') || m == "-" { m.clone() } else { format!("- **{}**", show(m)) };
                let pad = " ".repeat(d / 2 * 2);
                format!("{pad}{m} {}", show(s).replace('\n', &format!("\n{pad}  ")))
            }
            Block::Code(l) => fence(l.join("\n")),
            Block::Examples(l) => fence(examples(l)),
        })
    }
    /// For a terminal.
    pub fn plain(&self) -> String {
        let show = |s: &str| {
            inline(s, &mut |s, k| match k {
                Kind::Link(to) if to != s => format!("{s} ({to})"),
                _ => s.into(),
            })
        };
        let pad = |s: String| s.lines().map(|l| format!("  {l}").trim_end().to_string()).collect::<Vec<_>>().join("\n");
        self.join(|b| match b {
            Block::Text(s) | Block::Head(s) => show(s),
            Block::Item(m, s, d) => {
                let m = if m.ends_with('.') || m == "-" { m.clone() } else { format!("- {}:", show(m)) };
                let pad = " ".repeat(*d);
                format!("{pad}{m} {}", show(s).replace('\n', &format!("\n{pad}  ")))
            }
            Block::Code(l) => pad(l.join("\n")),
            Block::Examples(l) => pad(examples(l)),
        })
    }
    /// Blocks with an empty line between them, except in lists.
    fn join(&self, f: impl Fn(&Block) -> String) -> String {
        let mut out = String::new();
        for (i, b) in self.0.iter().enumerate() {
            if i > 0 {
                let list = matches!((b, &self.0[i - 1]), (Block::Item(..), Block::Item(..)));
                out += if list { "\n" } else { "\n\n" };
            }
            out += &f(b);
        }
        out
    }
}

fn examples(l: &[(String, Vec<String>)]) -> String {
    let show = |(e, a): &(String, Vec<String>)| format!(">>> {e}{}", a.iter().map(|a| format!("\n{a}")).collect::<String>());
    l.iter().map(show).collect::<Vec<_>>().join("\n")
}

/// `* text`, `- text`, `1. text`, `(1) text` or `[term]: text`.
fn item(t: &str) -> Option<(String, &str)> {
    if let Some(r) = t.strip_prefix("* ").or_else(|| t.strip_prefix("- ")) {
        return Some(("-".into(), r.trim_start()));
    }
    let n = t.trim_start_matches('(');
    let digits = n.len() - n.trim_start_matches(|c: char| c.is_ascii_digit()).len();
    if digits > 0 {
        let end = if t.starts_with('(') { ") " } else { ". " };
        return n[digits..].strip_prefix(end).map(|r| (format!("{}.", &n[..digits]), r.trim_start()));
    }
    let (term, r) = t.strip_prefix('[')?.split_once(']')?;
    if let Some(r) = r.strip_prefix(':') {
        return Some((term.into(), r.trim_start()));
    }
    None
}

enum Kind<'a> {
    Text,
    Code,
    Bold,
    Slant,
    Link(&'a str),
}

/// Hands the pieces of a text to `f`, with the marks taken off.
fn inline(s: &str, f: &mut dyn FnMut(&str, Kind) -> String) -> String {
    let mut out = String::new();
    let mut text = String::new();
    let mut at = 0;
    while at < s.len() {
        let rest = &s[at..];
        let c = rest.chars().next().unwrap();
        let word = |c: Option<char>| c.is_some_and(|c| c.is_alphanumeric() || c == '_');
        let free = !word(s[..at].chars().next_back());
        // The text up to `end`, if it can stand between such marks.
        let upto = |open: usize, end: &str| {
            let n = rest.get(open..)?.find(end).filter(|n| *n > 0)?;
            Some((&rest[open..open + n], open + n + end.len()))
        };
        let tight = |x: &(&str, usize)| !x.0.starts_with(' ') && !x.0.ends_with(' ') && !x.0.contains('\n') && !word(rest[x.1..].chars().next());
        let mut code = String::new();
        let found: Option<(&str, usize, Kind)> = match c {
            '\\' if rest.starts_with("\\(") => upto(2, "\\)").map(|(m, n)| {
                code = maths(m);
                ("", n, Kind::Code)
            }),
            '\\' => {
                // The next character is meant as it is.
                if let Some(d) = rest[1..].chars().next().filter(|d| "\\/'`\"@<>#$*_=-".contains(*d)) {
                    text.push(d);
                    at += 2;
                    continue;
                }
                None
            }
            '@' => upto(1, "@").map(|(m, n)| {
                code = inline(m, &mut |s, _| s.into());
                ("", n, Kind::Code)
            }),
            '`' => upto(1, "`").map(|(m, n)| (m, n, Kind::Code)),
            '\'' if free => upto(1, "'").and_then(|(_, n)| {
                // Names may end in `'`.
                let more = rest[n..].chars().take_while(|c| *c == '\'').count();
                let m = &rest[1..n - 1 + more];
                is_name(m).then_some((m, n + more, Kind::Code))
            }),
            '"' if free => upto(1, "\"").filter(|x| x.0.contains('.') && x.0.split('.').all(|p| p.starts_with(char::is_uppercase) && p.chars().all(char::is_alphanumeric))).map(|(m, n)| (m, n, Kind::Code)),
            '/' if free => upto(1, "/").filter(tight).map(|(m, n)| (m, n, Kind::Slant)),
            '_' if free && rest.starts_with("__") => upto(2, "__").filter(tight).map(|(m, n)| (m, n, Kind::Bold)),
            '<' => upto(1, ">").filter(|x| x.0.starts_with("http")).map(|(m, n)| {
                let (to, name) = m.split_once(char::is_whitespace).unwrap_or((m, m));
                (name.trim(), n, Kind::Link(to))
            }),
            '[' => upto(1, "](").and_then(|(m, n)| {
                let end = rest[n..].find(')')?;
                Some((m, n + end + 1, Kind::Link(&rest[n..n + end])))
            }),
            _ => None,
        };
        let Some((m, n, k)) = found else {
            text.push(c);
            at += c.len_utf8();
            continue;
        };
        if !text.is_empty() {
            out += &f(&std::mem::take(&mut text), Kind::Text);
        }
        out += &f(if m.is_empty() { &code } else { m }, k);
        at += n;
    }
    if !text.is_empty() {
        out += &f(&text, Kind::Text);
    }
    out
}

/// A name or an operator, perhaps with a module before it.
fn is_name(s: &str) -> bool {
    let s = s.strip_prefix('(').and_then(|s| s.strip_suffix(')')).unwrap_or(s);
    let ident = |s: &str| {
        s.starts_with(|c: char| c.is_alphabetic() || c == '_') && s.chars().all(|c| c.is_alphanumeric() || matches!(c, '_' | '\'' | '.' | '#'))
    };
    let op = |s: &str| !s.is_empty() && s.chars().all(|c| "!#$%&*+./<=>?@\\^|-~:".contains(c));
    ident(s) || op(s) || matches!(s, "[]" | "()") || s.rsplit_once('.').is_some_and(|(q, o)| ident(q) && op(o))
}

/// Formulas are mostly costs such as `\mathcal{O}(n \log n)`.
fn maths(s: &str) -> String {
    let mut s = s.replace("\\mathcal{O}", "O").replace("\\bigl", "").replace("\\bigr", "");
    for (a, b) in [("\\left", ""), ("\\right", ""), ("\\cdot", "*"), ("\\times", "*"), ("\\leq", "<="), ("\\le", "<="), ("\\geq", ">="), ("\\frac", "")] {
        s = s.replace(a, b);
    }
    s.replace('\\', "").trim().into()
}

#[cfg(test)]
mod tests {
    use super::*;

    const SRC: &str = "{-# LANGUAGE Foo #-}
-- |
-- Module      : Data.Thing
-- Copyright   : someone
--               else
-- License     : BSD
--
-- Things and what to do with them.
module Data.Thing where

import Data.List -- | not about anything

------------------------------------------------------------------
-- Section

-- | The first.
--
-- Still the first.
{-# INLINE one #-}
one :: Int
one = 1

-- plain comment
-- of two lines
two, three :: Int
two = 2
three = 3

-- far away

four :: Int
four = 4

five :: Int -- ^ Five.
five = 5

-- | Puts something in.
put
  :: Ord k
  => k           -- ^ the key
  -> (a -> b)    -- ^ how to
                 -- change it
  -> Int
put = undefined

{- | A block
   of text. -}
data T a
  = -- | The A.
    A Int
  | B -- ^ The B.
  | C
      { x, y :: Int, -- ^ Where.
        -- | How big.
        size :: (Int, Int)
      , z :: Int -- ^ Depth.
      }
  deriving (Eq)

-- | Boxes.
class Box f where
  -- | Opens it.
  open :: f a -> a

  close :: a -> f a -- ^ Shuts it.

-- | Adds.
(+++) :: Int -> Int -> Int
a +++ b = a + b

type S = String -- ^ Text.
-- | Unboxed.
f# :: Int -> Int
f# = id
";

    #[test]
    fn finds_comments() {
        let d = Docs::read(SRC);
        assert_eq!(d.module, "Things and what to do with them.");
        let v = |n: &str| d.val(n).unwrap_or("-").to_string();
        assert_eq!(v("one"), "The first.\n\nStill the first.");
        assert_eq!(v("two"), "plain comment\nof two lines");
        assert_eq!(v("three"), v("two"));
        assert_eq!(v("four"), "-");
        assert_eq!(v("five"), "Five.");
        assert_eq!(v("put"), "Puts something in.\n\n* @k@: the key\n* @(a -> b)@: how to change it");
        assert_eq!(d.ty("T"), Some("A block\nof text."));
        assert_eq!((v("A"), v("B"), v("C")), ("The A.".into(), "The B.".into(), "-".into()));
        assert_eq!((v("x"), v("y"), v("size"), v("z")), ("Where.".into(), "Where.".into(), "How big.".into(), "Depth.".into()));
        assert_eq!(d.ty("Box"), Some("Boxes."));
        assert_eq!((v("open"), v("close")), ("Opens it.".into(), "Shuts it.".into()));
        assert_eq!(v("+++"), "Adds.");
        assert_eq!(d.ty("S"), Some("Text."));
        assert_eq!(v("f#"), "Unboxed.");
    }

    #[test]
    fn survives_broken_code() {
        let d = Docs::read("-- | One.\none :: Int\none = (\n\n-- | Two.\ntwo :: Int\ntwo = 2\n");
        assert_eq!((d.val("one"), d.val("two")), (Some("One."), Some("Two.")));
        for i in (0..SRC.len()).filter(|i| SRC.is_char_boundary(*i)) {
            Docs::read(&SRC[..i]);
            Doc::new(&SRC[..i]).markdown();
        }
    }

    #[test]
    fn markup() {
        let md = |s: &str| Doc::new(s).markdown();
        assert_eq!(md("Like 'foldl'' but /lazy/, don't use @x 'y'@ or \"Data.Map\"."), "Like `foldl'` but *lazy*, don't use `x y` or `Data.Map`.");
        assert_eq!(md("\\(\\mathcal{O}(n \\log n)\\). __Beware__ of a <b>."), "`O(n log n)`. **Beware** of a \\<b>.");
        assert_eq!(md("Text:\n\n  >>> 1 + 1\n  2\n\n>>> 3\n  3\n\nEnd."), "Text:\n\n```haskell\n>>> 1 + 1\n2\n>>> 3\n  3\n```\n\nEnd.");
        assert_eq!(md("> f x\n>   = 1\n\n@\nlet 'x' = 1\n  in x\n@\n\n@since 4.8"), "```haskell\nf x\n  = 1\n```\n\n```haskell\nlet x = 1\n  in x\n```");
        assert_eq!(md("* one\ntwo\n* three\n\n[a]: b\n\n(2) c"), "- one\n  two\n- three\n- **a** b\n2. c");
        assert_eq!(md("See <https://x.org the page> and and/or either/or."), "See [the page](https://x.org) and and/or either/or.");
        assert_eq!(Doc::new("Uses 'x'.\n\n>>> x\n1").plain(), "Uses x.\n\n  >>> x\n  1");
    }
}
