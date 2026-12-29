//! What `import C` brings into scope, as a Haskell file to read. The types are those
//! of the module that the compiler uses; the comments come from the header.
use crate::{CModule, Item, CONSTANT};
use std::collections::HashMap;
use std::path::{Path, PathBuf};

#[derive(Default)]
pub struct View {
    pub text: String,
    /// Where the names are, those of types with `true`.
    at: HashMap<(String, bool), (usize, usize)>,
    module: (usize, usize),
}

/// A binding or the module, by where it stands in a view.
#[derive(Debug, PartialEq)]
pub enum Named {
    Module,
    /// The name is defined here.
    Item(String, bool),
    /// A type is used here.
    Use(String),
}

/// A view that an editor has open.
pub struct Opened {
    pub module: CModule,
    /// The folder of a project that has the library.
    pub project: Option<PathBuf>,
}

fn is_word(c: char) -> bool {
    c.is_alphanumeric() || c == '_' || c == '\''
}

/// A line of the module without the `H.` in front of what `Shsc.C` has.
fn plain(s: &str) -> String {
    let mut out = String::new();
    let mut rest = s;
    while let Some(i) = rest.find("H.") {
        let start = !rest[..i].ends_with(is_word) && (i > 0 || !out.ends_with(is_word));
        out += &rest[..i];
        out += if start { "" } else { "H." };
        rest = &rest[i + 2..];
    }
    out + rest
}

/// Without the signs around a comment and those that only decorate it.
fn tidy(lines: &[&str]) -> Vec<String> {
    let clean = |l: &&str| {
        let l = l.trim().trim_end_matches("*/").trim_end_matches('*');
        l.trim_start_matches('/').trim_start_matches(['*', '!', '<']).trim().to_string()
    };
    let mut out: Vec<String> = lines.iter().map(clean).collect();
    out.iter_mut().filter(|l| l.len() > 3 && !l.contains(char::is_alphanumeric)).for_each(|l| l.clear());
    out.dedup_by(|a, b| a.is_empty() && b.is_empty());
    let blank = |l: Option<&String>| l.is_some_and(|l| l.is_empty());
    while blank(out.first()) {
        out.remove(0);
    }
    while blank(out.last()) {
        out.pop();
    }
    if out.len() > 40 {
        out.truncate(40);
        out.push("...".into());
    }
    out
}

impl Item {
    /// The declaration without the comment behind it.
    pub fn code(&self) -> &str {
        let last = self.decl.rfind('\n').map_or(0, |i| i + 1);
        let comment = |i: &usize| self.decl[*i..].starts_with(";  //") || self.decl[*i..].starts_with(";  /*") && self.decl.ends_with("*/");
        self.decl[last..].find(";  /").map(|i| last + i).filter(comment).map_or(&self.decl, |i| &self.decl[..i])
    }
    /// What `header`, the text of its file, says about it.
    pub fn comment(&self, header: &str) -> String {
        comment(&header.lines().collect::<Vec<_>>(), self.line as usize, &self.decl).join("\n")
    }
}

/// A comment behind a declaration, or above it. `line` counts from 1.
fn comment(lines: &[&str], line: usize, decl: &str) -> Vec<String> {
    // Not what stands in a string, such as an address.
    let sign = |s: &str| [s.find("//"), s.find("/*")].into_iter().flatten().min().filter(|i| s[..*i].matches('"').count() % 2 == 0);
    let own = lines.get(line.wrapping_sub(1)).copied().unwrap_or("");
    let last = decl.lines().last().unwrap_or("");
    if last.contains(";  /") {
        if let Some(i) = sign(last) {
            return tidy(&[&last[i..]]);
        }
    }
    if let Some(i) = sign(own) {
        // Inside of brackets it is about a parameter or the first field.
        let count = |cs: [char; 2]| own[..i].matches(cs).count();
        if count(['(', '{']) == count([')', '}']) && !own[..i].trim().is_empty() {
            let more = if own[i..].starts_with("//") { Some(0) } else { lines[line - 1..].iter().take(60).position(|l| l.trim_end().ends_with("*/")) };
            if let Some(n) = more {
                let mut all = vec![&own[i..]];
                all.extend(&lines[line..line + n]);
                return tidy(&all);
            }
        }
    }
    let mut n = line.saturating_sub(1).min(lines.len());
    // The type may be on lines of its own.
    for _ in 0..3 {
        let l = if n > 0 { lines[n - 1].trim() } else { "" };
        if l.is_empty() || l.ends_with([';', '}', '{', ',', '/']) || l.starts_with(['#', '/', '*']) {
            break;
        }
        n -= 1;
    }
    let end = n;
    if n > 0 && lines[n - 1].trim_end().ends_with("*/") {
        while n > 0 && !lines[n - 1].contains("/*") {
            n -= 1;
        }
        n = n.saturating_sub(1);
        // It belongs to what is in front of it.
        if !lines[n].trim_start().starts_with("/*") {
            return Vec::new();
        }
    } else {
        while n > 0 && lines[n - 1].trim_start().starts_with("//") {
            n -= 1;
        }
    }
    tidy(&lines[n..end])
}

impl View {
    pub fn find(&self, name: &str, is_type: bool) -> Option<(usize, usize)> {
        self.at.get(&(name.to_string(), is_type)).copied()
    }
    pub fn module(&self) -> (usize, usize) {
        self.module
    }
    fn name(&mut self, name: &str, is_type: bool) {
        let at = self.text.len();
        self.text += name;
        self.at.entry((name.into(), is_type)).or_insert((at, self.text.len()));
    }
    fn comment(&mut self, c: &[String], more: Option<&str>) {
        let mut first = true;
        for l in c.iter().map(String::as_str).chain(more) {
            let sign = if first { "-- | " } else { "-- " };
            self.text += format!("{sign}{l}").trim_end();
            self.text.push('\n');
            first = false;
        }
    }
}

impl CModule {
    fn title(&self) -> String {
        let stem = crate::stem(&self.header);
        let mut cs = stem.chars().map(|c| if c.is_ascii_alphanumeric() { c } else { '_' });
        let first = cs.next().filter(char::is_ascii_alphabetic).map_or("C".to_string(), |c| c.to_ascii_uppercase().to_string());
        first + &cs.collect::<String>()
    }

    pub fn view(&self) -> View {
        // What the compiler's text says about each name.
        let (mut values, mut types): (HashMap<&str, &str>, HashMap<&str, &str>) = Default::default();
        for l in self.text.lines().skip(3).filter(|l| !l.starts_with(' ')) {
            let word = |s: &'_ str| s.find(|c| !is_word(c)).unwrap_or(s.len());
            if let Some(r) = l.strip_prefix("type ").or(l.strip_prefix("data ")) {
                types.insert(&r[..word(r)], l);
                continue;
            }
            let l = l.strip_prefix("foreign import ccall \"").and_then(|r| Some(r.split_once("\" ")?.1)).unwrap_or(l);
            if let Some((n, t)) = l.split_once(" :: ").filter(|x| word(x.0) == x.0.len() && !x.0.starts_with("c'")) {
                values.insert(n.strip_prefix(CONSTANT).unwrap_or(n), t);
            }
        }
        let mut sources: HashMap<&str, String> = HashMap::new();
        for i in &self.items {
            sources.entry(&i.file).or_insert_with(|| std::fs::read(&i.file).map(|b| String::from_utf8_lossy(&b).into_owned()).unwrap_or_default());
        }
        let sources: HashMap<&str, Vec<&str>> = sources.iter().map(|(f, t)| (*f, t.lines().collect())).collect();
        let about = |i: &Item| comment(&sources[i.file.as_str()], i.line as usize, &i.decl);

        let mut v = View::default();
        v.text += &format!(
            "-- What `import C \"{}\"` brings into scope. shsc made this file from the header, so\n\
             -- changes are lost. Go to Definition on a name here opens the C code.\nmodule ",
            self.header
        );
        let (title, at) = (self.title(), v.text.len());
        v.text += &title;
        v.module = (at, v.text.len());
        v.text += " where\n";

        // In the order of the files, the header first.
        let rank: HashMap<String, usize> = self.files.iter().enumerate().map(|(k, f)| (f.display().to_string(), k)).collect();
        let mut items: Vec<&Item> = self.items.iter().collect();
        items.sort_by_key(|i| (rank.get(&i.file).copied().unwrap_or(usize::MAX), i.line, i.col, !i.is_type));
        let mut file = self.files.first().map(|f| f.display().to_string()).unwrap_or_default();
        for i in &items {
            let line = if i.is_type { types.get(i.name.as_str()) } else { values.get(i.name.as_str()) };
            // Constructors and fields are with their type.
            let Some(line) = line else { continue };
            if i.file != file {
                file = i.file.clone();
                v.text += &format!("\n-- From {file}\n");
            }
            v.text.push('\n');
            let one = i.code();
            v.comment(&about(i), Some(&format!("C: {one}")).filter(|_| !one.contains('\n')).map(|s| s.as_str()));
            if !i.is_type {
                if i.name.starts_with(char::is_uppercase) {
                    v.text += "pattern ";
                }
                v.name(&i.name, false);
                v.text += &format!(" :: {}\n", plain(line));
                continue;
            }
            v.text += &line[..5];
            v.name(&i.name, true);
            let rest = &line[5 + i.name.len()..];
            let Some((con, fields)) = rest.strip_prefix(" = ").and_then(|r| r.split_once(" { ")).filter(|_| line.starts_with("data ")) else {
                v.text += &format!("{}\n", plain(rest));
                continue;
            };
            v.text += " = ";
            v.name(con, false);
            let (fields, end) = fields.rsplit_once(" } ").unwrap_or((fields, ""));
            let fields: Vec<&str> = fields.split(", ").collect();
            for (k, f) in fields.iter().enumerate() {
                v.text += if k == 0 { "\n  { " } else { "\n    " };
                let (n, t) = f.split_once(" :: ").unwrap_or((f, ""));
                v.name(n, false);
                v.text += &format!(" :: {}{}", plain(t), if k + 1 < fields.len() { "," } else { "" });
                let c = self.item(n, false).map(|i| about(i).join(" ")).unwrap_or_default();
                if !c.is_empty() {
                    v.text += &format!(" -- ^ {c}");
                }
            }
            v.text += &format!("\n  }}\n  {}\n", plain(end));
        }
        if !self.skipped.is_empty() {
            v.text += "\n-- Not available in Haskell:\n";
            for (n, why) in &self.skipped {
                v.text += &format!("-- {n}: {}\n", why.replace('\n', " "));
            }
        }
        v
    }

    /// Writes the view next to the module in the cache, for editors to open.
    pub fn write_view(&self, project: Option<&Path>) -> Option<(PathBuf, View)> {
        use std::os::unix::fs::PermissionsExt;
        let v = self.view();
        let put = |name: &str, text: &str| {
            let (p, tmp) = (self.dir.join(name), self.dir.join(format!("{name}.{}", std::process::id())));
            if std::fs::read_to_string(&p).is_ok_and(|t| t == text) {
                return Some(p);
            }
            std::fs::write(&tmp, text).ok()?;
            std::fs::set_permissions(&tmp, std::fs::Permissions::from_mode(0o444)).ok()?;
            std::fs::rename(&tmp, &p).ok()?;
            Some(p)
        };
        if let Some(d) = project {
            put("project", &d.display().to_string())?;
        }
        Some((put(&format!("{}.hs", self.title()), &v.text)?, v))
    }
}

/// The module of a view that `write_view` wrote.
pub fn opened(file: &Path) -> Option<Opened> {
    let dir = file.parent()?;
    if !dir.join("shim.c").is_file() || !dir.parent()?.ends_with("shsc/c") {
        return None;
    }
    let (module, _) = crate::load(dir, None)?;
    let project = std::fs::read_to_string(dir.join("project")).ok().map(PathBuf::from);
    (*file.file_name()? == *format!("{}.hs", module.title())).then_some(Opened { module, project })
}

/// What stands at a place in a view, and where it starts and ends.
pub fn named(text: &str, at: usize) -> Option<(Named, usize, usize)> {
    let lo = text.get(..at)?.rfind(|c| !is_word(c)).map_or(0, |i| i + text[i..].chars().next().unwrap().len_utf8());
    let hi = text[at..].find(|c| !is_word(c)).map_or(text.len(), |i| at + i);
    let start = text[..lo].rfind('\n').map_or(0, |i| i + 1);
    let (name, before, after) = (&text[lo..hi], text[start..lo].trim(), text[hi..].trim_start_matches(' '));
    if name.is_empty() || before.contains("--") {
        return None;
    }
    let n = match before {
        "module" => Named::Module,
        "type" | "data" => Named::Item(name.into(), true),
        _ if before.starts_with("data") && before.ends_with('=') => Named::Item(name.into(), false),
        "" | "{" | "pattern" if after.starts_with("::") => Named::Item(name.into(), false),
        _ => Named::Use(name.into()),
    };
    Some((n, lo, hi))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn comments() {
        let h = "// Two of them\n// here\nint a(int);\nint b(int);  // Behind\n/** Doc.\n *  More.\n */\nstatic int\nc(int);\nint d; /**< Why */\nint e;\n#define U \"http://x\"\n";
        let l: Vec<&str> = h.lines().collect();
        assert_eq!(comment(&l, 3, "int a(int)"), ["Two of them", "here"]);
        assert_eq!(comment(&l, 4, "int b(int);  // Behind"), ["Behind"]);
        assert_eq!(comment(&l, 9, "static int c(int)"), ["Doc.", "More."]);
        assert_eq!(comment(&l, 10, "int d"), ["Why"]);
        assert_eq!(comment(&l, 11, "int e"), [""; 0]);
        let h = "int a; /* One\n * two */\nint b;\nenum { A = (1 << 2), // Bit\nint f(int x, // The x\n  int y);\n A2 = (1 << 3), // Bit\n";
        let m: Vec<&str> = h.lines().collect();
        assert_eq!(comment(&m, 1, "int a"), ["One", "two"]);
        assert_eq!(comment(&m, 3, "int b"), [""; 0]);
        assert_eq!(comment(&m, 5, "int f(int x, // The x int y)"), [""; 0]);
        assert_eq!(comment(&m, 7, "A2 = (1 << 3)"), ["Bit"]);
        assert_eq!(comment(&l, 12, "#define U \"http://x\""), [""; 0]);
    }

    #[test]
    fn places() {
        let t = "module X where\n-- C: int f\nf :: Color -> IO ()\ndata Color = Color\n  { color_r :: CInt,\n";
        let n = |s: &str, skip: usize| named(t, t.find(s).unwrap() + skip).map(|x| x.0);
        assert_eq!(n("X where", 0), Some(Named::Module));
        assert_eq!(n("int f", 4), None);
        assert_eq!(n("f ::", 1), Some(Named::Item("f".into(), false)));
        assert_eq!(n("Color ->", 2), Some(Named::Use("Color".into())));
        assert_eq!(n("Color =", 2), Some(Named::Item("Color".into(), true)));
        assert_eq!(n("= Color", 3), Some(Named::Item("Color".into(), false)));
        assert_eq!(n("color_r", 7), Some(Named::Item("color_r".into(), false)));
        assert_eq!(plain("H.CStr s => H.Ptr H.CInt"), "CStr s => Ptr CInt");
    }
}
