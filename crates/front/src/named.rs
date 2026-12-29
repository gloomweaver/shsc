//! Finds the packages that a program names in its imports, as in
//! `import "split@0.2.5" Data.List.Split`, from the text alone. They have to be there
//! before anything is parsed, and most programs name none, so this has to be quick.
use std::collections::HashMap;
use std::path::{Path, PathBuf};

/// A package as an import names it.
#[derive(Clone, Debug, PartialEq)]
pub struct Named {
    /// What stands between the quotes.
    pub package: String,
    pub file: PathBuf,
    pub line: usize,
}

/// The packages that `file` and the modules next to it name. `open` has text to use in
/// place of what is on disk.
pub fn packages(file: &Path, dirs: &[PathBuf], open: &HashMap<PathBuf, String>) -> Vec<Named> {
    let dirs: Vec<PathBuf> = file.parent().map(Path::to_path_buf).into_iter().chain(dirs.iter().cloned()).collect();
    let mut out = Vec::new();
    let mut todo = vec![file.to_path_buf()];
    let mut seen: Vec<String> = Vec::new();
    while let Some(f) = todo.pop() {
        let text = match open.get(&f) {
            Some(t) => t.clone(),
            None => std::fs::read_to_string(&f).unwrap_or_default(),
        };
        let literate = f.extension().is_some_and(|e| e == "lhs");
        for (line, package, module) in imports(&text, literate) {
            if let Some(package) = package {
                out.push(Named { package, file: f.clone(), line });
                continue;
            }
            if !seen.contains(&module) {
                let rel = module.replace('.', "/");
                let paths = dirs.iter().flat_map(|d| ["hs", "lhs"].map(|e| d.join(format!("{rel}.{e}"))));
                todo.extend(paths.into_iter().find(|p| open.contains_key(p) || p.is_file()));
                seen.push(module);
            }
        }
    }
    out
}

/// Line, package and module of every import in the text.
pub fn imports(text: &str, literate: bool) -> Vec<(usize, Option<String>, String)> {
    let mut out = Vec::new();
    let mut depth = 0;
    for (n, line) in text.lines().enumerate() {
        let line = if literate { line.strip_prefix('>').unwrap_or(line) } else { line };
        let start = line.trim_start();
        // `\begin{code}' has the code itself without a mark.
        if depth == 0 {
            if let Some(rest) = start.strip_prefix("import").filter(|r| r.starts_with([' ', '\t', '"', '{'])) {
                if let Some((package, module)) = import(rest) {
                    out.push((n + 1, package, module));
                }
                depth = comments(rest, 0);
                continue;
            }
        }
        if depth > 0 || line.contains("{-") {
            depth = comments(line, depth);
        }
    }
    out
}

/// How deep in comments the line ends that begins at `depth`.
fn comments(line: &str, mut depth: u32) -> u32 {
    let b = line.as_bytes();
    let (mut i, mut quoted) = (0, false);
    while i < b.len() {
        match &b[i..] {
            [b'\\', _, ..] if quoted => i += 1,
            [b'"', ..] if depth == 0 && !(i > 0 && b[i - 1] == b'\'') => quoted = !quoted,
            [b'{', b'-', ..] if !quoted => {
                depth += 1;
                i += 1;
            }
            [b'-', b'}', ..] if depth > 0 => {
                depth -= 1;
                i += 1;
            }
            [b'-', b'-', ..] if depth == 0 && !quoted && !b[i..].iter().find(|c| **c != b'-').is_some_and(|c| b"!#$%&*+./<=>?@\\^|~:".contains(c)) => return 0,
            _ => {}
        }
        i += 1;
    }
    depth
}

/// Package and module behind the word `import`.
fn import(s: &str) -> Option<(Option<String>, String)> {
    let mut package = None;
    let mut s = s.trim_start();
    loop {
        if let Some(r) = s.strip_prefix("{-") {
            s = r.split_once("-}")?.1.trim_start();
        } else if let Some(r) = s.strip_prefix('"') {
            let (p, r) = r.split_once('"')?;
            package = Some(p.to_string()).filter(|p| !p.is_empty());
            s = r.trim_start();
        } else {
            let n = s.find(|c: char| !(c.is_alphanumeric() || "._'".contains(c))).unwrap_or(s.len());
            match &s[..n] {
                "qualified" | "safe" => s = s[n..].trim_start(),
                // A header, which is no package.
                "C" if s[n..].trim_start().starts_with('"') => return None,
                "" => return None,
                m => return Some((package, m.to_string())),
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn finds_imports() {
        let t = "{- import \"no\" A\n{- -} import \"no\" B -}\nmodule Main where\nimport \"split@0.2.5\" Data.List.Split -- {-\nimport safe qualified \"a\" A.B as C\n  import D (x)\nimport {-# SOURCE #-} E\nimport C \"x.h\" as X\nimport C\nimportant = 1\ns = \"{-\"\nt = '\"' {- \"\nimport \"no\" F\n-}\nimport qualified \"github.com/u/r@v1\" G.H\nx --> y = 1 {-\nimport \"no\" I -}\n";
        let v: Vec<String> = imports(t, false).into_iter().map(|(l, p, m)| format!("{l} {} {m}", p.unwrap_or("-".into()))).collect();
        assert_eq!(v, ["4 split@0.2.5 Data.List.Split", "5 a A.B", "6 - D", "7 - E", "9 - C", "15 github.com/u/r@v1 G.H"]);
        assert_eq!(imports("text\n\n> import \"a\" B\n", true), [(3, Some("a".into()), "B".into())]);
    }
}
