//! TOML, as `shsc.toml` and `shsc.lock` use it. The parser is the `toml_edit` crate, which
//! also changes single entries and leaves the rest of the file as it was.
use crate::node::{at, Node, Res, Val};
use std::ops::Range;
use toml_edit::{Datetime, Document, DocumentMut, Item, Key, Table, TomlError, Value};

fn wrong(src: &str, e: &TomlError) -> String {
    let line = src[..e.span().map_or(0, |s| s.start.min(src.len()))].matches('\n').count() + 1;
    format!("{line}: {}", e.message().trim_end().replace('\n', ", "))
}

struct Reader<'a> {
    src: &'a str,
    /// Where lines begin.
    lines: Vec<usize>,
}

pub fn parse(src: &str) -> Res<Node> {
    let doc = Document::parse(src).map_err(|e| wrong(src, &e))?;
    let lines = std::iter::once(0).chain(src.match_indices('\n').map(|x| x.0 + 1)).collect();
    let r = Reader { src, lines };
    let t = doc.as_table();
    r.table(t.iter().map(|(k, v)| (k, t.key(k), v)), 1)
}

impl Reader<'_> {
    fn line(&self, s: Option<Range<usize>>, or: usize) -> usize {
        s.map_or(or, |s| self.lines.partition_point(|l| *l <= s.start))
    }
    fn table<'t>(&self, l: impl Iterator<Item = (&'t str, Option<&'t Key>, &'t Item)>, line: usize) -> Res<Node> {
        let mut out = Vec::new();
        for (name, key, v) in l {
            let line = self.line(key.and_then(Key::span), line);
            out.push((Node { v: Val::Word(name.into()), line, hi: 0 }, self.item(v, line)?));
        }
        Ok(Node { v: Val::Map(out), line, hi: 0 })
    }
    fn item(&self, i: &Item, line: usize) -> Res<Node> {
        match i {
            Item::None => Ok(Node { v: Val::Empty, line, hi: 0 }),
            Item::Value(v) => self.value(v, line),
            Item::Table(t) => self.table(t.iter().map(|(k, v)| (k, t.key(k), v)), line),
            Item::ArrayOfTables(l) => {
                let one = |t: &Table| self.table(t.iter().map(|(k, v)| (k, t.key(k), v)), self.line(t.span(), line));
                Ok(Node { v: Val::List(l.iter().map(one).collect::<Res<_>>()?), line, hi: 0 })
            }
        }
    }
    fn value(&self, v: &Value, line: usize) -> Res<Node> {
        let line = self.line(v.span(), line);
        let v = match v {
            Value::String(s) => Val::Word(s.value().clone()),
            Value::Boolean(b) => Val::Bool(*b.value()),
            Value::Array(l) => Val::List(l.iter().map(|v| self.value(v, line)).collect::<Res<_>>()?),
            Value::InlineTable(t) => {
                let mut out = Vec::new();
                for (k, v) in t.iter() {
                    let line = self.line(t.key(k).and_then(Key::span), line);
                    out.push((Node { v: Val::Word(k.into()), line, hi: 0 }, self.value(v, line)?));
                }
                Val::Map(out)
            }
            // As it is written: 1.10 is not 1.1.
            v => Val::Other(v.span().map_or_else(|| v.to_string(), |s| self.src[s].to_string())),
        };
        Ok(Node { v, line, hi: 0 })
    }
}

/// A text as a value.
pub fn quote(s: &str) -> String {
    Value::from(s).to_string()
}
/// A name in front of `=`, with quotes if it needs them.
pub fn key(s: &str) -> String {
    Key::new(s).to_string()
}
/// A date as one of TOML, if it can be.
pub fn date(s: &str) -> String {
    if s.parse::<Datetime>().is_ok() { s.into() } else { quote(s) }
}

/// Changes an entry of a table, given by its place in it. `None` removes it, but no
/// comment in lines of its own.
pub fn change(src: &str, table: &str, i: usize, new: Option<&str>) -> Res<String> {
    let doc = Document::parse(src).map_err(|e| wrong(src, &e))?;
    let missing = || format!("1: there is no such entry in `{table}'");
    let all = doc.get(table).ok_or_else(missing)?;
    let name = all.as_table_like().and_then(|t| t.iter().nth(i)).ok_or_else(missing)?.0.to_string();
    if let (None, Item::Table(t)) = (new, all) {
        if let (Some(k), Some(Some(v))) = (t.key(&name).and_then(Key::span), t.get(&name).map(|v| v.as_value().and_then(Value::span))) {
            let lo = src[..k.start].rfind('\n').map_or(0, |n| n + 1);
            let hi = src[v.end..].find('\n').map_or(src.len(), |n| v.end + n + 1);
            return Ok(format!("{}{}", &src[..lo], &src[hi..]));
        }
    }
    let mut doc = doc.into_mut();
    let t = doc.get_mut(table).and_then(Item::as_table_like_mut).ok_or_else(missing)?;
    match new {
        None => drop(t.remove(&name)),
        Some(new) => {
            let mut new = value(new)?;
            let old = t.get_mut(&name).ok_or_else(missing)?;
            if let Some(v) = old.as_value() {
                *new.decor_mut() = v.decor().clone();
            }
            *old = Item::Value(new);
        }
    }
    Ok(doc.to_string())
}

/// Adds an entry at the end of a table, and the table if there is none.
pub fn add(src: &str, table: &str, name: &str, new: &str) -> Res<String> {
    let mut doc: DocumentMut = src.parse().map_err(|e| wrong(src, &e))?;
    let t = doc.entry(table).or_insert_with(|| {
        let mut t = Table::new();
        t.decor_mut().set_prefix(if src.trim().is_empty() { "" } else { "\n" });
        Item::Table(t)
    });
    let t = t.as_table_like_mut().ok_or_else(|| format!("1: `{table}' should be a table"))?;
    t.insert(name, Item::Value(value(new)?));
    Ok(doc.to_string())
}

fn value(s: &str) -> Res<Value> {
    s.parse().or_else(|e: TomlError| at(1, e.message()))
}

#[cfg(test)]
mod tests {
    use super::*;

    const DOC: &str = "# top\nname = \"é\"\nl = [\"x\", \"y\"]\nday = 2018-05-01\n\n[d]   # these\n# about a\na = \"^>=1\"   # why\n\nb = \">=2\"\n# end\n\n[f]\np = {x = true}\n\n[f.q]\ny = 1.10\n\n[[last]]\nn = \"one\"\n[[last]]\nn = \"two\"\n";

    #[test]
    fn reads() {
        let n = parse(DOC).unwrap();
        assert_eq!((n.get("day").unwrap().text(), n.get("l").unwrap().words()), (Ok("2018-05-01"), Ok(vec!["x", "y"])));
        assert_eq!((n.get("d").unwrap().get("b").unwrap().word(), n.get("d").unwrap().get("b").unwrap().line), (Ok(">=2"), 10));
        let f = n.get("f").unwrap();
        assert_eq!(f.get("p").unwrap().get("x").unwrap().yes(), Ok(true));
        assert_eq!(f.get("q").unwrap().get("y").unwrap().word(), Err("17: write quotes around it: \"1.10\"".into()));
        assert_eq!(n.get("last").unwrap().list().unwrap()[1].get("n").unwrap().line, 22);
        for (bad, why) in [("a = 1\nb = 2\na = 3", "3: "), ("a = \"x\"\nb = ^>=1", "2: "), ("name: a", "1: "), ("a = [1", "1: ")] {
            let e = parse(bad).unwrap_err();
            assert!(e.starts_with(why), "{bad}: {e}");
        }
        assert!(parse(&format!("a = {}", "[".repeat(5000))).is_err());
    }

    #[test]
    fn edits() {
        let is = |r: Res<String>, from: &str, to: &str| assert_eq!(r.unwrap(), DOC.replacen(from, to, 1));
        is(change(DOC, "d", 0, Some("\"==3\"")), "^>=1", "==3");
        is(change(DOC, "d", 0, None), "a = \"^>=1\"   # why\n", "");
        is(change(DOC, "d", 1, None), "b = \">=2\"\n", "");
        is(change(DOC, "f", 1, None), "\n[f.q]\ny = 1.10\n", "");
        is(add(DOC, "d", "g.com/x", "{a = 1}"), "\">=2\"\n", "\">=2\"\n\"g.com/x\" = {a = 1}\n");
        is(add(DOC, "new", "c", "\"1\""), "\"two\"\n", "\"two\"\n\n[new]\nc = \"1\"\n");
        assert_eq!(add("a = {x = 1}", "a", "y", "2").unwrap(), "a = {x = 1, y = 2 }\n");
        assert_eq!(add("[a.b]\nx = 1\n", "a", "y", "2").unwrap(), "[a]\ny = 2\n[a.b]\nx = 1\n");
        assert_eq!(add("", "a", "y", "2").unwrap(), "[a]\ny = 2\n");
    }

    #[test]
    fn quotes() {
        for s in ["^>=0.2", ">=1 && <2", "1.10", "", "a:{b,c}", "say \"hi\" \\", "it's", "both \" and '", "é"] {
            let n = parse(&format!("k = {}\n{} = 1\n", quote(s), key(s))).unwrap();
            assert_eq!((n.get("k").unwrap().word(), n.map().unwrap()[1].0.word()), (Ok(s), Ok(s)));
        }
        assert_eq!((quote("^>=0.2"), key("split"), key("github.com/a/b"), date("2018-05-01"), date("soon")), ("\"^>=0.2\"".into(), "split".into(), "\"github.com/a/b\"".into(), "2018-05-01".into(), "\"soon\"".into()));
    }
}
