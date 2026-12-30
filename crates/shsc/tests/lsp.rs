//! Scripted editor sessions with `lsp`, over its stdin and stdout.
use lsp::json::Json;
use lsp::obj;
use std::io::{BufRead, BufReader, Read, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, ChildStdin, Command, Stdio};
use std::sync::mpsc::{channel, Receiver};
use std::time::Duration;

struct Editor {
    server: Child,
    to: ChildStdin,
    from: Receiver<Json>,
    dir: PathBuf,
    text: std::collections::HashMap<String, String>,
    version: usize,
    id: usize,
    /// Requests from the server.
    asked: Vec<Json>,
    /// The latest problems of each file.
    problems: std::collections::HashMap<String, Vec<Json>>,
}

impl Editor {
    /// Starts a server on a new folder with these files.
    fn new(name: &str, files: &[(&str, &str)]) -> Editor {
        Editor::at_home(name, files, None)
    }
    /// With another place for what `shsc` keeps, a folder of the new one.
    fn at_home(name: &str, files: &[(&str, &str)], home: Option<&str>) -> Editor {
        let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join("lsp").join(name);
        let _ = std::fs::remove_dir_all(&dir);
        for (f, t) in files {
            let p = dir.join(f);
            std::fs::create_dir_all(p.parent().unwrap()).unwrap();
            std::fs::write(p, t).unwrap();
        }
        let dir = dir.canonicalize().unwrap();
        let mut server = Command::new(env!("CARGO_BIN_EXE_shsc"))
            .args(["lsp", "--stdio"])
            .envs(home.map(|h| ("SHSC_HOME", dir.join(h))))
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let to = server.stdin.take().unwrap();
        let mut out = BufReader::new(server.stdout.take().unwrap());
        let (tx, from) = channel();
        std::thread::spawn(move || loop {
            let (mut len, mut l) = (0, String::new());
            while out.read_line(&mut l).unwrap_or(0) > 2 {
                if let Some(n) = l.strip_prefix("Content-Length: ") {
                    len = n.trim().parse().unwrap();
                }
                l.clear();
            }
            let mut b = vec![0; len];
            if len == 0 || out.read_exact(&mut b).is_err() {
                return;
            }
            let _ = tx.send(Json::parse(std::str::from_utf8(&b).unwrap()).unwrap());
        });
        let mut e = Editor {
            server, to, from, dir, text: Default::default(), version: 0, id: 0, asked: vec![], problems: Default::default(),
        };
        let root = e.uri("");
        let r = e.ask("initialize", obj! { "rootUri": root, "capabilities": obj! {} });
        assert_eq!(r["capabilities"]["positionEncoding"].str(), Some("utf-16"));
        e.tell("initialized", obj! {});
        for (f, _) in files.iter().filter(|(f, _)| *f == "Main.hs") {
            e.open(f);
        }
        e
    }
    fn uri(&self, f: &str) -> String {
        format!("file://{}", self.dir.join(f).display())
    }
    fn write(&mut self, m: Json) {
        let s = m.to_string();
        write!(self.to, "Content-Length: {}\r\n\r\n{s}", s.len()).unwrap();
        self.to.flush().unwrap();
    }
    fn tell(&mut self, method: &str, p: Json) {
        self.write(obj! { "jsonrpc": "2.0", "method": method, "params": p });
    }
    fn next(&mut self) -> Json {
        let m = self.from.recv_timeout(Duration::from_secs(20)).expect("the server answers");
        if m["method"].str() == Some("textDocument/publishDiagnostics") {
            let p = &m["params"];
            self.problems.insert(p["uri"].str().unwrap().into(), p["diagnostics"].items().to_vec());
        } else if !m["method"].is_null() {
            self.asked.push(m.clone());
        }
        m
    }
    fn reply(&mut self, method: &str, p: Json) -> Json {
        self.id += 1;
        let id = self.id;
        self.write(obj! { "jsonrpc": "2.0", "id": id, "method": method, "params": p });
        loop {
            let m = self.next();
            if m["id"].num() == Some(id) {
                return m;
            }
        }
    }
    fn ask(&mut self, method: &str, p: Json) -> Json {
        let m = self.reply(method, p);
        assert!(m["error"].is_null(), "{method}: {m}");
        m["result"].clone()
    }

    fn open(&mut self, f: &str) {
        let t = std::fs::read_to_string(self.dir.join(f)).unwrap();
        self.version += 1;
        let doc = obj! { "uri": self.uri(f), "languageId": "haskell", "version": self.version, "text": t.clone() };
        self.text.insert(f.into(), t);
        self.tell("textDocument/didOpen", obj! { "textDocument": doc });
    }
    /// Replaces the only `old` by `new`, sent as a change of that range.
    fn edit(&mut self, f: &str, old: &str, new: &str) {
        let range = obj! { "start": self.at(f, old, 0), "end": self.at(f, old, old.len()) };
        let t = self.text.get_mut(f).unwrap();
        *t = t.replacen(old, new, 1);
        self.version += 1;
        let doc = obj! { "uri": self.uri(f), "version": self.version };
        let change = obj! { "range": range, "text": new };
        self.tell("textDocument/didChange", obj! { "textDocument": doc, "contentChanges": vec![change] });
    }
    /// The position `skip` bytes into the first `s`.
    fn at(&self, f: &str, s: &str, skip: usize) -> Json {
        let t = &self.text[f];
        let i = t.find(s).unwrap_or_else(|| panic!("no {s:?} in {f}")) + skip;
        let line = t[..i].rfind('\n').map_or(0, |n| n + 1);
        obj! { "line": t[..i].matches('\n').count(), "character": t[line..i].encode_utf16().count() }
    }
    fn about(&mut self, method: &str, f: &str, s: &str, skip: usize) -> Json {
        let p = obj! { "textDocument": obj! { "uri": self.uri(f) }, "position": self.at(f, s, skip) };
        self.ask(&format!("textDocument/{method}"), p)
    }
    /// Where a jump goes, `file:line:from-to`, and the whole path.
    fn jump(&mut self, kind: &str, f: &str, s: &str, skip: usize) -> (String, String) {
        let d = self.about(kind, f, s, skip);
        let path = d["uri"].str().unwrap_or("").trim_start_matches("file://").to_string();
        let (r, f) = (&d["range"], path.rsplit('/').next().unwrap());
        let n = |j: &Json| j.num().unwrap_or(0);
        (format!("{f}:{}:{}-{}", n(&r["start"]["line"]) + 1, n(&r["start"]["character"]), n(&r["end"]["character"])), path)
    }
    fn hover(&mut self, s: &str, skip: usize) -> String {
        self.about("hover", "Main.hs", s, skip)["contents"]["value"].str().unwrap_or("").to_string()
    }
    /// `line:message` of the problems in the current text.
    fn problems(&mut self, f: &str) -> Vec<String> {
        let uri = self.uri(f);
        let v = self.version;
        loop {
            let m = self.next();
            let p = &m["params"];
            if p["uri"].str() == Some(&uri) && p["version"].num().is_none_or(|n| n == v) {
                break;
            }
        }
        self.problems_now(f)
    }
    fn problems_now(&self, f: &str) -> Vec<String> {
        let show = |d: &Json| format!("{}:{}", d["range"]["start"]["line"].num().unwrap() + 1, d["message"].str().unwrap());
        self.of_severity(f, |n| n == 1).iter().map(show).collect()
    }
    /// The advice of `shsc lint`.
    fn advice(&self, f: &str) -> Vec<String> {
        self.of_severity(f, |n| n > 1).iter().map(|d| d["message"].str().unwrap().to_string()).collect()
    }
    fn of_severity(&self, f: &str, want: fn(usize) -> bool) -> Vec<Json> {
        let l = self.problems.get(&self.uri(f)).into_iter().flatten();
        l.filter(|d| want(d["severity"].num().unwrap())).cloned().collect()
    }
    fn hints(&mut self) -> Vec<String> {
        let end = obj! { "line": 10000, "character": 0 };
        let range = obj! { "start": obj! { "line": 0, "character": 0 }, "end": end };
        let r = self.ask("textDocument/inlayHint", obj! { "textDocument": obj! { "uri": self.uri("Main.hs") }, "range": range });
        let show = |h: &Json| format!("{}:{} {}", h["position"]["line"].num().unwrap() + 1, h["position"]["character"].num().unwrap(), h["label"].str().unwrap());
        r.items().iter().map(show).collect()
    }
    fn complete(&mut self, s: &str, skip: usize) -> Vec<Json> {
        self.about("completion", "Main.hs", s, skip)["items"].items().to_vec()
    }
    fn actions(&mut self, s: &str) -> Vec<Json> {
        let at = self.at("Main.hs", s, 0);
        let p = obj! {
            "textDocument": obj! { "uri": self.uri("Main.hs") }, "range": obj! { "start": at.clone(), "end": at },
            "context": obj! { "diagnostics": Json::Arr(vec![]) },
        };
        self.ask("textDocument/codeAction", p).items().to_vec()
    }
    /// A file's text after a workspace edit.
    fn after(&self, edit: &Json, f: &str) -> String {
        let mut t = self.text.get(f).cloned().unwrap_or_else(|| std::fs::read_to_string(self.dir.join(f)).unwrap());
        let mut es = edit["changes"][&self.uri(f)[..]].items().to_vec();
        es.sort_by_key(|e| (e["range"]["start"]["line"].num(), e["range"]["start"]["character"].num()));
        for e in es.iter().rev() {
            let at = |p: &Json| {
                let line: usize = t.split_inclusive('\n').take(p["line"].num().unwrap()).map(str::len).sum();
                let (mut n, mut i) = (p["character"].num().unwrap(), line);
                for c in t[line..].chars().take_while(|c| *c != '\n') {
                    if n == 0 {
                        break;
                    }
                    n -= c.len_utf16();
                    i += c.len_utf8();
                }
                i
            };
            let (lo, hi) = (at(&e["range"]["start"]), at(&e["range"]["end"]));
            t.replace_range(lo..hi, e["newText"].str().unwrap());
        }
        t
    }
    fn rename(&mut self, s: &str, new: &str) -> Json {
        let p = obj! {
            "textDocument": obj! { "uri": self.uri("Main.hs") }, "position": self.at("Main.hs", s, 0), "newName": new,
        };
        self.reply("textDocument/rename", p)
    }
}
impl Drop for Editor {
    fn drop(&mut self) {
        let _ = self.server.kill();
        let _ = self.server.wait();
    }
}
fn labels(v: &[Json]) -> Vec<&str> {
    v.iter().map(|i| i["label"].str().unwrap()).collect()
}
fn titles(v: &[Json]) -> Vec<&str> {
    v.iter().map(|i| i["title"].str().unwrap()).collect()
}

const SHAPE: &str = "module Data.Shape (Shape(..), area) where

-- | A shape in the plane.
data Shape = Circle { radius :: Double } | Square Double

-- | How large it is.
area :: Shape -> Double
area (Circle r) = 3 * r * r
area (Square s) = s * s
";
const MAIN: &str = "module Main where

import qualified Data.Map as M
import Data.List (sortBy)
import Data.Shape

count xs = M.fromListWith (+) [(x, 1 :: Int) | x <- xs]

grow :: Shape -> Shape
grow Circle { radius = r } = Circle { radius = r * 2 }
grow s = s

main :: IO ()
main = do
  let m = count \"héllo 𝔸\"
      go 0 = []
      go k = k : go (k - 1)
  line <- return \"x\"
  print (M.toList m) >> print (area (grow (Square 2)))
  mapM_ putStrLn (sortBy compare [line])
";

fn project(name: &str) -> Editor {
    let mut e = Editor::new(name, &[("Main.hs", MAIN), ("Data/Shape.hs", SHAPE)]);
    assert_eq!(e.problems("Main.hs"), [""; 0]);
    e
}

#[test]
fn types_and_comments_on_hover() {
    let mut e = project("hover");
    assert!(e.hover("count xs", 2).contains("count :: Ord a => [a] -> Map a Int"));
    let s = e.hover("M.toList", 0);
    assert!(s.contains("toList :: Map k a -> [(k, a)]\n-- here: Map Char Int -> [(Char, Int)]"), "{s}");
    let s = e.hover("area (", 0);
    assert!(s.contains("area :: Shape -> Double") && s.contains("How large it is.") && s.contains("`Data.Shape`"), "{s}");
    assert!(e.hover("Shape ->", 0).contains("data Shape"));
    // After characters that take two units.
    assert!(e.hover("𝔸\"", 0).contains(":: String") || e.hover("𝔸\"", 0).contains(":: [Char]"));
    assert_eq!(e.hover("  line <-", 0), "");
}

#[test]
fn documentation() {
    let lib = "module Data.Shape where

-- | Things with an area, see 'area' and @'Square' 2@.
data Shape
  = -- | All sides are the same.
    Square Double
  | Circle
      { radius :: Double -- ^ Half as wide.
      }

-- | Its size:
--
-- >>> area (Square 2)
-- 4.0
{-# INLINE area #-}
area, extent ::
  Shape ->
  -- | in square metres
  Double
area (Square a) = a * a
area (Circle r) = 3 * r * r
extent = area
";
    let main = "module Main where
import Data.Shape
main :: IO ()
main = print (area (Square 2), extent (Circle 1), radius (Circle 1), foldl' (+) 0 [1])
  where
    -- About nothing.
    x :: Int
    x = 1
";
    let mut e = Editor::new("documentation", &[("Main.hs", main), ("Data/Shape.hs", lib)]);
    assert_eq!(e.problems("Main.hs"), [""; 0]);
    for name in ["area", "extent"] {
        let s = e.hover(&format!("{name} ("), 0);
        assert!(s.contains("\n\nIts size:\n\n```haskell\n>>> area (Square 2)\n4.0\n```"), "{s}");
    }
    assert!(e.hover("Square 2", 0).contains("All sides are the same."));
    assert!(e.hover("radius (", 0).contains("Half as wide."));
    assert!(e.hover("x = 1", 0).contains("About nothing."));
    let s = e.hover("foldl' (", 0);
    assert!(s.contains("Combines the elements from the left") && s.contains("```haskell\n>>> foldl'"), "{s}");
    let file = e.dir.join("Data/Shape.hs").display().to_string();
    let mut doc = |name: &str, kind: usize| {
        let data = obj! { "module": "Data.Shape", "name": name, "file": file.clone() };
        let r = e.ask("completionItem/resolve", obj! { "label": name, "kind": kind, "data": data });
        assert_eq!(r["label"].str(), Some(name));
        r["documentation"]["value"].str().unwrap_or("").to_string()
    };
    assert_eq!(doc("Shape", 7), "Things with an area, see `area` and `Square 2`.");
    assert_eq!(doc("Shape", 3), "");
    assert_eq!(doc("radius", 5), "Half as wide.");
    // From the list of completions, as an editor asks for it.
    let mut doc = |typed: &str, label: &str, is_type: bool| {
        e.edit("Main.hs", "x = 1", &format!("x = {typed} 1"));
        let v = e.complete(&format!("{typed} 1"), typed.len());
        let fits = |i: &&Json| i["label"].str() == Some(label) && matches!(i["kind"].num(), Some(7 | 8)) == is_type;
        let i = v.iter().find(fits).unwrap_or_else(|| panic!("{label}: {:?}", labels(&v))).clone();
        assert!(i["documentation"].str().is_none() && i["documentation"]["value"].str().is_none());
        let r = e.ask("completionItem/resolve", i.clone());
        assert_eq!(r["textEdit"]["newText"].str(), Some(label));
        assert_eq!(r["additionalTextEdits"].items().len(), i["additionalTextEdits"].items().len());
        e.edit("Main.hs", &format!("x = {typed} 1"), "x = 1");
        r["documentation"]["value"].str().unwrap_or("").to_string()
    };
    assert!(doc("exte", "extent", false).contains("Its size:"));
    assert_eq!(doc("radi", "radius", false), "Half as wide.");
    assert_eq!(doc("Squ", "Square", false), "All sides are the same.");
    assert!(doc("forM", "forM_", false).len() > 20);
    assert!(doc("mapMay", "mapMaybe", false).len() > 20);
    assert!(doc("undefined :: Sha", "Shape", true).starts_with("Things with an area"));
}

#[test]
fn type_hints() {
    let mut e = project("hints");
    assert_eq!(e.hints(), ["7:8 :: Map a Int", "15:7 :: Map Char Int", "16:10 :: [a]", "18:6 :: String"]);
}

#[test]
fn signatures_can_be_added() {
    let mut e = project("signatures");
    let a = e.actions("count xs");
    assert_eq!(titles(&a), ["Add type signature: count :: Ord a => [a] -> M.Map a Int"]);
    assert!(e.after(&a[0]["edit"], "Main.hs").contains("\ncount :: Ord a => [a] -> M.Map a Int\ncount xs ="));
    let lens = e.ask("textDocument/codeLens", obj! { "textDocument": obj! { "uri": e.uri("Main.hs") } });
    assert_eq!(lens.items().len(), 1);
    let c = lens[0]["command"].clone();
    e.ask("workspace/executeCommand", obj! { "command": c["command"].clone(), "arguments": c["arguments"].clone() });
    let r = e.asked.iter().find(|m| m["method"].str() == Some("workspace/applyEdit")).unwrap();
    assert!(e.after(&r["params"]["edit"], "Main.hs").contains("\ncount :: Ord a"));
    // Without a name for the type there is no signature to offer.
    e.edit("Main.hs", "import qualified Data.Map as M", "import qualified Data.Map as M hiding (Map)");
    assert_eq!(titles(&e.actions("count xs")), [""; 0]);
}

#[test]
fn definitions_and_uses() {
    let mut e = project("places");
    let d = e.about("definition", "Main.hs", "area (", 0);
    assert_eq!(d["uri"].str().unwrap(), e.uri("Data/Shape.hs"));
    assert_eq!(d["range"]["start"]["line"].num(), Some(7));
    let d = e.about("definition", "Main.hs", "sortBy c", 0);
    assert!(d["uri"].str().unwrap().ends_with("/Data/List.hs"));
    let d = e.about("typeDefinition", "Main.hs", "Square 2", 0);
    assert_eq!(d["range"]["start"]["line"].num(), Some(3));
    let mut p = obj! { "textDocument": obj! { "uri": e.uri("Main.hs") }, "position": e.at("Main.hs", "Square 2", 0) };
    p = p.with("context", obj! { "includeDeclaration": true });
    let r = e.ask("textDocument/references", p);
    let mut at: Vec<_> = r.items().iter().map(|x| (x["uri"].str().unwrap().ends_with("Main.hs"), x["range"]["start"]["line"].num().unwrap())).collect();
    at.sort();
    assert_eq!(at, [(false, 3), (false, 8), (true, 18)]);
    let r = e.about("documentHighlight", "Main.hs", "line]", 0);
    assert_eq!(r.items().len(), 2);
}

#[test]
fn symbols() {
    let mut e = project("symbols");
    e.open("Data/Shape.hs");
    let r = e.ask("textDocument/documentSymbol", obj! { "textDocument": obj! { "uri": e.uri("Data/Shape.hs") } });
    let names: Vec<_> = r.items().iter().map(|s| s["name"].str().unwrap()).collect();
    assert_eq!(names, ["Shape", "area"]);
    let cons: Vec<_> = r[0]["children"].items().iter().map(|s| s["name"].str().unwrap()).collect();
    assert_eq!(cons, ["Circle", "Square"]);
    assert_eq!(r[0]["children"][0]["children"][0]["name"].str(), Some("radius"));
    let r = e.ask("workspace/symbol", obj! { "query": "circ" });
    assert_eq!(r.items().len(), 1);
}

#[test]
fn errors_while_typing() {
    let mut e = project("typing");
    // Each state of the text as someone types a new line.
    e.edit("Main.hs", "  mapM_", "  print (len\n  mapM_");
    let p = e.problems("Main.hs");
    assert_eq!(p.len(), 1, "{p:?}");
    assert!(p[0].starts_with("19:") || p[0].starts_with("20:"), "{p:?}");
    // Everything else still has its type.
    assert!(e.hover("count xs", 0).contains("Map a Int"));
    assert!(e.hover("line <-", 0).contains("line :: String"));
    assert!(e.hover("sortBy c", 0).contains("[String] -> [String]"));
    e.edit("Main.hs", "(len\n", "(length line\n");
    assert_eq!(e.problems("Main.hs").len(), 1);
    e.edit("Main.hs", "(length line\n", "(length line)\n");
    assert_eq!(e.problems("Main.hs"), [""; 0]);
    e.edit("Main.hs", "(length line)", "(length line + line)");
    let p = e.problems("Main.hs");
    assert!(p.len() == 1 && p[0].starts_with("20:"), "{p:?}");
    e.edit("Main.hs", "module Main where", "module Main whe");
    assert!(!e.problems("Main.hs").is_empty());
    assert!(e.hover("area (", 0).contains("Shape -> Double"));
}

#[test]
fn missing_modules_do_not_hide_the_rest() {
    let mut e = Editor::new("missing", &[("Main.hs", "import Data.Nowhere (thing)\nimport Data.Char\n\nf x = thing (toUpper x)\ng = not 'c'\n")]);
    let p = e.problems("Main.hs");
    assert_eq!(p.len(), 2, "{p:?}");
    assert!(p[0].starts_with("1:") && p[1].starts_with("5:"), "{p:?}");
    assert!(e.hover("toUpper", 0).contains("Char -> Char"));
}

#[test]
fn unsaved_text_of_other_files_counts() {
    let mut e = project("unsaved");
    e.open("Data/Shape.hs");
    e.edit("Data/Shape.hs", "(Shape(..), area)", "(Shape(..))");
    while e.problems_now("Main.hs").is_empty() {
        e.next();
    }
    assert!(e.problems_now("Main.hs")[0].contains("area"));
    // Closing it goes back to the file on disk.
    e.tell("textDocument/didClose", obj! { "textDocument": obj! { "uri": e.uri("Data/Shape.hs") } });
    while !e.problems_now("Main.hs").is_empty() {
        e.next();
    }
}

#[test]
fn completion() {
    let mut e = project("completion");
    e.edit("Main.hs", "print (M.toList m)", "print (M.toL m li)");
    let v = e.complete("M.toL", 5);
    assert_eq!(labels(&v)[0], "toList");
    assert_eq!(v[0]["detail"].str(), Some("Map k a -> [(k, a)]"));
    // Local names come first.
    assert_eq!(labels(&e.complete(" li)", 3))[0], "line");
    // Something that is not imported yet, with the edit that imports it.
    e.edit("Main.hs", "sortBy compare [line]", "sortO");
    let v = e.complete("sortO)", 5);
    let i = v.iter().find(|i| i["label"].str() == Some("sortOn")).unwrap();
    assert_eq!(i["additionalTextEdits"][0]["newText"].str(), Some(", sortOn"));
    // Modules after `import`, without the library's own.
    e.edit("Main.hs", "import Data.Shape\n", "import Data.Shape\nimport Data.S\n");
    let v = e.complete("Data.S\n", 6);
    assert!(labels(&v).contains(&"Shape") && labels(&v).contains(&"Set"), "{:?}", labels(&v));
    e.edit("Main.hs", "import Data.S\n", "import S\n");
    let v = e.complete("import S\n", 8);
    assert!(labels(&v).iter().all(|l| !l.contains('.') || l.starts_with("System.")), "{:?}", labels(&v));
    // What a module exports, inside the import list.
    e.edit("Main.hs", "import S\n", "import Data.Char (toU)\n");
    assert_eq!(labels(&e.complete("toU)", 3)), ["toUpper"]);
}

#[test]
fn quick_fixes() {
    let mut e = project("fixes");
    e.edit("Main.hs", "grow s = s", "grow s = grwo (fromMaybe s (Set.lookupMin Set.empty))");
    let a = e.actions("grwo");
    assert_eq!(titles(&a), ["Change to `grow`"]);
    assert!(e.after(&a[0]["edit"], "Main.hs").contains("grow s = grow (from"));
    let a = e.actions("fromMaybe");
    let t = e.after(&a.iter().find(|a| a["title"].str() == Some("Import fromMaybe from Data.Maybe")).unwrap()["edit"], "Main.hs");
    // These are in no order, so the new one goes last.
    assert!(t.contains("import Data.Shape\nimport Data.Maybe (fromMaybe)\n"), "{t}");
    let a = e.actions("Set.empty");
    let t = e.after(&a.iter().find(|a| a["title"].str().unwrap().ends_with("from Data.Set")).unwrap()["edit"], "Main.hs");
    assert!(t.contains("\nimport qualified Data.Set as Set\n"), "{t}");
}

/// Names of the project's own modules, and where their import goes.
#[test]
fn auto_import() {
    let tools = "module Tools.Few (Few (..), Sized (..), few, (<+>), hid') where\n\ndata Few = One | Two Int\n\nclass Sized a where\n  size' :: a -> Int\n\nfew :: Few\nfew = One\n\n(<+>) :: Int -> Int -> Int\na <+> b = a + b\n\nhid' :: Int\nhid' = 1\n";
    let main = "module App where\n\nimport Data.Char (toUpper)\nimport Data.Map qualified as M (Map)\nimport System.IO\n\nx = HERE\n";
    let mut e = Editor::new("autoimport", &[
        ("App.hs", main), ("Tools/Few.hs", tools), ("Tools/User.hs", "module Tools.User where\n\nimport App\n\nfewer :: Int\nfewer = 1\n"),
        ("Main.hs", "import App\n\nmain = pure ()\n"), ("shsc.toml", "name = \"a\"\nversion = \"0.1.0\"\n"),
    ]);
    e.open("App.hs");
    let mut now = "HERE".to_string();
    // The titles for a name, and the imports after each.
    let mut fixes = |e: &mut Editor, name: &str| -> Vec<(String, String)> {
        e.edit("App.hs", &format!("x = {now}\n"), &format!("x = {name}\n"));
        now = name.into();
        let at = e.at("App.hs", &format!("x = {name}\n"), 4);
        let p = obj! {
            "textDocument": obj! { "uri": e.uri("App.hs") }, "range": obj! { "start": at.clone(), "end": at },
            "context": obj! { "diagnostics": Json::Arr(vec![]) },
        };
        let v = e.ask("textDocument/codeAction", p).items().to_vec();
        let v: Vec<&Json> = v.iter().filter(|a| a["title"].str().unwrap().starts_with("Import ")).collect();
        for (k, a) in v.iter().enumerate() {
            assert_eq!(a["isPreferred"] == Json::Bool(true), k == 0, "{a}");
        }
        v.iter().map(|a| {
            let t = e.after(&a["edit"], "App.hs");
            // What `shsc fmt` would do is done.
            assert_eq!(syntax::fmt::format(&t).unwrap(), t);
            (a["title"].str().unwrap().into(), t.lines().filter(|l| l.starts_with("import")).collect::<Vec<_>>().join("|"))
        }).collect()
    };
    let old = ["import Data.Char (toUpper)", "import Data.Map qualified as M (Map)", "import System.IO"];
    let with = |k: usize, l: &str| {
        let mut v = old.to_vec();
        v.insert(k, l);
        v.join("|")
    };
    let v = fixes(&mut e, "few");
    assert_eq!(v, [("Import few from Tools.Few".into(), with(3, "import Tools.Few (few)"))]);
    let v = fixes(&mut e, "Two");
    assert_eq!(v[0], ("Import Two from Tools.Few".into(), with(3, "import Tools.Few (Few (Two))")));
    assert_eq!(v[1], ("Import Few (..) from Tools.Few".into(), with(3, "import Tools.Few (Few (..))")));
    assert_eq!(fixes(&mut e, "hid'")[0].0, "Import hid' from Tools.Few");
    assert_eq!(fixes(&mut e, "1 <+> 2").len(), 0);
    assert_eq!(fixes(&mut e, "(<+>) 1 2")[0].1, with(3, "import Tools.Few ((<+>))"));
    // Tools.User imports this module.
    assert_eq!(fixes(&mut e, "fewer").len(), 0);
    let v = fixes(&mut e, "forM_");
    assert_eq!((v[0].0.as_str(), v[1].0.as_str()), ("Import forM_ from Control.Monad", "Import forM_ from Data.Foldable"));
    assert_eq!(v[0].1, with(0, "import Control.Monad (forM_)"));
    assert_eq!(fixes(&mut e, "isDigit")[0].1, with(0, "").replacen("|import Data.Char (toUpper)", "import Data.Char (isDigit, toUpper)", 1));
    assert_eq!(fixes(&mut e, "M.toList")[0].1, old.join("|").replace("M (Map)", "M (Map, toList)"));
    assert_eq!(fixes(&mut e, "L.sort")[0], ("Import L.sort from Data.List".into(), with(1, "import Data.List qualified as L")));

    // The same when completing, also after the other module has changed.
    std::fs::write(e.dir.join("Tools/Few.hs"), tools.replace("few ::", "fewest ::").replace("few =", "fewest =").replace("few,", "fewest,")).unwrap();
    fixes(&mut e, "fewe");
    let v = e.about("completion", "App.hs", "x = fewe", 8)["items"].items().to_vec();
    assert_eq!(labels(&v)[0], "fewest");
    assert_eq!(v[0]["additionalTextEdits"][0]["newText"].str(), Some("import Tools.Few (fewest)\n"));
    assert_eq!(v[0]["data"]["module"].str(), Some("Tools.Few"));
    assert_eq!(v[0]["data"]["file"].str(), Some(&e.dir.join("Tools/Few.hs").display().to_string()[..]));
}

/// A library's header, for a qualifier that looks like its name.
#[test]
fn auto_import_c() {
    let mut e = Editor::new("autoc", &[
        ("Main.hs", "main :: IO ()\nmain = V.twice 2 >>= print\n"), ("shsc.toml", "name = \"vecs\"\n\n[c-libs]\nvec = {sources = [\"c/vec.c\"]}\n"),
        ("c/vec.h", "int twice(int);\n"), ("c/vec.c", "int twice(int n) { return 2 * n; }\n"),
    ]);
    assert_eq!(e.problems("Main.hs").len(), 1);
    let a = e.actions("V.twice");
    assert_eq!(titles(&a), ["Import C \"vec.h\" as V"]);
    assert!(e.after(&a[0]["edit"], "Main.hs").starts_with("import C \"vec.h\" as V\n\nmain"));
}

/// A program's own settings count for its files and not for the others.
#[test]
fn programs_apart() {
    let toml = "name = \"a\"\nsource = \"src\"\nextensions = [\"NoImplicitPrelude\"]\n\n[[bins]]\nname = \"a\"\nmain = \"app/Main.hs\"\nextensions = []\n";
    let mut e = Editor::new("apart", &[
        ("shsc.toml", toml), ("app/Main.hs", "import Near\nimport Lib ()\nmain = print near\n"),
        ("app/Near.hs", "module Near where\nnear = length \"ab\"\n"), ("src/Lib.hs", "module Lib where\nlib = length \"ab\"\n"),
    ]);
    e.open("app/Near.hs");
    assert_eq!(e.problems("app/Near.hs"), [""; 0]);
    e.open("src/Lib.hs");
    let p = e.problems("src/Lib.hs");
    assert!(p.len() == 1 && p[0].contains("`length'"), "{p:?}");
}

/// A library that an import names, which the editor gets when it is told to.
#[test]
fn fetch_c() {
    let main = "import C \"github.com/a/geo@v1/geo.h\" as G\n\nmain :: IO ()\nmain = G.geo_by 5 >>= print\n";
    let (h, c) = ("int geo_by(int x);\n", "#include \"geo.h\"\nint geo_by(int x) { return 2 * x; }\n");
    let make = "libgeo.a: geo.o\n\tar rcs $@ $^\ninstall: libgeo.a\n\tmkdir -p $(PREFIX)/lib $(PREFIX)/include\n\tcp libgeo.a $(PREFIX)/lib\n\tcp geo.h $(PREFIX)/include\n";
    // The hash of the files is known only when they are there.
    let dir = pkg::store::temp(&std::env::temp_dir(), "geo");
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(dir.join("geo.h"), h).unwrap();
    std::fs::write(dir.join("geo.c"), c).unwrap();
    std::fs::write(dir.join("Makefile"), make).unwrap();
    let tree = pkg::store::tree_hash(&dir).unwrap();
    std::fs::remove_dir_all(&dir).unwrap();
    let commit = "c".repeat(40);
    let pin = format!("version = 1\n\n[[c-libs]]\nname = \"geo\"\nsource = \"github.com/a/geo\"\nref = \"v1\"\ncommit = \"{commit}\"\nchecksum = \"{tree}\"\n");
    let files = [
        ("Main.hs", main), ("home/store/geo/geo.h", h), ("home/store/geo/geo.c", c), ("home/store/geo/Makefile", make), ("home/refs/a+geo@v1", &pin),
        (&format!("home/archives/github+a+geo+{commit}"), &format!("geo {tree}\n")),
    ];
    let mut e = Editor::at_home("fetchc", &files, Some("home"));
    let p = e.problems("Main.hs");
    assert_eq!(p, ["1:github.com/a/geo has not been fetched yet; `shsc fetch github.com/a/geo@v1/geo.h' does that"]);
    let a = e.actions("import C");
    assert_eq!(titles(&a), ["Fetch github.com/a/geo@v1/geo.h"]);
    let c = &a[0]["command"];
    e.ask("workspace/executeCommand", obj! { "command": c["command"].clone(), "arguments": c["arguments"].clone() });
    while !e.problems("Main.hs").is_empty() {}
    assert!(e.asked.iter().any(|m| m["params"]["message"].str() == Some("github.com/a/geo@v1/geo.h is ready")));
    // The names of the header, and where they are written.
    assert!(e.hover("geo_by 5", 1).contains("CInt -> IO CInt"));
    assert_eq!(e.jump("implementation", "Main.hs", "geo_by 5", 1).0, "geo.c:2:4-10");
    assert_eq!(e.jump("declaration", "Main.hs", "geo_by 5", 1).0, "geo.h:1:4-10");
    // Only addresses of repositories are run.
    let bad = obj! { "command": c["command"].clone(), "arguments": vec!["fetch", "--update", ""] };
    assert!(!e.reply("workspace/executeCommand", bad)["error"].is_null());
}

/// Packages that a single file names, which the editor gets when it is told to.
#[test]
fn fetch_packages() {
    let cabal = "name: abc\nversion: 1.0\nbuild-type: Simple\nlibrary\n  exposed-modules: Abc\n  build-depends: base\n";
    let code = "module Abc (abc) where\n\nabc :: Int\nabc = 1\n";
    let dir = pkg::store::temp(&std::env::temp_dir(), "abc");
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(dir.join("Abc.hs"), code).unwrap();
    std::fs::write(dir.join("abc.cabal"), cabal).unwrap();
    let tree = pkg::store::tree_hash(&dir).unwrap();
    std::fs::remove_dir_all(&dir).unwrap();
    let (archive, hash) = ("a".repeat(64), pkg::fetch::sha256(cabal.as_bytes()));
    let main = "import \"abc@1.0\" Abc\nimport \"abc\" Abc qualified as A\n\nmain :: IO ()\nmain = print (abc + A.abc)\n";
    let files = [
        ("Main.hs", main), ("home/store/abc/Abc.hs", code), ("home/store/abc/abc.cabal", cabal), (&format!("home/cabal/{hash}.cabal"), cabal),
        (&format!("home/archives/{archive}"), &format!("abc {tree}\n")),
        ("shsc.toml.off", "name = \"p\"\n"),
    ];
    let mut e = Editor::at_home("fetchp", &files, Some("home"));
    let p = e.problems("Main.hs");
    let why = "this package has not been fetched yet; `shsc fetch abc@1.0' gets it";
    assert_eq!(p, [format!("1:{why}"), format!("2:{why}")]);
    assert_eq!(titles(&e.actions("import \"abc@")), ["Fetch abc@1.0"]);
    // What `shsc fetch' leaves behind.
    let file = std::fs::canonicalize(e.dir.join("Main.hs")).unwrap();
    let memory = e.dir.join(format!("home/files/Main-{}", &pkg::fetch::sha256(file.to_string_lossy().as_bytes())[..16]));
    std::fs::create_dir_all(&memory).unwrap();
    std::fs::write(memory.join("shsc.lock"), format!("version = 1\ndependencies = [\"abc\"]\n[[packages]]\nname = \"abc\"\nversion = \"1.0\"\nsource = \"hackage\"\nchecksum = \"{archive}\"\ncabal-checksum = \"{hash}\"\nrevision = 0\n")).unwrap();
    e.edit("Main.hs", "abc + ", "abc * ");
    assert_eq!(e.problems("Main.hs"), [""; 0]);
    assert!(e.hover("abc *", 1).contains("Int"));
    e.edit("Main.hs", "\"abc\" Abc", "\"abc@2\" Abc");
    assert!(e.problems("Main.hs")[0].contains("a program has one version of each package"));
    // In a project it is added there.
    std::fs::rename(e.dir.join("shsc.toml.off"), e.dir.join("shsc.toml")).unwrap();
    e.edit("Main.hs", "\"abc@2\" Abc", "\"abc@1.0\" Abc");
    while !e.problems("Main.hs").iter().all(|p| p.contains("`shsc install abc@1.0' adds it")) {}
    assert_eq!(titles(&e.actions("import \"abc@")), ["Add abc@1.0 to shsc.toml"]);
    let bad = |a: &str| obj! { "command": "shsc.getLibrary", "arguments": vec!["install", a, ""] };
    for a in ["--update", "../x", "abc --update", "a/b"] {
        assert!(!e.reply("workspace/executeCommand", bad(a))["error"].is_null(), "{a}");
    }
}

/// The editor may have less open than the project, and need not say what changes on disk.
#[test]
fn projects() {
    let mut e = Editor::new("projects", &[
        ("one/shsc.toml", "name = \"one\"\nversion = \"0.1.0\"\nexecutables = {one = {source-dirs = \"app\"}}\n"), ("one/app/Main.hs", "import Lib\nmain = print lib\n"),
        ("one/src/Lib.hs", "module Lib where\n\nlib :: Int\nlib = 1\n"), ("one/src/Use.hs", "module Use where\n\nimport Lib\n\nuse :: Int\nuse = lib\n"),
        ("two/shsc.toml", "name = \"two\"\nversion = \"0.1.0\"\n"), ("two/src/Lib.hs", "module Lib where\n\nlib :: Char\nlib = 'c'\n"),
        ("two/src/Main.hs", "module Main where\n\nimport Lib\nimport New\n\nmain :: IO ()\nmain = print (lib, new)\n"),
    ]);
    // Each file is part of the project around it.
    e.open("one/src/Use.hs");
    assert_eq!(e.problems("one/src/Use.hs"), [""; 0]);
    e.open("two/src/Main.hs");
    let p = e.problems("two/src/Main.hs");
    assert!(p.len() == 1 && p[0].contains("New"), "{p:?}");
    assert!(e.jump("definition", "two/src/Main.hs", "lib,", 1).1.ends_with("two/src/Lib.hs"));
    // Nobody tells the server of a new file, or of a change.
    std::fs::write(e.dir.join("two/src/New.hs"), "module New where\n\nnew :: Int\nnew = 1\n").unwrap();
    while !e.problems("two/src/Main.hs").is_empty() {}
    std::fs::write(e.dir.join("two/src/New.hs"), "module New where\n\nnewer :: Int\nnewer = 1\n").unwrap();
    while !e.problems("two/src/Main.hs").iter().any(|p| p.contains("`new'")) {}

    // Only a folder of the project is open.
    let root = e.uri("one/app");
    let mut small = Editor::new("projects-small", &[("empty", "")]);
    small.dir = e.dir.clone();
    small.ask("initialize", obj! { "rootUri": root, "capabilities": obj! {} });
    small.open("one/src/Use.hs");
    let uri = small.uri("one/src/Use.hs");
    let p = obj! { "textDocument": obj! { "uri": uri }, "position": small.at("one/src/Use.hs", "lib\n", 0), "context": obj! { "includeDeclaration": true } };
    let r = small.ask("textDocument/references", p);
    let mut files: Vec<&str> = r.items().iter().map(|x| x["uri"].str().unwrap().rsplit('/').next().unwrap()).collect();
    files.sort();
    files.dedup();
    assert!(files.contains(&"Lib.hs") && files.contains(&"Use.hs"), "{r}");
    assert!(r.items().iter().all(|x| x["uri"].str().unwrap().contains("/one/")), "{r}");
}

#[test]
fn renaming() {
    let mut e = project("rename");
    let r = e.rename("area (", "size");
    assert!(e.after(&r["result"], "Main.hs").contains("print (size (grow"));
    let shape = e.after(&r["result"], "Data/Shape.hs");
    assert_eq!(shape, SHAPE.replace("area", "size"));
    let r = e.rename("radius", "rad");
    assert_eq!(e.after(&r["result"], "Main.hs"), MAIN.replace("radius", "rad"));
    let r = e.rename("r }", "q");
    assert_eq!(e.after(&r["result"], "Main.hs"), MAIN.replace("= r }", "= q }").replace("= r *", "= q *"));
    // Would change the meaning, is not a name, or is not ours.
    for (s, new) in [("line]", "m"), ("k - 1", "go"), ("grow s", "Grow"), ("grow s", "let"), ("mapM_", "each")] {
        let r = e.rename(s, new);
        if (s, new) != ("line]", "m") {
            assert!(r["error"]["message"].str().is_some(), "{s} to {new}: {r}");
        }
    }
}

#[test]
fn argument_help() {
    let mut e = project("arguments");
    let r = e.about("signatureHelp", "Main.hs", "sortBy compare ", 15);
    assert_eq!(r["signatures"][0]["label"].str(), Some("sortBy :: (a -> a -> Ordering) -> [a] -> [a]"));
    assert_eq!(r["activeParameter"].num(), Some(1));
}

#[test]
fn protocol() {
    let mut e = project("protocol");
    let r = e.reply("textDocument/unheardOf", obj! { "textDocument": obj! { "uri": e.uri("Main.hs") } });
    assert_eq!(r["error"]["code"].to_string(), "-32601");
    e.tell("$/setTrace", obj! {});
    assert!(e.reply("shutdown", Json::Null)["result"].is_null());
    e.tell("exit", Json::Null);
    assert_eq!(e.server.wait().unwrap().code(), Some(0));
}

#[test]
fn packages_of_a_project() {
    // A package where `shsc install` would have put it.
    let home = Path::new(env!("CARGO_TARGET_TMPDIR")).join("lsp/packages-home");
    let _ = std::fs::remove_dir_all(&home);
    let put = |f: &str, t: &str| {
        std::fs::create_dir_all(home.join(f).parent().unwrap()).unwrap();
        std::fs::write(home.join(f), t).unwrap();
    };
    let cabal = "cabal-version: 2.4\nname: nice\nversion: 1.0\nlibrary\n  exposed-modules: Data.Nice\n  build-depends: base\n  default-language: Haskell2010\n";
    put("tmp/nice.cabal", cabal);
    put("tmp/Data/Nice.hs", "module Data.Nice where\n\n-- | As it was.\nnice :: a -> a\nnice x = x\n");
    let tree = pkg::store::tree_hash(&home.join("tmp")).unwrap();
    let entry = format!("nice-1.0-{}", &tree[..16]);
    std::fs::create_dir_all(home.join("store")).unwrap();
    std::fs::rename(home.join("tmp"), home.join("store").join(&entry)).unwrap();
    let (archive, hash) = (pkg::fetch::sha256(b"nice"), pkg::fetch::sha256(cabal.as_bytes()));
    put(&format!("archives/{archive}"), &format!("{entry} {tree}\n"));
    put(&format!("cabal/{hash}.cabal"), cabal);
    std::env::set_var("SHSC_HOME", &home);

    let main = "import Data.Nice\n\nmain = print (nice 'c')\n";
    let mut e = Editor::new("packages", &[("Main.hs", main), ("shsc.toml", "name = \"p\"\nversion = \"0.1\"\n\n[dependencies]\nnice = \"==1.0\"\n")]);
    // Nothing has been fetched for it yet, and the editor does not do that.
    let p = e.problems("Main.hs");
    assert!(p.len() == 1 && p[0].contains("Data.Nice"), "{p:?}");
    assert!(e.asked.iter().any(|m| m["params"]["message"].str().is_some_and(|m| m.contains("shsc install"))));
    assert!(!e.dir.join("shsc.lock").exists());

    let l = pkg::project::Lock::parse(&format!("version = 1\ndependencies = [\"nice\"]\n[[packages]]\nname = \"nice\"\nversion = \"1.0\"\nsource = \"hackage\"\nchecksum = \"{archive}\"\ncabal-checksum = \"{hash}\"\nrevision = 0\n")).unwrap();
    l.save(&e.dir).unwrap();
    e.edit("Main.hs", "'c'", "'d'");
    assert_eq!(e.problems("Main.hs"), [""; 0]);
    let s = e.hover("nice '", 0);
    assert!(s.contains("nice :: a -> a") && s.contains("As it was."), "{s}");
    let d = e.about("definition", "Main.hs", "nice '", 0);
    assert!(d["uri"].str().unwrap().ends_with("/Data/Nice.hs"), "{d}");
    e.edit("Main.hs", "import Data.Nice\n", "import Data.Nice\nimport Data.N\n");
    assert!(labels(&e.complete("Data.N\n", 6)).contains(&"Nice"));
    // Its names can be imported from where they are not yet.
    e.edit("Main.hs", "import Data.Nice\nimport Data.N\n", "");
    assert_eq!(e.problems("Main.hs").len(), 1);
    let a = e.actions("nice '");
    assert_eq!(titles(&a), ["Import nice from Data.Nice"]);
    assert!(e.after(&a[0]["edit"], "Main.hs").contains("import Data.Nice (nice)\n"));
}

/// Looking at a project runs nothing of its packages; building it does.
#[test]
fn packages_with_splices() {
    let tmp = Path::new(env!("CARGO_TARGET_TMPDIR")).join("lsp/made-package");
    let _ = std::fs::remove_dir_all(&tmp);
    std::fs::create_dir_all(tmp.join("Data")).unwrap();
    let ran = Path::new(env!("CARGO_TARGET_TMPDIR")).join("lsp/made-ran");
    let _ = std::fs::remove_file(&ran);
    let cabal = "cabal-version: 2.4\nname: made\nversion: 1.0\nlibrary\n  exposed-modules: Data.Made\n  build-depends: base, template-haskell\n  default-language: Haskell2010\n";
    let made = format!(
        "{{-# LANGUAGE TemplateHaskell #-}}\nmodule Data.Made where\nimport Language.Haskell.TH\n\n$(runIO (writeFile {:?} \"\") >> [d| made :: Int; made = 1 |])\n",
        ran.to_str().unwrap()
    );
    std::fs::write(tmp.join("made.cabal"), cabal).unwrap();
    std::fs::write(tmp.join("Data/Made.hs"), &made).unwrap();
    let tree = pkg::store::tree_hash(&tmp).unwrap();
    let entry = format!("made-1.0-{}", &tree[..16]);
    let (archive, hash) = (pkg::fetch::sha256(b"made"), pkg::fetch::sha256(cabal.as_bytes()));
    let lock = format!("version = 1\ndependencies = [\"made\"]\n[[packages]]\nname = \"made\"\nversion = \"1.0\"\nsource = \"hackage\"\nchecksum = \"{archive}\"\ncabal-checksum = \"{hash}\"\nrevision = 0\n");
    let files = [
        ("Main.hs".to_string(), "import Data.Made\n\nmain :: IO ()\nmain = print (made + 1)\n".to_string()),
        ("shsc.toml".into(), "name = \"p\"\nversion = \"0.1\"\n\n[dependencies]\nmade = \"==1.0\"\n".into()),
        ("shsc.lock".into(), lock),
        (format!("home/store/{entry}/made.cabal"), cabal.into()),
        (format!("home/store/{entry}/Data/Made.hs"), made),
        (format!("home/archives/{archive}"), format!("{entry} {tree}\n")),
        (format!("home/cabal/{hash}.cabal"), cabal.into()),
    ];
    let files: Vec<(&str, &str)> = files.iter().map(|(f, t)| (&f[..], &t[..])).collect();
    let mut e = Editor::at_home("made", &files, Some("home"));
    // What the splice would define is not known, and is not held against the file.
    assert_eq!(e.problems("Main.hs"), [""; 0]);
    e.edit("Main.hs", "+ 1", "+ 2");
    assert_eq!(e.problems("Main.hs"), [""; 0]);
    let shsc = |args: &[&str]| Command::new(env!("CARGO_BIN_EXE_shsc")).args(args).env("SHSC_HOME", e.dir.join("home")).current_dir(&e.dir).output().unwrap();
    let o = shsc(&["lint", "Main.hs"]);
    assert!(o.status.success(), "{o:?}");
    assert!(!ran.exists());
    let o = shsc(&["run", "Main.hs"]);
    assert_eq!(String::from_utf8_lossy(&o.stdout), "2\n", "{o:?}");
    assert!(ran.exists());
}

#[test]
fn formatting() {
    let mut e = Editor::new("formatting", &[("Main.hs", "module Main where\n\nf x  =  x+1 -- é\n\nmain = print (f 1)\n")]);
    let uri = e.uri("Main.hs");
    let ask = |e: &mut Editor| e.ask("textDocument/formatting", obj! { "textDocument": obj! { "uri": uri.clone() } });
    let r = ask(&mut e);
    assert_eq!(r.items().len(), 1, "{r}");
    assert_eq!(r[0]["newText"].str(), Some("f x = x + 1 -- é\n"));
    assert_eq!((r[0]["range"]["start"]["line"].num(), r[0]["range"]["end"]["line"].num()), (Some(2), Some(3)));
    e.edit("Main.hs", "f x  =  x+1", "f x = x + 1");
    assert_eq!(ask(&mut e).items().len(), 0);
    // Unfinished code stays as it is.
    e.edit("Main.hs", "f x = x + 1", "f x  = (x");
    assert!(ask(&mut e).is_null());
}

#[test]
fn advice() {
    let main = "import Data.List (nub, sort)\n\nmain :: IO ()\nmain = print (first (nub [1 :: Int]))\n\nfirst :: [a] -> a\nfirst (x : _) = x\n";
    let mut e = Editor::new("advice", &[("Main.hs", main)]);
    assert_eq!(e.problems("Main.hs"), [""; 0]);
    assert_eq!(e.advice("Main.hs"), ["`sort' is imported from `Data.List' but not used", "`first' has no match for: []"]);
    let fix = e.actions("sort");
    assert!(fix.iter().any(|a| a["title"].str() == Some("Remove what is not used")), "{fix:?}");
    // Errors come first; advice waits until they are gone.
    e.edit("Main.hs", "= x\n", "= y\n");
    assert_eq!((e.problems("Main.hs").len(), e.advice("Main.hs").len()), (1, 0));
}

const LAMP: &str = "#define DIM 3
typedef struct Lamp { int watts; } Lamp; // hangs somewhere
/* Changes how bright it is. */
static inline Lamp LampTurn(Lamp l, int by) { l.watts += by; return l; }
void lamp_ring(const char *who); // needs a library
";
const LAMPS: &str = "module Main where

import C \"lamp.h\" as L
import C \"lamp.h\" (Lamp)

main :: IO ()
main = do
  l <- L.lampTurn (L.Lamp 40) L.DIM
  print (L.lamp_watts l)
";

#[test]
fn c_headers() {
    let mut e = Editor::new("c", &[("Main.hs", LAMPS), ("lamp.h", LAMP), ("shsc.toml", "name = \"lamps\"\nversion = \"0.1.0\"\n")]);
    assert_eq!(e.problems("Main.hs"), [""; 0]);
    let h = e.hover("lampTurn", 2);
    assert!(h.contains("\n\nChanges how bright it is.\n\n"), "{h}");
    assert!(h.contains("lampTurn :: Lamp -> CInt -> IO Lamp") && h.contains("```c\nstatic inline Lamp LampTurn(Lamp l, int by)"), "{h}");
    assert!(h.contains("*Declared in `lamp.h`, line 4*"), "{h}");
    assert!(e.hover("Lamp 40", 1).contains("struct Lamp { int watts; }"));
    assert!(e.hover("DIM", 1).contains("#define DIM 3"));
    assert!(e.hover("lamp.h", 1).contains("#include \"lamp.h\""));

    let d = e.about("declaration", "Main.hs", "lampTurn", 1);
    assert_eq!(d["uri"].str(), Some(&e.uri("lamp.h")[..]));
    let from = |d: &Json| (d["range"]["start"]["line"].num(), d["range"]["start"]["character"].num(), d["range"]["end"]["character"].num());
    assert_eq!(from(&d), (Some(3), Some(19), Some(27)));
    assert_eq!(from(&e.about("declaration", "Main.hs", "lamp_watts", 1)), (Some(1), Some(26), Some(31)));
    // Names of the header are not ours to change.
    assert!(!e.rename("lampTurn", "x")["error"].is_null());

    e.edit("Main.hs", "print (L.lamp_watts l)", "L.la");
    let v = e.complete("L.la", 4);
    let l = labels(&v);
    assert!(l.contains(&"lampTurn") && l.contains(&"lamp_ring") && l.contains(&"lamp_watts"), "{l:?}");
    let ring = v.iter().find(|i| i["label"].str() == Some("lamp_ring")).unwrap();
    assert_eq!(ring["detail"].str(), Some("CStr s1 => s1 -> IO ()"));

    // Declared, but nothing to link.
    e.edit("Main.hs", "L.la\n", "L.lamp_ring \"x\"\n");
    let p = e.problems("Main.hs");
    assert_eq!(p, ["3:`lamp.h' declares `lamp_ring', but no linked library has it; add the library with `shsc link LIBRARY', such as `shsc link lamp'"]);
    // The header is read again when it changes.
    std::fs::write(e.dir.join("lamp.h"), LAMP.replace("void lamp_ring(const char *who);", "static inline void lamp_ring(const char *who) {}")).unwrap();
    e.edit("Main.hs", "\"x\"", "\"y\"");
    assert_eq!(e.problems("Main.hs"), [""; 0]);

    e.edit("Main.hs", "\"lamp.h\" as", "\"lamb.h\" as");
    let p = e.problems("Main.hs");
    assert!(p[0].starts_with("3:could not find the C header `lamb.h'") && p[0].contains("shsc link lamb"), "{p:?}");
    e.edit("Main.hs", "\"lamb.h\" as", "\"lamp.h\" as");
    assert_eq!(e.problems("Main.hs"), [""; 0]);
    // What `shsc link` writes counts without an edit.
    std::fs::write(e.dir.join("shsc.toml"), "name = \"lamps\"\nversion = \"0.1.0\"\n\n[c-libs]\nnosuchlamp = \"*\"\n").unwrap();
    assert_eq!(e.problems("Main.hs"), ["3:Could not find C library 'nosuchlamp' via pkg-config or -lnosuchlamp"]);
}

/// Something unknown is said once, and not again as what follows from it.
#[test]
fn unknown_names() {
    let main = "module Main where\n\ng (Bug l) = l\n\nmain :: IO ()\nmain = print (g 1)\n";
    let mut e = Editor::new("unknown", &[("Main.hs", main)]);
    assert_eq!(e.problems("Main.hs"), ["3:data constructor not in scope: `Bug'"]);
    // These have brought the server down.
    let two = "module Main where\n\nclass M a where\n  len :: a -> Int\n\nclass (M a)\n\ninstance M Int where len _ = 1\n\nmain :: IO ()\nmain = print (len (1 :: Int))\n";
    let mut e = Editor::new("unknown3", &[("Main.hs", two)]);
    assert_eq!(e.problems("Main.hs").len(), 1);
    assert!(e.hover("len (1", 1).contains("len ::"));
    let list = "module Main where\n\nimport Data.List (sort (IO (..)), forall a. nub)\n\nmain :: IO ()\nmain = print (length [1])\n";
    let mut e = Editor::new("unknown4", &[("Main.hs", list)]);
    assert!(e.problems("Main.hs")[0].starts_with("3:parse error"));
    assert!(e.hover("length", 1).contains("length ::"));
    let io = "module Main where\n\nforeign import ccall \"wrapper\" mk :: (Int -> Int) -> IO\n\nmain :: IO ()\nmain = print 1\n";
    let mut e = Editor::new("unknown5", &[("Main.hs", io)]);
    assert!(e.problems("Main.hs")[0].starts_with("3:`IO' needs 1 more argument"));
    // An equality that has to wait is reported where it comes from.
    let late = "{-# LANGUAGE TypeFamilies #-}\nmodule Main where\n\ntype family Swap a\n\ninner :: a -> Swap a\ninner x y = \"abc\"\n\nmain :: IO ()\nmain = print 1\n";
    let mut e = Editor::new("unknown8", &[("Main.hs", late)]);
    assert!(e.problems("Main.hs")[0].starts_with("7:couldn't match type `Swap a'"));
    // Two constraints that contradict each other kept the checker busy without end.
    let two = "module Main where\n\nclass Monad m => Has s m | m -> s where\n  put :: s -> m ()\n\nboth = \\() -> put 'x' >> put True\n\nmain :: IO ()\nmain = print 1\n";
    let mut e = Editor::new("unknown7", &[("Main.hs", two)]);
    assert!(e.problems("Main.hs")[0].contains("which a functional dependency asks for"));
    let own = "module Main where\n\nclass Monad m => Has s m | m -> s where\n  got :: m s\n\ninstance Has s m => Has s (Wrap m) where\n  got = Wrap got\n\nmain :: IO ()\nmain = print 1\n";
    let mut e = Editor::new("unknown6", &[("Main.hs", own)]);
    assert_eq!(e.problems("Main.hs"), ["6:type constructor or class not in scope: `Wrap'", "7:data constructor not in scope: `Wrap'"]);
    // A wrong instance is no reason to find fault with the library.
    let text = |of: &str| format!("{{-# LANGUAGE TypeFamilies #-}}\nmodule Main where\nimport GHC.IsList (IsList (..))\n\ntype instance Item {of} = Int\n\nmain :: IO ()\nmain = print (toList [1 :: Int, 2])\n");
    for (of, want) in [("Bag", "5:type constructor or class not in scope: `Bag'"), ("[a]", "5:conflicting instances of the family `Item'")] {
        let mut e = Editor::new("unknown2", &[("Main.hs", &text(of)[..])]);
        assert_eq!(e.problems("Main.hs"), [want]);
    }
}

/// Places are those in the file on disk, not in what the preprocessor makes of it.
#[test]
fn preprocessed() {
    let cpp = "{-# LANGUAGE CPP #-}\n#define TWICE(x) (x + x)\n#if defined(mingw32_HOST_OS) && some_more_words_to_make_this_long\nmodule Cpp where\nold = 1\n#else\nmodule Cpp where\n#endif\n\n-- | It has a comment.\nfar :: Int\nfar = TWICE(near) + near\n\nnear :: Int\nnear = 2\n\n#if 0\nhalf = 1\n#else\nhalf = 2\n#endif\n";
    let main = "module Main where\n\nimport Cpp\nimport Foreign.C.Types (CInt)\nimport Lit\n\none :: CInt\none = 1\n\nmain :: IO ()\nmain = print (one, far, near, half, lit)\n";
    let lit = "Prose that says lit, and a lot more than that.\n\n> module Lit where\n>\n> lit :: Int\n> lit = 3\n";
    let mut e = Editor::new("cpp", &[("Main.hs", main), ("Cpp.hs", cpp), ("Lit.lhs", lit)]);
    assert_eq!(e.problems("Main.hs"), [""; 0]);
    let text = |e: &Editor, d: &Json, all: &str| {
        let (a, b) = (&d["range"]["start"], &d["range"]["end"]);
        assert_eq!(a["line"], b["line"], "{d}");
        let l = all.lines().nth(a["line"].num().unwrap()).unwrap();
        let _ = e;
        l[a["character"].num().unwrap()..].to_string()[..b["character"].num().unwrap() - a["character"].num().unwrap()].to_string() + "|" + l
    };
    // In the import list and in a type.
    let types = std::fs::read_to_string(concat!(env!("CARGO_MANIFEST_DIR"), "/../../lib/Foreign/C/Types.hs")).unwrap();
    for at in ["CInt)", "CInt\n"] {
        let d = e.about("definition", "Main.hs", at, 1);
        assert!(text(&e, &d, &types).starts_with("CInt|newtype CInt = "), "{d}");
    }
    for (n, want) in [("far,", "far|far = "), ("near,", "near|near = 2"), ("half,", "half|half = 2")] {
        let d = e.about("definition", "Main.hs", n, 1);
        assert_eq!(d["uri"].str(), Some(&e.uri("Cpp.hs")[..]));
        assert!(text(&e, &d, cpp).starts_with(want), "{n}: {}", text(&e, &d, cpp));
    }
    let d = e.about("definition", "Main.hs", "lit)", 1);
    assert!(text(&e, &d, lit).starts_with("lit|> lit = 3"), "{d}");
    assert!(e.hover("far,", 1).contains("It has a comment."));

    let p = obj! { "textDocument": obj! { "uri": e.uri("Main.hs") }, "position": e.at("Main.hs", "near,", 1), "context": obj! { "includeDeclaration": true } };
    let r = e.ask("textDocument/references", p);
    let mut lines: Vec<String> = r.items().iter().map(|x| text(&e, x, if x["uri"].str().unwrap().ends_with("Cpp.hs") { cpp } else { main })).collect();
    lines.sort();
    lines.dedup();
    assert!(lines.iter().all(|l| l.starts_with("near|")) && lines.len() == 4, "{lines:?}");

    // A quick fix keeps the `#if` lines, which the compiler does not see.
    let own = "{-# LANGUAGE CPP #-}\nmodule Own where\n\nimport Data.Char (ord)\n#if 1\nimport Data.Maybe (fromMaybe)\n#endif\nimport Data.List (nub)\n\n#define ONE 1\nx = sort [ONE, ord 'a', fromMaybe 1 Nothing]\ny = nub [ONE]\n";
    std::fs::write(e.dir.join("Own.hs"), own).unwrap();
    e.open("Own.hs");
    let p = obj! { "textDocument": obj! { "uri": e.uri("Own.hs") }, "range": obj! { "start": e.at("Own.hs", "sort", 1), "end": e.at("Own.hs", "sort", 1) }, "context": obj! { "diagnostics": vec![Json::Null; 0] } };
    let r = e.ask("textDocument/codeAction", p);
    let fix = r.items().iter().find(|a| a["title"].str().is_some_and(|t| t.starts_with("Import sort from Data.List"))).unwrap_or_else(|| panic!("{r}")).clone();
    let Json::Obj(changes) = &fix["edit"]["changes"] else { panic!("{fix}") };
    let edit = &changes[0].1.items()[0];
    assert_eq!((edit["range"]["start"].clone(), edit["newText"].str()), (edit["range"]["end"].clone(), Some(", sort")), "{edit}");
    assert_eq!(edit["range"]["start"]["line"].num(), Some(7), "{edit}");

    // One is in code that is left out here, the others are not.
    let bad = e.rename("half,", "whole");
    assert!(bad["error"]["message"].str().is_some_and(|m| m.contains("preprocessor leaves the code out")), "{bad}");
    for (n, new) in [("near,", "close"), ("lit)", "literal")] {
        let r = e.rename(n, new);
        assert!(r["error"].is_null(), "{n}: {r}");
        for (uri, edits) in match &r["result"]["changes"] { Json::Obj(v) => v.clone(), x => panic!("{x}") } {
            let all = if uri.ends_with("Cpp.hs") { cpp } else if uri.ends_with("Lit.lhs") { lit } else { main };
            for x in edits.items() {
                assert!(text(&e, x, all).starts_with(&format!("{}|", &n[..n.len() - 1])), "{x}");
            }
        }
    }
}

/// The header's comments are there while completing, on hover and in the binding.
#[test]
fn c_comments() {
    let h = "// A point on the screen\ntypedef struct Spot {\n    float x;                // How far right\n    float y;  // How far down\n} Spot;\n\
        #define LIMIT 40            // The most there can be\n#define PLAIN 1\ntypedef enum {\n    MODE_ON = (1 << 2),    // Set to be on\n    MODE_OFF        // Set to be off\n} Mode;\n\
        static inline void BeginAll(void) {}   // Starts everything\n/* Ends everything,\n * at once. */\nstatic inline void EndAll(Spot at) {}\nvoid Bare(void);\nextern void BeginNow(void);    // Starts, see \"now\"\n";
    let main = "import C \"spot.h\" as S\n\nmain :: IO ()\nmain = do\n  S.beginAll\n  S.endAll (S.Spot 1 2)\n  print (S.LIMIT, S.MODE_ON, S.spot_x (S.Spot 1 2))\n";
    let mut e = Editor::new("ccomments", &[("Main.hs", main), ("spot.h", h), ("shsc.toml", "name = \"spots\"\n")]);
    assert_eq!(e.problems("Main.hs"), [""; 0]);
    for (n, want) in [("beginAll", "Starts everything"), ("endAll", "Ends everything,\nat once."), ("LIMIT", "The most there can be"), ("MODE_ON", "Set to be on"), ("spot_x", "How far right"), ("Spot", "A point on the screen")] {
        let t = e.hover(n, 1);
        assert!(t.contains(&format!("```\n\n{want}\n\n")), "{n}: {t}");
    }
    e.edit("Main.hs", "S.beginAll\n", "S.be\n");
    let doc = |e: &mut Editor, word: &str, name: &str| {
        let v = e.complete(word, word.len());
        let i = v.iter().find(|i| i["label"].str() == Some(name)).unwrap_or_else(|| panic!("no {name}")).clone();
        let r = e.ask("completionItem/resolve", i.clone());
        (i["kind"].num(), r["documentation"]["value"].str().unwrap_or("").to_string())
    };
    assert_eq!(doc(&mut e, "S.be", "beginNow"), (Some(3), "```c\nextern void BeginNow(void)\n```\n\nStarts, see \"now\"".into()));
    assert_eq!(doc(&mut e, "S.be", "beginAll").0, Some(3));
    assert_eq!(e.hover("LIMIT", 1).matches("The most").count(), 1);
    let mut was = "S.be";
    for (word, name, want) in [("S.en", "endAll", "\n\nEnds everything,\nat once."), ("S.LI", "LIMIT", "\n\nThe most there can be"), ("S.PL", "PLAIN", "#define PLAIN 1\n```"), ("S.MO", "MODE_ON", "\n\nSet to be on"),
        ("S.MOD", "MODE_OFF", "\n\nSet to be off"), ("S.sp", "spot_y", "\n\nHow far down"), ("S.Sp", "Spot", "\n\nA point on the screen"), ("S.ba", "bare", "void Bare(void)\n```")] {
        e.edit("Main.hs", &format!("{was}\n"), &format!("{word}\n"));
        was = word;
        let (kind, d) = doc(&mut e, word, name);
        assert!(d.ends_with(want), "{name}: {d}");
        assert_eq!(kind == Some(21), matches!(name, "LIMIT" | "PLAIN" | "MODE_ON" | "MODE_OFF"), "{name}: {kind:?}");
    }
}

/// C that is built from source: nothing is built for the editor, and nothing is said
/// to be missing because of that.
#[test]
fn c_files() {
    let main = "import C \"cbits/vec.h\" as V\nimport C \"own.c\" as O\n\nmain :: IO ()\nmain = do\n  V.twice 2 >>= print\n  O.triple 2 >>= print\n";
    let toml = "name = \"vecs\"\n\n[c-libs]\nvec = {sources = [\"cbits/vec.c\"]}\n";
    let mut e = Editor::new("cfiles", &[
        ("Main.hs", main), ("shsc.toml", toml), ("cbits/vec.h", "int twice(int);\n"), ("cbits/vec.c", "int twice(int n) { return 2 * n; }\n"),
        ("own.c", "static int hidden(int n) { return n; }\n// Three times.\nint triple(int n) { return 3 * hidden(n); }\nint gone(int);\n"),
    ]);
    assert_eq!(e.problems("Main.hs"), [""; 0]);
    let d = e.about("implementation", "Main.hs", "triple", 1);
    assert_eq!((d["uri"].str(), d["range"]["start"]["line"].num()), (Some(&e.uri("own.c")[..]), Some(2)));
    e.edit("Main.hs", "O.triple 2", "O.hidden 2");
    assert!(e.problems("Main.hs")[0].contains("not in scope"));
    e.edit("Main.hs", "O.hidden 2", "O.gone 2");
    assert!(e.problems("Main.hs")[0].starts_with("2:`own.c' declares `gone', but no linked library has it"));
    e.edit("Main.hs", "O.gone 2", "O.triple 2");
    assert_eq!(e.problems("Main.hs"), [""; 0]);
    std::fs::write(e.dir.join("own.c"), "int triple(int n) { return m; }\n").unwrap();
    e.edit("Main.hs", "O.triple 2", "O.triple 3");
    let p = e.problems("Main.hs");
    assert!(p[0].starts_with("2:clang cannot read `own.c': ") && p[0].contains("own.c:1:28: error: use of undeclared identifier 'm'"), "{p:?}");
}

/// The implementation of a C function is its body, and the declaration is in the header.
#[test]
fn c_bodies() {
    let main = "import C \"vec.h\" as V\n\nmain :: IO ()\nmain = do\n  V.twice 2 >>= print\n  V.vec_len 2 >>= print\n  V.where_am_i\n  V.inside 2 >>= print\n  print V.LIMIT\n  V.gone\n";
    let toml = "name = \"vecs\"\n\n[c-libs]\nvec = {sources = [\"c/vec.c\", \"c/other.c\"], cflags = \"-DGOOD\"}\n";
    let header = "#define LIMIT 3\nint twice(int);\nint vec_len(int);\nvoid where_am_i(void);\nstatic inline int inside(int n) { return n; }\nvoid gone(void);\n";
    let other = "static int twice(int n) { return n; }\nint other(void) { return twice(1); }\n";
    let vec = "#include \"vec.h\"\n#define FN(name) int vec_##name(int n)\n#ifdef GOOD\n#include \"good.c\"\n#else\n#include \"bad.c\"\n#endif\n/* twice() */\nint\ntwice(int n)\n{\n  return 2 * n;\n}\n  FN(len) { return n; }\n";
    let mut e = Editor::new("cbodies", &[
        ("Main.hs", main), ("shsc.toml", toml), ("c/vec.h", header), ("c/other.c", other), ("c/vec.c", vec),
        ("c/good.c", "\nvoid where_am_i(void) {}\n"), ("c/bad.c", "void where_am_i(void) {}\n"),
    ]);
    e.problems("Main.hs");
    let view = e.jump("definition", "Main.hs", "twice", 1).1;
    e.open(&view);
    let mut to = |kind: &str, name: &str| e.jump(kind, "Main.hs", name, 1).0;
    let all = [
        ("twice", "vec.c:10:0-5"), ("vec_len", "vec.c:14:2-23"), ("where_am_i", "good.c:2:5-15"),
        // Only in the header.
        ("inside", "vec.h:5:18-24"), ("LIMIT", "vec.h:1:8-13"), ("gone", "vec.h:6:5-9"),
    ];
    for (name, c) in all {
        assert_eq!(to("implementation", name), c);
        assert!(to("definition", name).starts_with("Vec.hs:"), "{name}");
    }
    assert_eq!(to("declaration", "twice"), "vec.h:2:4-9");
    assert_eq!(to("declaration", "main ="), "Main.hs:4:0-4");
    std::fs::write(e.dir.join("c/vec.c"), vec.replace("int\ntwice", "int twice")).unwrap();
    let d = e.about("implementation", "Main.hs", "twice", 1);
    assert_eq!(d["range"]["start"]["line"].num(), Some(8));
    // The same from the binding.
    std::fs::write(e.dir.join("c/vec.c"), vec).unwrap();
    for (name, c) in all {
        for kind in ["definition", "implementation"] {
            assert_eq!(e.jump(kind, &view, &format!("{name} ::"), 1).0, c);
        }
    }
    assert_eq!(e.jump("declaration", &view, "twice ::", 1).0, "vec.h:2:4-9");
}

/// Definition goes to the Haskell side of `import C` first.
#[test]
fn c_bindings() {
    let mut e = Editor::new("cview", &[("Main.hs", LAMPS), ("lamp.h", LAMP), ("shsc.toml", "name = \"lamps\"\nversion = \"0.1.0\"\n")]);
    assert_eq!(e.problems("Main.hs"), [""; 0]);
    let (at, view) = e.jump("definition", "Main.hs", "lampTurn", 1);
    let text = std::fs::read_to_string(&view).unwrap();
    let place = |s: &str, skip: usize, name: &str| {
        let i = text.find(s).unwrap_or_else(|| panic!("no {s} in {text}")) + skip;
        let col = i - text[..i].rfind('\n').map_or(0, |n| n + 1);
        format!("Lamp.hs:{}:{col}-{}", text[..i].matches('\n').count() + 1, col + name.len())
    };
    assert_eq!(at, place("lampTurn :: Lamp -> CInt -> IO Lamp\n", 0, "lampTurn"));
    assert_eq!(e.jump("definition", "Main.hs", "lamp_watts", 1).0, place("lamp_watts :: CInt", 0, "lamp_watts"));
    assert_eq!(e.jump("definition", "Main.hs", "DIM", 1).0, place("pattern DIM :: Num a => a", 8, "DIM"));
    assert_eq!(e.jump("definition", "Main.hs", "Lamp 40", 1).0, place("data Lamp = Lamp", 12, "Lamp"));
    assert_eq!(e.jump("definition", "Main.hs", "lamp.h", 1).0, place("module Lamp", 7, "Lamp"));
    assert!(std::fs::metadata(&view).unwrap().permissions().readonly());

    // It is only there to be read.
    e.open(&view);
    assert_eq!(e.problems(&view), [""; 0]);
    assert_eq!(e.advice(&view), [""; 0]);
    let doc = obj! { "textDocument": obj! { "uri": e.uri(&view) } };
    for m in ["codeLens", "documentSymbol", "formatting"] {
        assert!(e.ask(&format!("textDocument/{m}"), doc.clone()).is_null(), "{m}");
    }
    assert!(e.about("completion", &view, "lampTurn ::", 3).is_null());
    assert_eq!(e.jump("definition", &view, "lampTurn ::", 1).0, "lamp.h:4:19-27");
    assert_eq!(e.jump("definition", &view, "Lamp -> CInt", 1).0, place("data Lamp", 5, "Lamp"));
    assert_eq!(e.jump("definition", &view, "data Lamp", 6).0.split(':').next(), Some("lamp.h"));
    assert_eq!(e.jump("definition", &view, "module Lamp", 8).0, "lamp.h:1:0-0");
    assert!(e.about("definition", &view, "CInt -> IO", 1).is_null());
    assert!(e.about("hover", &view, "lampTurn ::", 1)["contents"]["value"].str().unwrap().contains("Lamp LampTurn(Lamp l, int by)"));

    // Editing goes on in the other file.
    e.edit("Main.hs", "lampTurn", "lampTurm");
    assert_eq!(e.problems("Main.hs").len(), 1);
}

/// A `foreign import` is a binding itself.
#[test]
fn c_foreign() {
    let main = "import Foreign.C\n\nforeign import ccall \"twice\" two :: CInt -> IO CInt\nforeign import ccall \"vec.h three\" three :: CInt -> IO CInt\nforeign import ccall \"sin\" sine :: Double -> Double\n\nmain :: IO ()\nmain = two 2 >>= three >> print (sine 1)\n";
    let mut e = Editor::new("cforeign", &[
        ("Main.hs", main), ("shsc.toml", "name = \"vecs\"\n\n[c-libs]\nvec = {sources = [\"vec.c\"]}\n"),
        ("vec.h", "int twice(int);\nint three(int);\n"), ("vec.c", "int twice(int n) { return 2 * n; }\n"),
    ]);
    e.problems("Main.hs");
    assert_eq!(e.jump("definition", "Main.hs", "two 2", 1).0, "Main.hs:3:29-32");
    assert_eq!(e.jump("definition", "Main.hs", "two ::", 1).0, "vec.c:1:4-9");
    assert_eq!(e.jump("implementation", "Main.hs", "two 2", 1).0, "vec.c:1:4-9");
    // Not in the source, so the header has to do.
    assert_eq!(e.jump("definition", "Main.hs", "three ::", 1).0, "vec.h:2:4-9");
    assert_eq!(e.jump("declaration", "Main.hs", "three >>", 1).0, "vec.h:2:4-9");
    // Nothing is known of this one.
    assert_eq!(e.jump("definition", "Main.hs", "sine ::", 1).0, "Main.hs:5:27-31");
}

/// From every character of a name, the editor is told the whole of it.
#[test]
fn links_cover_whole_names() {
    let text = "module Main where

import qualified Data.Map as M
import Data.List (foldl')

infixl 6 <+>
(<+>) :: Int -> Int -> Int
a <+> b = a + b

my_name' :: Int -> Int
my_name' x = x

élan :: Int
élan = 1

main :: IO ()
main = do
  print (my_name' 3 <+> élan `max` 2)
  print (M.toList (M.fromList [(foldl' (+) 0 [1], \"𝔸\")]), M.empty M.!? 'c' == Just élan)
";
    let mut e = Editor::new("links", &[("Main.hs", text)]);
    assert_eq!(e.problems("Main.hs"), [""; 0]);
    let link = obj! { "linkSupport": true };
    let doc = obj! { "definition": link.clone(), "typeDefinition": link };
    let caps = obj! { "textDocument": doc };
    e.ask("initialize", obj! { "rootUri": e.uri(""), "capabilities": caps });
    // The text to find, and the part of it that is the name.
    let names = [
        ("my_name' 3", "my_name'"), ("<+> élan", "<+>"), ("élan `max`", "élan"), ("max` 2", "max"), ("M.toList", "M.toList"),
        ("foldl' (", "foldl'"), ("+) 0", "+"), ("M.!? 'c'", "M.!?"), ("élan)\n", "élan"), ("Int -> Int\nmy", "Int"),
    ];
    for (at, name) in names {
        let range = obj! { "start": e.at("Main.hs", at, 0), "end": e.at("Main.hs", at, name.len()) };
        for (k, _) in name.char_indices() {
            let d = e.about("definition", "Main.hs", at, k);
            assert_eq!(d[0]["originSelectionRange"].to_string(), range.to_string(), "{name} at {k}: {d}");
            assert!(d[0]["targetUri"].str().is_some() && !d[0]["targetSelectionRange"].is_null(), "{d}");
            let h = e.about("hover", "Main.hs", at, k);
            assert_eq!(h["range"].to_string(), range.to_string(), "{name} at {k}: {h}");
        }
    }
    // Uses are marked without the qualifier, which a rename leaves alone.
    let r = e.about("documentHighlight", "Main.hs", "my_name' 3", 7);
    let marked: Vec<_> = r.items().iter().map(|h| h["range"]["end"]["character"].num().unwrap() - h["range"]["start"]["character"].num().unwrap()).collect();
    assert_eq!(marked, [8, 8, 8]);
}

#[test]
fn completion_replaces_the_started_name() {
    let mut e = Editor::new("replaces", &[("Main.hs", "import qualified Data.Map as M\nimport Data.List\n\nmy_name' = 1\nmain = print (my_na, foldl', M.fromL, my_name')\n")]);
    e.problems("Main.hs");
    for (typed, name, label) in [("my_na,", "my_na", "my_name'"), ("foldl',", "foldl'", "foldl'"), ("fromL,", "fromL", "fromList"), ("my_name')", "my_name'", "my_name'")] {
        let v = e.complete(typed, name.len());
        let i = v.iter().find(|i| i["label"].str() == Some(label)).unwrap_or_else(|| panic!("{label}: {:?}", labels(&v)));
        let range = obj! { "start": e.at("Main.hs", typed, 0), "end": e.at("Main.hs", typed, name.len()) };
        assert_eq!(i["textEdit"]["range"].to_string(), range.to_string(), "{label}");
    }
}

#[test]
fn new_projects() {
    let mut e = Editor::new("init", &[("x", "")]);
    let o = Command::new(env!("CARGO_BIN_EXE_shsc")).args(["init", "."]).current_dir(&e.dir).output().unwrap();
    assert!(o.status.success(), "{o:?}");
    e.open("src/Main.hs");
    assert_eq!(e.problems("src/Main.hs"), [""; 0]);
    assert_eq!(e.advice("src/Main.hs"), [""; 0]);
    e.edit("src/Main.hs", "\"Hello, world!\"", "'x'");
    assert_eq!(e.problems("src/Main.hs").len(), 1);
}
