//! The `>>>` examples in the library's comments, typed at the prompt.
//! `SHSC_DOCS_WITH='ghci -v0 -ignore-dot-ghci -package containers -package transformers -package array'` tries them with GHC
//! instead, so that the comments are true for both.
use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use syntax::docs::{Block, Doc, Docs};

/// What the examples may use without an import.
const SETUP: &str = "
import Control.Applicative
import Control.Concurrent
import Control.Exception
import Control.Monad
import Control.Monad.ST
import Control.Monad.Trans.Except
import Control.Monad.Trans.Reader
import Control.Monad.Trans.State.Strict
import Control.Monad.Trans.Writer (runWriter, tell)
import Data.Array
import Data.Bifunctor
import Data.Bool
import Data.Char
import Data.Coerce
import Data.Either
import Data.Foldable
import Data.Function
import Data.Functor hiding (unzip)
import Data.IORef
import Data.List
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe
import Data.Monoid
import Data.Ord
import Data.Ratio
import Data.STRef
import Data.Semigroup (Max (..), sconcat, stimes)
import Data.Tree
import Data.Traversable
import Data.Tuple
import Data.Typeable
import Debug.Trace
import Foreign
import Foreign.C.Types
import GHC.ResponseFile (unescapeArgs)
import Language.Haskell.TH.Syntax (mkName, nameBase)
import Numeric
import Text.Printf
import Text.Read (readEither, readMaybe)
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map as Map
import qualified Data.Map.Strict as Strict
import qualified Data.Set as Set
";

struct Example {
    of: String,
    input: String,
    want: Vec<String>,
}

fn files(d: &Path, out: &mut Vec<PathBuf>) {
    for e in std::fs::read_dir(d).unwrap() {
        let p = e.unwrap().path();
        if p.is_dir() {
            files(&p, out);
        } else if p.extension().is_some_and(|e| e == "hs") {
            out.push(p);
        }
    }
}

fn examples() -> Vec<Example> {
    let lib = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../lib");
    let mut all = Vec::new();
    files(&lib, &mut all);
    all.sort();
    let mut out = Vec::new();
    for f in all {
        let d = Docs::read(&std::fs::read_to_string(&f).unwrap());
        for (name, text) in d.all().into_iter().chain([("module", &d.module[..])]) {
            for b in Doc::new(text).0 {
                let Block::Examples(l) = b else { continue };
                let of = format!("{}: {name}", f.strip_prefix(&lib).unwrap().display());
                out.extend(l.into_iter().map(|(input, want)| Example { of: of.clone(), input, want }));
            }
        }
    }
    out
}

/// Types examples at a prompt; returns those with another answer.
fn run(l: &[Example], with: Option<&str>) -> Vec<String> {
    let mut c = match with {
        Some(w) => {
            let mut c = Command::new("sh");
            c.args(["-c", &format!("exec timeout 300 {w} 2>&1")]);
            c
        }
        None => {
            let mut c = Command::new("sh");
            c.args(["-c", &format!("exec timeout 120 '{}' repl -v0 2>&1", env!("CARGO_BIN_EXE_shsc"))]);
            c
        }
    };
    let mut p = c.stdin(Stdio::piped()).stdout(Stdio::piped()).spawn().unwrap();
    let mut s = format!(":set prompt \"\"\n:set prompt-cont \"\"\n{SETUP}");
    for (i, e) in l.iter().enumerate() {
        s += &format!("Prelude.putStrLn \"\\n@@{i}\"\n{}\n", e.input);
    }
    s += "Prelude.putStrLn \"\\n@@\"\n:quit\n";
    let mut to = p.stdin.take().unwrap();
    let w = std::thread::spawn(move || to.write_all(s.as_bytes()));
    let got = String::from_utf8_lossy(&p.wait_with_output().unwrap().stdout).into_owned();
    let _ = w.join();
    let mut bad = Vec::new();
    let mut parts = got.split("@@");
    let first = parts.next().unwrap_or("").replace("shsci>", "").replace("ghci>", "");
    if !first.trim().is_empty() {
        bad.push(format!("the imports: {}", first.trim()));
    }
    let answers: Vec<(&str, &str)> = parts.filter_map(|p| p.split_once('\n')).collect();
    for (i, e) in l.iter().enumerate() {
        let a = answers.iter().find(|a| a.0 == i.to_string()).map_or("<nothing>", |a| a.1);
        let a: Vec<&str> = a.trim_end().lines().map(str::trim_end).collect();
        if a != e.want {
            bad.push(format!("{}\n  >>> {}\n  got  {a:?}\n  want {:?}", e.of, e.input, e.want));
        }
    }
    bad
}

#[test]
fn examples_are_right() {
    let l = examples();
    assert!(l.len() > 100, "only {} examples", l.len());
    let with = std::env::var("SHSC_DOCS_WITH").ok();
    // Examples of one comment may build on each other, so they stay together.
    let size = l.len().div_ceil(4);
    let mut parts: Vec<Vec<Example>> = vec![Vec::new()];
    let count = l.len();
    for e in l {
        let p = parts.last_mut().unwrap();
        if p.len() >= size && p.last().unwrap().of != e.of {
            parts.push(vec![e]);
        } else {
            p.push(e);
        }
    }
    let bad: Vec<String> = std::thread::scope(|s| {
        let runs: Vec<_> = parts.iter().map(|c| s.spawn(|| run(c, with.as_deref()))).collect();
        runs.into_iter().flat_map(|r| r.join().unwrap()).collect()
    });
    assert!(bad.is_empty(), "{} of {}:\n{}", bad.len(), count, bad.join("\n"));
}
