//! The `lint` command: what it finds, what it leaves alone and what it fixes.
use std::path::{Path, PathBuf};
use std::process::Command;

fn dir(name: &str, files: &[(&str, &str)]) -> PathBuf {
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join("lint").join(name);
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    for (f, t) in files {
        std::fs::write(dir.join(f), t).unwrap();
    }
    dir
}
fn lint(dir: &Path, args: &[&str]) -> (bool, Vec<String>) {
    let o = Command::new(env!("CARGO_BIN_EXE_shsc")).arg("lint").args(args).current_dir(dir).output().unwrap();
    let out = String::from_utf8(o.stdout).unwrap();
    (o.status.success(), out.lines().filter(|l| l.contains(": warning: ") || l.contains(": error: ")).map(String::from).collect())
}

const BAD: &str = r#"module Bad (run, T (..)) where

import qualified Data.Map as M
import Data.Char (isDigit, toUpper)
import Data.List

data T = A | B Int | C

run :: T -> Int -> Int
run A n = n
run (B n) _ = let n = 2; m = 3 in n
run A 3 = 4

dead :: Int -> Int
dead n = dead (n - 1)

yes :: [Int] -> Bool
yes xs = if length xs == 0 then True else False

both :: (String -> Bool) -> String -> IO String
both p s = do
  l <- getLine
  x <- pure (((l ++ map toUpper s)))
  return x

main' = (yes [], both, concat (map show [1]), p == True)
  where p = case [1] of
          [] -> True
          (_ : []) -> False
"#;

#[test]
fn finds() {
    let d = dir("finds", &[("Bad.hs", BAD)]);
    let (ok, l) = lint(&d, &["Bad.hs"]);
    assert!(!ok);
    let want = "\
Bad.hs:3:1: warning: the import of `Data.Map' is not used [unused-import]
Bad.hs:4:19: warning: `isDigit' is imported from `Data.Char' but not used [unused-import]
Bad.hs:5:1: warning: the import of `Data.List' is not used [unused-import]
Bad.hs:10:1: warning: `run' has no match for: C _ [missing-pattern]
Bad.hs:11:19: warning: `n' hides the `n' of line 11 [shadowing]
Bad.hs:11:26: warning: `m' is defined but not used [unused-definition]
Bad.hs:12:1: warning: never reached: the patterns above match everything that this one does [unreachable]
Bad.hs:15:1: warning: `dead' is neither used nor exported [unused-definition]
Bad.hs:18:1: warning: `yes' is neither used nor exported [unused-definition]
Bad.hs:18:10: warning: `if c then True else False' is just `c' [simplify]
Bad.hs:18:13: warning: `length' goes through the whole list to compare with 0; use `null' [simplify]
Bad.hs:21:1: warning: `both' is neither used nor exported [unused-definition]
Bad.hs:23:3: warning: `x <- a' and then `return x' is just `a' [simplify]
Bad.hs:23:13: warning: two pairs of parentheses where one is enough [simplify]
Bad.hs:23:14: warning: two pairs of parentheses where one is enough [simplify]
Bad.hs:26:1: warning: `main'' is neither used nor exported [unused-definition]
Bad.hs:26:24: warning: `concat' of a `map' is `concatMap' [simplify]
Bad.hs:26:47: warning: comparing with True or False: use the condition itself, or `not' [simplify]
Bad.hs:27:13: warning: this case has no match for: _ : (_ : _) [missing-pattern]";
    assert_eq!(l.join("\n"), want);
}

const GOOD: &str = r#"{-# LANGUAGE RecordWildCards, NamedFieldPuns, GADTs, LambdaCase #-}
module Good (module Good, module Data.Maybe) where

import Data.Foldable (Foldable (foldMap), toList)
import Data.Maybe
import qualified Data.Map as M
import qualified Data.Map.Strict as S (insert)
import Data.Monoid ()
import Prelude hiding (length)

data R = R { size :: Int, name :: String }
newtype Box a = Box [a]
instance Foldable Box where
  foldMap f (Box xs) = foldMap f xs

data E a where
  I :: Int -> E Int
  B :: Bool -> E Bool

-- The type rules out B.
int :: E Int -> Int
int (I n) = n

length :: [a] -> Int
length = const 0
user :: [a] -> Bool
user xs = length xs == 0

make :: Int -> R
make size = let { name = "x" } in R {..}
label :: R -> String
label R {..} = name ++ show size
pun :: R -> Int
pun R { size } = size

sign :: Int -> String
sign = \case
  0 -> "zero"
  n | n < 0 -> "neg"
    | otherwise -> "pos"
word :: String -> Int
word "" = 0
word "a" = 1
word (_ : rest) = word rest
table :: M.Map Int [Int]
table = S.insert 1 (toList (Box [1])) M.empty
flags :: Bool -> Bool -> Int
flags True _ = 1
flags _ True = 2
flags False False = 3
strange _unused = let _also = 1 in ()
"#;

#[test]
fn leaves_alone() {
    let d = dir("leaves_alone", &[("Good.hs", GOOD)]);
    assert_eq!(lint(&d, &[]), (true, vec![]));
}

#[test]
fn fixes() {
    let other = "module Other where\nimport Inst\nimport Good\nx = good\n";
    let inst = "module Inst where\ndata Q = Q\ninstance Show (a -> b) where show _ = \"f\"\n";
    let d = dir("fixes", &[("Bad.hs", BAD), ("Other.hs", other), ("Inst.hs", inst), ("Good.hs", "module Good where\ngood = 1\n")]);
    lint(&d, &["--fix"]);
    let text = std::fs::read_to_string(d.join("Bad.hs")).unwrap();
    assert!(text.contains("where\n\nimport Data.Char (toUpper)\n\ndata T"), "{text}");
    assert!(text.contains("yes xs = length xs == 0\n") && text.contains("pure (l ++ map toUpper s)\n"), "{text}");
    // Instances may be what an import is for.
    assert!(std::fs::read_to_string(d.join("Other.hs")).unwrap().starts_with("module Other where\nimport Inst ()\nimport Good\n"));
    let (_, l) = lint(&d, &["Bad.hs"]);
    assert_eq!(l.len(), 13, "{l:#?}");
}

#[test]
fn broken_files() {
    let d = dir("broken", &[("A.hs", "module A where\nx = y\n"), ("B.hs", "module B where\nimport A\nimport Data.List\nz = 1\n")]);
    let (ok, l) = lint(&d, &["A.hs"]);
    assert!(!ok && l.len() == 1 && l[0].contains("not in scope: `y'"), "{l:?}");
}

/// `pureC` is for functions without side effects.
#[test]
fn pure_effect() {
    let h = "static inline double twice(double x) { return 2 * x; }\nstatic inline void beep(int n) {}\nvoid quiet(void);\n";
    let m = "import C \"x.h\" as X\n\nmain :: IO ()\nmain = do\n  print (pureC (X.twice 2))\n  print (pureC (X.beep 1))\n  print (pureC $ X.quiet)\n  mapM_ (print . pureC . X.beep) [1]\n  print (X.pureC mine)\n  X.beep 2\n\nmine :: IO ()\nmine = pure ()\n";
    let d = dir("pure", &[("x.h", h), ("Main.hs", m)]);
    let (ok, l) = lint(&d, &["Main.hs"]);
    assert!(!ok);
    let at: Vec<&str> = l.iter().map(|l| l.split(": warning").next().unwrap()).collect();
    assert_eq!(at, ["Main.hs:6:10", "Main.hs:7:10", "Main.hs:8:10", "Main.hs:9:10"], "{l:#?}");
    assert!(l[0].contains("`X.beep' returns `()'") && l.iter().all(|l| l.ends_with("[pure-effect]")), "{l:#?}");
}
