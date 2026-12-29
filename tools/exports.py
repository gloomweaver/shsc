#!/usr/bin/env python3
"""Compares what our library modules export with GHC's base.

  exports.py            every module that we have: what is missing from it
  exports.py MODULE...  the same for these
  exports.py absent     modules of base that we do not have
"""
import collections, concurrent.futures as cf, glob, os, re, subprocess as sp, sys, tempfile
ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
S = ROOT + "/target/release/shsc"
GHC = os.path.expanduser("~/.ghcup/bin/ghc")
LIBS = sp.run([GHC, "--print-libdir"], capture_output=True, text=True).stdout.strip()
PKGS = ("base", "ghc-prim", "ghc-internal", "ghc-bignum", "array", "containers", "transformers", "mtl", "pretty", "stm", "deepseq")
def ifaces():
    out = {}
    for d in glob.glob(LIBS + "/../lib/*/*/"):
        p = re.sub(r"-\d.*", "", os.path.basename(d.rstrip("/")))
        if p not in PKGS: continue
        for f in glob.glob(d + "**/*.hi", recursive=True):
            out.setdefault(os.path.relpath(f, d)[:-3].replace("/", "."), f)
    return out
def base(n):
    """`GHC.Internal.Base.fmap` as `fmap`, also for operators."""
    return re.sub(r"^(?:[A-Z][\w']*\.)+(?=[^\s])", "", n) or n
def exports(f):
    t = sp.run([GHC, "--show-iface", f], capture_output=True, text=True, stdin=sp.DEVNULL).stdout
    t = re.search(r"^exports:\n((?:  .*\n)*)", t, re.M)[1]
    for l in re.findall(r"^  (\S.*(?:\n {4,}.*)*)", t, re.M):
        l = re.sub(r"\s+", " ", l)
        m = re.match(r"(.+?)\|?\{(.*)\}$", l)
        name, subs = (m[1], m[2].split()) if m else (l, [])
        yield base(name.strip()), [base(x) for x in subs]
def paren(n): return n if re.match(r"[\w']+#*$", n) else "(" + n + ")"
def check(m, f):
    head = "{-# LANGUAGE MagicHash, PatternSynonyms, ExplicitNamespaces, NoImplicitPrelude #-}\nmodule Main where\n"
    items = []
    for n, subs in exports(f):
        if n in ("[]", "()"): continue
        if n[0].isupper() or n[0] == ":" or subs:
            items.append("type " * (not re.match(r"\w", n)) + paren(n))
            for s in subs:
                if s != n or True: items.append((paren(n), paren(s)))
        else: items.append(paren(n))
    items = [i if isinstance(i, str) else f"{i[0]} ({i[1]})" for i in items]
    with tempfile.TemporaryDirectory() as d:
        open(d + "/Main.hs", "w").write(head + "".join(f"import {m} ({i})\n" for i in items) + "main = main\n")
        r = sp.run([S, "dump", "types", d + "/Main.hs"], capture_output=True, text=True).stderr
    bad = {int(x) for x in re.findall(r"Main\.hs:(\d+):", r)}
    other = [l for l in r.splitlines() if "error:" in l and "Main.hs" not in l]
    return len(items), [items[i - 3] for i in sorted(bad) if i >= 3], other[:2]
if __name__ == "__main__":
    have = {os.path.relpath(f, ROOT + "/lib")[:-3].replace("/", ".") for f in glob.glob(ROOT + "/lib/**/*.hs", recursive=True)}
    all_ = ifaces()
    if sys.argv[1:] == ["absent"]:
        print("\n".join(sorted(m for m in all_ if m not in have and not m.startswith("GHC.Internal")))); sys.exit()
    ms = sys.argv[1:] or sorted(m for m in have if m in all_)
    with cf.ThreadPoolExecutor(12) as ex:
        for m, (n, bad, other) in zip(ms, ex.map(lambda m: check(m, all_[m]), ms)):
            if bad or other: print(f"{m}: {len(bad)} of {n} missing: {' '.join(bad)} {' '.join(other)}")
