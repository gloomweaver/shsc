#!/usr/bin/env python3
"""Names ending in `#` that the unpacked packages use and `GHC.Exts` lacks,
with the number of packages for each. `primops.py [-v]`: -v names packages."""
import collections, os, re, subprocess, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
STORE = os.path.expanduser("~/.shsc/store")
SKIP = {"test", "tests", "benchmarks", "bench", "examples", "example"}
use = collections.defaultdict(set)
for p in os.listdir(STORE):
    pkg = re.sub(r"-[\d.]+(-[0-9a-f]{16})?$", "", p)
    if pkg in ("ghc-prim", "base", "ghc-bignum", "ghc-internal"):
        continue
    for d, ds, fs in os.walk(os.path.join(STORE, p)):
        ds[:] = [x for x in ds if x not in SKIP]
        for f in fs:
            if not f.endswith((".hs", ".hsc", ".lhs")):
                continue
            t = open(os.path.join(d, f), errors="replace").read()
            if "MagicHash" not in t:
                continue
            t = re.sub(r"\{-.*?-\}|--[^\n]*|\"(\\.|[^\"\n])*\"", " ", t, flags=re.S)
            for n in set(re.findall(r"(?<![\w'])[A-Za-z_][\w']*#+", t)):
                use[n].add(pkg)
have = set()
for m in ("GHC/Exts.hs", "GHC/Base.hs", "Shsc/Prim.hs"):
    f = os.path.join(ROOT, "lib", m)
    if os.path.exists(f):
        have |= set(re.findall(r"[A-Za-z_][\w']*#+", open(f).read()))
for n, v in sorted(use.items(), key=lambda x: (-len(x[1]), x[0])):
    if n not in have:
        print(len(v), n, " ".join(sorted(v)[:8]) if "-v" in sys.argv else "")
