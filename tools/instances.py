#!/usr/bin/env python3
"""Compares the instances of our library's types with those of GHC's.

  instances.py MODULE...   for every type that these modules export, the
                           classes that GHC has an instance of and we do not
"""
import re, subprocess as sp, sys
sys.path.insert(0, __file__.rsplit("/", 1)[0])
from exports import GHC, S, ROOT, ifaces, exports
# Classes that do not count: we lack them on purpose or not yet.
SKIP = {"Data", "Generic", "Generic1", "Lift", "NFData", "NFData1", "Binary"}
def ask(cmd, ms, types):
    script = "".join(f"import {m}\n" for m in ms if m != "Prelude")
    script += "".join(f"putStrLn \"@@{t}\"\n:info {t}\n" for t in types)
    r = sp.run(cmd, input=script, capture_output=True, text=True).stdout
    out = {}
    for part in r.split("@@")[1:]:
        t, _, body = part.partition("\n")
        own = set()
        for l in re.findall(r"^\s*instance (.*(?:\n {4,}.*)*)", body, re.M):
            l = re.sub(r"\s+", " ", l).split(" -- ")[0]
            l = re.sub(r"^forall [^.]*\. ", "", l)
            l = l.split("=> ")[-1].strip()
            c, _, a = l.partition(" ")
            a = re.sub(r"\((\w+(?:\.\w+)*) ::[^()]*\)", r"\1", a)
            if re.match(r"[(\[]*(?:\w+\.)*" + re.escape(t) + r"\b", a) or t in ("[]",): own.add(c.split(".")[-1])
        out[t.strip()] = own
    return out
if __name__ == "__main__":
    fs = ifaces()
    ms = sys.argv[1:]
    types = []
    for m in ms:
        for n, subs in exports(fs[m]):
            if re.match(r"[A-Z]\w*$", n) and n not in types and n not in SKIP: types.append(n)
    a = ask([GHC, "--interactive", "-v0", "-ignore-dot-ghci"], ms, types)
    b = ask([S, "repl"], ms, types)
    for t in types:
        d = a.get(t, set()) - b.get(t, set()) - SKIP
        if d: print(f"{t}: {' '.join(sorted(d))}")
