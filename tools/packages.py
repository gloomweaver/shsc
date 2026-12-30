#!/usr/bin/env python3
"""Tries packages from Hackage: resolves and fetches each, then compiles and runs a
program that imports all of its modules.

  packages.py NAME...      print what happened to each
  packages.py small N      a random sample of N packages that need only base,
                           containers, array, split, void and pretty
"""
import collections, concurrent.futures as cf, os, random, shutil, subprocess as sp, sys, tempfile
ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
S = os.environ.get("SHSC", ROOT + "/target/release/shsc")
R = tempfile.mkdtemp(prefix="shsc-packages-")
def one(n):
    d=f"{R}/{n}"; shutil.rmtree(d,ignore_errors=True); os.makedirs(d)
    open(d+"/shsc.toml","w").write('name = "main"\n')
    try: g=sp.run([S,"install",n],cwd=d,capture_output=True,text=True,timeout=90)
    except sp.TimeoutExpired: return n,"install","timeout"
    if g.returncode: return n,"install",g.stderr.strip()
    if "comes with" in g.stderr: return n,"builtin",""
    c=sp.run([S,"pkg","modules",n],cwd=d,capture_output=True,text=True).stdout.split()
    note=" ".join(l for l in g.stderr.splitlines() if l.startswith("note"))
    open(d+"/Main.hs","w").write("".join(f"import {m} ()\n" for m in c)+"main :: IO ()\nmain = putStrLn \"ok\"\n")
    try: b=sp.run([S,"run"],cwd=d,capture_output=True,text=True,timeout=60)
    except sp.TimeoutExpired: return n,"build","timeout"
    if b.stdout=="ok\n": return n,"ok",f"{len(c)} modules"
    return n,"build",(b.stderr.strip().splitlines() or [f"exit {b.returncode}"])[0]+"  "+note
if __name__ == "__main__":
    names = sys.argv[1:]
    if names[:1] == ["small"]:
        c = ["cargo", "run", "-q", "--release", "-p", "pkg", "--example", "small", "--", "base", "containers", "array", "split", "void", "pretty"]
        every = sp.run(c, cwd=ROOT, capture_output=True, text=True, check=True).stdout.split()
        names = random.Random(1).sample(every, int(names[1]))
    with cf.ThreadPoolExecutor(6) as ex:
        r = list(ex.map(one, names))
    shutil.rmtree(R)
    for n, what, why in r:
        print(f"{n:24}{what:8}{why[:int(os.environ.get("SHSC_WHY", "230"))]}".replace(os.path.expanduser("~/.shsc/store/"), ""))
    print(dict(collections.Counter(x[1] for x in r)))
