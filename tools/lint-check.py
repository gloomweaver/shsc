#!/usr/bin/env python3
"""Compares `shsc lint` with GHC's warnings. Usage: lint-check.py SHSC PATH..."""
import collections, concurrent.futures, os, re, subprocess, sys, tempfile

GHC = os.path.expanduser('~/.ghcup/bin/ghc')
KINDS = {'unused-imports': 'unused-import', 'dodgy-imports': 'unused-import', 'unused-top-binds': 'unused-definition',
         'unused-local-binds': 'unused-definition', 'name-shadowing': 'shadowing', 'incomplete-patterns': 'missing-pattern',
         'overlapping-patterns': 'unreachable', 'inaccessible-code': 'unreachable'}
FLAGS = ['-W' + k for k in KINDS]

def ghc(f):
    d = os.path.dirname(f)
    with tempfile.TemporaryDirectory() as t:
        r = subprocess.run([GHC, '-w', *FLAGS, '-fno-code', '-dsuppress-uniques', '-i' + d, '-outputdir', t, f],
                           capture_output=True, text=True, errors='replace', timeout=100, cwd=d)
    if r.returncode:
        return f, None
    out = {}
    for m in re.finditer(r'^(\S+?):(?:\()?(\d+)[,:]\d+\S* warning: (.*(?:\n (?!\s*\d* \|).*)*)', r.stdout + r.stderr, re.M):
        k = re.search(r'\[-W([a-z-]+)', m[3])
        if k and k[1] in KINDS and os.path.join(d, m[1]) == f:
            out[int(m[2]), KINDS[k[1]]] = ' '.join(m[3].split())
    return f, out

def ours(shsc, files):
    r = subprocess.run([shsc, 'lint', *files], capture_output=True, text=True, errors='replace')
    out, bad = collections.defaultdict(dict), set()
    for l in (r.stdout + r.stderr).splitlines():
        if m := re.match(r'(\S+?):(\d+):\d+: warning: (.*) \[([a-z-]+)\]$', l):
            if m[4] != 'simplify':
                out[m[1]][int(m[2]), m[4]] = m[3]
        elif m := re.match(r'(\S+?):\d+:\d+: error', l):
            bad.add(m[1])
    return out, bad, r.stdout

files = []
for p in sys.argv[2:]:
    p = os.path.abspath(p)
    files += [p] if os.path.isfile(p) else [os.path.join(d, f) for d, _, l in os.walk(p) for f in l if f.endswith('.hs')]
mine, _, text = ours(sys.argv[1], files)
errors = {l.split(':')[0] for l in text.splitlines() if ': error: ' in l}
count = collections.Counter()
with concurrent.futures.ThreadPoolExecutor(6) as pool:
    for f, g in pool.map(ghc, files):
        if g is None or f in errors:
            count['skipped'] += 1
            continue
        count['files'] += 1
        m = mine.get(f, {})
        for k in set(g) | set(m):
            side = 'both' if k in g and k in m else 'only GHC' if k in g else 'only shsc'
            count[k[1], side] += 1
            if side != 'both':
                print(f'{side}: {f}:{k[0]} [{k[1]}] {(g.get(k) or m.get(k))[:200]}')
for k, n in sorted(count.items(), key=str):
    print(k, n)
