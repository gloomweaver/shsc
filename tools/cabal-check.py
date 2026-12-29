#!/usr/bin/env python3
"""Does cabal accept the versions shsc chose, and do both agree on what can be solved?

  cabal-check.py NAME...   needs cabal, after `cabal update`, and GHC 9.10.3

Two differences are expected: cabal also wants the dependencies of a package's
executables, and system libraries that pkg-config finds.
"""
import concurrent.futures as cf, os, re, shutil, subprocess as sp, sys, tempfile
INST="binary-0.8.9.3 bytestring-0.12.2.0 deepseq-1.5.0.0 directory-1.3.8.5 exceptions-0.10.9 filepath-1.5.4.0 mtl-2.3.1 os-string-2.0.7 parsec-3.1.18.0 process-1.6.26.1 stm-2.5.3.1 text-2.1.3 time-1.12.2 transformers-0.6.1.1 unix-2.8.7.0"
os.environ["ASSUME"]=INST+" containers-0.7 array-0.5.8.0 pretty-1.1.3.6"
ROOT=os.path.dirname(os.path.dirname(os.path.abspath(__file__))); H=tempfile.mkdtemp(prefix="cabal-check-"); os.environ["PATH"]=os.path.expanduser("~/.ghcup/bin:")+os.environ["PATH"]
def cabal(n,cons,tag):
    d=f"{H}/cabal/{n}-{tag}"; os.makedirs(d,exist_ok=True)
    open(d+"/main.cabal","w").write(f"cabal-version: 2.4\nname: main\nversion: 0\nlibrary\n  build-depends: base, {n}\n  default-language: Haskell2010\n")
    open(d+"/cabal.project","w").write("packages: .\n"+(("constraints: "+",\n  ".join(cons)+"\n") if cons else ""))
    r=sp.run(["cabal","build","--dry-run","-v1"],cwd=d,capture_output=True,text=True)
    return r.returncode==0,(r.stdout+r.stderr)
def one(l):
    n=l.split()[0]; body=l.split(": ",1)[1]; bad=body.startswith("ERROR")
    cons=[]
    if not bad:
        for w in body.split():
            m=re.match(r"(.*)-([0-9.]+)\[(.*)\]",w)
            if m[1] in("base","ghc-prim","ghc-bignum","ghc-internal","rts","template-haskell","ghc","ghc-boot-th","integer-gmp","system-cxx-std-lib") : continue
            cons.append(f"{m[1]} =={m[2]}"); 
            if m[3]: cons.append(m[1]+" "+m[3].replace(","," "))
    ok,out=cabal(n,cons,"c")
    return n,bad,ok,out,body
if __name__=="__main__":
    names=sys.argv[1:]
    out=sp.run(["cargo","run","-q","--release","-p","pkg","--example","resolve","--",*names],cwd=ROOT,capture_output=True,text=True,check=True).stdout.splitlines()
    with cf.ThreadPoolExecutor(8) as ex: rs=list(ex.map(one,out))
    both=sum(not b and o for _,b,o,_,_ in rs); nei=sum(b and not o for _,b,o,_,_ in rs)
    print(f"{len(rs)} packages: both solve {both}, neither {nei}")
    for n,b,o,t,body in rs:
        if b==o: print(("WE FAIL, CABAL SOLVES " if b else "CABAL REJECTS OUR CHOICE ")+n, body[:300] if b else [x for x in t.splitlines() if "reject" in x or "conflict" in x or "rror" in x][:4])
    shutil.rmtree(H)
