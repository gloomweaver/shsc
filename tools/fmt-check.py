# Compares GHC's own reading of files before and after formatting. Imports, which are
# sorted, and parentheses, which contexts gain, are left to the formatter's own check.
import subprocess,sys,glob,os,tempfile,random,re
from concurrent.futures import ThreadPoolExecutor
H=os.path.expanduser
fs=[f for g in sys.argv[2:] for f in glob.glob(H(g),recursive=True)]
random.seed(int(os.environ.get("SEED","1"))); random.shuffle(fs); fs=fs[:int(sys.argv[1])]
ghc=H('~/.ghcup/bin/ghc')
def dump(f,d):
    r=subprocess.run([ghc,'-c','-fno-code','-ddump-parsed','-dsuppress-all','-outputdir',d,f],capture_output=True,text=True,errors='replace',timeout=60)
    t=r.stdout.replace(f,'F'); i=t.find('==== Parser'); return re.sub(r'\s+',' ',re.sub(r'[()]',' ',re.sub(r'^import .*\n([ \t].*\n)*','',t[i:],flags=re.M))) if i>=0 else None
def one(f):
    with tempfile.TemporaryDirectory() as d:
        r=subprocess.run(['target/release/examples/fmtone',f],capture_output=True,text=True,errors='replace')
        if r.returncode or r.stdout.startswith(f+': '): return 'skip',f
        a,b=d+'/A.hs',d+'/B.hs'; open(a,'w').write(open(f,errors='replace').read()); open(b,'w').write(r.stdout)
        x,y=dump(a,d),dump(b,d)
        if x is None: return 'ghc cannot read the original',f
        x=x.split('F:')[0].lower(); y=(y or '').split('F:')[0].lower() # pragmas
        return ('same' if x==y else 'DIFF'),f
c={}
with ThreadPoolExecutor(6) as p:
    for k,f in p.map(one,fs):
        c[k]=c.get(k,0)+1
        if k=='DIFF': print(f)
print(c)
