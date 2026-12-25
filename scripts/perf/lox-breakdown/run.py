#!/usr/bin/env python3
"""run.py [-l layouts] [-w 'vm walker'] name[=dir] ...  interleaved: every layout runs every variant"""
import sys,os,subprocess,statistics as st,glob,argparse,json
H=os.path.dirname(os.path.abspath(__file__)); S=os.path.dirname(H)
a=argparse.ArgumentParser();a.add_argument('-l',type=int,default=5);a.add_argument('-w',default='vm walker');a.add_argument('-n',default='24');a.add_argument('-r',default='5');a.add_argument('-t',default='');a.add_argument('v',nargs='+',help='base, a variant of patch.py, or name=ebin:lib/*/ebin for a build of its own');a=a.parse_args()
PADS=[None,3,13,37,79,199,509,1,7,23,53,113,257][:a.l]
libs=glob.glob('/usr/local/lib/beamtalk/lib/*/ebin')
PKG=os.environ.get('PKG','lox'); EB=f'{S}/{PKG}/_build/dev/ebin'; PV='' if PKG=='lox' else PKG+'-'
res={}; best=1e9; redo=0
for p in PADS:
    for v in a.v:
        name=v; d=f'{H}/var/{PV}{v}'; own=v.partition('=')[2]; eb,lb=(own.split(':')[0],glob.glob(own.split(':')[1])) if own else (EB,libs)
        dirs=[d] if v!='base' and not own else []
        env=dict(os.environ,LOX_EBIN=eb,LOX_N=a.n,LOX_REPS=a.r,LOX_WHICH=a.w,BEAMTALK_NO_FILE_LOG='1')
        cmd=['erl','-noshell','-pa']+lb+[eb,f'{H}/out',f'{H}/pads']
        for x in dirs: cmd+=['-pa',x]
        if p: cmd+=['-s',f'pad{p}','start']
        cmd+=['-s','lox_h' if PKG=='lox' else 'prog_h','main']
        o=subprocess.run(cmd,env=env,capture_output=True,text=True)
        ok=False
        for l in o.stdout.splitlines():
            f=l.split()
            if l.startswith('cal '): continue
            if len(f)==3 and f[0] in a.w.split() and float(f[1])==0: print('!! no quiet time',v,l); ok=True
            elif len(f)==3 and f[0] in a.w.split(): redo+=int(f[2]); res.setdefault((v,f[0]),[]).append(float(f[1])); ok=True
            else: print('??',l[:400])
        if not ok: sys.exit(v+o.stdout[-800:]+o.stderr[-800:])
UNIT='ns/call' if PKG=='lox' else 'us/run'
for w in a.w.split():
    b=st.median(res[(a.v[0],w)])
    for v in a.v:
        r=res.get((v,w),[]); 
        if r:
            pd=[x-y for x,y in zip(r,res[(a.v[0],w)])]
            print(f'{w:8}{v.partition(chr(61))[0]:28}{st.median(r):8.0f} {UNIT}  [{min(r):.0f}..{max(r):.0f}]  d={st.median(pd):+7.0f} ({100*st.median(r)/b-100:+.0f}%)')
print('disturbed repetitions discarded:',redo)
