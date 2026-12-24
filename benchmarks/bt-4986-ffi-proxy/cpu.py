# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
import sys,statistics as st
D={}
for l in open(sys.argv[1]):
    f=l.split()
    if len(f)<5 or f[1]!='CPU': 
        if 'rror' in l: print(l)
        continue
    r,s,c=int(f[0]),f[2],f[3]; v=dict(zip(f[4::2],map(float,f[5::2]))); v['emu+gc']=v['emulator_us']+v['gc_us']
    for k,x in v.items(): D.setdefault((c,k),{}).setdefault(s,{}).setdefault(r,[]).append(x)
for (c,k),v in sorted(D.items()):
    if k in('port_us','gc_us','emulator_us'): continue
    m={s:{r:st.median(x) for r,x in d.items()} for s,d in v.items()}
    print('##',c,k,' '.join(f"{s}: med {st.median(d.values()):.2f} ({min(d.values()):.2f}-{max(d.values()):.2f})" for s,d in sorted(m.items())))
    for s in('ctl','prop','all'):
        ref={r:m['base'][r] if s=='ctl' else (m['base'][r]+m['ctl'][r])/2 for r in m['base']}
        d=[m[s][r]-ref[r] for r in sorted(ref)]; se=st.stdev(d)/len(d)**.5; b=st.mean(ref.values())
        print(f"   {s:4} {st.mean(d):+.2f} us ± {se:.2f} se = {100*st.mean(d)/b:+.1f}% ± {100*se/b:.1f}  [{' '.join('%+.1f'%x for x in d)}]")
