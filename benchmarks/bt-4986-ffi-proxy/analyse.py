# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
import json,glob,re,statistics as st,sys
D={}
for f in glob.glob(sys.argv[1]+'/raw/*/raw-*.jsonl'):
    s,r=re.search(r'raw/(\w+)-(\d+)/',f).groups()
    for l in open(f):
        j=json.loads(l); m=j['metrics']
        assert m['errors']==0,(f,m)
        D.setdefault(j['row'],{}).setdefault(s,{})[int(r)]=m
conc={'get_c1':1,'get_c10':10,'h2_get_10x10':100}
for row,v in D.items():
    print('##',row)
    for s in('base','ctl','prop','all'):
        if s not in v: continue
        x=[m['rps'] for m in v[s].values()]; p=[m['p99'] for m in v[s].values()]; p50=[m['p50'] for m in v[s].values()]
        us=[conc[row]*1e6/y for y in x]
        print(f"{s:5} n={len(x)} rps med {st.median(x):.0f} min {min(x):.0f} max {max(x):.0f} cv {100*st.stdev(x)/st.mean(x):.1f}% | us/req/conn med {st.median(us):.1f} | p50 {st.median(p50):.0f} p99 med {st.median(p):.0f} ({min(p):.0f}-{max(p):.0f})")
    b=v['base'];c=v['ctl']
    for s in('ctl','prop','all'):
        rs=sorted(set(v[s])&set(b)&set(c))
        ref={r:(b[r]['rps']+c[r]['rps'])/2 if s!='ctl' else b[r]['rps'] for r in rs}
        d=[100*(v[s][r]['rps']/ref[r]-1) for r in rs]
        if len(d)<2: continue
        se=st.stdev(d)/len(d)**.5
        print(f"  {s} vs {'base' if s=='ctl' else 'mean(base,ctl)'} paired: mean {st.mean(d):+.1f}% se {se:.1f} wins {sum(x>0 for x in d)}/{len(d)}  [{' '.join('%+.1f'%x for x in d)}]")
