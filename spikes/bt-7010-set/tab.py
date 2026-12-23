# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
import collections,statistics as s
d=collections.defaultdict(list)
for l in open('b3.txt'):
    r,k,n,m,o,v=l.split(); d[k,int(n),o,m].append(float(v))
ms=['beamtalk_set','hyb_0','hyb_32','hyb_128','treap_s','treap_r','lt32','tup32']
f=lambda v:f"{v/1000:.3g}"
for o in dict.fromkeys(x[2] for x in d):
    print(f"\n{o} (us; words as is)".ljust(26)+"".join(m.rjust(13) for m in ms)+"   spread")
    for k in ['atom','str','tup']:
        for n in [10,100,1000,10000]:
            vs=[s.median(d[k,n,o,m]) for m in ms]; sp=max(max(d[k,n,o,m])/max(min(d[k,n,o,m]),.1) for m in ms)
            print(f"  {k:5}{n:7}".ljust(26)+"".join((f"{v:.0f}" if o=='words' else f(v)).rjust(13) for v in vs)+f"   {sp:.2f}")
