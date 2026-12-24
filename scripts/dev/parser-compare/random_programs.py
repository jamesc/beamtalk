# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Writes random valid programs with random line breaks: random_programs.py OUT_DIR COUNT SEED (BT-7098)."""
import random,sys,os
out,n,seed=sys.argv[1],int(sys.argv[2]),int(sys.argv[3]); R=random.Random(seed)
C=['Integer','String','Foo','List','Object','Protocol','Actor','Value']; V=['n','x','state','type','field','sealed','native','class','internal','typed','uses']
def name(): return R.choice(['n','x'])
def lit(): return R.choice(['1','2.5','"s"','#a','#(1, 2)','nil','true','$c'])
def atom(d):
    k=R.randrange(12)
    if d<=0 or k<4: return [R.choice([name(),lit(),R.choice(C),'self'])]
    if k==4: return ['(']+expr(d-1)+[')']
    if k in(5,6,7): return mp(d)
    if k==8: return ['#(']+sep(lambda:unit(d-1),R.randrange(4))+[')']
    if k==9: return ['{']+sep(lambda:unit(d-1),R.randrange(1,4))+['}']
    if k==10: return ['#[']+sep(lambda:unit(d-1),R.randrange(3))+[']']
    return block(d)
def sep(f,k):
    o=[]
    for i in range(k): o+=([','] if i else [])+f()
    return o
def key(d):
    k=R.randrange(8)
    if k<4: return [R.choice(C)]
    if k==4: return [R.choice(C),R.choice(['class','new','name'])]
    if k==5: return ['(']+expr(d-1)+[')']
    if k==6: return atom(d-1) if d>0 else ['1']
    return [R.choice(['#a','1','"k"'])]
def mp(d): return ['#{']+sep(lambda:key(d-1)+['=>']+expr(d-1),R.randrange(4))+['}']
def unit(d): return atom(d)+[R.choice(['size','class','foo']) for _ in range(R.randrange(4)==0)]
def bin(d):
    o=unit(d)
    while R.randrange(3)==0: o+=[R.choice(['+','-','=:=','++','>>','<','%','*'])]+unit(d)
    return o
def expr(d):
    k=R.randrange(10)
    if k<5 or d<=0: return bin(d)
    if k<8:
        o=bin(d)
        for _ in range(R.randrange(1,3)): o+=[R.choice(['foo:','at:','put:','subclass:','state:','field:','define:'])]+bin(d-1)
        return o
    if k==8: return [name(),'match:','[']+sum([[R.choice(['1','#a','nil','_']) ,'->']+expr(d-1)+[';'] for _ in range(R.randrange(1,3))],[])+['_','->']+expr(d-1)+[']']
    return ['(',name(),'foo',';','bar',';','at:']+bin(d-1)+[')']
def block(d):
    ps=[':y'] if R.randrange(2) else []
    if ps and R.randrange(2): ps+=['::']+R.choice([['Integer'],['(','Integer','|','String',')'],['List','(','Integer',')']])
    o=['[']+ps+(['|'] if ps else [])
    for i in range(R.randrange(1,3)): o+=(['.'] if i else [])+R.choice([[],[],['z',':='],[R.choice(V[1:]),':='],['^']])+expr(d-1)
    return o+[']']
OPEN={'(','#(','#{','{','[','#['}; CL={')',']','}'}
UN={'size','class','foo','new','name'}
def layout(t):
    d=0;s='';p=R.choice([.05,.15,.4]);ind=R.choice([[0],[2],[1,2],[0,2,4],[2,4,8]]);prev=''
    for i,x in enumerate(t):
        if x in CL: d-=1
        g='' if i==0 else ('' if (x in ('.',',',';') or x in CL or prev in OPEN) else ' ')
        if i and d+(x in CL)>0 and not (x[-1]==':' and x[0].isalpha()) and (x not in UN or R.random()<.02) and R.random()<p: g=R.choice(['\n','\n','\n\n',' // c\n'])+' '*R.choice(ind)
        s+=g+x; prev=x
        if x in OPEN: d+=1
    return s
H='// Copyright 2026 James Casey\n// SPDX-License-Identifier: Apache-2.0\n\nObject subclass: Foo\n'
for i in range(n):
    e=[layout(expr(R.randrange(2,5))) for _ in range(2)]
    k=i%5
    if k==0: s=H+'  a: n =>\n    '+e[0]+'\n\n  b => 3\n'
    elif k==1: s=H+'  b => 3\n\n  a: n => '+e[0]+'\n'
    elif k==2: s=H+'  class a: n => '+e[0]+'\n\n  class b => 3\n'
    elif k==3: s=H+'  b => 3\n\nFoo >> a: n => '+e[0]+'\n\nFoo class >> c: n => '+e[1]+'\n'
    else: s=H+'  a: n =>\n    q := '+e[0]+'\n    ^'+e[1]+'\n\n  b => 3\n'
    q=f'{out}/{i}';os.makedirs(q);open(q+'/foo.bt','w').write(s)
