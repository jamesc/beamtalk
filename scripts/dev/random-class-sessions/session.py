#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""One random REPL session over four classes: session.py SEED STEPS [value|actor]. See README.md."""
import random, sys, os, subprocess, re, shutil
seed=int(sys.argv[1]); steps=int(sys.argv[2]); KIND=sys.argv[3] if len(sys.argv)>3 else ("value","actor")[seed%2]
ACT=KIND=="actor"
R=random.Random(seed*7919+13); D=os.path.abspath(f"t{seed}"); shutil.rmtree(D,ignore_errors=True); os.makedirs(D)
N=["GzA","GzB","GzC","GzD"]; SEL=["alpha","beta"]; V=["i0","i1","i2"]
NEW="spawn" if ACT else "new"; ST="state" if ACT else "field"
lines=[]; tags=[]; k=0
def fresh():
    global k; k+=1; return k
def emit(l,*t): lines.append(l); tags.append(t)
PROJ=os.environ.get("PROJ")  # a project with a dependency: files in src/, outside it, and classes typed at the prompt
DEP=[]
sn=lambda n: re.sub(r"(?<=[a-z])([A-Z])",r"_\1",n).lower()
def load(name,src,*t):
    global k
    if PROJ and name in ("GzRoot","GzA","GzB","GzC","GzD") and k<6 and name not in DEP:
        DEP.append(name); k+=1; os.makedirs(f"{D}/dep/src",exist_ok=True); open(f"{D}/dep/src/{sn(name)}.bt","w").write(src); emit("nil",*t); return
    r=R.random() if PROJ else R.choice([.1,1,1,1]) if os.environ.get("ONELINE") else 1
    if os.environ.get("ONELINE") and t[0]=="def" and r>=.3 and R.random()<.4 and src.count("\n")>3:
        h,st,*b=src.rstrip("\n").split("\n"); i=R.randint(1,len(b)); src="\n".join([h,st,"  "+". ".join(x.strip() for x in b[:i])]+b[i:])+"\n"
    if r<.3 and not os.environ.get("ONELINE"): r=.5
    if r<.3 and t[0]=="def" and [x for x in t[3] if x[1]!="init"]:
        fresh(); h,*b=src.rstrip("\n").split("\n"); emit(h+"  "+". ".join(x.strip() for x in b),*t); return
    if r<.75:
        d=f"src/{'p'+str(fresh())}"; os.makedirs(f"{D}/{d}"); os.makedirs(f"{D}/hold",exist_ok=True); h=f"hold/{k}.txt"; open(f"{D}/{h}","w").write(src); f=f"{d}/{sn(name)}.bt"
        emit(f'(File writeAll: "{f}" contents: (File readAll: "{h}") unwrap) unwrap',"x"); emit(f'Workspace load: "{f}"',*t); return
    d=f"{D}/{fresh()}"; os.makedirs(d); open(f"{d}/{name.lower()}.bt","w").write(src)
    emit(f'Workspace load: "{d}/{name.lower()}.bt"',*t)
def val(s,n):
    r=R.random(); f=fresh()
    if r<.35: return f"#v{f}"
    if r<.5: return f"#(#w{f})"
    if r<.72: return f"super {s}"
    if s=="alpha" and r<.88: return "self beta"
    if s!="gamma": return f"self.f{n[-1].lower()}"
    return f"#v{f}"
def cls(n):
    i=N.index(n); sup=R.choice(["GzRoot"]+N[:i]*2); m={}
    for s in SEL:
        if R.random()<.5: m["i",s]=val(s,n)
    if R.random()<.4: m["c","gamma"]=val("gamma",n)
    if ACT and R.random()<.4: m["i","init"]=f"k{fresh()}"
    sealed="sealed " if i==3 and R.random()<.3 else ""
    fl=f"f{n[-1].lower()}"; s=f"{sealed}{sup} subclass: {n}\n  {ST}: {fl} = #{fl}\n"
    for (sd,x),v in m.items():
        if x=="init": s+=f'  initialize => self.log := self.log ++ "{v} "\n'
        else: s+=f"  {'class ' if sd=='c' else ''}{x} => {v}\n"
    load(n,s,"def",n,sup,m)
def caller(c):
    s=f"Object subclass: {c}\n"
    j=lambda xs:' ++ "|" ++ '.join(f"(GzS s: [{x}])" for x in xs)
    s+=f"  class u: x => {j(['x '+q for q in SEL])}\n"
    for n in N: s+=f"  class t{n}: x :: {n} => {j(['x '+q for q in SEL])}\n"
    s+="  class mk => "+j([f"{n} {NEW} {q}" for n in N for q in SEL])+"\n"
    s+="  class cl => "+j([f"{n} gamma" for n in N])+"\n"
    if ACT: s+="  class lg => "+j([f"{n} spawn log" for n in N])+"\n"
    load(c,s,"caller",c)
def check():
    for c in ("GzP","GzQ"):
        for v in V: emit(f'({c} u: {v}) ++ "|" ++ '+' ++ "|" ++ '.join(f"({c} t{n}: {v})" for n in N),"old",c,v)
        emit(f"{c} mk","mk",c); emit(f"{c} cl","cl",c)
        if ACT: emit(f"{c} lg","lg",c)
    emit(' ++ "|" ++ '.join(f"(GzS s: [((Beamtalk classNamed: #{n}) perform: #{NEW}) perform: #{q}])" for n in N for q in SEL),"mk","dyn")
root=("Actor" if ACT else "Value")+" subclass: GzRoot\n"+(f'  state: log = ""\n  log => self.log\n' if ACT else "")
load("GzRoot",root,"root")
load("GzS","Object subclass: GzS\n  class s: b => [b value printString] on: Error do: [:e | \"!\" ++ ([e kind printString] on: Error do: [:_f | e class name printString])]\n","root")
for n in N: cls(n)
for v,n in zip(V,N): emit(f"{v} := {n} {NEW}","inst",v,n)
caller("GzP"); caller("GzQ"); check()
for _ in range(steps):
    n=R.choice(N); s=R.choice(SEL); r=R.random()
    if r<.36: cls(n)
    elif r<.44: f=f"#p{fresh()}"; emit(f"{n} >> {s} => {f}","patch",n,("i",s),f)
    elif r<.48: f=f"#p{fresh()}"; emit(f"{n} class >> gamma => {f}","patch",n,("c","gamma"),f)
    elif r<.56: emit(f"{n} removeSelector: #{s}","unpatch",n,("i",s))
    elif r<.59: emit(f"{n} class removeSelector: #gamma","unpatch",n,("c","gamma"))
    elif r<.66: emit(f"{n} removeFromSystem","rm",n)
    elif r<.78:
        f={("i",x):f"#f{fresh()}" for x in R.sample(SEL,R.randint(0,2))}
        if R.random()<.4: f["c","gamma"]=f"#f{fresh()}"
        sup=R.choice(["GzRoot"]+N[:N.index(n)]*2); fl=f"f{n[-1].lower()}"
        mm=lambda sd:"#{"+", ".join(f"#{x} => [:_s | {v}]" for (d,x),v in f.items() if d==sd)+"}"
        emit(f"Object classBuilder name: #{n}; superclass: {sup}; fields: #{{#{fl} => #{fl}}}; methods: {mm('i')}; classMethods: {mm('c')}; register","build",n,sup,f)
    elif r<.86: t=R.choice([x for x in N if x!=n]); emit(f"{n} renameTo: #{t}","ren",n,t)
    elif r<.92: caller(R.choice(["GzP","GzQ"]))
    else: emit(f"{R.choice(V)} := {n} {NEW}","inst",lines and R.choice(V),n); t=tags[-1]; lines[-1]=f"{t[1]} := {n} {NEW}"
    check()
if PROJ:
    os.makedirs(f"{D}/src",exist_ok=True)
    open(f"{D}/beamtalk.toml","w").write('[package]\nname = "app"\nversion = "0.1.0"\n\n[dependencies]\ndep = { path = "dep" }\n')
    open(f"{D}/dep/beamtalk.toml","w").write('[package]\nname = "dep"\nversion = "0.1.0"\n')
    open(f"{D}/src/app_main.bt","w").write("Object subclass: AppMain\n  class go => GzA\n")
open(f"{D}/in.txt","w").write("\n".join(lines)+"\n")
W=f"fzi{seed}_{os.getpid()}"; BT=os.environ.get("BT") or os.path.abspath(os.path.join(os.path.dirname(__file__),"../../../target/debug/beamtalk"))
out=subprocess.run([BT,"repl","-e","--no-color","--workspace",W],stdin=open(f"{D}/in.txt"),stdout=subprocess.PIPE,stderr=subprocess.STDOUT,text=True,timeout=1500,cwd=D).stdout
subprocess.run([BT,"workspace","stop",W,"--force"],capture_output=True)
open(f"{D}/out.txt","w").write(out)
P=re.split(r"^> ?\n?",out,flags=re.M)[1:]
C={}; I={}; M={}; W={}; DEPC={}
def chain(n):
    r=[]
    while n in C and n not in r: r.append(n); n=C[n]["sup"]
    return r+[n]
def broken(n): return chain(n)[-1]!="GzRoot" or any(C[x].get("orphan") for x in chain(n) if x in C)  # orphan: loaded without its superclass, compiled as an actor
def look(n,key,recv):
    while n in C:
        c=C[n]; v=c["f"].get(key,c["m"].get(key))
        if v is None: n=c["sup"]; continue
        if v.startswith("super"): n=c["sup"]; continue
        if v=="self beta": return look(recv,("i","beta"),recv)
        if v.startswith("self.f"): return "#"+v[5:]
        return v
    return "!#does_not_understand"
def src(c,sup,ms): c.pop("built",None); c.pop("orphan",None); c.update(sup=sup,m=ms,f={},src=(sup,dict(ms)))
def apply(t,a):
    if re.search(r"^Error|Error:",a,re.M) : return False
    if t[0]=="def":
        sup=t[2]
        if DEPC.pop(t[1],0) and ACT: [I.pop(v) for v in list(I) if I[v]==t[1]]  # the project's class replaces the dependency's: another class, whose actors keep running
        while sup not in C and sup in W: sup=W[sup]
        C[t[1]]={"id":fresh()} if t[1] not in C else C[t[1]]; src(C[t[1]],sup,t[3]); broken(t[1]) and C[t[1]].update(orphan=1); W.pop(t[1],None)
    elif t[0]=="patch" and t[1] in C:
        c=C[t[1]]; sup,ms=c["src"] or (c["sup"],{}); src(c,sup,{**ms,t[2]:t[3]})
    elif t[0]=="unpatch" and t[1] in C:
        c=C[t[1]]
        if t[2] in c["f"]: del c["f"][t[2]]
        elif c["src"]: sup,ms=c["src"]; src(c,sup,{x:v for x,v in ms.items() if x!=t[2]})
    elif t[0]=="rm": C.pop(t[1],None); ACT and [I.pop(v) for v in list(I) if I[v]==t[1]]
    elif t[0]=="build":
        old=C.get(t[1]); C[t[1]]={"sup":t[2],"m":{},"f":dict(t[3]),"src":old and old["src"]}
        if ACT: [I.pop(v) for v in list(I) if I[v]==t[1]]
    elif t[0]=="ren" and t[1] in C:
        a,b=t[1:]; C[b]=C.pop(a); W[a]=b; W.pop(b,None); rn=lambda x:b if x==a else x
        for c in C.values():
            c["sup"]=rn(c["sup"]); c["src"]=c["src"] and (rn(c["src"][0]),c["src"][1])
        for q in M: M[q]={x:rn(y) for x,y in M[q].items()}
        if ACT:
            for v in I: I[v]=rn(I[v])
    elif t[0]=="caller": M[t[1]]={n:n for n in N}
    elif t[0]=="inst": I[t[1]]=t[2]
    return True
def want(t):
    now=M.get(t[1],{n:n for n in N}); any_="*"
    def on(n,key):
        if n not in C: return any_ if not key else "!missing"
        return any_ if broken(n) else look(n,key,n)
    if t[0]=="old":
        n=I.get(t[2]); return [any_ if n not in C else on(n,("i",q)) for _ in range(5) for q in SEL]
    if t[0]=="cl": return [on(now[n],("c","gamma")) for n in N]
    if t[0]=="mk": return ["!spawn" if ACT and now[n] in C and not C[now[n]]["m"] and C[now[n]].get("built") else on(now[n],("i",q)) for n in N for q in SEL]
    r=[]
    for n in N:
        n=now[n]
        if n not in C or broken(n): r.append(any_); continue
        r.append('"'+"".join(C[x]["m"]["i","init"]+" " for x in reversed(chain(n)[:-1]) if ("i","init") in C[x]["m"])+'"')
    return r
names=lambda t:[f"{w} {q}" for w in ["u"]+["t"+n for n in N] for q in SEL] if t[0]=="old" else [f"{n} {q}" for n in N for q in SEL] if t[0]=="mk" else N
bad=init=star=tot=0; prev=None; seen={}
for i,(l,t) in enumerate(zip(lines,tags)):
    a=P[i].strip() if i<len(P) else "<none>"
    if t[0]=="x": continue
    if PROJ and l=="nil" and t[0]=="def": apply(t,a); DEPC[t[1]]=1; continue
    if t[0] not in("old","mk","cl","lg"):
        ok=apply(t,a); prev=(i+1,l[:230] if not l.startswith("Work") else open(os.path.join(D,l.split('"')[1])).read(),"applied" if ok else "REFUSED "+a[:200])
        if t[0]=="build" and ok: C[t[1]]["built"]=1
        continue
    g=a.split("\n")[-1]; g=g[1:-1].replace('""','"').split("|") if g[:1]=='"' else None
    w=want(t); nm=names(t)
    if g is None or len(g)!=len(w):
        bad+=1; bad<=4 and print(f"  UNPARSED {i+1} {t} {a[:300]!r}\n    prev {prev}"); continue
    d=[]
    for x,y,z in zip(nm,g,w):
        tot+=1
        if z=="*": star+=1; continue
        if z=="!missing" and y.startswith("!"): continue
        if t[0] in("mk","lg") and ACT and z!=y and y.startswith("!") and C.get(M.get(t[1],{}).get(x.split()[0],x.split()[0]),{}).get("built"): continue
        if z!=y: d.append((x,y,z))
    if t[0]=="lg" and not os.environ.get("INITBAD"): init+=len(d); continue
    if d:
        key=(t[0],str(d))
        if key in seen: continue
        seen[key]=1; bad+=1
        if bad<=4: print(f"  BAD line {i+1} {t} (site, got, want) {d[:5]}\n    prev {prev}")
print("seed",seed,KIND,"lines",len(lines),"answers",len(P),"sites",tot,"wildcards",star,"known-init",init,"BAD",bad)
