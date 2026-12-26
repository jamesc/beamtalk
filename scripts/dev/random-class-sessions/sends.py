#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""One random session of sends, compared with a model: sends.py SEED [--steps N] [--bt PATH] [--out DIR].

Four classes, GzA to GzD below GzRoot, change in random ways while two compiled callers and a dynamic look-up send to old and new
instances. The whole session is written first and then piped into the prompt. See README.md.
"""
import argparse, random, sys, os, subprocess, re, shutil
ap=argparse.ArgumentParser(); ap.add_argument("seed",type=int); ap.add_argument("--steps",type=int,default=25); ap.add_argument("--bt",default="beamtalk")
ap.add_argument("--out",help="a folder that the session deletes and writes; s<SEED> here by default"); o=ap.parse_args()
seed,steps=o.seed,o.steps; BT=os.path.abspath(o.bt) if "/" in o.bt else o.bt
ACT=seed%2==1; PROJ=seed//2%2==1; SRV=ACT and seed//4%2==1  # PROJ: a project with a dependency, with files in src/, outside it, and classes typed at the prompt
R=random.Random(seed*7919+13); D=os.path.abspath(o.out or f"s{seed}"); shutil.rmtree(D,ignore_errors=True); os.makedirs(D)
N=["GzA","GzB","GzC","GzD"]; SEL=["alpha","beta"]; V=["i0","i1","i2"]
NEW="spawn" if ACT else "new"; ST="state" if ACT else "field"
lines=[]; tags=[]; k=0
def fresh():
    global k; k+=1; return k
def emit(l,*t): lines.append(l); tags.append(t)
DEP=[]
sn=lambda n: re.sub(r"(?<=[a-z])([A-Z])",r"_\1",n).lower()
def load(name,src,*t):
    global k
    if PROJ and name in ("GzRoot","GzA","GzB","GzC","GzD") and k<6 and name not in DEP:
        DEP.append(name); k+=1; os.makedirs(f"{D}/dep/src",exist_ok=True); open(f"{D}/dep/src/{sn(name)}.bt","w").write(src); emit("nil",*t); return
    r=R.random() if PROJ else R.choice([.1,1,1,1])
    if t[0]=="def" and r>=.3 and R.random()<.4 and src.count("\n")>3:  # some methods share a line
        h,*b=src.rstrip("\n").split("\n"); f=[x for x in b if x.startswith(f"  {ST}:")]; b=b[len(f):]
        if b: i=R.randint(1,len(b)); src="\n".join([h]+f+["  "+". ".join(x.strip() for x in b[:i])]+b[i:])+"\n"
    if r<.3 and t[0]=="def" and [x for x in t[3] if x[1] in SEL+["gamma"]]:
        fresh(); h,*b=src.rstrip("\n").split("\n"); emit(h+"  "+". ".join(x.strip() for x in b),*t); return
    if r<.75:
        d=f"src/{'p'+str(fresh())}"; os.makedirs(f"{D}/{d}"); os.makedirs(f"{D}/hold",exist_ok=True); h=f"hold/{k}.txt"; open(f"{D}/{h}","w").write(src); f=f"{d}/{sn(name)}.bt"
        emit(f'(File writeAll: "{f}" contents: (File readAll: "{h}") unwrap) unwrap',"x"); emit(f'Workspace load: "{f}"',*t); return
    d=f"{D}/{fresh()}"; os.makedirs(d); open(f"{d}/{name.lower()}.bt","w").write(src)
    emit(f'Workspace load: "{d}/{name.lower()}.bt"',*t)
def val(s,n,m={}):
    r=R.random(); f=fresh()
    if r<.35: return f"#v{f}"
    if r<.5: return f"#(#w{f})"
    if r<.72: return f"super {s}"
    if s=="alpha" and r<.88: return "self beta"
    if s!="gamma" and ("t","field") in m and r<.95: return f"self.t{n[-1].lower()}"
    if s!="gamma": return f"self.f{n[-1].lower()}"
    return f"#v{f}"
TERM="terminate: _r => Erlang persistent_term put: #gz value: "
def cls(n):
    i=N.index(n); sup=R.choice(["GzRoot"]+N[:i]*2); m={}; tf=f"t{n[-1].lower()}"
    if R.random()<.25: m["t","field"]=1  # a typed field without a default, which an `initialize` may set
    for s in SEL:
        if R.random()<.5: m["i",s]=val(s,n,m)
    if R.random()<.4: m["c","gamma"]=val("gamma",n)
    if ACT and R.random()<(.8 if ("t","field") in m else .4): m["i","init"]=f"k{fresh()}"
    if ACT and R.random()<.25: m["i","terminate:"]=f"#k{fresh()}"
    if SRV and R.random()<.25: m["i","link"]=f"k{fresh()}"
    sealed="sealed " if i==3 and R.random()<.3 else ""
    fl=f"f{n[-1].lower()}"; s=f"{sealed}{sup} subclass: {n}\n  {ST}: {fl} = #{fl}\n"+(f"  {ST}: {tf} :: Integer\n" if ("t","field") in m else "")
    for (sd,x),v in m.items():
        if sd=="t": continue
        if x=="init": s+=f'  initialize => self.log := self.log ++ "{v} "'+(f". self.{tf} := 1" if ("t","field") in m else "")+"\n"
        elif x=="terminate:": s+=f"  {TERM}{v}\n"
        elif x=="link": s+=f'  onLinkedExit: _p :: Pid | Port reason: _r :: Object => self.log := self.log ++ "{v} "\n'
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
    if ACT: s+='  class ex => '+' ++ "|" ++ '.join(f"(GzS x: [{n} spawn])" for n in N)+"\n"
    load(c,s,"caller",c)
def check():
    for c in ("GzP","GzQ"):
        for v in V: emit(f'({c} u: {v}) ++ "|" ++ '+' ++ "|" ++ '.join(f"({c} t{n}: {v})" for n in N),"old",c,v)
        emit(f"{c} mk","mk",c); emit(f"{c} cl","cl",c)
        if ACT: emit(f"{c} lg","lg",c); emit(f"{c} ex","ex",c)
    emit(' ++ "|" ++ '.join(f"(GzS s: [((Beamtalk classNamed: #{n}) perform: #{NEW}) perform: #{q}])" for n in N for q in SEL),"mk","dyn")
root=("Server" if SRV else "Actor" if ACT else "Value")+" subclass: GzRoot\n"+(f'  state: log = ""\n  log => self.log\n' if ACT else "")
load("GzRoot",root,"root")
if ACT: load("GzK","Actor subclass: GzK\n  boom: p => (Erlang erlang) exit: p reason: #boom\n","root")  # not the spawner: an exit of that one ends a server
load("GzS","Object subclass: GzS\n  class s: b => [b value printString] on: Error do: [:e | \"!\" ++ ([e kind printString] on: Error do: [:_f | e class name printString])]\n"
  # What the log of a new actor says after a linked process died, or `!` if the actor did too, and what its `terminate:` left.
  "  class x: b =>\n    Erlang persistent_term put: #gz value: #none\n    l := [a := b value. GzK spawn boom: a pid. r := a log. a stop. r] on: Exception do: [:_e | \"!\"]\n"
  '    l ++ "," ++ (Erlang persistent_term get: #gz) printString\n',"root")
for n in N: cls(n)
for v in V: emit(f"{v} := nil","x")
for v,n in zip(V,N): emit(f"{v} := {n} {NEW}","inst",v,n)
caller("GzP"); caller("GzQ"); check()
for _ in range(steps):
    n=R.choice(N); s=R.choice(SEL); r=R.random()
    if r<.36: cls(n)
    elif ACT and r<.38: f=f"#k{fresh()}"; emit(f"{n} >> {TERM}{f}","patch",n,("i","terminate:"),f)
    elif ACT and r<.4: emit(f"{n} removeSelector: #terminate:","unpatch",n,("i","terminate:"))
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
W=f"fzs{seed}_{os.getpid()}"
try: out=subprocess.run([BT,"repl","-e","--no-color","--workspace",W],stdin=open(f"{D}/in.txt"),stdout=subprocess.PIPE,stderr=subprocess.STDOUT,text=True,errors="replace",timeout=1500,cwd=D).stdout
except subprocess.TimeoutExpired: print("FOUND the session hangs"); sys.exit(1)
finally: subprocess.run([BT,"workspace","stop",W,"--force"],stdin=subprocess.DEVNULL,capture_output=True)
open(f"{D}/out.txt","w").write(out)
P=re.split(r"^> ?\n?",out,flags=re.M)[1:]
C={}; I={}; M={}; W={}; DEPC={}
def chain(n):
    r=[]
    while n in C and n not in r: r.append(n); n=C[n]["sup"]
    return r+[n]
def broken(n): return chain(n)[-1]!="GzRoot" or any(C[x].get("orphan") for x in chain(n) if x in C)  # orphan: loaded without its superclass, compiled as an actor
def look(n,key,recv,old=False):
    while n in C:
        c=C[n]; v=c["f"].get(key,c["m"].get(key))
        if v is None: n=c["sup"]; continue
        if v.startswith("super"): n=c["sup"]; continue
        if v=="self beta": return look(recv,("i","beta"),recv,old)
        if v.startswith("self.t"): return "*" if old and ACT else "1" if ACT else "nil"  # an actor older than the field has `nil`
        if v.startswith("self.f"): return "#"+v[5:]
        return v
    return "!#does_not_understand"
def unset(n): return ACT and any(("t","field") in C[x]["m"] and ("i","init") not in C[x]["m"] for x in chain(n)[:-1])  # it can't start
def src(c,sup,ms): c.pop("built",None); c.pop("orphan",None); c.update(sup=sup,m=ms,f={},src=(sup,dict(ms)))
def apply(t,a):
    if re.search(r"^Error|Error:",a,re.M) : return False
    if t[0]=="def":
        sup=t[2]
        if DEPC.pop(t[1],0) and ACT: [I.pop(v) for v in list(I) if I[v]==t[1]]  # the project's class replaces the dependency's: another class, whose actors keep running
        while sup not in C and sup in W: sup=W[sup]
        C[t[1]]={"id":fresh()} if t[1] not in C else C[t[1]]; src(C[t[1]],sup,t[3]); broken(t[1]) and C[t[1]].update(orphan=1); W.pop(t[1],None)
        if not broken(t[1]): [C[x].pop("orphan",None) for x in C if t[1] in chain(x)]  # compiled again now that all above them is there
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
        return any_ if broken(n) else look(n,key,n,t[0]=="old")
    if t[0]=="old":
        n=I.get(t[2]); return [any_ if n not in C else on(n,("i",q)) for _ in range(5) for q in SEL]
    if t[0]=="cl": return [on(now[n],("c","gamma")) for n in N]
    if t[0]=="mk": return ["!#instantiation_error" if now[n] in C and not broken(now[n]) and unset(now[n]) else "!spawn" if ACT and now[n] in C and not C[now[n]]["m"] and C[now[n]].get("built") else on(now[n],("i",q)) for n in N for q in SEL]
    r=[]
    for n in N:
        n=now[n]
        if n not in C or broken(n): r.append(any_); continue
        term=look(n,("i","terminate:"),n); term="#none" if term[0]=="!" else term
        if unset(n): r.append("!#instantiation_error" if t[0]=="lg" else "!,"+term); continue  # it runs `terminate:` too
        log="".join(C[x]["m"]["i","init"]+" " for x in reversed(chain(n)[:-1]) if ("i","init") in C[x]["m"])
        if t[0]=="lg": r.append('"'+log+'"'); continue
        hook=look(n,("i","link"),n)
        r.append(("!" if hook[0]=="!" else log+hook+" ")+","+term)
    return r
names=lambda t:[f"{w} {q}" for w in ["u"]+["t"+n for n in N] for q in SEL] if t[0]=="old" else [f"{n} {q}" for n in N for q in SEL] if t[0]=="mk" else N
log=open(f"{D}/log.txt","w"); bad=star=tot=0; prev=None; seen={}
for i,(l,t) in enumerate(zip(lines,tags)):
    a=P[i].strip() if i<len(P) else "<none>"
    if t[0]=="x": continue
    if PROJ and l=="nil" and t[0]=="def": apply(t,a); DEPC[t[1]]=1; continue
    if t[0] not in("old","mk","cl","lg","ex"):
        if t[0]!="caller": log.write(f"{i+1} "+(l if l[:4]!="Work" else open(os.path.join(D,l.split('"')[1])).read().rstrip())+"\n    => "+a.replace("\n","\n       ")+"\n")
        ok=apply(t,a); prev=(i+1,l[:230] if not l.startswith("Work") else open(os.path.join(D,l.split('"')[1])).read(),"applied" if ok else "REFUSED "+a[:200])
        if t[0]=="build" and ok: C[t[1]]["built"]=1
        continue
    g=a.split("\n")[-1]; g=g[1:-1].replace('""','"').split("|") if g[:1]=='"' else None
    w=want(t); nm=names(t)
    if g is None or len(g)!=len(w):
        bad+=1; bad<=4 and print(f"FOUND line {i+1} {t}: no answer in {a[:300]!r}\n    after {prev}"); continue
    d=[]
    for x,y,z in zip(nm,g,w):
        tot+=1
        if z=="*": star+=1; continue
        if z=="!missing" and y.startswith("!"): continue
        if t[0] in("mk","lg","ex") and ACT and z!=y and y.startswith("!") and C.get(M.get(t[1],{}).get(x.split()[0],x.split()[0]),{}).get("built"): continue
        if z!=y: d.append((x,y,z))
    if d:
        key=(t[0],str(d))
        if key in seen: continue
        seen[key]=1; bad+=1
        if bad<=4: print(f"FOUND line {i+1} {t} (site, got, want) {d[:5]}\n    after {prev}")
print(f"seed {seed}: {'server' if SRV else 'actor' if ACT else 'value'} classes{' in a project' if PROJ else ''}, {tot} answers, {star} of them not modelled")
sys.exit(1 if bad else 0)
