#!/usr/bin/env python3
"""patch.py out_variant switch,switch,...   patch every hot .core and compile it as the build does"""
import re,sys,os,glob,subprocess,collections
H=os.path.dirname(os.path.abspath(__file__)); S=os.path.dirname(H); PKG=os.environ.get('PKG','lox'); EB=f'{S}/{PKG}/_build/dev/ebin'
name,sw=sys.argv[1],[s for s in sys.argv[2].split(',') if s]
A=r"'(?:[^'\\]|\\.)*'"
fields={}
for f in glob.glob(f'{S}/{PKG}/src/**/*.bt',recursive=True):
    t=open(f).read(); m=re.search(r'Value subclass: (\w+)',t)
    if m: fields[m.group(1)]=set(re.findall(r'^\s*field: (\w+)',t,re.M))
# dropping the self check or a class-arm miss is right only when the class has no subclasses
if PKG!='lox' and {'self','kind'}&set(sw): sys.exit('self and kind need sealed classes; only lox has them')
n=collections.Counter(); uid=[0]
def bal(s,i):
    """end of the parenthesised group opening at s[i], skipping quoted atoms/strings"""
    d=0
    while True:
        c=s[i]
        if c in "'\"":
            j=i+1
            while s[j]!=c: j+=2 if s[j]=='\\' else 1
            i=j
        elif c in '([{': d+=1
        elif c in ')]}':
            d-=1
            if d==0: return i+1
        i+=1
def args(s):
    out=[];d=0;b=0;i=0
    while i<len(s):
        c=s[i]
        if c in "'\"":
            j=i+1
            while s[j]!=c: j+=2 if s[j]=='\\' else 1
            i=j
        elif c in '([{': d+=1
        elif c in ')]}': d-=1
        elif c==',' and d==0: out.append(s[b:i].strip()); b=i+1
        i+=1
    if s[b:].strip(): out.append(s[b:].strip())
    return out
def calls(s,head,fn):
    """rewrite every `head(args)`; inner ones first"""
    i=len(s)
    while True:
        i=s.rfind(head+'(',0,i)
        if i<0: return s
        e=bal(s,i+len(head)); r=fn(args(s[i+len(head)+1:e-1]),s[i:e])
        if r is not None: s=s[:i]+r+s[e:]
def sub(k,p,r,s,**kw):
    s,c=re.subn(p,r,s,**kw); n[k]+=c; return s
def v(): uid[0]+=1; return f'_Hv{uid[0]}'
G="call 'bt_g':'any'()"
def swapped(const,old): return f"case {G} of <'false'> when 'true' -> {const} <_> when 'true' -> {old} end"
TK=re.compile(r"""'(?:[^'\\]|\\.)*'|"(?:[^"\\]|\\.)*"|\bcase\b|\bend\b""")
def case_end(s,i):
    d=0
    for m in TK.finditer(s,i):
        t=m.group(0)
        if t in('case','receive'): d+=1
        elif t=='end':
            d-=1
            if d==0: return m.end()
def patch(mod,s):
    if 'swapown' in sw: s=sub('swapown',r"call 'persistent_term':'get'\('\w+ class', 'false'\)",lambda m:swapped("'true'",m.group(0)),s)
    if 'swapmoved' in sw: s=sub('swapmoved',rf"call 'persistent_term':'get'\('\$bt_superclass_module:[^']*', ({A})\)",lambda m:swapped(m.group(1),m.group(0)),s)
    if 'swapchain' in sw: s=sub('swapchain',rf"(call 'persistent_term':'get'\(\{{'beamtalk_superclass_chain', {A}\}}, 'undefined'\)) of <({A})>",lambda m:swapped(m.group(2),m.group(1))+f" of <{m.group(2)}>",s)
    if 'swapstatic' in sw: s=sub('swapstatic',r"case call 'persistent_term':'get'\('(\w+) class static calls', ~\{\}~\) of <~\{\{[^}]*?\} := (_StaticRef@\d+)\}~> when 'true' -> \2 <_> when 'true' -> (call 'beamtalk_class_shadow_flags':'static_call_target'\((?:[^()]*)\)) end",lambda m:swapped("{'$beamtalk_class', '%s'}"%m.group(1),m.group(0)),s)
    if 'moved' in sw: s=sub('moved',rf"call 'persistent_term':'get'\('\$bt_superclass_module:[^']*', ({A})\)",r"\1",s)
    if 'chain' in sw: s=sub('chain',rf"call 'persistent_term':'get'\(\{{'beamtalk_superclass_chain', {A}\}}, 'undefined'\) of <({A})>",r"\1 of <\1>",s)
    if 'static' in sw or 'atomkey' in sw:
        def f(m):
            if 'static' in sw: return "{'$beamtalk_class', '%s'}"%m.group(1)
            x=v(); return f"case call 'persistent_term':'get'('{m.group(1)}>>{m.group(3)}', 'false') of <'false'> when 'true' -> {m.group(2)} <{x}> when 'true' -> {x} end"
        p=rf"case call 'persistent_term':'get'\('(\w+) class static calls', ~\{{\}}~\) of <~\{{\{{[^}}]*?\}} := (_StaticRef@\d+)\}}~> when 'true' -> \2 <_> when 'true' -> (call 'beamtalk_class_shadow_flags':'static_call_target'\((?:[^()]*)\)) end"
        if 'static' in sw: s=sub('static',p,lambda m:"{'$beamtalk_class', '%s'}"%m.group(1),s)
        else:
            def g(m):
                key=re.search(r"\(\{(?:'constant_value', [^,]+, )?('[^']*'), ('[^']*')",m.group(3)); x=v()
                return f"case call 'persistent_term':'get'('sc:{m.group(1)}:{key.group(2)[1:-1]}', 'false') of <'false'> when 'true' -> {m.group(3)} <{x}> when 'true' -> {x} end"
            s=sub('atomkey',p,g,s)
    if 'getter' in sw:
        def f(m):
            c,body,sel,rv=m.group(1),m.group(0),m.group(3),m.group(4)
            if sel not in fields.get(c,()): return body
            n['getter_inlined']+=1; x=v(); d=m.group(2)
            return body.replace(d,f"case {rv} of <~{{'{sel}' := {x}}}~> when 'true' -> {x} <_> when 'true' -> {d} end")
        s=sub('getter',r"<~\{'\$beamtalk_class' := '(\w+)'\}~> when 'true' -> \( case (?:call 'persistent_term':'get'\([^()]*\)|'[^']*') of <'[^']*'> when 'true' -> (call '[^']*':'dispatch'\('(\w+)', \[\], (_\w+@\d+)\))",f,s)
    if 'getter1' in sw or 'swapgetter' in sw:   # the whole getter as one map match, before the moved check
        def f(m):
            rv,c,sel=m.group(1),m.group(2),m.group(3)
            if sel not in fields.get(c,()): return m.group(0)
            n['getter1_inlined']+=1; x=v()
            pat=f"<~{{'$beamtalk_class' := '{c}', '{sel}' := {x}}}~> when "
            if 'swapgetter' in sw:   # the guard decides whether the one-match read is allowed
                return f"SWAPG[{rv}|{c}|{sel}|{x}]"+m.group(0)
            return f"case {rv} of {pat}'true' -> {x} "+m.group(0)[len(f'case {rv} of '):]
        s=sub('getter1',r"case (_TTaggedRecv@\d+) of <~\{'\$beamtalk_class' := '(\w+)'\}~> when 'true' -> \( case (?:call 'persistent_term':'get'\([^()]*\)|'[^']*') of <'[^']*'> when 'true' -> call '[^']*':'dispatch'\('(\w+)', \[\], \1\)",f,s)
    while (m:=re.search(r"SWAPG\[([^|]*)\|([^|]*)\|([^|]*)\|([^]]*)\]",s)):
        rv,c,sel,x=m.groups(); e=case_end(s,m.end()); assert e; old=s[m.end():e]; g=v()
        s=s[:m.start()]+f"case {G} of <'false'> when 'true' -> case {rv} of <~{{'$beamtalk_class' := '{c}', '{sel}' := {x}}}~> when 'true' -> {x} <_> when 'true' -> call 'beamtalk_message_dispatch':'send'({rv}, '{sel}', []) end <_> when 'true' -> {old} end"+s[e:]
    if 'binctx' in sw:
        s=sub('binctx',r"let (_BinMatch@\d+) = case (_Match@\d+) of <\{'beamtalk_string', (_BinInner@\d+)\}> when 'true' -> \3 <(_BinOther@\d+)> when 'true' -> \4 end in case \1 of","case \\2 of",s)
    if 'valinl' in sw:
        s=sub('valinl',r"\( apply '__method_value:'/2\((_TTaggedRecv@\d+), (_TTaggedArg@\d+)\) -\| \[[^\]]*\] \)",r"\2",s)
    def disp(pred,k):
        def f(a,whole):
            m=re.match(r"call ('bt@[^']*'):",whole)
            if not pred(m.group(1)) or not a[1].startswith('['): return None
            sel="'__method_"+a[0][1:]; aa=args(a[1][1:-1]); n[k]+=1
            return f"call {m.group(1)}:{sel}({', '.join([a[2]]+aa)})"
        return f
    def allmods(s,f):
        for h in sorted(set(re.findall(r"call 'bt@[^']*':'dispatch'(?=\()",s))): s=calls(s,h,lambda a,w:f(a,w))
        return s
    if 'inlist' in sw:
        def f(a,w):
            X=a[2]; x=v(); 
            if a[0]=="'first'": n['inlist']+=1; return f"case {X} of <[{x}|_]> when 'true' -> {x} <_> when 'true' -> {w} end"
            if a[0]=="'rest'": n['inlist']+=1; return f"case {X} of <[_|{x}]> when 'true' -> {x} <_> when 'true' -> {w} end"
            if a[0]=="'size'": n['inlist']+=1; return f"call 'erlang':'length'({X})"
        # not re-entrant on its own fallback: mark it
        s=calls(s.replace("call 'bt@stdlib@list':'dispatch'","call 'bt@stdlib@list':'DISP'"),"call 'bt@stdlib@list':'DISP'",f).replace("'DISP'","'dispatch'")
    if 'intuple' in sw:
        def f(a,w):
            if a[0]!="'at:'": return None
            i=a[1][1:-1]; X=a[2]; n['intuple']+=1
            return f"case {i} of <_Ix> when call 'erlang':'and'(call 'erlang':'>='(_Ix, 1), call 'erlang':'=<'(_Ix, call 'erlang':'tuple_size'({X}))) -> call 'erlang':'element'(_Ix, {X}) <_> when 'true' -> {w} end"
        s=calls(s,"call 'bt@stdlib@tuple':'dispatch'",f)
    if 'direct' in sw: s=allmods(s,disp(lambda m:'@stdlib@' not in m,'direct'))
    if 'directstd' in sw: s=allmods(s,disp(lambda m:'@stdlib@' in m,'directstd'))
    if 'self' in sw:
        s=sub('self',r"(let (_TTaggedRecv@\d+) = Self in (?:(?!case \2 of).)*?case \2 of )<~\{'\$beamtalk_class' := '\w+'\}~>( when 'true' -> \( apply )",r"\1<_>\3",s,flags=re.S)
    if 'exexists' in sw:
        s=sub('exexists',r"case call 'beamtalk_class_registry':'class_exists'\(('\w+')\) of <'false'> when 'true' -> call 'beamtalk_class_dispatch':'raise_undefined_class'\('\w+'\) <_> when 'true' -> \1 end",r"\1",s)
    if 'innertry' in sw:
        # number op number needs no try of its own: the outer handler or the raw error is the same
        s=sub('innertry',r"case call 'erlang':'is_number'\((_BinLeft@\d+)\) of <'true'> when 'true' -> try \( (call 'erlang':'[-+*/]'\(\1, (_BinRight@\d+)\))",
          lambda m:f"case call 'erlang':'and'(call 'erlang':'is_number'({m.group(1)}), call 'erlang':'is_number'({m.group(3)})) of <'true'> when 'true' -> {m.group(2)} <_> when call 'erlang':'is_number'({m.group(1)}) -> try ( {m.group(2)}",s)
    if 'kind' in sw:
        s=sub('kind',r"call 'beamtalk_behaviour_intrinsics':'valueIsKindOfClass'\([^()]*\)","'false'",s)
    if 'mapsget' in sw:
        s=sub('mapsget',r"case call 'maps':'get'\('\$beamtalk_class', (\w+@?\d*), 'undefined'\) of <('\w+')> when 'true' -> 'true'",r"case \1 of <~{'$beamtalk_class' := \2}~> when 'true' -> 'true'",s)
    if 'tupguard' in sw:
        s=sub('tupguard',r"when call 'erlang':'and'\(call 'erlang':'and'\(call 'erlang':'not'\(call 'erlang':'is_record'\(\w+@\d+, 'beamtalk_string', 2\)\), call 'erlang':'not'\(call 'erlang':'is_record'\(\w+@\d+, '\$beamtalk_class', 2\)\)\), call 'erlang':'not'\(call 'erlang':'is_record'\(\w+@\d+, '\$beamtalk_metaclass', 2\)\)\) ->","when 'true' ->",s)
    if 'pdproxy' in sw or 'pdraw' in sw:
        def f(a,w):
            n['pd']+=1; x=v()
            g=f"call 'erlang':'get'({a[1]})" if 'pdraw' in sw else f"call 'beamtalk_process_ops':'dictGet'({a[1]})"
            none="'undefined'"
            return f"case {g} of <{none}> when 'true' -> apply {a[2]} () <{x}> when 'true' -> {x} end"
        s=calls(s,"call 'bt@stdlib@process_dictionary':'class_at:ifAbsent:'",f)
    return s
out=f'{H}/var/'+('' if PKG=='lox' else PKG+'-')+name; subprocess.run(['rm','-rf',out]); os.makedirs(out)
for f in glob.glob(EB+'/*.core'):
    if PKG=='lox' and re.search(r'scanner|parser|resolver|printer|@compiler|session|outcome|bench',f): continue
    s=open(f).read(); t=s; allsw=sw
    if 'swapgetter' in allsw: sw=['swapgetter']; t=patch('',t); sw=[x for x in allsw if x!='swapgetter']
    t=patch('',t); sw=allsw
    if t!=s: open(f'{out}/{os.path.basename(f)}','w').write(t)
print(name,dict(n))
r=subprocess.run(['erl','-noshell','-eval',f'''[begin case compile:file(F,[from_core{",inline,{{inline_size,24}}" if "inl" in sw else ""},return_errors,return_warnings,debug_info,clint,{{outdir,"{out}"}}]) of {{ok,_,_}}->ok; E->io:format("~p ~P~n",[F,E,40]) end end||F<-filelib:wildcard("{out}/*.core")],halt().'''],capture_output=True,text=True)
if r.stdout.strip(): print(r.stdout[:3000]); sys.exit(1)
