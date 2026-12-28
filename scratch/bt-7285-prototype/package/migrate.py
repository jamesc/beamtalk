import subprocess,time,re
p=subprocess.Popen(['beamtalk','repl','--ephemeral'],stdin=subprocess.PIPE,stdout=open('mig.log','w'),stderr=subprocess.STDOUT,text=True)
def s(*l,w=1.5):
    for x in l: p.stdin.write(x+"\n"); p.stdin.flush(); time.sleep(w)
s(':sync',w=10)
s('a := Asker spawn','w := Worker spawn','x := Worker spawn','a ask: w sel: #park args: #() extra: #("migrated")','a watch: x','a later: 25000 key: "timer"','a open',w=1)
for n in (2,3,4):
    t=open('src/asker.bt').read()
    t=re.sub(r'  shapeVersion: \d\n','',t).replace('typed Actor subclass: Asker\n','typed Actor subclass: Asker\n  shapeVersion: %d\n'%n)
    t=t.replace('  state: got ::','  state: extra%d :: Integer = %d\n  state: got ::'%(n,n),1)
    if n>2: t=re.sub(r'  class migrateFromV\d.*\n','',t)
    t+='  /// x\n  class migrateFromV%d: old :: Dictionary -> Dictionary => old at: #extra%d put: %d\n'%(n-1,n,n)
    if n==4: t=t.replace('add: "{k}:','add: "NEW {k}:')
    open('src/asker.bt','w').write(t); s(':sync',w=4)
s('w release: 7','x kill','a open',w=1); time.sleep(12)
s('a isAlive','a got printString','a open','Asker shapeVersion','a inspect',w=1)
p.stdin.close();p.wait(60)
