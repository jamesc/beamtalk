# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Writes `@expect` in 20 spellings at every position of 7 templates: expect_positions.py OUT_DIR (BT-7103)."""
import os,sys,json
out=sys.argv[1]
H='// Copyright 2026 James Casey\n// SPDX-License-Identifier: Apache-2.0\n\n'
# § marks a position; the text before it on its line is the indentation or an opener
T={
'members':'§Object subclass: Foo\n  §state: x :: Integer = 0\n  §field: y = 1\n\n  §a => §self b\n\n  §b: n =>\n    §z := n\n    §z. §self a\n    §^z\n\n  §class c => 1\n\n  §sealed d => 2\n§',
'standalone':'Object subclass: Foo\n  a => 1\n\n§Foo >> b => §self a\n\n§Foo class >> c: n => §n\n\n§Foo >> d =>\n  §self a\n  §self b\n\n§Foo >> e => 3\n§',
'indented':'Object subclass: Foo\n  a => 1\n\n  §Foo >> b => 2\n  §Foo >> c =>\n    §self a\n§',
'lastbody':'Object subclass: Foo\n  a =>\n    §self b\n    §\n\n§Foo >> b =>\n  self a\n  §\n§Foo >> c => 3\n',
'groups':'Object subclass: Foo\n  a: n =>\n    n do: [:y | §y foo]\n    n do: [\n      §n foo\n      §n bar. §n baz\n      §]\n    [§n >> Foo] value\n    (§n foo)\n    #(§1, §2)\n    #{§Integer => §1, §String => 2}\n    n match: [\n      §1 -> §n foo;\n      §_ -> 2\n    ]\n  b => 1\n',
'top':'§x := 1\n§x foo\n\n§Foo >> n\n§Foo >> b => 1\n§x bar. §x baz\n§Foo class >> c => 2\n§',
'protocol':'§Protocol define: P\n  §one -> Integer\n  §two => 2\n\n§type Id = Integer\n\n§Object subclass: Foo\n  §uses: P\n  §a => 1\n\n§Object subclass: Bar\n§  a => 1\n',
}
V={'line':'@expect type\n{i}','line+c':'@expect type // c\n{i}','line+d':'@expect type /// d\n{i}','reason':'@expect type, dnu "why"\n{i}','blank':'@expect type\n\n{i}','c+line':'// c\n{i}@expect type\n{i}','d+line':'/// d\n{i}@expect type\n{i}','line+d2':'@expect type\n{i}/// d\n{i}','line+c2':'@expect type\n{i}// c\n{i}','twice':'@expect type\n{i}@expect dnu\n{i}',
'dot':'@expect type. ','dot-reason':'@expect type, dnu "why". ','dot-nl':'@expect type.\n{i}','same':'@expect type ','two-dot':'@expect type. @expect dnu. ','dot-two':'@expect type. n foo. ','dot-c':'@expect type. // c\n{i}','lone':'@expect type. n foo\n{i}','lone-kw':'@expect type. n at: 1 put: 2\n{i}','lone-map':'@expect type. #{Integer => 1}\n{i}'}
k=0
for t,s in T.items():
    parts=s.split('§')
    for p in range(1,len(parts)):
        pre=''.join(parts[:p]); post=''.join(parts[p:]); l=pre.rsplit('\n',1)[-1]; i=l if not l.strip() else ' '*(len(l)-len(l.lstrip())+2)
        for v,d in V.items():
            q=f'{out}/{t}-{p}-{v}'; os.makedirs(q); open(q+'/foo.bt','w').write(H+pre+d.replace('{i}',i)+post); k+=1
print(k)
