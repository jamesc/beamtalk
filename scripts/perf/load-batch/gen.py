# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""gen.py N DIR: a package `pk` of N classes that use each other"""
import sys,os
n,d=int(sys.argv[1]),sys.argv[2]
os.makedirs(d+'/src'); open(d+'/beamtalk.toml','w').write('[package]\nname = "pk"\nversion = "0.1.0"\n')
for i in range(n):
    sup='Value' if i%10==0 else f'Pk{i-i%10}'
    a,b=(i*7+3)%n,(i*13+5)%n
    t=f'{sup} subclass: Pk{i}\n  field: f{i} :: Integer = {i}\n'
    for k in range(8): t+=f'  m{i}x{k}: x :: Integer -> Integer => x + self.f{i} + {k}\n'
    t+=f'  class c{i} -> Integer => {i}\n  class d{i}: x :: Integer -> Integer => x + {i}\n'
    if a!=i: t+=f'  class g{i}: o :: Pk{a} -> Integer => o f{a} + 1\n'
    if b!=i: t+=f'  class s{i} -> Integer => (Pk{b} d{b}: 1) + 1\n'
    t+=f'  class k{i}: o => o match: [_ :: Pk{i} -> 2; _ :: Pk{b} -> 1; _ -> 0]\n'
    open(f'{d}/src/pk{i}.bt','w').write(t)
