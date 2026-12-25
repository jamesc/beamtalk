#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""The changes of a session with their answers: show.py t<SEED> LAST_LINE [FIRST_LINE]."""
import re,sys
D=sys.argv[1]; to=int(sys.argv[2]); fr=int(sys.argv[3]) if len(sys.argv)>3 else 1
L=open(D+"/in.txt").read().split("\n"); P=re.split(r"^> ?\n?",open(D+"/out.txt").read(),flags=re.M)[1:]
for i,(l,p) in enumerate(zip(L,P)):
    if i+1>to or i+1<fr or l.startswith("(Gz") or " mk" in l or " cl" in l[:8] or " lg" in l[:8]: continue
    if l.startswith("Workspace"):
        l=open(l.split('"')[1] if l.split('"')[1][0]=='/' else sys.argv[1]+'/'+l.split('"')[1]).read()
        if "GzP" in l or "GzQ" in l: l=l.split("\n")[0]
    p=re.sub(r"⚠[^\n]*\n(  Hint[^\n]*\n)?","",p)
    print(i+1,l.strip(),"\n      =>",p.strip()[:260].replace("\n"," | "))
