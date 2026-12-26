#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""One random session of constructors, compared with a model: constructors.py SEED [--steps N] [--bt PATH] [--out DIR] [--busy].

Four classes, GzA to GzD below GzR, change which `new` and `new:` they define, and after each change every class gets both messages in every
way there is to send them (ADR 0170). The whole session is written first and then piped into the prompt. See README.md.
"""
import argparse, os, random, re, shutil, subprocess, sys

ap = argparse.ArgumentParser()
ap.add_argument("seed", type=int); ap.add_argument("--steps", type=int, default=25); ap.add_argument("--bt", default="beamtalk")
ap.add_argument("--out", help="a folder that the session deletes and writes; c<SEED> here by default")
ap.add_argument("--busy", action="store_true", help="an actor sends all the time, and what it saw that fits no state is printed, not judged")
o = ap.parse_args()
BT = os.path.abspath(o.bt) if "/" in o.bt else o.bt
D = os.path.abspath(o.out or f"c{o.seed}")
R = random.Random(o.seed * 104729 + 7)
VALUE = o.seed % 2 == 1            # below Value, where the generated constructors build; else below Object, where a user's do
MAKE = VALUE or o.seed % 4 != 0    # GzR has `class make => self new`, which compiles below Object only if GzR has constructors too
ROOT, N = "GzR", ["GzA", "GzB", "GzC", "GzD"]
ARGS = {"map": "#{#x => 4}", "5": "5", "bad": "#{#nope => 1}"}
SHOWN = {None: "", "map": ", #{#x => 4}", "5": ", 5", "bad": ", #{#nope => 1}"}

C = {}         # class -> sup, abs, sealed, y (the field's default), built (by ClassBuilder), new and new: -> (tag, does it send super)
lines = []     # the prompt's input
want = []      # (answer, site, the change before it), by the number in the output
changes = ["the start"]
states = set() # every answer a busy caller may see
k = 0


def fresh():
    global k; k += 1; return k


def load(name, src):
    d = f"{D}/{fresh()}"; os.makedirs(d)
    with open(f"{d}/{name.lower()}.bt", "w") as f: f.write(src)
    lines.append(f'Workspace load: "{d}/{name.lower()}.bt"')


# ---- the model

def chain(n):
    r = []
    while n in C: r.append(n); n = C[n]["sup"]
    return r


def definer(sel, n): return next((m for m in chain(n) if sel in C[m]["m"]), None)


def run(sel, n, recv, arg):
    """What the constructor found from n on answers: #(#tag, receiver[, argument]), or the superclass's answer inside it."""
    d = definer(sel, n)
    if d is None: return None
    tag, sup = C[d]["m"][sel]
    if not sup: return f"#(#{tag}, {recv}{arg})"
    up = run(sel, C[d]["sup"], recv, arg)
    return "!any" if up is None or up[0] == "!" else f"#(#{tag}, {up})"


def answer(sel, n, arg=None, meta=False):
    if n not in C: return "!#class_not_found"
    found = definer(sel, n)
    if not VALUE and meta and found is None: return "!#does_not_understand"
    if C[n]["abs"]: return "!#instantiation_error"
    if VALUE:
        if arg == "5": return "!#type_error"
        if arg == "bad": return "!#unknown_field"
        return f"#({n}, {4 if arg == 'map' else 0}, {next((C[m]['y'] for m in chain(n) if C[m]['y'] is not None), 0)})"
    # A plain instance or a refusal: below Object, main does not say which when no class has the constructor.
    return f"?{n}" if found is None else run(sel, n, n, SHOWN[arg])


def fits(got, w):
    if w == "!any": return got[0] == "!"
    if w == "!arity": return got in ("!#does_not_understand", "!#arity_mismatch")  # the second where the method is a ClassBuilder block
    if w[0] == "?": return got in (w[1:], w[1:] + "()", "!#instantiation_error", "!#type_error", "!#unknown_field", "!#does_not_understand")
    return got == w


# ---- the sends

def check():
    def ask(e, w, site): lines.append(f'"@@{len(want)}@" ++ ({e})'); want.append((w, site, changes[-1]))
    for n in N:
        ask(f"GzP l{n}", answer("new", n), f"{n} new")
        ask(f"GzP m{n}", answer("new:", n, "map"), f"{n} new: {ARGS['map']}")
        for a in ARGS: ask(f"GzP n{n}: {ARGS[a]}", answer("new:", n, a), f"{n} new: a, a = {ARGS[a]}")
        states.update((answer("new", n), answer("new:", n, "map")))
        if n not in C: continue
        ask(f"GzT many: {n}", "!arity", f"{n} perform: #new withArguments: #(#{{}})")
        ask(f"GzT none: {n}", "!arity", f"{n} perform: #new: withArguments: #()")
        for w in ("var", "perf", "self", "meta", "typed"):
            if w == "self" and (not MAKE or C[n]["abs"]): continue  # ADR 0170 leaves open what an abstract class's own `self new` does
            a = R.choice(list(ARGS))
            ask(f"GzT {w}: {n}", answer("new", n, None, w == "meta"), f"{n}, new sent by {w}:")
            ask(f"GzT {w}: {n} a: {ARGS[a]}", answer("new:", n, a, w == "meta"), f"{n}, new: {ARGS[a]} sent by {w}:")


def safe(sig, e): return f"  class {sig} => GzS s: [{e}]\n"


def callers():
    show = "#(o class, o x, o y) printString" if VALUE else "o printString"
    load("GzS", f'Object subclass: GzS\n  class s: b =>\n    [\n      o := b value\n      {show}\n    ] on: Error do: [:e | "!" ++ e kind printString]\n')
    load("GzP", "Object subclass: GzP\n" + "".join(safe(f"l{n}", f"{n} new") + safe(f"m{n}", f"{n} new: {ARGS['map']}") + safe(f"n{n}: a", f"{n} new: a") for n in N))
    s = "Object subclass: GzT\n" + safe("many: c", "c perform: #new withArguments: #(#{})") + safe("none: c", "c perform: #new: withArguments: #()")
    for w, one, two in (("var", "c new", "c new: a"), ("perf", "c perform: #new", "c perform: #new: withArguments: #(a)"),
                        ("self", "c make", "c make: a"), ("meta", "c class new", "c class new: a"), ("typed", "c new", "c new: a")):
        c = "c :: GzR class" if w == "typed" else "c"
        if w != "self" or MAKE: s += safe(f"{w}: {c}", one) + safe(f"{w}: {c} a: a", two)
    load("GzT", s)


# ---- the changes

def source(n):
    c = C[n]; f = f"f{n[-1].lower()}"
    s = ("abstract " if c["abs"] else "") + ("sealed " if c["sealed"] else "") + f"{c['sup']} subclass: {n}\n"
    if c["y"] is not None: s += f"  field: {f} = {c['y']}\n  y => self.{f}\n"
    for sel in c["m"]: s += f"  class {method(n, sel)}\n"
    return s


def method(n, sel):
    tag, sup = C[n]["m"][sel]; a, b = ("", "") if sel == "new" else (" a", ", a")
    return f"{sel}{a} => #(#{tag}, " + (f"super {sel}{a})" if sup else f"self{b})")


def new_class(n, plain=False, built=False):
    i = N.index(n); sup = R.choice([ROOT] + [m for m in N[:i] if m in C] * 2)
    c = {"sup": sup, "abs": not plain and not built and R.random() < .15, "sealed": not built and i == 3 and R.random() < .4, "m": {}, "y": None, "built": built}
    if VALUE: c["y"] = fresh() if R.random() < .6 else None
    else:
        for sel in ("new", "new:"):
            if plain or R.random() < .45: c["m"][sel] = (f"t{fresh()}", not plain and not built and R.random() < .5 and definer(sel, sup) is not None)
    C[n] = c


def define(n, plain=False):
    new_class(n, plain); changes.append(source(n).rstrip()); load(n, source(n))


def build(n):
    new_class(n, built=True); c = C[n]
    ms = ", ".join(f"#{s} => [:s | #(#{t}, s)]" if s == "new" else f"#{s} => [:s :a | #(#{t}, s, a)]" for s, (t, _) in c["m"].items())
    f = "" if c["y"] is None else f" fields: #{{#f{n[-1].lower()} => {c['y']}}}; methods: #{{#y => [:_s | {c['y']}]}};"
    typed(f"Object classBuilder name: #{n}; superclass: {c['sup']};{f} classMethods: #{{{ms}}}; register")


def typed(l): changes.append(l); lines.append(l)


def change():
    n, r = R.choice(N), R.random()
    if n not in C: return build(n) if r < .25 else define(n)
    if r < .45: return define(n)
    if r < .6: return build(n)
    if r < .68 and not any(c["sup"] == n for c in C.values()): del C[n]; return typed(f"{n} removeFromSystem")
    if VALUE or C[n]["built"]: return define(n)
    sel = R.choice(["new", "new:"])
    if sel in C[n]["m"] and R.random() < .5: del C[n]["m"][sel]; return typed(f"{n} class removeSelector: #{sel}")
    C[n]["m"][sel] = (f"t{fresh()}", R.random() < .4 and definer(sel, C[n]["sup"]) is not None)
    typed(f"{n} class >> {method(n, sel)}")


# ---- the session

def session():
    shutil.rmtree(D, ignore_errors=True); os.makedirs(D)
    C[ROOT] = {"sup": "Value" if VALUE else "Object", "abs": False, "sealed": False, "y": None, "built": False,
               "m": {} if VALUE or not MAKE else {"new": ("t0", False), "new:": ("t00", False)}}
    root = f"{C[ROOT]['sup']} subclass: GzR\n" + ("  field: x = 0\n" if VALUE else "") + "".join(f"  class {method(ROOT, s)}\n" for s in C[ROOT]["m"])
    load(ROOT, root + ("  class make => self new\n  class make: a => self new: a\n" if MAKE else "") + "  y => 0\n")
    for n in N: define(n, plain=True)
    callers()
    if o.busy:
        load("GzL", "Actor subclass: GzL\n  state: seen = #{}\n  go =>\n    [(Erlang persistent_term get: #gzstop default: false) == false] whileTrue: [\n"
             + "".join(f"      self.seen := self.seen at: GzP {w}{n} put: 1\n" for n in N for w in "lm") + "    ]\n  seen => self.seen keys printString\n")
        lines.extend(("Erlang persistent_term put: #gzstop value: false", "lp := GzL spawn", "lp go!"))
    check()
    for _ in range(o.steps): change(); check()
    if o.busy: lines.extend(("Erlang persistent_term put: #gzstop value: true", '"@@busy@" ++ (lp seen)'))
    with open(f"{D}/in.txt", "w") as f: f.write("\n".join(lines) + "\n")
    with open(f"{D}/log.txt", "w") as f: f.write("\n".join(changes) + "\n")
    w = f"gzc{o.seed}_{os.getpid()}"
    try:
        with open(f"{D}/in.txt") as f:
            out = subprocess.run([BT, "repl", "-e", "--no-color", "--workspace", w], stdin=f, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, errors="replace", cwd=D).stdout
    finally: subprocess.run([BT, "workspace", "stop", w, "--force"], stdin=subprocess.DEVNULL, capture_output=True)
    with open(f"{D}/out.txt", "w") as f: f.write(out)
    return out


def main():
    out = session(); bad = 0
    got = {m[1]: m[2].replace('\\"', '"').replace("\\{", "{") for m in re.finditer(r'^(?:> ?)*"@@(\w+)@(.*)"$', out, re.M)}
    refused = re.findall(r"^(?:> ?)*(Error.*)", out, re.M)
    for i, (w, site, after) in enumerate(want):
        g = got.get(str(i), "no answer")
        if fits(g, w): continue
        bad += 1
        if bad <= 4: print(f"FOUND {site}: got {g}, want {w}\n    after {after}")
    if refused: bad += 1; print(f"FOUND a change is refused: {refused[0]}")
    if o.busy:
        seen = re.findall(r'""(.*?)""', got.get("busy", "").replace("\\", ""))
        print("busy caller, fits no state (send in flight during a change; compare with another build):", sorted(x for x in seen if not any(fits(x, w) for w in states)) if seen else "saw nothing")
    print(f"seed {o.seed}: constructors below {C[ROOT]['sup']}, {len(want)} answers")
    sys.exit(1 if bad else 0)


main()
