#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""One random session of edits, compared with a model and with the files: edits.py SEED [--steps N] [--bt PATH] [--out DIR].

The classes are FzA to FzE below FzRoot, in the files of a project, and FzX in a file outside it.
What each step may do is in `Session.steps`; what is checked after it is in README.md.
"""
import argparse, collections, copy, os, random, re, shutil, signal, subprocess, sys, threading

NAMES = ["FzA", "FzB", "FzC", "FzD", "FzE"]
OUTSIDE = "FzX"  # its file is not in the project: no flush writes it
SELECTORS = ["alpha", "beta", "gamma", "delta"]
SIDES = ["", "class "]
HELPER = """Object subclass: FzS
  class s: b => [b value printString] on: Error do: [:e | "!" ++ e kind printString]

  class of: c new: n =>
    r := #(#superclass, #alpha, #beta, #gamma, #delta) collect: [:s | FzS s: [c perform: s]]
    i := #(n, #alpha, #beta, #gamma, #delta) collect: [:s | FzS s: [c new perform: s]]
    (r ++ i) inject: "" into: [:a :x | a ++ x ++ " "]
"""


class Found(Exception):
    """A difference. The session ends: what follows it would only repeat it."""


class Cls:
    def __init__(s, sup, field, methods, doc=""):
        s.sup, s.field, s.methods, s.doc = sup, field, methods, doc  # methods: (side, selector) -> (doc, body)

    def key(s): return (s.sup, s.field, s.methods, s.doc)
    def __eq__(s, o): return o is not None and s.key() == o.key()


# ---------------------------------------------------------------- texts
def slot(name): return "f" + name[-1].lower()  # the field a definition gives a class; it keeps its name when the class is renamed
def snake(name): return re.sub(r"(?<=[a-z])([A-Z])", r"_\1", name).lower()


def text(name, c, R=None):
    """The file of a class. With `R`, some methods share a line, if they have no comment."""
    t = (f"/// {c.doc}\n" if c.doc else "") + f"{c.sup} subclass: {name}\n" + "".join(f"  field: {f} = {v}\n" for f, v in c.field.items())
    joined = False
    for (side, sel), (doc, body) in c.methods.items():
        m = f"{side}{sel} => {body}"
        if joined and not doc and R and R.random() < .4: t = t[:-1] + ". " + m + "\n"; continue
        t += "\n" + (f"  /// {doc}\n" if doc else "") + "  " + m + "\n"
        joined = True
    return t


def parse(t):
    """[(name, Cls)] of a file, by the forms that `text` writes. A line it does not know is a difference."""
    out, doc, cur = [], "", None
    for line in t.split("\n"):
        s = line.strip()
        if not s: continue
        if s.startswith("/// "): doc += s[4:]; continue
        m = re.fullmatch(r"(\w+) subclass: (\w+)", s)
        if m: cur = Cls(m[1], {}, {}, doc); out.append((m[2], cur)); doc = ""; continue
        m = re.fullmatch(r"field: (\w+) = (.+)", s)
        if m and cur: cur.field[m[1]] = m[2]; continue
        for one in s.rstrip(".").split(". "):  # a flush leaves the dot of a line whose other methods are gone
            m = re.fullmatch(r"(class )?(\w+) => (.+)", one)
            if not m or not cur or (m[1] or "", m[2]) in cur.methods: raise Found(f"a file holds the line {line!r} in\n{t}")
            cur.methods[m[1] or "", m[2]] = (doc, m[3]); doc = ""
    if doc: raise Found(f"a file ends with a comment of nothing\n{t}")
    return out


# ---------------------------------------------------------------- the model
class Model:
    def __init__(s):
        s.classes, s.renamed = {}, {}  # renamed: old name -> name, while no class has the old one

    def now(s, name): return s.renamed.get(name, name) if name not in s.classes else name

    def define(s, name, c):
        s.renamed.pop(name, None); s.classes[name] = c

    def below(s, name): return [n for n, c in s.classes.items() if n != name and name in s.chain(n)]

    def chain(s, name):
        r = []
        while name in s.classes:
            if name in r: raise RecursionError
            r.append(name); name = s.classes[name].sup
        return r

    def answer(s, name, side, sel, start=None, depth=0):
        """What `sel` answers for the class `name` or an instance of it. `super` starts above `start`."""
        if depth > 40: raise RecursionError
        for n in s.chain(name if start is None else s.classes[start].sup):
            c = s.classes[n]
            if (side, sel) in c.methods:
                w = c.methods[side, sel][1].split()
                if len(w) == 1: return w[0]
                if w[0] == "self": return s.answer(name, side, w[1], None, depth + 1)
                if w[0] == "super": return s.answer(name, side, w[1], n, depth + 1)
                return s.answer(w[0], "class ", w[1], None, depth + 1) if w[0] in s.classes else "!#class_not_found"
            if side == "" and sel in c.field: return c.field[sel]
        return "!#does_not_understand"

    def answers(s, name):
        return [s.classes[name].sup] + [s.answer(name, "class ", q) for q in SELECTORS] + [s.answer(name, "", q) for q in [s.slot(name)] + SELECTORS]

    def slot(s, name): return next(iter(s.classes[name].field))

    def rename_class(s, a, b):
        s.classes = {b if n == a else n: c for n, c in s.classes.items()}
        s.renamed.pop(b, None); s.renamed = {o: b if n == a else n for o, n in s.renamed.items()}; s.renamed[a] = b
        for c in s.classes.values():
            if c.sup == a: c.sup = b
            for k, (doc, body) in c.methods.items(): c.methods[k] = (doc, re.sub(rf"\b{a}\b", b, body))

    def rename_method(s, name, side, a, b):
        """The method, its overrides below and the sends that reach them: `super` in the class itself goes above it. False: the rename is refused."""
        tree = [name] + s.below(name)
        above = [k for n in s.chain(name)[1:] for k in s.classes[n].methods]
        if (side, a) in above or (side, b) in above or any((side, b) in s.classes[n].methods for n in tree): return False
        for n in tree:
            s.classes[n].methods = {(sd, b if (sd, q) == (side, a) else q): (doc, re.sub(rf"^(self{'' if n == name else '|super'}) {a}$", rf"\1 {b}", body) if sd == side else body)
                                    for (sd, q), (doc, body) in s.classes[n].methods.items()}
        return True


# ---------------------------------------------------------------- the workspace
class Repl:
    def __init__(s, bt, cwd, name):
        s.bt, s.name, s.n, s.sent, s.log = bt, name, 0, [], []
        s.p = subprocess.Popen([bt, "repl", "-e", "--no-color", "--workspace", name], cwd=cwd, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                               stderr=subprocess.STDOUT, text=True, errors="replace", bufsize=1, start_new_session=True)

    def ask(s, line, timeout=120):
        s.n += 1; mark = f'"@@{s.n}"'
        s.sent += [line, mark]
        t = threading.Timer(timeout, s.kill); t.start()
        try:
            s.p.stdin.write(f"{line}\n{mark}\n"); s.p.stdin.flush()
            got = []
            while True:
                l = s.p.stdout.readline()
                if not l: raise Found(f"no answer to {line!r} within {timeout} s, or the workspace died: {''.join(got)[-600:]}")
                l = re.sub(r"^((> |\.\.> ) ?)+", "", l.rstrip("\n"))
                if l == mark: break
                if l.strip() not in ("", ">", "..>"): got.append(l + "\n")
        except BrokenPipeError: raise Found(f"the workspace died before {line!r}")
        finally: t.cancel()
        a = "".join(got).strip(); s.log.append((line, a))
        return a

    def kill(s):
        if s.p.poll() is None: os.killpg(s.p.pid, signal.SIGKILL)

    def stop(s):
        try: s.p.stdin.close(); s.p.wait(60)
        except Exception: s.kill()
        try: subprocess.run([s.bt, "workspace", "stop", s.name, "--force"], stdin=subprocess.DEVNULL, capture_output=True, timeout=60)
        except subprocess.TimeoutExpired: print(f"`beamtalk workspace stop {s.name} --force` hangs", file=sys.stderr)


class Session:
    def __init__(s, seed, bt, out):
        s.seed, s.R, s.n, s.model, s.count = seed, random.Random(seed), 0, Model(), collections.Counter()
        s.dir = os.path.abspath(out); s.app, s.src = s.dir + "/app", s.dir + "/app/src"
        shutil.rmtree(s.dir, ignore_errors=True)
        for d in ("app/src", "hold", "outside"): os.makedirs(f"{s.dir}/{d}")
        s.write("app/beamtalk.toml", '[package]\nname = "app"\nversion = "0.1.0"\n')
        s.write("app/src/fz_root.bt", "Value subclass: FzRoot\n"); s.write("app/src/fz_s.bt", HELPER)
        for n in NAMES[:3]:
            c = s.random_class(n); s.model.define(n, c); s.write(f"app/src/{snake(n)}.bt", text(n, c, s.R))
        s.outside = f"{s.dir}/outside/fz_x.bt"
        s.outside_text = text(OUTSIDE, s.random_class(OUTSIDE), s.R); s.write("outside/fz_x.bt", s.outside_text)
        shutil.copytree(s.dir, s.dir + "/start", ignore=lambda d, _: ["start"])
        s.repl = Repl(bt, s.app, f"fze{seed}_{os.getpid()}")

    def write(s, path, t):
        with open(f"{s.dir}/{path}", "w") as f: f.write(t)

    def fresh(s, p): s.n += 1; return f"{p}{s.n}"

    # ------------------------------------------------------------ random texts
    def body(s, name, side, sel):
        r = s.R.random()
        if r < .5: return "#" + s.fresh("v")
        if r < .65: return f"super {sel}"
        if r < .85: return "self " + s.R.choice(SELECTORS)
        others = [n for n in s.model.classes if n != OUTSIDE]
        return f"{s.R.choice(others)} {s.R.choice(SELECTORS)}" if others and name != OUTSIDE else "#" + s.fresh("v")

    def random_class(s, name):
        """No `self` or class it can't answer yet: `possible` says whether the answers end."""
        while True:
            sup = s.R.choice(["FzRoot"] + [n for n in s.model.classes if n != name and name not in s.model.chain(n)] * 2) if name != OUTSIDE else "FzRoot"
            ms = {}
            for side in SIDES:
                for sel in SELECTORS:
                    if s.R.random() < .35: ms[side, sel] = (s.fresh("m") if s.R.random() < .3 else "", s.body(name, side, sel))
            c = Cls(sup, {slot(name): "#" + s.fresh("f")}, ms, s.fresh("c") if s.R.random() < .4 else "")
            m = copy.deepcopy(s.model); m.define(name, c)
            if s.possible(m): return c

    def possible(s, m):
        try:
            for n in m.classes: m.answers(n)
            return True
        except RecursionError: return False

    # ------------------------------------------------------------ the files
    def disk(s):
        """[(name, path, Cls)] for each file of the project."""
        r = []
        for d, _, fs in os.walk(s.src):
            for f in fs:
                if f in ("fz_root.bt", "fz_s.bt"): continue
                p = os.path.join(d, f); cs = parse(open(p).read())
                if len(cs) != 1 or f != snake(cs[0][0]) + ".bt": raise Found(f"{p} defines {[n for n, _ in cs]}")
                r.append((cs[0][0], p, cs[0][1]))
        return r

    def compare(s, what):
        want = {n: c for n, c in s.model.classes.items() if n != OUTSIDE}; disk = s.disk(); got = {n: c for n, _, c in disk}
        if len(got) < len(disk): raise Found(f"{what}: two files define one class: {[(n, p) for n, p, _ in disk]}")
        for n in sorted(want.keys() | got.keys()):
            a, b = got.get(n), want.get(n)
            if a is None or b is None: raise Found(f"{what}: the files {'lack' if a is None else 'still define'} {n}")
            if a != b: raise Found(f"{what}: {n} is\n{text(n, a)}\n  in the files, and should be\n{text(n, b)}")
        s.count["file comparisons"] += 1

    # ------------------------------------------------------------ steps
    def hold(s, t):
        s.write(f"hold/{s.fresh('')}.txt", t)
        return f'(File readAll: "{s.dir}/hold/{s.n}.txt") unwrap'

    def pick(s, outside=.15):
        """A class, or None if there is none (without `outside`: none of the project)."""
        ns = [n for n in s.model.classes if n != OUTSIDE]
        return OUTSIDE if OUTSIDE in s.model.classes and (s.R.random() < outside if ns else outside) else s.R.choice(ns) if ns else None

    def steps(s):
        """(weight, step). A step answers (prompt line, model after it), or None when it does not apply."""
        return [(30, s.save), (12, s.remove_method), (8, s.define), (10, s.rename_class), (8, s.rename_method), (6, s.remove_class),
                (12, s.new_class), (10, s.load_again), (6, s.edit_file), (5, s.load_outside)]

    def save(s):
        n = s.pick(); side, sel = s.R.choice(SIDES), s.R.choice(SELECTORS); b = s.body(n, side, sel)
        m = copy.deepcopy(s.model); c = m.classes[n]
        s.target = n, lambda c: c.methods.get((side, sel))
        doc = s.fresh("m") if s.R.random() < .2 else ""
        c.methods[side, sel] = (doc or c.methods.get((side, sel), ("",))[0], b)
        t = (f"/// {doc}\n" if doc else "") + f"{sel} => {b}"
        if doc or s.R.random() < .3: return f"{n} {side}compile: #{sel} source: {s.hold(t)}", m
        return f"{n} {side}>> {t}", m

    def remove_method(s):
        n = s.pick(); c = s.model.classes[n]
        if not c.methods: return None
        side, sel = s.R.choice(list(c.methods)); s.target = n, lambda c: c.methods.get((side, sel)); m = copy.deepcopy(s.model); del m.classes[n].methods[side, sel]
        return f"{n} {side}removeSelector: #{sel}", m

    def define(s):
        n = s.pick(); s.target = n, lambda c: (c.sup, c.field); m = copy.deepcopy(s.model); c = m.classes[n]
        c.sup = s.R.choice(["FzRoot"] + [x for x in m.classes if n not in m.chain(x)] if n != OUTSIDE else ["FzRoot"]); c.field = {slot(n): "#" + s.fresh("f")}
        return f"{c.sup} subclass: {n}\n  field: {slot(n)} = {c.field[slot(n)]}\n", m

    def rename_class(s):
        n = s.pick(0); free = [x for x in NAMES if x not in s.model.classes]
        # Most of what a second rename does before a flush is to be refused by it.
        if not n or not free or any(k == "rename-class" for _, k, _ in s.pending) and s.R.random() < .8: return None
        m = copy.deepcopy(s.model); b = s.R.choice(free); m.rename_class(n, b)
        return f"{n} renameTo: #{b}", m

    def rename_method(s):
        n = s.pick(0); c = n and s.model.classes[n]
        if not c or not c.methods: return None
        side, a = s.R.choice(list(c.methods)); free = [q for q in SELECTORS if (side, q) not in c.methods]
        if not free: return None
        b = s.R.choice(free); m = copy.deepcopy(s.model); s.refused = not m.rename_method(n, side, a, b)
        return f"{n} {side}renameSelector: #{a} to: #{b}", m

    def remove_class(s):
        n = s.pick(0)
        if not n or s.model.below(n): return None
        m = copy.deepcopy(s.model); del m.classes[n]
        return f"{n} removeFromSystem", m

    def new_class(s):
        free = [x for x in NAMES if x not in s.model.classes]
        if not free: return None
        old = [x for x in free if x in s.model.renamed]  # the name of a renamed class is the interesting one
        n = s.R.choice(old or free); c = s.random_class(n); m = copy.deepcopy(s.model); m.define(n, c)
        d = "src/" + s.fresh("d")
        return f'Workspace newClass: {s.hold(text(n, c, s.R))} at: "{d}/{snake(n)}.bt"', m

    def load_again(s):
        """A file whose class has no edit of its own: the load changes nothing, whatever the file calls the superclass."""
        fits = []
        for n, p, c in s.disk():
            c.sup = s.model.now(c.sup)
            if n in s.model.classes and c == s.model.classes[n]: fits.append(p)
        return (f'Workspace load: "{s.R.choice(sorted(fits))}"', copy.deepcopy(s.model)) if fits else None

    def edit_file(s):
        """An editor writes a file that nothing pending touches, and it is loaded."""
        fits = [(n, p) for n, p, c in s.disk() if s.model.classes.get(n) == c and not s.pending]
        if not fits: return None
        n, p = s.R.choice(sorted(fits)); m = copy.deepcopy(s.model); m.define(n, s.random_class(n))
        s.repl.ask(f'(File writeAll: "{os.path.relpath(p, s.app)}" contents: {s.hold(text(n, m.classes[n], s.R))}) unwrap')
        return f'Workspace load: "{p}"', m

    def load_outside(s):
        m = copy.deepcopy(s.model); m.define(OUTSIDE, parse(s.outside_text)[0][1])
        return f'Workspace load: "{s.outside}"', m

    # ------------------------------------------------------------ checks
    def entries(s):
        a = s.repl.ask("Workspace changes activeEntries collect: [:e | #(e seq, e kind, e className)]")
        return [(int(x), k.strip("'"), n) for x, k, n in re.findall(r"#\((\d+), #('[\w-]+'|\w+), #(\w+)\)", a)]

    def check(s, after):
        for n in s.model.classes:
            a = s.repl.ask(f"FzS of: (Beamtalk classNamed: #{n}) new: #{s.model.slot(n)}")
            a = next((l for l in reversed(a.split("\n")) if l[:1] == '"'), a).strip('"').split()  # warnings of an earlier step can come late
            w = s.model.answers(n); s.count["answers"] += len(w)
            if a != w:
                names = ["superclass"] + ["class " + q for q in SELECTORS] + [s.model.slot(n)] + SELECTORS
                raise Found(f"after {after!r}, {n}: " + ("; ".join(f"{q} is {x}, not {y}" for q, x, y in zip(names, a, w) if x != y) if len(a) == len(w) else f"answers {a}"))
        gone = [n for n in NAMES if n not in s.model.classes]
        a = s.repl.ask("#(" + ", ".join(f"(Beamtalk classNamed: #{n}) isNil" for n in gone) + ")").split("\n")[-1] if gone else "#()"
        if "false" in a: raise Found(f"after {after!r}: of {gone}, which should not exist, some do: {a}")
        if open(s.outside).read() != s.outside_text: raise Found(f"after {after!r}: the file outside the project has changed")
        s.pending = s.entries()

    def do(s, step):
        s.refused, s.target = False, None; r = step()
        if r is None or not s.possible(r[1]): return None
        a = s.repl.ask(r[0])
        if bool(re.search(r"^Error", a, re.M)) != s.refused: raise Found(f"{r[0]!r} is {'not ' * s.refused}refused: {a[:500]}")
        s.count[step.__name__] += 1; s.model = r[1]
        return r[0]

    def flush(s, confirmed):
        line = "Workspace flushIncludingDestructive" if confirmed else "Workspace flush"
        s.count["confirmed flush" if confirmed else "flush"] += 1
        s.write_all(line)
        left = [e for e in s.entries() if e[2] != OUTSIDE]
        s.disk()  # the files can be read
        if confirmed or not any(re.match("rename|remove-class", e[1]) for e in left):
            if left: raise Found(f"{line} leaves {left}: {s.repl.ask('Erlang maps get: #skipped with: r')[-600:]}")
            s.compare(line)
            s.flushed = dict(s.model.renamed)
        s.check(line)

    def write_all(s, line):
        """What it writes; an undo of all changes takes the later ones, also those that a still later one replaced."""
        s.flush_all(line)
        s.written = int(s.repl.ask("Workspace changes allEntries inject: -1 into: [:n :e | n max: e seq]").split("\n")[-1])

    def flush_all(s, line):
        c = s.conflicts(line)
        if "mixed_rename" in c and "Destructive" in line: s.count["flush in steps"] += 1
        for _ in range(9):  # it says what to flush first, and doing just that has to work
            says = [l for d in re.findall(r'#detail => "([^"]*)"', c) if "Undo the" not in d for l in re.findall(r"`(Workspace [^`]*)`", d)]
            says += [f"Workspace flush: #{new} confirmDestructive: true" for new in re.findall(r"two rename-class entries \(\w+ -> (\w+) and", c)]
            if "Destructive" not in line or not says: break
            c = s.conflicts(says[0]) or s.conflicts(line)
        if c: raise Found(f"{line}: conflicts: {c[:900]}")

    def conflicts(s, line):
        a = s.repl.ask(f"r := {line}")
        if re.search(r"^Error", a, re.M): raise Found(f"{line}: {a[:500]}")
        c = s.repl.ask("Erlang maps get: #conflicts with: r").split("\n")[-1]
        return "" if c == "#()" else c

    def undo_last(s, before, seqs, line):
        """An edit of a method or a definition goes back to what the file has, so that has to be what was there before."""
        if s.target:
            n, part = s.target; c = next((c for x, _, c in s.disk() if x == n), None)
            if n == OUTSIDE: c = parse(s.outside_text)[0][1]
            if c is None or part(c) != part(before.classes[n]): return False
        new = [e for e in s.pending if e[0] not in seqs]
        if len(new) != 1: return False
        a = s.repl.ask(f"Workspace changes revert: (Workspace changes activeEntries detect: [:e | e seq =:= {new[0][0]}])")
        if re.search(r"^Error", a, re.M): raise Found(f"undo of {line!r} is refused: {a[:500]}")
        s.count["undo"] += 1; s.model = before
        s.check(f"undo of {line}")
        return True

    def undo_all(s):
        """Then the classes are what the files say. What an undo leaves is written first, and then they are too."""
        if not s.pending: return
        a = s.repl.ask(f"Workspace changes revertAll: (Workspace changes select: [:e | e isActive or: [e isShadowed and: [e seq > {s.written}]]])")
        if re.search(r"^Error", a, re.M): raise Found(f"revertAll: {a[:500]}")
        outside = OUTSIDE in s.model.classes
        s.pending = s.entries(); s.count["undo of all"] += 1
        if s.pending:
            s.count["undo of all, some left"] += 1
            s.write_all("Workspace flushIncludingDestructive")
        m = Model()
        for n, _, c in s.disk(): m.define(n, c)
        m.renamed = {} if s.pending else {o: n for o, n in s.flushed.items() if o not in m.classes}
        for c in m.classes.values(): c.sup = m.now(c.sup)
        if outside: m.define(OUTSIDE, parse(s.outside_text)[0][1])
        s.model = m
        s.check("undo of all" + (", with some left and flushed" if s.pending else ""))

    def run(s, steps):
        s.pending, s.flushed, s.written = [], {}, -1
        try:
            s.repl.ask("nil", 300); s.check("the start")
            for _ in range(steps):
                r = s.R.random()
                if r < .07: s.flush(False); continue
                if r < .14: s.flush(True); continue
                if r < .17: s.undo_all(); continue
                ws = s.steps(); line = None
                while line is None:
                    if not s.model.classes: ws = [(1, s.new_class)]
                    before, seqs = s.model, {e[0] for e in s.pending}
                    line = s.do(s.R.choices([f for _, f in ws], [w for w, _ in ws])[0])
                s.check(line)
                if s.R.random() < .15: s.undo_last(before, seqs, line)
            s.flush(True)
        except Found as e: return str(e)
        finally:
            s.repl.stop()
            s.write("in.txt", "\n".join(s.repl.sent) + "\n")
            s.write("log.txt", "".join(f"{l}\n    => {a}\n" for l, a in s.repl.log))
        return None

    def history(s): return [l for l, _ in s.repl.log if not re.match(r"FzS of|#\(\(Beam|Workspace changes activeE|nil$|Erlang maps", l)]


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("seed", type=int); ap.add_argument("--steps", type=int, default=25)
    ap.add_argument("--bt", default="beamtalk"); ap.add_argument("--out", help="a folder that the session deletes and writes; e<SEED> here by default")
    o = ap.parse_args()
    s = Session(o.seed, os.path.abspath(o.bt) if "/" in o.bt else o.bt, o.out or f"e{o.seed}"); found = s.run(o.steps)
    print(f"seed {o.seed}: " + ", ".join(f"{v} {k}" for k, v in s.count.items()))
    if found: print("FOUND " + found + "\n  history:\n" + "\n".join("    " + l for l in s.history()[-14:])); sys.exit(1)


if __name__ == "__main__": main()
