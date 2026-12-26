#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Random programs must give the same result however they are run (BT-7135).

    run.py [--count N] [--seed S] [--size K] [--jobs J] [--bt PATH] [--no-prompt] [--out DIR]

Each program runs with three sets of inputs as a method of a Value, the class side of an Object and
an actor, and as an actor method whose locals are fields; each in a default and an `--optimize`
build; and at the prompt. All results are compared with the reference interpreter in lang.py.
Programs that the compiler rejects are counted by message; a rejection with an internal text is
reported too.
"""
import tempfile
import argparse, collections, concurrent.futures as cf, copy, json, os, re, shutil, signal, subprocess, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from gen import Gen, INPUTS, LOCALS, PARAMS, TYPES
from lang import BtError, Interp, TooBig, Unknown, lit, render, show

HEAD = "// Copyright 2026 James Casey\n// SPDX-License-Identifier: Apache-2.0\n\n"
KINDS = {"V": "Value", "C": "Object", "A": "Actor", "F": "Actor", "T": "TestCase"}
FIELDS = "FT"  # the kinds whose variables are fields: `self.x`
LIVE = "F"  # those whose kept blocks see the fields of when they run; a TestCase is a value, whose block has its own `self`
HELP = """  {c}inc: v => v + 1

  {c}ap: blk :: Block => blk value

  {c}ap: blk :: Block with: v => blk value: v

  {c}twice: blk :: Block =>
    blk value
    blk value
"""
GROUP = 20


RUNNING = {}  # pid -> process, of this worker
INTERRUPTED = False  # Ctrl-C reached this worker, which would take the next job of the queue


def kill_all():
    global INTERRUPTED
    INTERRUPTED = True
    for pid, p in list(RUNNING.items()):
        if p.poll() is None: os.killpg(pid, signal.SIGKILL)


def typed(i): return i // 100 % 2 == 1  # every other hundred programs declare the types of their parameters


def uses_self(n): return n == ("self",) or isinstance(n, (tuple, list)) and any(uses_self(x) for x in n)
def has_ret(n): return isinstance(n, (tuple, list)) and (len(n) == 2 and n[0] == "ret" or any(has_ret(x) for x in n))


def floats(t):
    t = re.sub(r"-?\d+\.\d+(?:e[+-]?\d+)?", lambda m: repr(float(m[0])), t)
    return t.replace("-0.0", "0.0")


def expected(prog, inp, fields=()):
    """(result text or None if not modelled, error kind or None)"""
    try: return floats(show(Interp(fields).run(prog, copy.deepcopy(inp))))
    except BtError as e: return "! " + e.kind
    except Unknown: return None


def method(i, prog, kind, typed):
    c = "class " if kind == "C" else ""
    F = tuple(LOCALS) if kind in FIELDS else ()
    ps = " ".join(f"{'p%d' % i if j == 0 else k}: {k}" + (f" :: {TYPES[k]}" if typed else "") for j, k in enumerate(PARAMS))
    return f"  {c}{ps} =>\n" + "".join("    " + render(s, F) + "\n" for s in prog)


SEL = lambda i: "#'p%d:%s'" % (i, "".join(k + ":" for k in list(PARAMS)[1:]))


class Batch:
    def __init__(s, out, bt, progs, typed, kinds="VCAFT"):
        s.dir, s.bt, s.progs, s.typed = out, bt, progs, typed
        s.live = {(k, i) for k in kinds for i in progs}
        s.rejected = {}

    def sh(s, args, cwd, inp=None, timeout=600):
        env = {**os.environ, "NO_COLOR": "1"}
        err = subprocess.STDOUT if inp else subprocess.PIPE  # the prompt writes its errors to stderr
        # A process group of its own, so that a timeout or Ctrl-C (see `kill_all`) ends the Erlang processes too.
        p = subprocess.Popen([s.bt, *args], cwd=cwd, stdin=subprocess.PIPE if inp else subprocess.DEVNULL, stdout=subprocess.PIPE,
                             stderr=err, text=True, errors="replace", env=env, start_new_session=True)
        RUNNING[p.pid] = p
        try:
            if INTERRUPTED: raise KeyboardInterrupt  # `kill_all` ran before this process was known to it
            o, e = p.communicate(inp, timeout=timeout)
        except subprocess.TimeoutExpired:
            os.killpg(p.pid, signal.SIGKILL)
            o, e = p.communicate()[0], "TIMEOUT"
        except BaseException:  # Ctrl-C: end it here, the `finally` hides it from `kill_all`
            if p.poll() is None: os.killpg(p.pid, signal.SIGKILL)
            raise
        finally: RUNNING.pop(p.pid, None)
        if args[0] == "repl" and p.returncode:  # its workspace is a node of its own, which a killed client leaves running
            try: subprocess.run([s.bt, "workspace", "stop", "--force"], cwd=cwd, env=env, stdin=subprocess.DEVNULL, capture_output=True, timeout=60)
            except subprocess.TimeoutExpired: print(f"{cwd}: `beamtalk workspace stop --force` hangs, its node is still running", file=sys.stderr)
        return p.returncode, o, e or ""

    def write(s):
        src = s.dir + "/d/src"; os.makedirs(src, exist_ok=True)
        open(s.dir + "/d/beamtalk.toml", "w").write('[package]\nname = "rp"\nversion = "0.1.0"\n')
        ids = sorted(s.progs); s.lines = {}
        for k in KINDS:
            for g in range(0, len(ids), GROUP):
                name = f"R{k}{g // GROUP}"
                t = HEAD + f"{KINDS[k]} subclass: {name}\n"
                if k in FIELDS: t += "".join(f"  {'state' if k == 'F' else 'field'}: {n} = nil\n" for n in LOCALS)
                t += HELP.format(c="class " if k == "C" else "")
                m = []
                for i in ids[g:g + GROUP]:
                    if (k, i) in s.live:
                        t += "\n"; a = t.count("\n") + 1
                        t += method(i, s.progs[i], k, s.typed)
                        m.append((a, t.count("\n"), (k, i)))
                f = f"{src}/{name.lower()}.bt"
                if not os.path.exists(f) or open(f).read() != t: open(f, "w").write(t)
                s.lines[os.path.basename(f)] = m
        t = HEAD + """Object subclass: Main
  class try: n with: blk =>
    r := [blk value printString] on: Exception do: [:e | "! " ++ e kind printString ++ " " ++ e message printString]
    Console printLine: "@@ " ++ n ++ " " ++ r

"""
        for j, inp in enumerate(INPUTS):
            t += f"  class in{j} => #(" + ", ".join(lit(v) if not str(lit(v)).startswith("-") else lit(v) for v in inp.values()) + ")\n\n"
        t += "  class one: n sel: sel to: mk =>\n"
        for j in range(len(INPUTS)):
            t += f'    self try: n ++ " {j}" with: [mk value perform: sel withArguments: self in{j}]\n'
        t += "\n"
        parts = collections.defaultdict(list)
        for k, i in sorted(s.live):
            c = f"R{k}{ids.index(i) // GROUP}"
            parts[c].append(f'    self one: "{k} {i}" sel: {SEL(i)} to: [{c + {"V": " new", "C": "", "A": " spawn", "F": " spawn", "T": " new"}[k]}]\n')
        for c, ls in parts.items(): t += f"  class go{c} =>\n" + "".join(ls) + "    nil\n\n"
        t += "  class run =>\n" + "".join(f"    self go{c}\n" for c in parts) + "    nil\n"
        open(src + "/main.bt", "w").write(t)

    def build(s):
        while True:  # each round takes at least one method out
            s.write()
            rc, out, err = s.sh(["build", "--no-warnings", "--format", "json"], s.dir + "/d")
            if rc == 0: return True
            bad = 0
            try: diags = json.loads(out)["diagnostics"]
            except Exception: diags = []
            for d in diags:
                if d.get("severity") != "error": continue
                f = os.path.basename(d.get("file") or d.get("path") or "")
                ln = d.get("line") or 0
                for a, b, key in s.lines.get(f, ()):
                    if a <= ln <= b and key in s.live:
                        s.live.discard(key); s.rejected[key] = d["message"]; bad += 1
            m = re.search(r"'([^']*\.bt)'(?s:.*?)─▶ ([^\n]*) at offset (\d+)", err)
            if m:  # codegen stops at its first error and gives a byte offset
                ln = open(s.dir + "/d/" + m[1], "rb").read()[:int(m[3])].count(b"\n") + 1
                for a, b, key in s.lines.get(os.path.basename(m[1]), ()):
                    if a <= ln <= b: s.live.discard(key); s.rejected[key] = m[2]; bad += 1
            if not bad and "panicked at" in err:  # a verifier of a debug compiler: it names a place, not the file
                for f, ms in s.lines.items():
                    e = s.sh(["build", "--no-warnings", "src/" + f], s.dir + "/d")[2]
                    m = re.search(r"start: (\d+), end", e)
                    if "panicked at" not in e or not m: continue
                    ln = open(s.dir + "/d/src/" + f, "rb").read()[:int(m[1])].count(b"\n") + 1
                    t = next((l for l in e.split("\n") if "verify found" in l), "panic")
                    for a, b, key in ms:
                        if a <= ln <= b: s.live.discard(key); s.rejected[key] = t; bad += 1
            m = re.search(r"'\./src/([^']*\.bt)'(?s:.*)╰─▶ ([^\n]*)", err)
            if not bad and m:  # an error that names only the file
                key = s.isolate([k for _, _, k in s.lines.get(m[1], ())])
                if key: s.rejected[key] = m[2]; s.live.discard(key); bad = 1
            m = re.search(r"Error compiling \S*bt@rp@(\w+)\.core: ", err)
            if not bad and m:  # Core Erlang that does not compile: it names the method, or only the module
                keys = [k for _, _, k in s.lines.get(m[1] + ".bt", ()) if k in s.live]
                e = re.search(rf"bt@rp@{m[1]}: ([^\n]*)", err)
                q = e and re.search(r"'p(\d+):", e[1])
                key = next((k for k in keys if q and k[1] == int(q[1])), None) or s.isolate(keys)
                if key: s.rejected[key] = "Core Erlang does not compile: " + (e[1] if e else ""); s.live.discard(key); bad = 1
            if not bad:
                open(s.dir + "/build.err", "w").write(out + "\n" + err)
                print(f"{s.dir}: build fails without a place in a program, see build.err", file=sys.stderr)
                return False

    def isolate(s, keys):
        """One of `keys` (programs of one class) that does not build without the others, by halving."""
        live = s.live
        while len(keys) > 1:
            for half in (keys[:len(keys) // 2], keys[len(keys) // 2:]):
                s.live = set(half); s.write()
                if s.sh(["build", "--no-warnings"], s.dir + "/d")[0]: keys = half; break
            else: keys = []
        s.live = live
        return keys[0] if keys else None

    def run_built(s, opt):
        d = s.dir + ("/o" if opt else "/d")
        if opt: shutil.copytree(s.dir + "/d", d, dirs_exist_ok=True)
        rc, out, err = s.sh(["run", "Main", "run"] + (["--optimize"] if opt else []), d, timeout=300)
        open(d + ".out", "w").write(out + "\n--- stderr\n" + err)
        r = {}
        for l in out.split("\n"):
            m = re.match(r"@@ (\w) (\d+) (\d) (.*)$", l)
            if m: r[m[1] + ("o" if opt else "d"), int(m[2]), int(m[3])] = floats(m[4])
        want = len(s.live) * len(INPUTS)
        if len(r) != want: print(f"{d}: {len(r)} of {want} results", file=sys.stderr)
        return r

    def run_prompt(s):
        """One input per program (P), and one input per statement if it has no `^` (S)."""
        lines, tags = [], []
        for i, prog in sorted(s.progs.items()):
            if uses_self(prog): continue
            for j, inp in enumerate(INPUTS):
                pre = [f"{k} := {lit(v)}" for k, v in inp.items()]
                body = [render(x) for x in prog]
                lines.append(". ".join(pre + body)); tags.append(("P", i, j))
                if j == 0 and not has_ret(prog):
                    ls = [". ".join(pre)] + body
                    lines += ls; tags += [None] * (len(ls) - 1) + [("S", i, j)]
            # Before BT-7153 a kept block held every binding of the session, earlier blocks included, and
            # some 24 of them exhausted the workspace's memory; an older build can be checked too.
            kept = sorted(set(re.findall(r"\b([a-z]\d+_\d+) := \[", " ".join(body))))
            lines += [f"{k} := nil" for k in kept]; tags += ["skip"] * len(kept)
        os.makedirs(s.dir + "/p", exist_ok=True)
        rc, out, err = s.sh(["repl", "--ephemeral", "--no-color"], s.dir + "/p", "\n".join(lines) + "\n")
        open(s.dir + "/p.out", "w").write(out + "\n--- stderr\n" + err)
        chunks = re.split(r"(?m)^> ?$\n?", out)[1:]
        if "Reconnect failed" in out:
            del chunks[-1]
            print(f"DIFF the workspace died in this input\n  {lines[len(chunks)]}", flush=True)
        if len(chunks) < len(lines): print(f"{s.dir}/p: {len(chunks)} answers for {len(lines)} inputs", file=sys.stderr)
        s.asked = [t for t in tags if t and t != "skip"]
        r, bad = {}, False
        for t, ch in zip(tags, chunks):
            ls = [l for l in ch.split("\n") if l]
            e = [l for l in ls if l.startswith("Error: ")]
            unbound = re.search(r"unbound variable '[^']*'", ch)  # below the first line of a "does not compile"
            if e and unbound and unbound[0] not in e[0]: e[0] += " " + unbound[0]
            if t == "skip": continue
            if t is None:
                if e: bad = bad or e[0]
                continue
            if not ls: bad = False; continue  # no answer at all
            v = "? " + e[0][7:] if e else floats(ls[-1])
            if t[0] == "S" and bad: v = "? " + bad[7:]
            bad = False
            r[t] = v
        return r


def norm(v):
    """Errors: (kind, message)."""
    m = re.match(r'! #(\w+) "(.*)"$', v)
    # An actor's error names the method: `RA2>>p17:b:o:q:d:t:: message`.
    return ("!", m[1], re.sub(r"^R[VCAFT]\d+>>\S+: ", "", m[2].replace('""', '"'))) if m else ("?", None, v[2:]) if v.startswith("? ") else v


# Documented restrictions of the language: a program that hits one is counted, not reported.
REJECT = re.compile(r"is assigned in a block|writes outer local|arm writes outer|bound multiple times|when:. guard|Non-exhaustive|returns non-locally|ends the input with its value|"
                    r"not threaded|Cannot (?:assign to|mutate) field|Destructuring pattern needs|cleanup|cannot return the write|is written in the guard|BT-4003")
BROKEN = re.compile(r"mixed up the result|Code generation|Compiler port|Compile error|Core Erlang|verify found|carrier|interpolation")


def known_differences():
    """[(issue, pattern)] of known.txt. They excuse a rejection by its text, never a wrong result."""
    ls = [l.rstrip("\n").split("\t", 1) for l in open(os.path.join(os.path.dirname(os.path.abspath(__file__)), "known.txt")) if l.strip() and l[0] != "#"]
    return [(issue, re.compile(p)) for issue, p in ls]


def known_issue(wrong, known):
    """The issue of a difference whose every way was rejected with a known text, or None."""
    found = {next((n for n, p in known if type(v) is tuple and v[0] in ("rejected", "?") and p.search(v[2])), None) for v in wrong.values()}
    return None if None in found else ", ".join(sorted(found))


def closure_return(n, inside=False):
    """Whether a block that is not run where it is written holds a `^`: at the prompt it answers from that block only."""
    if not isinstance(n, (tuple, list)): return False
    if n and n[0] == "ret" and inside: return True
    if n and n[0] == "asg" and n[2][0] == "blk": inside = True
    if n and n[0] == "kw" and n[1] in (["then"], ["ap"], ["ap", "with"], ["twice"]): inside = True
    return any(closure_return(x, inside) for x in n)


def job(a):
    if INTERRUPTED: raise KeyboardInterrupt
    try:
        out, bt, ids, size, prompt, types, kinds = a
        progs = {}
        for i in ids:
            p = Gen(i, size, kinds == "F").program()
            try:
                for inp in INPUTS:
                    expected(p, inp); expected(p, inp, LOCALS)
            except TooBig: continue
            progs[i] = p
        return compare(out, bt, progs, prompt, types, kinds)
    except KeyboardInterrupt: kill_all(); raise  # wherever it lands: the worker takes no other job


def compare(out, bt, progs, prompt, typed, kinds):
    shutil.rmtree(out, ignore_errors=True); os.makedirs(out)
    b = Batch(out, bt, progs, typed, kinds)
    with cf.ThreadPoolExecutor(2) as ex:
        pf = ex.submit(b.run_prompt) if prompt else None
        res = {}
        try:
            if b.build():
                res.update(b.run_built(False)); res.update(b.run_built(True))
            if pf: res.update(pf.result())
        except BaseException: kill_all(); raise  # the prompt's thread would be waited for
    # Results that never came: a hang, a crash that ended the run, or a build that failed.
    asked = [(k + o, i, j) for o in "do" for k, i in sorted(b.live) for j in range(len(INPUTS))] + (b.asked if pf else [])
    missing = [t for t in asked if t not in res]
    diffs = []
    for i, p in progs.items():
        for j, inp in enumerate(INPUTS):
            got = {k[0]: norm(v) for k, v in res.items() if k[1] == i and k[2] == j}
            ex = {False: expected(p, inp), True: expected(p, inp, LOCALS)}
            wrong = {}
            groups = collections.defaultdict(list)
            for w, v in got.items():
                e = ex[w[0] in LIVE]
                if type(v) is tuple and v[0] == "?":
                    msgs = {x[2] for x in got.values() if type(x) is tuple and x[0] == "!"}
                    if v[2] in msgs: continue
                    if w in "PS" and not (e and not e.startswith("!")) and not msgs: b.rejected.setdefault((w, i), v[2]); continue
                    if REJECT.search(v[2]): b.rejected[(w, i)] = v[2]; continue
                if w in "PS" and closure_return(p): continue
                if e is None: groups[v].append(w)
                elif e.startswith("! "):
                    if not (type(v) is tuple and (v[0] == "?" or v[1] == e[2:])): wrong[w] = v
                elif v != e: wrong[w] = v
            if len(groups) > 1: wrong = {" ".join(w): v for v, w in groups.items()}
            if wrong: diffs.append((i, j, ex[False], ex[True], wrong))
    for (k, i), m in b.rejected.items():
        # The prompt raised where the reference expects an error or has no answer, and no built way is left to name its kind.
        raised = k in "PS" and not BROKEN.search(m) and any((e or "! ").startswith("! ") for e in (expected(progs[i], x) for x in INPUTS))
        if not REJECT.search(m) and not raised: diffs.append((i, 0, "", "", {k: ("rejected", None, m)}))
    count = collections.Counter()
    for (w, i, j) in res:
        e = expected(progs[i], INPUTS[j], LOCALS) if w[0] in LIVE else expected(progs[i], INPUTS[j])
        count[w, "all"] += 1; count[w, "reference"] += e is not None
    return progs, count, b.rejected, diffs, missing


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--count", type=int, default=400); ap.add_argument("--seed", type=int, default=0)
    ap.add_argument("--size", type=int, default=3); ap.add_argument("--jobs", type=int, default=3)
    ap.add_argument("--batch", type=int, default=100); ap.add_argument("--bt", default="beamtalk")
    ap.add_argument("--no-prompt", action="store_true"); ap.add_argument("--out", help="a new directory by default; an old one can hold a workspace of an older build, which the prompt then connects to")
    ap.add_argument("--kinds", default="VCAFT", help="F alone: kept blocks may write the fields"); ap.add_argument("--show", type=int, default=15)
    ap.add_argument("--ids", help="a file of program numbers, one a line, instead of --seed and --count")
    o = ap.parse_args()
    o.out = o.out or tempfile.mkdtemp(prefix="random-programs-")
    ids = [int(x) for x in open(o.ids)] if o.ids else list(range(o.seed, o.seed + o.count)); o.count = len(ids)
    jobs = []
    for t in (False, True):
        part = [i for i in ids if typed(i) == t]
        jobs += [(f"{o.out}/{'t' if t else 'u'}{n}", o.bt, part[n:n + o.batch], o.size, not o.no_prompt and o.kinds != "F", t, o.kinds)
                 for n in range(0, len(part), o.batch)]
    np = nd = lost = 0; tally = collections.Counter(); rej = collections.Counter(); ex_rej = {}; seen = set(); known = known_differences(); old = collections.Counter()
    with cf.ProcessPoolExecutor(o.jobs) as ex:
        for a, (progs, count, rejected, diffs, missing) in zip(jobs, ex.map(job, jobs)):
            np += len(progs); tally += count; lost += len(missing)
            for w in sorted({t[0] for t in missing}):
                ts = [t for t in missing if t[0] == w]
                print(f"\nMISSING {len(ts)} results of {w} in {a[0]}, the first of program {ts[0][1]} input {ts[0][2]}")
            for (k, i), m in rejected.items():
                t = re.sub(r"`[^`]*`|'[^']*'|\d+", "_", m)[:110]
                rej[k, t] += 1; ex_rej.setdefault((k, t), i)
            for i, j, e, f, wrong in diffs:
                issue = known_issue(wrong, known)
                if issue: old[issue] += 1; continue
                if i in seen: continue
                seen.add(i); nd += 1
                if nd <= o.show:
                    print(f"\nDIFF program {i} input {j}\n  {'. '.join(render(x) for x in progs[i])}\n  expected {e}" + (f" (fields: {f})" if f != e else ""))
                    for w, v in wrong.items(): print(f"  {w}: {str(v)[:400]}")
    print(f"\n{np} programs, {sum(c for (_, t), c in tally.items() if t == 'all')} results, {nd} programs differ, {lost} results are missing")
    for w in sorted({w for w, _ in tally}): print(f"  results {w:2} {tally[w, 'all']:7}, of which the reference answers {tally[w, 'reference']}")
    for n, c in sorted(old.items()): print(f"  known    {c:4} {n}")
    for (k, t), c in rej.most_common(40): print(f"  rejected {c:4} {k} e.g. {ex_rej[k, t]}: {t}")


if __name__ == "__main__": main()
