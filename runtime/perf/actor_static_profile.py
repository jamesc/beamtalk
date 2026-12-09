#!/usr/bin/env python3
# BT-5918: static profile of real actor code. Heuristic (regex) scan of .bt
# sources; no compiler involved. Counts, per instance method of every class
# that descends from `Actor`:
#   reads   `self.x` not followed by `:=`
#   writes  `self.x :=`
#   sends   `self <selector>` (a message to self; `self class` etc. included)
#   loops   a loop/iteration selector (whileTrue:, to:do:, do:, collect:, ...)
#
# Usage: actor_static_profile.py <stdlib dir> <repo dir> [<repo dir> ...]
# The stdlib dir is only used to resolve superclass names.
import re
import statistics
import sys
from pathlib import Path

HDR = re.compile(r"^(?:(?:typed|sealed|abstract|final)\s+)*(\w+)\s+(?:subclass|class):\s*(\w+)")
METHOD = re.compile(r"^  (?:(?:sealed|override|internal)\s+)*(class\s+)?(?!state:|field:|//|@)(.+?)\s*=>\s*$")
LOOP = re.compile(
    r"\b(?:whileTrue|whileFalse|timesRepeat|to:\s*[^\n]*?\bdo|do|collect|select|reject|inject|detect"
    r"|anySatisfy|allSatisfy|count|flatMap|groupBy|keysAndValuesDo|doWithIndex|reverseDo|do:separatedBy"
    r"|sort|takeWhile|dropWhile|partition|by:\s*[^\n]*?\bdo|with:\s*[^\n]*?\bdo)\s*:?\s*\[",
)
ON_DO = re.compile(r"\bon:\s*[\w.]+\s+do:")


def strip(line):
    line = re.sub(r'"(?:[^"\\]|\\.)*"', '""', line)
    return line.split("//")[0]


def classes_of(path):
    """Yield (class_name, super_name, [(is_class_side, sig, body_lines)])."""
    cur = None
    meth = None
    for raw in path.read_text(errors="replace").splitlines():
        m = HDR.match(raw)
        if m:
            if cur:
                yield cur
            cur = (m.group(2), m.group(1), [])
            meth = None
            continue
        if cur is None:
            continue
        mm = METHOD.match(raw)
        if mm and not raw.lstrip().startswith("//"):
            meth = [bool(mm.group(1)), mm.group(2), []]
            cur[2].append(meth)
            continue
        if meth is not None:
            if raw.startswith("  ") and not raw.startswith("   ") and raw.strip() and not raw.strip().startswith("//"):
                meth = None  # next 2-space member (state:, etc.)
            else:
                meth[2].append(raw)
    if cur:
        yield cur


def metrics(body):
    text = "\n".join(strip(l) for l in body)
    writes = len(re.findall(r"\bself\.\w+\s*:=", text))
    refs = len(re.findall(r"\bself\.\w+", text))
    reads = refs - writes
    sends = len(re.findall(r"\bself\s+[a-zA-Z_]", text))
    loops = len(LOOP.findall(ON_DO.sub("", text)))
    return reads, writes, sends, loops


def quant(xs, q):
    xs = sorted(xs)
    return xs[min(len(xs) - 1, int(q * len(xs)))] if xs else 0


def main(argv):
    stdlib = Path(argv[0])
    repos = [Path(a) for a in argv[1:]]
    sup = {}
    for root in [stdlib] + repos:
        for p in root.rglob("*.bt"):
            for name, s, _ in classes_of(p):
                sup.setdefault(name, s)

    def is_actor(n, seen=()):
        if n == "Actor":
            return True
        if n in seen or n not in sup:
            return False
        return is_actor(sup[n], seen + (n,))

    print(f"{'repo':<12}{'scope':<6}{'actors':>7}{'methods':>8}{'r/m':>6}{'w/m':>6}{'s/m':>6}"
          f"{'%w>0':>6}{'%s>0':>6}{'%loop':>6}{'%loop+w':>8}{'max r':>6}{'max w':>6}{'max s':>6}")
    allrows = {"src": [], "test": []}
    for repo in repos:
        rows = {"src": [], "test": []}
        nact = {"src": set(), "test": set()}
        for p in repo.rglob("*.bt"):
            rel = p.relative_to(repo).parts
            if any(x in ("_build", ".git") for x in rel):
                continue
            scope = "test" if any(x in ("test", "tests", "examples") for x in rel) else "src"
            for name, s, ms in classes_of(p):
                if not is_actor(name):
                    continue
                nact[scope].add(name)
                for cls_side, sig, body in ms:
                    if cls_side:
                        continue
                    rows[scope].append(metrics(body))
        for scope in ("src", "test"):
            r = rows[scope]
            allrows[scope] += r
            emit(repo.name.replace("beamtalk-", ""), scope, len(nact[scope]), r)
    for scope in ("src", "test"):
        emit("ALL", scope, "", allrows[scope])


def emit(name, scope, nact, r):
    if not r:
        print(f"{name:<12}{scope:<6}{nact!s:>7}{0:>8}")
        return
    n = len(r)
    f = lambda i: statistics.mean(x[i] for x in r)
    pct = lambda pred: 100.0 * sum(1 for x in r if pred(x)) / n
    print(
        f"{name:<12}{scope:<6}{nact!s:>7}{n:>8}{f(0):>6.1f}{f(1):>6.1f}{f(2):>6.1f}"
        f"{pct(lambda x: x[1] > 0):>6.0f}{pct(lambda x: x[2] > 0):>6.0f}{pct(lambda x: x[3] > 0):>6.0f}"
        f"{pct(lambda x: x[3] > 0 and x[1] > 0):>8.0f}"
        f"{max(x[0] for x in r):>6}{max(x[1] for x in r):>6}{max(x[2] for x in r):>6}"
    )


if __name__ == "__main__":
    main(sys.argv[1:])
