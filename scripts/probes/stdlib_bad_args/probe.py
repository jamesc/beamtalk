# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Probe: what does a stdlib method show when a typed parameter gets a wrong-typed value?

Driven by the declared signatures in stdlib/src/*.bt (see signatures.py). For each
method with a typed parameter, and for each such parameter, it calls the method
with a clearly wrong value for that parameter (and valid values for the others),
through UNTYPED variables so the static type checker does not reject the call
at compile time; it records what the user sees.

NOT run in CI. See README.md.
"""
import argparse
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parent))
from signatures import all_methods  # noqa: E402

# ---------------------------------------------------------------------------
# Skip rules. A method is skipped when probing it could block, do I/O, start a
# process, or touch the file system / network / the running workspace.
# ---------------------------------------------------------------------------
SKIP_CLASS = {
    # processes, supervision, distribution
    "Actor": "starts processes", "Server": "starts processes", "Supervisor": "starts processes",
    "DynamicSupervisor": "starts processes", "SupervisionSpec": "supervision tree",
    "SupervisionTree": "supervision tree", "SupervisorChild": "supervision tree",
    "SupervisionNode": "supervision tree", "Parallel": "starts processes", "Pid": "process messaging",
    "Port": "ports / external programs", "Subprocess": "starts OS processes",
    "ReactiveSubprocess": "starts OS processes", "Node": "distribution", "Session": "workspace session",
    "ReplyTo": "process messaging", "PendingCall": "process messaging", "TimeoutProxy": "process messaging", "Timer": "timers / processes",
    "ProcessDictionary": "mutates the process dictionary", "PersistentTerm": "mutates global VM state",
    "AtomicCounter": "VM-global resource", "Ets": "VM-global tables", "EtsTid": "VM-global tables",
    # I/O, file system, network, OS
    "File": "file system", "FileHandle": "file system", "IoDevice": "I/O", "Console": "console I/O",
    "Transcript": "console I/O", "TranscriptStream": "console I/O", "Os": "OS access",
    "System": "OS / VM access (halt, getenv, ...)", "Tls": "network", "ZlibStream": "I/O stream",
    "Logger": "logging side effects", "Tracing": "VM tracing", "TracingProfile": "VM tracing",
    "Telemetry": "global handlers", "Random": "nondeterministic (also pure; skipped to keep re-runs identical)",
    # reflection / workspace mutation
    "Workspace": "workspace mutation",
    "Beamtalk": "workspace / image access", "SystemNavigation": "workspace introspection",
    "SystemAnnouncer": "global announcer", "Announcer": "global announcer", "Subscription": "announcer",
    "ClassBuilder": "defines classes", "Class": "class mutation", "Metaclass": "class mutation",
    "Behaviour": "class mutation", "Erlang": "FFI to arbitrary modules", "ErlangModule": "FFI to arbitrary modules",
    "Program": "program entry", "TestCase": "test framework", "TestRunner": "test framework",
    "TestResult": "test framework", "ChangeLog": "workspace change log", "ChangeEntry": "workspace change log",
    "Inspector": "workspace introspection", "InspectorField": "workspace introspection",
    "Protocol": "class mutation", "Package": "package access", "Stream": "lazy stream (may not terminate)",
    "Process": "process access",
}
SKIP_SELECTOR = re.compile(
    r"(wait|sleep|delay|halt|exit|kill|receive|accept|listen|connect|spawn|stop|start|shutdown|crash|monitor|"
    r"link|register|subscribe|trace|^signal|^raise(?!dTo)|^pass$|^retry|^ensure|^on:do:|^ifCurtailed|^fork|^await|^run)",
    re.I,
)

# Receivers: (class, class_side) -> Beamtalk expression producing a valid receiver.
FIXTURES_INSTANCE = {
    "Integer": "5", "Number": "5", "Float": "2.5", "String": '"abc"', "Symbol": "#abc", "Character": "$a",
    "Boolean": ["true", "false"], "True": "true", "False": "false", "UndefinedObject": "nil",
    "List": "#(1, 2, 3)", "Collection": "#(1, 2, 3)", "Enumerable": "#(1, 2, 3)",
    "Set": "Set withAll: #(1, 2)", "Bag": "Bag withAll: #(1, 2)", "Array": "Array withAll: #(1, 2)",
    "Dictionary": "#{#a => 1, #b => 2}", "Tuple": "{1, 2}", "Interval": "1 to: 5",
    "Binary": "Binary fromBytes: #(1, 2)", "Block": "[1]", "Object": "5", "Value": "Duration seconds: 5",
    "Result": "Result ok: 1", "Duration": "Duration seconds: 5", "DateTime": "DateTime fromTimestamp: 0",
    "Queue": "Queue new", "Uuid": "Uuid v4", "Time": "Time now", "Regex": "Regex from: \"a+\"",
    "Digest": "Digest md5: \"a\"", "Exception": "Error new", "Error": "Error new",
}
# Class-side methods are probed with the class itself as receiver, for these pure classes only.
SAFE_CLASS_SIDE = {
    "Integer", "Float", "Number", "String", "Symbol", "Character", "Boolean", "List", "Collection",
    "Set", "Bag", "Array", "Dictionary", "Tuple", "Interval", "Binary", "Result", "Duration", "DateTime",
    "Queue", "Uuid", "Regex", "Digest", "Json", "Bitstring", "Time", "Object", "Value", "Enumerable",
}

# ---------------------------------------------------------------------------
# Value tables keyed by the declared type.
# ---------------------------------------------------------------------------
# Wrong-value candidates, in preference order: (label, expression, set of declared type heads it IS-A)
CANDIDATES = [
    ("Integer 42", "42", {"Integer", "Number", "Object", "Dynamic", "Comparable", "Printable", "Timeout", "Value"}),
    ("String \"bad\"", '"bad"', {"String", "Collection", "Enumerable", "Object", "Dynamic", "Comparable", "Printable", "Value"}),
    ("Symbol #bad", "#bad", {"Symbol", "Object", "Dynamic", "Comparable", "Printable", "Value", "Timeout"}),
    ("nil", "nil", {"Nil", "UndefinedObject", "Object", "Dynamic", "Value"}),
]
ANY = {"Object", "Dynamic", "Self", "Any", "ProtoObject"}


def head(t):
    return re.sub(r"\(.*$", "", t.strip())


def members(t):
    return [m.strip() for m in re.split(r"\|", t) if m.strip()]


def is_type_var(h, known):
    return h not in known and re.fullmatch(r"[A-Z][A-Z0-9]?", h) is not None


def bad_value(t, known):
    """Return (label, expr) or None when no clearly wrong value exists."""
    ms = [head(m) for m in members(t)]
    if not ms or any(m in ANY or is_type_var(m, known) for m in ms):
        return None
    for label, expr, isa in CANDIDATES:
        if not (set(ms) & isa):
            return label, expr
    return None


def block_arity_and_ret(t):
    m = re.match(r"Block\((.*)\)$", t.strip())
    if not m:
        return 1, ""
    args = [a.strip() for a in re.split(r",(?![^(]*\))", m.group(1))]
    return max(len(args) - 1, 0), args[-1]


def good_value(t, known):
    """A valid argument for declared type t, or None if we have no safe one."""
    t = (t or "").strip()
    if not t:
        return "1"
    for m in members(t):
        h = head(m)
        if h in ANY or is_type_var(h, known):
            return "1"
    m0 = members(t)[0]
    h = head(m0)
    simple = {
        "Integer": "10", "Number": "10", "Float": "1.5", "String": '"a"', "Symbol": "#a", "Character": "$a",
        "Boolean": "true", "Dictionary": "#{#a => 1}", "Tuple": "{1, 2}", "Binary": "Binary fromBytes: #(1)",
        "Nil": "nil", "UndefinedObject": "nil", "Timeout": "1", "Duration": "Duration seconds: 1",
        "DateTime": "DateTime fromTimestamp: 0", "Class": "Object", "Behaviour": "Object",
        "Regex": 'Regex from: "a"', "Uuid": "Uuid v4", "Result": "Result ok: 1",
    }
    if h == "Block":
        n, ret = block_arity_and_ret(m0)
        params = "".join(f":a{i} " for i in range(n))
        body = "true" if ret.startswith("Boolean") else ("a0" if n else "1")
        return f"[{params}| {body}]" if n else f"[{body}]"
    if h == "List":
        inner = re.match(r"List\((.*)\)$", m0)
        it = inner.group(1) if inner else "Integer"
        el = {"Symbol": "#a", "String": '"a"', "Dictionary": "#{#a => 1}", "Integer": "1"}.get(head(it), "1")
        return f"#({el})"
    if h == "Set":
        return "Set withAll: #(1)"
    if h in simple:
        return simple[h]
    return None


# ---------------------------------------------------------------------------
# Case generation
# ---------------------------------------------------------------------------
def build_cases(methods, known):
    cases, skipped = [], []
    cid = 0
    for m in methods:
        if not any(p.type for p in m.params):
            continue
        base = {"class": m.cls, "selector": m.selector, "class_side": m.class_side, "primitive": m.primitive,
                "file": f"{m.file}:{m.line}"}
        why = None
        if m.cls in SKIP_CLASS:
            why = SKIP_CLASS[m.cls]
        elif SKIP_SELECTOR.search(m.selector):
            why = "selector suggests blocking / process / I/O behaviour"
        elif m.selector == ",":
            why = "`,` cannot be written as a send in source (parse error)"
        elif m.internal:
            why = "internal (not user-callable)"
        elif m.class_side and m.abstract:
            why = "abstract class-side method (`self subclassResponsibility`): the declaring class cannot answer it (BT-6635)"
        elif m.class_side and m.cls not in SAFE_CLASS_SIDE:
            why = "class-side method of a class not on the safe list"
        elif not m.class_side and m.cls not in FIXTURES_INSTANCE:
            why = "no safe fixture receiver"
        if why:
            for i, p in enumerate(m.params):
                if p.type:
                    skipped.append({**base, "param": p.name, "type": p.type, "reason": why})
            continue
        fx = [m.cls] if m.class_side else FIXTURES_INSTANCE[m.cls]
        for recv in ([fx] if isinstance(fx, str) else fx):
          for i, p in enumerate(m.params):
              if not p.type:
                  continue
              bv = bad_value(p.type, known)
              if bv is None:
                  skipped.append({**base, "param": p.name, "type": p.type,
                                  "reason": "no clearly wrong value (Object / Dynamic / type variable)"})
                  continue
              args, missing = [], None
              for j, q in enumerate(m.params):
                  if j == i:
                      args.append(bv[1])
                  else:
                      g = good_value(q.type, known)
                      if g is None:
                          missing = q.type
                          break
                      args.append(g)
              if missing:
                  skipped.append({**base, "param": p.name, "type": p.type,
                                  "reason": f"no safe valid value for sibling parameter type {missing}"})
                  continue
              cid += 1
              cases.append({**base, "id": cid, "param": p.name, "type": p.type, "param_index": i,
                            "value": bv[0], "recv": recv, "args": args})
    return cases, skipped


def send_expr(sel, nargs):
    """r sel: a0 other: a1  /  r + a0"""
    if nargs == 0:
        return f"r {sel}"
    if re.match(r"^[A-Za-z_]", sel):
        kws = [k for k in sel.split(":") if k]
        return "r " + " ".join(f"{k}: a{i}" for i, k in enumerate(kws))
    return f"r {sel} a0"


def gen_beamtalk(cases):
    out = ["// Copyright 2026 James Casey", "// SPDX-License-Identifier: Apache-2.0",
           "// GENERATED by scripts/probes/stdlib_bad_args/probe.py -- do not edit.",
           "Object subclass: BadArgProbe", ""]
    out += [
        "  class ok: id with: v =>",
        "    Transcript show: (Json generate: #{#id => id, #status => \"ok\", #result => v class printString, "
        "#display => v printString}); cr",
        "  class err: id with: e =>",
        "    Transcript show: (Json generate: #{#id => id, #status => \"error\", #errClass => e class printString, "
        "#kind => e kind printString, #errorClass => e errorClass printString, #selector => e selector printString, "
        "#message => e message, #hint => e hint printString, #reason => e reason printString}); cr",
        "",
    ]
    for c in cases:
        k = len(c["args"])
        # untyped helper: receiver + args arrive as Dynamic
        sig = f"class k{c['id']}: r" + "".join(f" p{i}: a{i}" for i in range(k))
        out.append(f"  {sig} =>")
        out.append(f"    [self ok: {c['id']} with: ({send_expr(c['selector'], k)})] on: Exception do: [:e | self err: {c['id']} with: e]")
        call = f"self k{c['id']}: ({c['recv']})" + "".join(f" p{i}: ({a})" for i, a in enumerate(c["args"]))
        out.append(f"  class case{c['id']} => {call}")
    out.append("")
    out.append("  class main: args =>")
    # Program args arrive as Strings; `asInteger` parses the whole decimal id.
    out.append("    args do: [:s | self runCase: s asInteger]")
    out.append("  class runCase: n => self perform: (\"case\" ++ n printString) asAtom")
    return "\n".join(out) + "\n"


# ---------------------------------------------------------------------------
# Running
# ---------------------------------------------------------------------------
def prune_compile_errors(beamtalk, work, cases):
    """Build the generated project; drop cases whose lines fail to compile.

    A fixture or call the compiler rejects (e.g. a receiver expression that is not
    constructible, or a selector that cannot be written as a send) must not take the
    whole batch down. Parse errors cascade, so only the first parse error's case is
    dropped per round; semantic errors are all dropped.
    """
    rejected = []
    src = work / "src" / "bad_arg_probe.bt"
    for _ in range(300):
        src.write_text(gen_beamtalk(cases))
        p = subprocess.run([beamtalk, "build"], cwd=work, capture_output=True, text=True)
        if p.returncode == 0:
            break
        text = p.stdout + p.stderr
        lines = src.read_text().splitlines()
        errs = []
        for m in re.finditer(r"\u00d7\s+(.*)\n\s+\u256d\u2500\[[^\]]*bad_arg_probe\.bt:(\d+):(\d+)\]", text):
            msg, ln = m.group(1).strip(), int(m.group(2))
            cid = None
            for k in range(ln - 1, -1, -1):
                km = re.match(r"\s+class (?:k|case)(\d+)\b", lines[k])
                if km:
                    cid = int(km.group(1))
                    break
            if cid is not None:
                errs.append((cid, msg))
        if not errs:
            sys.exit("generated project does not compile and no case could be blamed:\n" + text[-1500:])
        parse = [e for e in errs if re.match(r"(Expected|Unexpected)", e[1])]
        if parse:
            drop = {parse[0][0]: parse[0][1]}  # later errors in this round may be cascades
        else:
            drop = dict(errs)
        for c in cases:
            if c["id"] in drop:
                rejected.append({**c, "reason": "does not compile: " + drop[c["id"]]})
        cases[:] = [c for c in cases if c["id"] not in drop]
    return rejected


def run_batch(beamtalk, proj, ids, timeout):
    cmd = [beamtalk, "run", "BadArgProbe", "main:", "--"] + [str(i) for i in ids]
    try:
        p = subprocess.run(cmd, cwd=proj, capture_output=True, text=True, timeout=timeout)
        return p.stdout, p.stderr, p.returncode, False
    except subprocess.TimeoutExpired as e:
        out = e.stdout.decode() if isinstance(e.stdout, bytes) else (e.stdout or "")
        return out, "", -1, True


def parse_lines(out):
    res = {}
    for ln in out.splitlines():
        ln = ln.strip()
        if ln.startswith("{") and '"id"' in ln:
            try:
                d = json.loads(ln)
                res[int(d["id"])] = d
            except Exception:
                pass
    return res


def run_all(beamtalk, proj, cases, batch, timeout):
    """Run cases in batches. Output is flushed per case, in order, so when a batch
    hangs or kills the node the first id without output is the culprit; it is
    recorded as `crash` and the rest of the batch is re-run."""
    results, notes = {}, {}
    pending = [c["id"] for c in cases]
    while pending:
        chunk = pending[:batch]
        out, err, rc, hung = run_batch(beamtalk, proj, chunk, timeout)
        got = parse_lines(out)
        results.update(got)
        missing = [i for i in chunk if i not in got]
        if missing:
            why = "hung (timeout)" if hung else f"node exited rc={rc}: {(err or out)[-300:].strip()}"
            notes[missing[0]] = why
        pending = [i for i in pending if i not in results and i not in notes]
    for i, n in notes.items():
        results[i] = {"id": i, "status": "crash", "message": n}
    return results


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--stdlib-src", default=str(Path(__file__).resolve().parents[3] / "stdlib" / "src"))
    ap.add_argument("--out", default="stdlib-bad-args-results.json")
    ap.add_argument("--workdir", default=None, help="generated project dir (default: a temp dir)")
    ap.add_argument("--beamtalk", default=shutil.which("beamtalk") or "beamtalk")
    ap.add_argument("--batch", type=int, default=150)
    ap.add_argument("--timeout", type=int, default=240, help="seconds per batch")
    ap.add_argument("--limit", type=int, default=0, help="only the first N cases (smoke test)")
    ap.add_argument("--only-class", default=None)
    args = ap.parse_args()

    methods = all_methods(args.stdlib_src)
    known = {m.cls for m in methods} | {"Integer", "String", "Symbol", "Boolean", "List", "Block", "Dictionary", "Set"}
    cases, skipped = build_cases(methods, known)
    if args.only_class:
        cases = [c for c in cases if c["class"] == args.only_class]
    if args.limit:
        cases = cases[: args.limit]
    work = Path(args.workdir or tempfile.mkdtemp(prefix="bt-badargs-"))
    (work / "src").mkdir(parents=True, exist_ok=True)
    (work / "beamtalk.toml").write_text('[package]\nname = "badargprobe"\nversion = "0.1.0"\n')
    rejected = prune_compile_errors(args.beamtalk, work, cases)
    skipped += [{k: v for k, v in r.items() if k not in ("recv", "args", "id", "value", "param_index")} for r in rejected]
    print(f"{len(cases)} cases, {len(skipped)} skipped parameters; project in {work}", file=sys.stderr)
    res = run_all(args.beamtalk, work, cases, args.batch, args.timeout)
    rows = []
    for c in cases:
        r = res.get(c["id"], {"status": "crash", "message": "no output"})
        rows.append({**c, "result": r})
    Path(args.out).write_text(json.dumps({"rows": rows, "skipped": skipped}, indent=1))
    print(f"wrote {args.out}", file=sys.stderr)


if __name__ == "__main__":
    main()
