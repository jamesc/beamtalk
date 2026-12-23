# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Wrong-value and valid-value ratchets for stdlib argument checks (ADR 0160 decisions 6 and 10).

Turns the probe's signature data into two generated BUnit test files that run in CI:

* `stdlib/test/stdlib_arg_ratchet_wrong_value_test.bt`: every probe row that raises a
  `type_error` today must keep raising one ("nothing that passed may fail"), and a row
  already in the reference wording keeps it.
* `stdlib/test/stdlib_arg_ratchet_valid_value_test.bt`: a `Binary` for `String`, an
  `Array`/`Interval`/`Set` for `List`, a user numeric type with the ADR 0116 hooks for
  `Number`, a tagged map for `Dictionary`, keep returning what they return today
  ("nothing valid may start failing"). A user object implementing `value` for `Block`
  is the one expected-to-change case: pinned to today's outcome and labelled until its
  class is on the argument-guard allowlist, then pinned to `type_error`.

The case list is `ratchet-baseline.json`, committed. Subcommands:

    ratchet.py capture [--beamtalk PATH]   run every case against a build, rewrite the baseline
                                           (refuses to let a `type_error` row move away from it)
    ratchet.py generate                    write the two test files from the baseline
    ratchet.py check                       fail if the baseline or the test files are stale:
                                           the live case list (from stdlib/src) must equal the
                                           baseline's, and the files must equal what `generate` writes

`capture` needs a built `beamtalk`; `generate` and `check` need only python3 (`just lint-arg-ratchet`).
"""
import argparse
import json
import re
import shutil
import sys
import tempfile
import textwrap
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parent))
from probe import (  # noqa: E402
    build_cases, head, members, prune_compile_errors, run_all, send_expr,
)
from report import REFERENCE  # noqa: E402
from signatures import all_methods  # noqa: E402

ROOT = Path(__file__).resolve().parents[3]
STDLIB_SRC = ROOT / "stdlib" / "src"
FIXTURES = ROOT / "stdlib" / "test" / "fixtures"
BASELINE = Path(__file__).parent / "ratchet-baseline.json"
WRONG_TEST = ROOT / "stdlib" / "test" / "stdlib_arg_ratchet_wrong_value_test.bt"
VALID_TEST = ROOT / "stdlib" / "test" / "stdlib_arg_ratchet_valid_value_test.bt"
ALLOWLIST = ROOT / "crates" / "beamtalk-codegen" / "src" / "core_erlang" / "argument_guard_classes.txt"

# Valid values for a declared type that the generated check must keep accepting
# (ADR 0160 decision 6): declared head -> [(label, expression)].
VALID_ALTERNATIVES = {
    "String": [("Binary", "Binary fromBytes: #(97, 98)")],
    # BT-6210: a parameter widened from `String` to `Binary` (the guard accepts a bare Binary and a
    # tagged String alike) must keep taking both.
    "Binary": [("Binary", "Binary fromBytes: #(97, 98)"), ("String", '"ab"')],
    # One element: a Set promises no order, and the results are compared as text.
    "List": [("Array", "Array withAll: #(1, 2)"), ("Interval", "1 to: 3"), ("Set", "Set withAll: #(1)")],
    "Number": [("user numeric type with the ADR 0116 hooks", "(ArgRatchetNumber new) withAmount: 3")],
    "Dictionary": [("tagged map (a Value instance)", "ArgRatchetRecord new")],
    "Block": [("user object implementing value", "ArgRatchetThunk new")],
}
# The one valid-value case that is expected to change when its class is migrated:
# the owner's decision is that a `Block` parameter accepts only a real block.
EXPECTED_TO_CHANGE = {"Block"}
TYPE_ERROR = "#type_error"

OPERATOR_NAMES = {"+": "plus", "-": "minus", "*": "times", "/": "divide", "<": "lt", ">": "gt", "=": "eq",
                  "%": "mod", ",": "comma", "~": "tilde", "&": "amp", "|": "bar", "\\": "backslash", "@": "at"}


# ---------------------------------------------------------------------------
# The live case list (from signatures.py)
# ---------------------------------------------------------------------------
def case_key(c, alt=None):
    side = " class" if c["class_side"] else ""
    k = f"{c['class']}{side}>>{c['selector']} #{c['param_index']} on {c['recv']}"
    return k if alt is None else f"{k} ~ {alt}"


def live_cases(stdlib_src=STDLIB_SRC):
    """(wrong-value cases, valid-value cases, skipped) exactly as the probe builds them."""
    methods = all_methods(stdlib_src)
    known = {m.cls for m in methods} | {"Integer", "String", "Symbol", "Boolean", "List", "Block", "Dictionary", "Set"}
    wrong, skipped = build_cases(methods, known)
    valid = []
    for c in wrong:
        heads = {head(m) for m in members(c["type"])}
        for h in sorted(heads & VALID_ALTERNATIVES.keys()):
            for label, expr in VALID_ALTERNATIVES[h]:
                args = list(c["args"])
                args[c["param_index"]] = expr
                valid.append({**c, "args": args, "alt": label, "alt_head": h, "value": label})
    for c in wrong:
        c["key"] = case_key(c)
    for c in valid:
        c["key"] = case_key(c, c["alt"])
    return wrong, valid, skipped


# ---------------------------------------------------------------------------
# Capture: run every case against a build and write the baseline
# ---------------------------------------------------------------------------
def wording_form(message):
    return "arg" if REFERENCE.match(message or "") else "other"


def summarize(res):
    if res["status"] == "ok":
        return {"status": "ok", "class": res["result"], "display": res.get("display")}
    if res["status"] == "error":
        return {"status": "error", "kind": res["kind"], "form": wording_form(res["message"])}
    raise SystemExit(f"case {res['id']} crashed the node ({res.get('message')}); fix the probe or the build first")


def merge_runs(a, b):
    """Keep a result detail only when two runs agree (a `Uuid` or a time is not a pin)."""
    out = {}
    for k in a:
        sa, sb = a[k], b[k]
        if sa != sb:
            sa = {**sa, "display": None} if sa.get("status") == "ok" and sb.get("status") == "ok" and sa["class"] == sb["class"] else None
            if sa is None:
                raise SystemExit(f"{k}: two runs disagree ({a[k]} vs {b[k]}); a nondeterministic case cannot be pinned")
        out[k] = sa
    return out


def capture(beamtalk, workdir):
    wrong, valid, skipped = live_cases()
    cases = wrong + valid
    for i, c in enumerate(cases, 1):
        c["id"] = i
    work = Path(workdir or tempfile.mkdtemp(prefix="bt-argratchet-"))
    (work / "src").mkdir(parents=True, exist_ok=True)
    (work / "beamtalk.toml").write_text('[package]\nname = "badargprobe"\nversion = "0.1.0"\n')
    for f in sorted(FIXTURES.glob("arg_ratchet_*.bt")):
        shutil.copy(f, work / "src" / f.name)
    rejected = prune_compile_errors(beamtalk, work, cases)
    runs = []
    for _ in range(2):
        res = run_all(beamtalk, work, cases, 150, 240)
        runs.append({c["key"]: summarize(res.get(c["id"], {"id": c["id"], "status": "crash", "message": "no output"}))
                     for c in cases})
    seen = merge_runs(*runs)
    new = {
        "note": "Generated by ratchet.py capture; do not edit. See scripts/probes/stdlib_bad_args/README.md.",
        "wrong": {c["key"]: seen[c["key"]] for c in wrong if c["key"] in seen},
        "valid": {c["key"]: seen[c["key"]] for c in valid if c["key"] in seen},
        "rejected": sorted(r["key"] if "key" in r else case_key(r) for r in rejected),
    }
    return new


def refuse_regressions(old, new):
    """A row that raised `type_error` (or already had the reference wording) must still do so."""
    bad = []
    for k, v in old.get("wrong", {}).items():
        n = new["wrong"].get(k)
        if n is None:
            continue  # the case itself is gone (signature change): `check` polices the case list
        if v.get("kind") == TYPE_ERROR and n.get("kind") != TYPE_ERROR:
            bad.append(f"{k}: was type_error, now {n}")
        elif v.get("form") == "arg" and n.get("form") != "arg":
            bad.append(f"{k}: lost the reference wording")
    for k, v in old.get("valid", {}).items():
        n = new["valid"].get(k)
        if n is None or "user object implementing value" in k:
            continue  # the Block case is the one expected to change
        if v.get("status") == "ok" and n.get("status") != "ok":
            bad.append(f"{k}: a valid value was accepted, now {n}")
        elif v.get("status") == "ok" and v.get("display") is not None and n.get("display") not in (None, v["display"]):
            bad.append(f"{k}: result changed from {v['display']} to {n['display']}")
    return bad


# ---------------------------------------------------------------------------
# Generation of the BUnit files
# ---------------------------------------------------------------------------
HEADER = """// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

// GENERATED by scripts/probes/stdlib_bad_args/ratchet.py from ratchet-baseline.json and
// stdlib/src (BT-6209, ADR 0160 decisions 6 and 10). Do not edit: `just gen-arg-ratchet`
// rewrites it and `just lint-arg-ratchet` (CI) fails when it is stale.
"""


def ident(sel):
    if re.match(r"^[A-Za-z_]", sel):
        words = [w for w in sel.split(":") if w]
        return "".join(w[0].upper() + w[1:] for w in words)
    return "Op" + "".join(OPERATOR_NAMES.get(ch, "X").capitalize() for ch in sel)


def bt_str(s):
    """A Beamtalk string literal for text without braces, quotes or backslashes."""
    assert not re.search(r'["{}\\]', s), s
    return f'"{s}"'


class Namer:
    def __init__(self):
        self.used = set()

    def name(self, c, suffix=""):
        side = "Class" if c["class_side"] else ""
        recv = re.sub(r"[^A-Za-z0-9]", "", c["recv"])[:12] if c["class"] in ("Boolean",) else ""
        base = f"{c['class']}{side}{ident(c['selector'])}P{c['param_index'] + 1}{recv}{suffix}"
        n, cand = 1, base
        while cand in self.used:
            n += 1
            cand = f"{base}{n}"
        self.used.add(cand)
        return cand


SIMPLE = re.compile(r'^(?:[#$]?[A-Za-z0-9_.]+|"[^"{}\\]*")$')


def whole_literal(expr):
    """`#(1, 2)`, `{1, 2}`, `[:a | a]`, `#{#a => 1}`: one bracketed literal spanning the whole text."""
    if not re.match(r"^#?[(\[{]", expr):
        return False
    depth = 0
    for i, ch in enumerate(expr):
        if ch in "([{":
            depth += 1
        elif ch in ")]}":
            depth -= 1
            if depth == 0:
                return i == len(expr) - 1
    return False


# The formatter's default width, read from its one definition.
LINE_WIDTH = int(
    re.search(
        r"DEFAULT_LINE_LENGTH: u16 = (\d+)",
        (ROOT / "crates/beamtalk-core/src/unparse/layout.rs").read_text(encoding="utf-8"),
    ).group(1)
)


def paren(expr):
    """Parenthesise an argument expression only when a keyword part needs it (the linter flags the rest)."""
    return expr if SIMPLE.match(expr) or whole_literal(expr) else f"({expr})"


# The layout below is what `beamtalk fmt` leaves alone (`just fmt-check` is part of CI). The formatter
# keeps a send on one line when it fits in 100 columns and puts one keyword per line otherwise, so the
# send under test is bound to a local block first, written in the layout that fits, and everything
# else stays one line.
def bindings(c):
    """Receiver and arguments as untyped locals (`self id:` answers its argument unchanged and
    untyped, so the static checker cannot reject the send), then the send as a block `call`."""
    lines = [f"    recv := self id: {paren(c['recv'])}"]
    lines += [f"    x{i} := self id: {paren(a)}" for i, a in enumerate(c["args"])]
    sel, k = c["selector"], len(c["args"])
    if not re.match(r"^[A-Za-z_]", sel):
        lines.append(f"    call := [recv {sel} x0]")
    elif k < 3:
        lines.append("    call := [" + re.sub(r"\ba(\d)", r"x\1", send_expr(sel, k).replace("r ", "recv ", 1)) + "]")
    else:
        kws = [x for x in sel.split(":") if x]
        one_line = "    call := [recv " + " ".join(f"{kw}: x{i}" for i, kw in enumerate(kws)) + "]"
        if len(one_line) <= LINE_WIDTH:
            lines.append(one_line)
        else:
            lines += ["    call := [", "      recv"] + [f"        {kw}: x{i}" for i, kw in enumerate(kws)] + ["    ]"]
    return lines


def test_method(name, c, doc, final):
    body = bindings(c) + final
    for ln in body:
        assert len(ln) <= LINE_WIDTH, f"generated line over the formatter width: {ln}"
    # `beamtalk fmt` reflows a `///` comment to LINE_WIDTH, so write it wrapped.
    doc_lines = textwrap.wrap(doc, LINE_WIDTH - len("  /// "), break_long_words=False, break_on_hyphens=False)
    # The wrap matches the formatter's reflow only while no word is wider than a line and no
    # continuation line starts a list item, heading or table row; `fmt-check` would catch a miss.
    assert doc and all(len(ln) <= LINE_WIDTH - len("  /// ") for ln in doc_lines), doc
    assert not any(ln[:1] in "-*#|" or re.match(r"\d+\. ", ln) for ln in doc_lines[1:]), doc
    doc_block = "".join(f"  /// {ln}\n" for ln in doc_lines)
    return f"{doc_block}  test{name} =>\n" + "\n".join(body) + "\n"


def migrated_classes():
    if not ALLOWLIST.exists():
        return set()
    # `Class` or `Class block-only`: either way its `Block` parameters are guarded, which is all
    # the one expected-to-change valid-value case (a non-block for a `Block`) concerns.
    lines = (ln.split("#")[0].strip() for ln in ALLOWLIST.read_text().splitlines())
    entries = [ln.split() for ln in lines if ln]
    for words in entries:
        # Checks the grammar of argument_guard_classes.txt; `parse_allowlist` (argument_guard.rs)
        # rejects the same lines, and its test parses the shipped file.
        assert len(words) == 1 or words[1:] == ["block-only"], f"unknown allowlist scope: {words}"
    return {words[0] for words in entries}


def gen_wrong(wrong_cases, baseline):
    nm = Namer()
    out = [HEADER, """// Wrong-value ratchet: every probe row that raises a `type_error` today must keep doing so.
// A row only enters this file by raising `type_error` when the baseline was captured, so a
// class migration can add rows and never remove one. The argument goes through an untyped
// parameter so the static checker does not stop the call at compile time.

TestCase subclass: StdlibArgRatchetWrongValueTest

  id: x => x

  kindOf: aBlock => [aBlock value] on: Exception do: [:e | e kind]

  messageOf: aBlock => [aBlock value] on: Exception do: [:e | e message]
"""]
    for c in wrong_cases:
        b = baseline["wrong"].get(c["key"])
        if not b or b.get("kind") != TYPE_ERROR:
            continue
        n = nm.name(c)
        final = ["    out := self kindOf: call", "    self assert: out equals: #type_error"]
        if b.get("form") == "arg":
            final += ["    msg := self messageOf: call", '    self assert: (msg startsWith: "Argument ") equals: true']
        doc = (f"{c['class']}{' class' if c['class_side'] else ''} `{c['selector']}`, parameter `{c['param']}` :: "
               f"`{c['type']}`, passed {c['value']}.")
        out.append(test_method(n, c, doc, final))
    return "\n".join(out)


SAFE_DISPLAY = re.compile(r"^[A-Za-z0-9 _.,:#()<>+*/=-]{0,60}$")


def display_pin(b):
    """The result's printString when it is stable and can sit in a string literal, else None."""
    d = b.get("display")
    return d if b["status"] == "ok" and d is not None and SAFE_DISPLAY.match(d) else None


def gen_valid(valid_cases, baseline):
    nm = Namer()
    migrated = migrated_classes()
    out = [HEADER, """// Valid-value ratchet: a value that is valid for the declared type's structural contract
// must keep returning what it returns today. Each test pins the outcome the baseline
// recorded (`ok:<result class>`, with `=<result>` when the result is stable, or `error:<kind>`).
//
// EXPECTED-TO-CHANGE cases are the ones labelled so below. A user object implementing
// `value` is not a Block; the owner decided a `Block` parameter takes only a real block
// (ADR 0160 decision 6), so once the method's class is on the argument-guard allowlist
// (crates/beamtalk-codegen/src/core_erlang/argument_guard_classes.txt) it must raise
// `type_error`, and this file pins that. Until then it pins today's behaviour.

TestCase subclass: StdlibArgRatchetValidValueTest

  id: x => x

  failure: e => "error:" ++ e kind printString

  describeClass: aBlock =>
    [self classOf: aBlock value] on: Exception do: [:e | self failure: e]

  describeValue: aBlock =>
    [self valueOf: aBlock value] on: Exception do: [:e | self failure: e]

  classOf: v => "ok:" ++ v class printString

  valueOf: v => "ok:" ++ v class printString ++ "=" ++ v printString
"""]
    # a parameter named by `@unchecked(param)` is not guarded, even in a migrated class
    exempt = {(m.cls, m.class_side, m.selector, p) for m in all_methods(STDLIB_SRC) for p in m.unchecked}
    for c in valid_cases:
        b = baseline["valid"].get(c["key"])
        if not b:
            continue
        # Rule A: a `_`-prefixed (unused) parameter is not guarded either.
        unchecked = (c["class"], c["class_side"], c["selector"], c["param"]) in exempt or c["param"].startswith("_")
        if c["alt_head"] not in EXPECTED_TO_CHANGE and b["status"] != "ok":
            continue  # rejected today: nothing to keep; an improvement is not a failure
        n = nm.name(c, "With" + re.sub(r"[^A-Za-z0-9]", "", c["alt"].title())[:14])
        if c["alt_head"] in EXPECTED_TO_CHANGE and not unchecked:
            if c["class"] in migrated:
                expected = f"error:{TYPE_ERROR}"
                label = (f"EXPECTED TO CHANGE (ADR 0160 decision 6): {c['class']} is migrated, so a non-block "
                         f"now raises type_error.")
            else:
                expected = pinned(b)
                label = (f"EXPECTED TO CHANGE (ADR 0160 decision 6): pins TODAY's behaviour; once {c['class']} is on the "
                         f"argument-guard allowlist the regenerated test pins type_error.")
        else:
            expected = pinned(b)
            label = "must keep returning what it returns today."
        if len(f"    expected := {bt_str(expected)}") > 80 and "=" in expected:
            expected = expected.split("=", 1)[0]  # a long display is not pinned; its class is
        describe = "describeValue" if expected.startswith("ok:") and "=" in expected else "describeClass"
        final = [f"    out := self {describe}: call", f"    expected := {bt_str(expected)}", "    self assert: out equals: expected"]
        doc = (f"{c['class']}{' class' if c['class_side'] else ''} `{c['selector']}`, parameter `{c['param']}` :: "
               f"`{c['type']}`, passed a {c['alt']}: {label}")
        out.append(test_method(n, c, doc, final))
    return "\n".join(out)


def pinned(b):
    if b["status"] == "ok":
        d = display_pin(b)
        return f"ok:{b['class']}" + (f"={d}" if d is not None else "")
    return f"error:{b['kind']}"


def outputs(baseline):
    wrong, valid, _ = live_cases()
    return {WRONG_TEST: gen_wrong(wrong, baseline), VALID_TEST: gen_valid(valid, baseline)}


# ---------------------------------------------------------------------------
def load_baseline():
    return json.loads(BASELINE.read_text())


def dump(b):
    return json.dumps(b, indent=1, sort_keys=True) + "\n"


def cmd_check():
    base = load_baseline()
    wrong, valid, _ = live_cases()
    live = {c["key"] for c in wrong + valid}
    have = set(base["wrong"]) | set(base["valid"]) | set(base["rejected"])
    problems = []
    for k in sorted(live - have):
        problems.append(f"new case not in the baseline: {k}")
    for k in sorted(have - live):
        problems.append(f"baseline case no longer in stdlib/src: {k}")
    if not problems:
        for path, text in outputs(base).items():
            if not path.exists() or path.read_text() != text:
                problems.append(f"{path.relative_to(ROOT)} differs from what ratchet.py generates")
    if problems:
        print("stdlib argument ratchet is stale:", file=sys.stderr)
        for p in problems[:40]:
            print("  " + p, file=sys.stderr)
        print("fix: `just arg-ratchet-capture` (needs a build) when stdlib signatures changed, then `just gen-arg-ratchet`.",
              file=sys.stderr)
        return 1
    print(f"stdlib argument ratchet is current ({len(base['wrong'])} wrong-value, {len(base['valid'])} valid-value cases).")
    return 0


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("cmd", choices=["capture", "generate", "check"])
    ap.add_argument("--beamtalk", default=str(ROOT / "target" / "debug" / "beamtalk"))
    ap.add_argument("--workdir", default=None)
    args = ap.parse_args()
    if args.cmd == "check":
        sys.exit(cmd_check())
    if args.cmd == "capture":
        new = capture(args.beamtalk, args.workdir)
        if BASELINE.exists():
            bad = refuse_regressions(load_baseline(), new)
            if bad:
                print("refusing to write the baseline: a row moved away from `correct`:", file=sys.stderr)
                for b in bad:
                    print("  " + b, file=sys.stderr)
                sys.exit(1)
        BASELINE.write_text(dump(new))
        print(f"wrote {BASELINE.relative_to(ROOT)}", file=sys.stderr)
    base = load_baseline()
    for path, text in outputs(base).items():
        path.write_text(text)
        print(f"wrote {path.relative_to(ROOT)}", file=sys.stderr)


if __name__ == "__main__":
    main()
