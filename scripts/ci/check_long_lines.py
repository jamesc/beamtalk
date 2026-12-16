#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Guard (BT-6344): `beamtalk lint` reports no `long-line` finding in the repository's own
Beamtalk sources (`.bt` under stdlib/ and examples/). The `.btscript` files of
stdlib/bootstrap-test are outside `beamtalk lint`; the test
`crates/beamtalk-lint/tests/bootstrap_btscript_long_lines.rs` holds them at zero with the same rule.

`beamtalk fmt` lays everything out to the line length except what it cannot split: a `//`
comment, a `///` paragraph it is not allowed to reflow, a header's type annotation. The lint
reports those; the owner's rule is to fix each by hand, not to exempt it. `beamtalk lint` exits
0 on a warning, so this reads its JSON and fails on any `long-line` finding.

    scripts/ci/check_long_lines.py            # lint stdlib/ and examples/ with the built beamtalk
    scripts/ci/check_long_lines.py --self-test
"""
import json
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
# Every directory of `.bt` sources. `beamtalk lint` reads only `.bt`, so stdlib/bootstrap-test
# (`.btscript` files) is not covered.
PATHS = ["stdlib/src", "stdlib/test", "stdlib/doc-fixtures", "examples"]
# The one place the lint spells the finding (beamtalk-core long_line rule).
MARKER = "columns, over the "


def long_line_findings(jsonl):
    """The `long-line` findings in `beamtalk lint --format json` output, as `file: message`."""
    found = []
    for line in jsonl.splitlines():
        line = line.strip()
        if not line.startswith("{"):
            continue
        d = json.loads(line)
        if MARKER in d.get("message", ""):
            found.append(f"{d.get('file')}: {d['message']}")
    return found


def ran(returncode, stdout):
    """Whether `beamtalk lint` ran to the end and linted at least one file: exit 0 or 1, and the
    summary object it prints last says `files_checked` > 0."""
    if returncode not in (0, 1):
        return False
    for line in reversed(stdout.splitlines()):
        line = line.strip()
        if line.startswith("{"):
            return json.loads(line).get("files_checked", 0) > 0
    return False


def self_test():
    ok = '{"file":"a.bt","message":"line is 104 columns, over the 100-column limit (goes over at column 101)"}'
    other = '{"file":"a.bt","message":"`report` receives 6 consecutive messages; consider using a cascade"}'
    cases = [("a long line", ok, 1), ("another rule", other, 0), ("both", ok + "\n" + other, 1), ("none", "", 0)]
    failed = False
    for label, text, want in cases:
        got = len(long_line_findings(text))
        if got != want:
            print(f"self-test FAILED: {label}: expected {want}, got {got}")
            failed = True
    summary = '{"files_checked":2,"total":0,"type":"summary"}'
    for label, rc, out, want in [("clean run", 0, summary, True), ("findings", 1, ok + "\n" + summary, True),
                                 ("exit 1, no output", 1, "", False), ("crash", 101, summary, False),
                                 ("nothing linted", 0, '{"files_checked":0,"total":0,"type":"summary"}', False)]:
        if ran(rc, out) != want:
            print(f"self-test FAILED: {label}")
            failed = True
    if failed:
        return 1
    print("self-test ok")
    return 0


def main():
    if "--self-test" in sys.argv:
        return self_test()
    cmd = ["cargo", "run", "--bin", "beamtalk", "--quiet", "--"]
    problems = []
    for path in PATHS:
        r = subprocess.run([*cmd, "lint", "--format", "json", path], cwd=ROOT, capture_output=True, text=True)
        # A finished run prints its summary object last; without it (a missing path, an unreadable
        # file, an invalid `[format] line-length`: exit 1, empty stdout) nothing was linted.
        if not ran(r.returncode, r.stdout):
            sys.exit(f"beamtalk lint {path} failed to run (exit {r.returncode}):\n{r.stderr}")
        problems += long_line_findings(r.stdout)
    if problems:
        print(f"❌ {len(problems)} line(s) over the formatter's line length (fix each by hand; see docs/beamtalk-tooling.md, `long-line` lint):")
        print("\n".join(f"  {p}" for p in problems))
        return 1
    print("✅ no long-line findings in the .bt sources of stdlib/ and examples/")
    return 0


if __name__ == "__main__":
    sys.exit(main())
