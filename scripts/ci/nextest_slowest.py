# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Summarise a nextest JUnit report as Markdown: slowest binaries and tests.

Used by coverage.yml's coverage-rust leg (BT-5356) and ci-platforms.yml's
platform-check legs (BT-5771), so the next trim or shard of a Rust test run is
chosen from a measurement. nextest puts `time` on each testcase, not on the
testsuite, and names each testsuite after its binary.

Usage: nextest_slowest.py JUNIT_XML TITLE [--binaries N] [--tests N]
"""

import argparse
import sys
import xml.etree.ElementTree as ET


def rows(path):
    """(binaries, tests): binaries as (summed time, name, count), tests as (time, binary, name)."""
    binaries, tests = [], []
    for suite in ET.parse(path).getroot().iter("testsuite"):
        name = suite.get("name", "")
        cases = list(suite.iter("testcase"))
        total = 0.0
        for case in cases:
            t = float(case.get("time", 0) or 0)
            total += t
            tests.append((t, name, case.get("name", "")))
        binaries.append((total or float(suite.get("time", 0) or 0), name, len(cases)))
    binaries.sort(reverse=True)
    tests.sort(reverse=True)
    return binaries, tests


def render(path, title, n_binaries, n_tests):
    binaries, tests = rows(path)
    out = [f"### {title}", ""]
    if n_binaries:
        out += [
            "Slowest test binaries (summed test time, not wall-clock):",
            "",
            "| Binary | Tests | Summed time (s) |",
            "|---|---|---|",
        ]
        out += [f"| {name} | {count} | {t:.0f} |" for t, name, count in binaries[:n_binaries]]
        out.append("")
    if n_tests:
        out += ["Slowest tests:", "", "| Binary | Test | Time (s) |", "|---|---|---|"]
        out += [f"| {binary} | `{name}` | {t:.1f} |" for t, binary, name in tests[:n_tests]]
        out.append("")
    return "\n".join(out)


def main(argv):
    p = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    p.add_argument("junit")
    p.add_argument("title")
    p.add_argument("--binaries", type=int, default=15)
    p.add_argument("--tests", type=int, default=0)
    a = p.parse_args(argv)
    print(render(a.junit, a.title, a.binaries, a.tests))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
