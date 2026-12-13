# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Summarise a JUnit report as Markdown: slowest binaries and tests.

Used by coverage.yml's coverage-rust leg (BT-5356) and ci-platforms.yml's
platform-check legs (BT-5771), so the next trim or shard of a Rust test run is
chosen from a measurement. nextest puts `time` on each testcase, not on the
testsuite, and names each testsuite after its binary.

BT-6080 (ADR 0159 decision 4): the EUnit and BUnit CI jobs use the same report.
EUnit writes one surefire XML per module (a directory, `BEAMTALK_EUNIT_SUREFIRE_DIR`)
and `beamtalk test --junit` writes one file; both name the suite after the
module or class, so "binary" reads as "module" or "class" there (`--unit`).
With `--test-budget` / `--binary-budget` a row over its budget is marked. A
budget is reported, never enforced: this script exits 0 either way.

Usage: nextest_slowest.py JUNIT_XML_OR_DIR TITLE [--also PATH ...] [--unit NAME]
           [--binaries N] [--tests N] [--test-budget S] [--binary-budget S]
"""

import argparse
import glob
import os
import sys
import xml.etree.ElementTree as ET


# surefire suite names that wrap many modules (an app, a test directory)
GROUPED_SUITE_PREFIXES = ('file "', 'directory "')


def xml_files(path):
    """The report files at PATH: the file itself, or every `*.xml` in a directory."""
    if os.path.isdir(path):
        return sorted(glob.glob(os.path.join(os.fspath(path), "*.xml")))
    return [path]


def rows(paths):
    """(binaries, tests): binaries as (summed time, name, count), tests as (time, binary, name).

    PATHS is a list of report files or directories of them.
    """
    binaries, tests = [], []
    if isinstance(paths, (str, os.PathLike)):
        paths = [paths]
    roots = []
    for path in paths:
        for f in xml_files(path):
            try:
                roots.append(ET.parse(f).getroot())
            except (ET.ParseError, OSError) as e:
                # A report cut short (a crashed run) must not fail the job: a
                # budget is reported, never enforced.
                print(f"warning: skipping unreadable report {f}: {e}", file=sys.stderr)
    suites = [suite for root in roots for suite in root.iter("testsuite")]
    for suite in suites:
        name = suite.get("name", "")
        cases = list(suite.iter("testcase"))
        if name.startswith(GROUPED_SUITE_PREFIXES):
            # rebar3 reports an app or a directory as one suite; the module is
            # the unit with a budget, so group its cases by their module.
            by_module = {}
            for case in cases:
                module = case.get("name", "").split(":", 1)[0]
                by_module.setdefault(f"module '{module}'", []).append(case)
            groups = list(by_module.items())
            suite_time = 0.0
        else:
            groups = [(name, cases)]
            # A surefire suite's own `time` also holds its fixtures; nextest has none.
            suite_time = float(suite.get("time", 0) or 0)
        for group, group_cases in groups:
            total = 0.0
            for case in group_cases:
                t = float(case.get("time", 0) or 0)
                total += t
                tests.append((t, group, case.get("name", "")))
            binaries.append((max(total, suite_time), group, len(group_cases)))
    binaries.sort(reverse=True)
    tests.sort(reverse=True)
    return binaries, tests


def over(t, budget):
    """The budget column's cell: a marker when T is past BUDGET (seconds), else empty."""
    return f"over {budget:g} s" if budget is not None and t > budget else ""


def render(
    paths,
    title,
    n_binaries,
    n_tests,
    unit="binary",
    test_budget=None,
    binary_budget=None,
):
    binaries, tests = rows(paths)
    unit_title = unit.capitalize()
    basis = (
        "summed test time, not wall-clock"
        if unit == "binary"
        else "suite time where the report has one, else summed test time"
    )
    units = {"binary": "binaries", "class": "classes"}.get(unit, f"{unit}s")
    out = [f"### {title}", ""]
    if n_binaries:
        time_col = "Summed time (s)" if unit == "binary" else "Time (s)"
        head = f"| {unit_title} | Tests | {time_col} |"
        rule = "|---|---|---|"
        if binary_budget is not None:
            head, rule = head + " Budget |", rule + "---|"
        out += [f"Slowest test {units} ({basis}):", "", head, rule]
        for t, name, count in binaries[:n_binaries]:
            row = f"| {name} | {count} | {t:.0f} |"
            if binary_budget is not None:
                row += f" {over(t, binary_budget)} |"
            out.append(row)
        out.append("")
    if n_tests:
        head = f"| {unit_title} | Test | Time (s) |"
        rule = "|---|---|---|"
        if test_budget is not None:
            head, rule = head + " Budget |", rule + "---|"
        out += ["Slowest tests:", "", head, rule]
        for t, binary, name in tests[:n_tests]:
            row = f"| {binary} | `{name}` | {t:.1f} |"
            if test_budget is not None:
                row += f" {over(t, test_budget)} |"
            out.append(row)
        out.append("")
    if test_budget is not None or binary_budget is not None:
        parts = []
        if test_budget is not None:
            n = sum(1 for t, _, _ in tests if over(t, test_budget))
            parts.append(f"{n} of {len(tests)} tests")
        if binary_budget is not None:
            n = sum(1 for t, _, _ in binaries if over(t, binary_budget))
            parts.append(f"{n} of {len(binaries)} {units}")
        out += [
            f"Over budget: {', '.join(parts)}. "
            "A budget is reported, not enforced; only a timeout fails the run.",
            "",
        ]
    return "\n".join(out)


def main(argv):
    p = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    p.add_argument("junit", help="a JUnit XML file, or a directory of them")
    p.add_argument("title")
    p.add_argument("--also", action="append", default=[], help="another file or directory")
    p.add_argument("--unit", default="binary", help="what a testsuite is: binary, module, class")
    p.add_argument("--test-budget", type=float, default=None, help="seconds per test")
    p.add_argument("--binary-budget", type=float, default=None, help="seconds per suite")
    p.add_argument("--binaries", type=int, default=15)
    p.add_argument("--tests", type=int, default=0)
    a = p.parse_args(argv)
    print(
        render(
            [a.junit, *a.also],
            a.title,
            a.binaries,
            a.tests,
            a.unit,
            a.test_budget,
            a.binary_budget,
        )
    )
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
