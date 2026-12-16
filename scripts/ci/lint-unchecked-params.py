#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Guard (BT-6206, ADR 0160 section 9): every `@unchecked(param)` in the stdlib
carries a `///` reason line for that parameter.

The marker opts one parameter of a stdlib method out of the generated argument
type check while keeping its declared type. An opt-out nobody can explain is a
hole in the check, so the method's doc comment must say why:

    /// unchecked(other): `5 + aMoney` reaches `Money>>plusFromNumber:` (ADR 0116)
    + other :: Number -> Number @unchecked(other) => @primitive

The reason line is `/// unchecked(<param>): <reason>` in the contiguous `///`
block directly above the method, with a non-empty reason. Usage:

    scripts/ci/lint-unchecked-params.py             # check stdlib/src
    scripts/ci/lint-unchecked-params.py --self-test # prove the check fires
"""
import re
import sys
from pathlib import Path

MARKER = re.compile(r"@unchecked\(\s*([A-Za-z_][A-Za-z0-9_]*)\s*\)")
REASON = re.compile(r"^\s*///\s*unchecked\(\s*([A-Za-z_][A-Za-z0-9_]*)\s*\)\s*:\s*(\S.*)$")


def code_part(line):
    """The line without a trailing `//` comment (strings holding `//` are not
    a concern for a method head)."""
    idx = line.find("//")
    return line if idx < 0 else line[:idx]


def doc_block_above(lines, index):
    """The contiguous `///` lines above the method head that contains `index`.

    A head may continue over a few lines, so skip up to three non-doc,
    non-blank lines before the block.
    """
    i = index - 1
    skipped = 0
    while i >= 0 and not lines[i].lstrip().startswith("///"):
        if not lines[i].strip() or skipped >= 3:
            return []
        i -= 1
        skipped += 1
    block = []
    while i >= 0 and lines[i].lstrip().startswith("///"):
        block.append(lines[i])
        i -= 1
    return block


def check_text(text, name):
    problems = []
    lines = text.splitlines()
    for index, line in enumerate(lines):
        if line.lstrip().startswith("//"):
            continue
        for match in MARKER.finditer(code_part(line)):
            param = match.group(1)
            reasons = {
                m.group(1)
                for m in (REASON.match(doc) for doc in doc_block_above(lines, index))
                if m
            }
            if param not in reasons:
                problems.append(
                    f"{name}:{index + 1}: @unchecked({param}) has no "
                    f"`/// unchecked({param}): <reason>` line in the doc comment above the method"
                )
    return problems


def self_test():
    good = (
        "/// Adds.\n"
        "/// unchecked(other): reflected hook (ADR 0116)\n"
        "+ other :: Number -> Number @unchecked(other) => @primitive\n"
    )
    no_doc = "+ other :: Number -> Number @unchecked(other) => @primitive\n"
    empty_reason = (
        "/// unchecked(other):\n+ other :: Number -> Number @unchecked(other) => @primitive\n"
    )
    wrong_param = (
        "/// unchecked(x): because\n"
        "and: aBlock :: Block -> Boolean @unchecked(aBlock) =>\n  self\n"
    )
    commented = "// @unchecked(other) is described here\n"
    cases = [
        ("good", good, 0),
        ("no doc comment", no_doc, 1),
        ("empty reason", empty_reason, 1),
        ("reason names another parameter", wrong_param, 1),
        ("marker only in a comment", commented, 0),
    ]
    failed = False
    # The spellings shared with the formatter's doc reflow (see the fixture's header).
    fixture = Path(__file__).with_name("unchecked-reason-spellings.txt")
    for row in fixture.read_text(encoding="utf-8").splitlines():
        if not row or row.startswith("#"):
            continue
        verdict, text = row.split("\t", 1)
        if bool(REASON.match("/// " + text)) != (verdict == "accept"):
            print(f"self-test FAILED: fixture row disagrees with REASON: {row!r}")
            failed = True
    for label, text, expected in cases:
        got = len(check_text(text, "fixture"))
        if got != expected:
            print(f"self-test FAILED: {label}: expected {expected} problem(s), got {got}")
            failed = True
    if failed:
        return 1
    print("self-test ok")
    return 0


def main():
    if "--self-test" in sys.argv[1:]:
        return self_test()
    root = Path(__file__).resolve().parents[2]
    problems = []
    for path in sorted((root / "stdlib" / "src").rglob("*.bt")):
        problems += check_text(path.read_text(), str(path.relative_to(root)))
    if problems:
        print("❌ @unchecked parameters without a reason (ADR 0160 section 9):")
        for problem in problems:
            print(f"  {problem}")
        return 1
    print("✅ every @unchecked parameter in stdlib/src has a reason line")
    return 0


if __name__ == "__main__":
    sys.exit(main())
