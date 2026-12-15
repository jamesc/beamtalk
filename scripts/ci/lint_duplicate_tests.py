#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Fail on a new group of tests whose normalised bodies are identical (BT-6321).

A second copy of a test adds run time and maintenance and checks nothing new.
This lists, per language, groups of two or more tests with the same body after
comments and insignificant whitespace are stripped:

* Rust:   `#[test]` functions in tracked `*.rs` files (attributes and signature
          are part of the body, so `#[should_panic(..)]` / `#[ignore]` differ).
* EUnit:  zero-arity `*_test` functions in tracked `*.erl` files.
* BUnit:  `test*` methods of `.bt` classes in tracked `*.bt` files.

A group is accepted in one of two ways:
* delete all but one copy (a true duplicate), or
* keep the copies and add `<lang> | <hash> | <copies> | <reason>` to
  scripts/ci/duplicate-tests-allowlist.txt, when the copies differ in setup (a
  different fixture, module, `setUp` or helper gives the same body another
  meaning). `<hash>` is printed by this script. An entry whose group no longer
  has two members fails, so the list only shrinks.

Files whose first lines say GENERATED are skipped: a generator owns their rows.

Copies are only looked for inside one scope (a crate, an example project, a parity
project, a package-compiler case, or "the rest"): the same class name in another
project is another class. The scope is part of the hash. An allowlist entry also
records the copy count, so a new copy of an allowlisted body fails.

Bodies shorter than MIN_BODY normalised characters are not compared: a trivial
body (`ok`, a one-line assert) is a coincidence, not a copy.

Usage: lint_duplicate_tests.py [--list] [--root DIR]
  --list   print every group (members and hash) and exit 0
"""
import hashlib
import os
import re
import subprocess
import sys
from collections import defaultdict

ALLOWLIST = "scripts/ci/duplicate-tests-allowlist.txt"
MIN_BODY = 40
GENERATED = re.compile(r"\bGENERATED\b|@generated")
LANGS = ("rust", "eunit", "bunit")


# --------------------------------------------------------------------------
# Normalisation helpers
# --------------------------------------------------------------------------

def squeeze(code, keep_newlines=False):
    """Drop whitespace around punctuation, collapse the rest to one space.

    With `keep_newlines` (Beamtalk, where a newline ends a statement) a run of
    blank space that holds a newline becomes one newline, not a space."""
    if keep_newlines:
        code = re.sub(r"[ \t]*\n\s*", "\n", code)
        code = re.sub(r"[ \t]+", " ", code)
        return re.sub(r"(?<=[^\w\n]) | (?=[^\w\n])", "", code).strip()
    code = re.sub(r"\s+", " ", code)
    return re.sub(r"(?<=\W) | (?=\W)", "", code).strip()


def normalise(pieces, keep_newlines=False):
    """`pieces` is [(kind, text)] with kind 'code' | 'str'; comments already gone."""
    out = []
    for kind, text in pieces:
        out.append(squeeze(text, keep_newlines) if kind == "code" else text)
    return "".join(out)


def scope_of(path):
    """The compilation unit a test belongs to: the same class or helper name in
    another project or crate is another thing, so copies are only looked for
    inside one scope."""
    parts = path.split("/")
    if parts[0] in ("crates", "examples") and len(parts) > 1:
        return "/".join(parts[:2])
    if len(parts) > 3 and parts[:2] == ["tests", "parity"] or parts[:1] == ["test-package-compiler"]:
        return "/".join(parts[:4])
    return ""


def digest(lang, scope, body):
    return hashlib.sha256((lang + "\n" + scope + "\n" + body).encode()).hexdigest()[:12]


# --------------------------------------------------------------------------
# Scanners: split source into (kind, text) pieces; comments are dropped
# --------------------------------------------------------------------------

def scan_rust(src):
    pieces, i, n, buf = [], 0, len(src), []

    def flush():
        if buf:
            pieces.append(("code", "".join(buf)))
            buf.clear()

    while i < n:
        c = src[i]
        if src.startswith("//", i):
            j = src.find("\n", i)
            i = n if j < 0 else j
            buf.append(" ")
        elif src.startswith("/*", i):
            depth, i = 1, i + 2
            while i < n and depth:
                if src.startswith("/*", i):
                    depth, i = depth + 1, i + 2
                elif src.startswith("*/", i):
                    depth, i = depth - 1, i + 2
                else:
                    i += 1
            buf.append(" ")
        elif c in "rb" and re.match(r"b?r#*\"", src[i:i + 12]) and not (i and (src[i - 1].isalnum() or src[i - 1] == "_")):
            m = re.match(r"b?r(#*)\"", src[i:i + 12])
            end = src.find('"' + m.group(1), i + m.end())
            end = n if end < 0 else end + 1 + len(m.group(1))
            flush()
            pieces.append(("str", src[i:end]))
            i = end
        elif c == '"':
            j = i + 1
            while j < n and src[j] != '"':
                j += 2 if src[j] == "\\" else 1
            flush()
            pieces.append(("str", src[i:j + 1]))
            i = j + 1
        elif c == "'":
            m = re.match(r"'(\\.[^']*|[^\\'])'", src[i:i + 12])
            if m:
                flush()
                pieces.append(("str", m.group(0)))
                i += m.end()
            else:  # lifetime
                buf.append(c)
                i += 1
        else:
            buf.append(c)
            i += 1
    flush()
    return pieces


def scan_erlang(src):
    pieces, i, n, buf = [], 0, len(src), []

    def flush():
        if buf:
            pieces.append(("code", "".join(buf)))
            buf.clear()

    while i < n:
        c = src[i]
        if c == "%":
            j = src.find("\n", i)
            i = n if j < 0 else j
            buf.append(" ")
        elif c in "\"'":
            j = i + 1
            while j < n and src[j] != c:
                j += 2 if src[j] == "\\" else 1
            flush()
            pieces.append(("str", src[i:j + 1]))
            i = j + 1
        elif c == "$":
            j = i + (3 if src[i + 1:i + 2] == "\\" else 2)
            flush()
            pieces.append(("str", src[i:j]))
            i = j
        else:
            buf.append(c)
            i += 1
    flush()
    return pieces


def scan_beamtalk(src):
    pieces, i, n, buf = [], 0, len(src), []

    def flush():
        if buf:
            pieces.append(("code", "".join(buf)))
            buf.clear()

    while i < n:
        c = src[i]
        if src.startswith("//", i):
            j = src.find("\n", i)
            i = n if j < 0 else j
        elif src.startswith("/*", i):
            j = src.find("*/", i + 2)
            i = n if j < 0 else j + 2
            buf.append(" ")
        elif c == '"':
            j = i + 1
            while j < n and src[j] != '"':
                j += 2 if src[j] == "\\" else 1
            flush()
            pieces.append(("str", src[i:j + 1]))
            i = j + 1
        elif c == "$" and i + 1 < n:
            flush()
            pieces.append(("str", src[i:i + 2]))
            i += 2
        else:
            buf.append(c)
            i += 1
    flush()
    return pieces


def mask(pieces):
    """One string with strings blanked (offsets preserved) for structural scans."""
    return "".join(t if k == "code" else " " * len(t) for k, t in pieces)


def slice_pieces(pieces, start, end):
    """Pieces covering [start, end) of the concatenated piece text."""
    out, pos = [], 0
    for kind, text in pieces:
        a, b = pos, pos + len(text)
        pos = b
        if b <= start or a >= end:
            continue
        out.append((kind, text[max(start, a) - a:min(end, b) - a]))
    return out


# --------------------------------------------------------------------------
# Extractors: each returns [(name, normalised_body)]
# --------------------------------------------------------------------------

RUST_FN = re.compile(
    r"((?:#\s*\[[^\]]*\]\s*)+)(?:pub(?:\([^)]*\))?\s+)?(?:async\s+)?(?:unsafe\s+)?fn\s+(\w+)\s*([^{;]*)\{"
)


def rust_tests(src):
    pieces = scan_rust(src)
    masked = mask(pieces)
    found = []
    for m in RUST_FN.finditer(masked):
        if not re.search(r"#\s*\[\s*test\s*\]", m.group(1)):
            continue
        depth, j = 1, m.end()
        while j < len(masked) and depth:
            depth += {"{": 1, "}": -1}.get(masked[j], 0)
            j += 1
        sig_start = m.start(3)
        body = normalise(slice_pieces(pieces, m.start(1), m.start(2))) + "|" + \
            normalise(slice_pieces(pieces, sig_start, j))
        found.append((m.group(2), body))
    return found


def erlang_tests(src):
    pieces = scan_erlang(src)
    masked = mask(pieces)
    found, start = [], 0
    for m in re.finditer(r"\.(?=\s|$)", masked):
        form = masked[start:m.end()]
        h = re.match(r"\s*(\w+_test)\(\)\s*->", form)
        if h and not re.search(r";\s*" + re.escape(h.group(1)) + r"\s*\(", masked[start:m.end()]):
            body = normalise(slice_pieces(pieces, start + h.end(), m.end()))
            found.append((h.group(1), body))
        start = m.end()
    return found


def bunit_tests(src):
    pieces = scan_beamtalk(src)
    text = "".join(t for _, t in pieces)
    lines = text.split("\n")
    # character offset of each line start in the concatenated (comment-stripped) text
    offs, pos = [], 0
    for ln in lines:
        offs.append(pos)
        pos += len(ln) + 1
    found, k = [], 0
    while k < len(lines):
        m = re.match(r"^(\s+)(test\w*)\s*=>(.*)$", lines[k])
        if not m:
            k += 1
            continue
        ind, name = len(m.group(1)), m.group(2)
        j = k + 1
        while j < len(lines) and (not lines[j].strip() or len(lines[j]) - len(lines[j].lstrip()) > ind):
            j += 1
        start = offs[k] + m.start(3)
        end = offs[j - 1] + len(lines[j - 1]) if j > k + 1 else offs[k] + len(lines[k])
        found.append((name, normalise(slice_pieces(pieces, start, end), keep_newlines=True)))
        k = j
    return found


EXTRACT = {"rust": ("*.rs", rust_tests), "eunit": ("*.erl", erlang_tests), "bunit": ("*.bt", bunit_tests)}


# --------------------------------------------------------------------------
# Grouping, allowlist, report
# --------------------------------------------------------------------------

def tracked(root, pattern):
    out = subprocess.run(["git", "ls-files", pattern], cwd=root, capture_output=True, text=True, check=True)
    return [p for p in out.stdout.splitlines() if p]


def find_groups(root):
    """{(lang, hash): [(path, name)]} for every group of two or more."""
    groups = {}
    for lang, (pattern, extract) in EXTRACT.items():
        by_body = defaultdict(list)  # (scope, body) -> members
        for path in tracked(root, pattern):
            try:
                with open(os.path.join(root, path), encoding="utf-8") as fh:
                    src = fh.read()
            except (OSError, UnicodeDecodeError):
                continue
            if GENERATED.search("\n".join(src.splitlines()[:12])):
                continue  # owned by a generator: dedupe there, not here
            for name, body in extract(src):
                if len(body) >= MIN_BODY:
                    by_body[(scope_of(path), body)].append((path, name))
        for (scope, body), members in by_body.items():
            if len(members) > 1:
                groups[(lang, digest(lang, scope, body))] = sorted(members)
    return groups


def read_allowlist(root):
    entries = {}
    try:
        with open(os.path.join(root, ALLOWLIST), encoding="utf-8") as fh:
            for no, raw in enumerate(fh, 1):
                line = raw.strip()
                if not line or line.startswith("#"):
                    continue
                parts = [p.strip() for p in line.split("|", 3)]
                if len(parts) != 4 or parts[0] not in LANGS or not parts[1] or not parts[2].isdigit() or not parts[3]:
                    raise SystemExit(f"{ALLOWLIST}:{no}: expected `<{'/'.join(LANGS)}> | <hash> | <copies> | <reason>`")
                key = (parts[0], parts[1])
                if key in entries:
                    raise SystemExit(f"{ALLOWLIST}:{no}: `{parts[0]} | {parts[1]}` is listed twice (first on line {entries[key][0]})")
                entries[key] = (no, int(parts[2]))
    except FileNotFoundError:
        pass
    return entries


def check(groups, allow):
    """Return problem lines for groups missing from / stale in the allowlist."""
    problems = []
    for key, members in sorted(groups.items()):
        lines = "\n".join(f"    {p}::{n}" for p, n in members)
        if key not in allow:
            problems.append(
                f"duplicate {key[0]} tests (identical bodies):\n{lines}\n"
                f"  delete all but one, or add `{key[0]} | {key[1]} | {len(members)} | <why they differ in setup>` to {ALLOWLIST}"
            )
        elif allow[key][1] != len(members):
            problems.append(
                f"{ALLOWLIST}:{allow[key][0]}: `{key[0]} | {key[1]}` is allowlisted for {allow[key][1]} copies but has {len(members)}:\n{lines}\n"
                f"  a new copy of an allowlisted body is a new group member: delete it, or raise the count with a reason"
            )
    for key, (no, _) in sorted(allow.items()):
        if key not in groups:
            problems.append(f"{ALLOWLIST}:{no}: stale entry `{key[0]} | {key[1]}`: no group of identical tests has this hash any more; remove it")
    return problems


def main(argv):
    root = os.getcwd()
    if "--root" in argv:
        root = argv[argv.index("--root") + 1]
    groups = find_groups(root)
    if "--list" in argv:
        for (lang, h), members in sorted(groups.items()):
            print(f"{lang} {h} ({len(members)} copies)")
            for p, n in members:
                print(f"    {p}::{n}")
        counts = {l: sum(1 for k in groups if k[0] == l) for l in LANGS}
        print(f"groups: {len(groups)} {counts}; tests in groups: {sum(len(m) for m in groups.values())}")
        return 0
    problems = check(groups, read_allowlist(root))
    if problems:
        print("\n".join(problems), file=sys.stderr)
        return 1
    print(f"lint-duplicate-tests: ok ({len(groups)} allowlisted groups)")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
