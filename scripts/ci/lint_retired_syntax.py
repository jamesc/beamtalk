#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Fail when docs, doc comments or templates show retired Beamtalk syntax (BT-6178).

Scope: Beamtalk code in fenced `beamtalk` blocks of docs/**/*.md, README.md,
examples/*/AGENTS.md and crates/beamtalk-cli/templates/*, and in the `///` doc
comments of stdlib/src/*.bt (their fenced `beamtalk` blocks).

Each form in RULES is retired: it is a compile or run-time error today, and the
message names the current form. To retire another form, add one RULES entry
(and a sample to test_lint_retired_syntax.py).

Exceptions, each with a reason:
* a file that records old syntax on purpose (an ADR): a line in
  scripts/ci/retired-syntax-allowlist.txt, `<path or glob> | <reason>`. An entry that
  suppresses nothing fails, so the list only shrinks.
* a single block: put `<!-- retired-syntax: <reason> -->` among the comment lines
  directly above the opening fence (next to a `<!-- btskip: ... -->`) (in a `.bt` doc comment: `/// <!-- retired-syntax: <reason> -->`).

Usage: lint_retired_syntax.py [--count]   (--count prints hits per rule, never fails)
"""
import fnmatch
import glob
import os
import re
import subprocess
import sys
from collections import Counter, namedtuple

Rule = namedtuple("Rule", "id message check")
Hit = namedtuple("Hit", "path line rule text")

ALLOWLIST = "scripts/ci/retired-syntax-allowlist.txt"
MARKER = re.compile(r"<!--\s*retired-syntax:\s*(\S.*?)\s*-->")
FENCE = re.compile(r"^(\s*)(`{3,})\s*([A-Za-z_-]*)")


def mask(line, in_string=False):
    """Blank out double-quoted string contents and drop a `//` comment.

    A string may span lines: `in_string` says the line starts inside one, and the third
    result says whether it ends inside one. Returns (code, comment, in_string); `code`
    keeps the quotes so a string still reads as one token.
    """
    out, i, n = [], 0, len(line)
    if in_string:
        j = i
        while j < n and line[j] != '"':
            j += 2 if line[j] == "\\" else 1
        if j >= n:
            return '"' + "_" * n, "", True
        out.append('"' + "_" * j + '"')
        i = j + 1
    while i < n:
        c = line[i]
        if c == "$":  # character literal: `$"` is not a string opener
            out.append(line[i : i + 2])
            i += 2
        elif c == '"':
            j = i + 1
            while j < n and line[j] != '"':
                j += 2 if line[j] == "\\" else 1
            if j >= n:
                out.append('"' + "_" * (n - i - 1))
                return "".join(out), "", True
            out.append('"' + "_" * (j - i - 1) + '"')
            i = j + 1
        elif c == "/" and line[i : i + 2] == "//":
            return "".join(out), line[i:], False
        else:
            out.append(c)
            i += 1
    return "".join(out), "", False


_ITEM = re.compile(r"""^(?:-?\d[\w.]*|#[\w:]+|"_*"|\$.|[A-Za-z_]\w*|[#(\[{].*)$""")


def _list_no_commas(code):
    """`#(a b)`: two or more plain items (number, symbol, string, name, nested literal) with
    no `,` or cons `|` between them. A keyword, operator or unary send makes it one expression: not judged."""
    for m in re.finditer(r"#\(", code):
        depth, toks, cur, sep, closed = 1, [], "", False, False
        for c in code[m.end() :]:
            if depth == 1 and (c.isspace() or c in ",|"):
                if cur:
                    toks.append(cur)
                cur, sep = "", sep or c in ",|"
                continue
            if c in "([{":
                depth += 1
            elif c in ")]}":
                depth -= 1
                if depth == 0:
                    closed = True
                    break
            cur += c
        if closed and cur:
            toks.append(cur)
        # a lowercase name after the first item is a unary send (`#(x size)`): one expression
        unary = any(re.fullmatch(r"[a-z_]\w*", t) for t in toks[1:])
        if closed and not sep and len(toks) >= 2 and all(_ITEM.match(t) for t in toks) and not unary:
            return True
    return False


def _single_quoted(code):
    return re.search(r"(?<![\w#$'])'[^'\n]*'", code) is not None


def _comma_join(code):
    return re.search(r"\"\s+,\s*\S", code) is not None or re.search(r"\S\s+,\s+\"", code) is not None


def _bare_map_key(code):
    return re.search(r"(?:#\{|,)\s*[a-z_]\w*\s*=>", code) is not None


def _line_pat(pattern):
    rx = re.compile(pattern)
    return lambda code: rx.search(code) is not None


def _dnu_override(code):
    m = re.match(r"\s*(?:sealed\s+|class\s+)*doesNotUnderstand:[^=\n]*=>", code)
    return bool(m) and "args:" not in m.group(0)


RULES = [
    Rule("list-no-commas", "list literal needs commas: `#(1, 2, 3)`, not `#(1 2 3)`", ("code", _list_no_commas)),
    Rule("single-quote-string", "strings are double-quoted: `\"text\"`, not `'text'`", ("code", _single_quoted)),
    Rule("comma-string-join", "join strings with `++`: `\"foo\" ++ \"bar\"`, not `\"foo\" , \"bar\"`", ("code", _comma_join)),
    Rule("bare-map-key", "map keys are symbols: `#{#x => 1}`, not `#{x => 1}`", ("code", _bare_map_key)),
    Rule("print-nl", "write with `Transcript show: \"…\"`, not `printNl`", ("code", _line_pat(r"\bprintNl\b"))),
    Rule("println", "write with `Transcript show: \"…\"`, not `println:`", ("code", _line_pat(r"\bprintln:"))),
    Rule("trace", "write with `Transcript show: \"…\"`, not `trace:`", ("code", _line_pat(r"\btrace:"))),
    Rule("trace-cr", "write with `Transcript show: \"…\"`, not `traceCr:`", ("code", _line_pat(r"\btraceCr:"))),
    Rule("class-state", "a class has no state of its own (ADR 0153): drop `classState:`; keep state in an actor or a `Value`", ("code", _line_pat(r"\bclassState:"))),
    Rule("dnu-no-args", "override `doesNotUnderstand: selector args: args =>`, not `doesNotUnderstand: x =>`", ("code", _dnu_override)),
]


def object_state_hits(lines):
    """`Object subclass: X` followed by `state:` (Object has no state: use Actor or Value).

    Takes the masked code lines of one block; returns the 0-based index of each
    offending `Object subclass:` line.
    """
    hits = []
    for i, ln in enumerate(lines):
        if not re.match(r"\s*Object\s+subclass:\s*\w+", ln):
            continue
        for nxt in lines[i + 1 :]:
            if re.search(r"\bsubclass:", nxt):
                break
            if re.match(r"\s+state:\s", nxt):
                hits.append(i)
                break
    return hits


OBJECT_STATE = Rule(
    "object-state",
    "`Object` has no state: use `Actor subclass: X` (process state) or `Value subclass: X` (immutable fields)",
    None,
)


def check_block(path, first_line, block):
    """Hits for one block of source lines; `first_line` is the 1-based number of its first line."""
    hits, masked, in_str = [], [], False
    for ln in block:
        code, comment, in_str = mask(ln, in_str)
        masked.append((code, comment))
    for off, (code, comment) in enumerate(masked):
        for r in RULES:
            kind, fn = r.check
            if fn(code if kind == "code" else comment):
                hits.append(Hit(path, first_line + off, r, block[off].strip()))
    for off in object_state_hits([c for c, _ in masked]):
        hits.append(Hit(path, first_line + off, OBJECT_STATE, block[off].strip()))
    return hits


def blocks_of(lines):
    """Yield (first_line_number, block_lines) for each fenced `beamtalk` block not marked retired."""
    i, n = 0, len(lines)
    while i < n:
        m = FENCE.match(lines[i])
        if not m:
            i += 1
            continue
        fence, lang = m.group(2), m.group(3)
        k = i - 1  # a marker may sit anywhere in the run of comment/blank lines above the fence
        marked = False
        while k >= 0 and (not lines[k].strip() or re.match(r"\s*(?:///\s*)?<!--.*-->\s*$", lines[k])):
            marked = marked or MARKER.search(lines[k]) is not None
            k -= 1
        j = i + 1
        while j < n and not re.match(r"^\s*`{" + str(len(fence)) + r",}\s*$", lines[j]):
            j += 1
        if lang == "beamtalk" and not marked:
            yield i + 2, lines[i + 1 : j]
        i = j + 1


def scan_markdown(path, text):
    return [h for first, blk in blocks_of(text.split("\n")) for h in check_block(path, first, blk)]


def scan_doc_comments(path, text):
    """Hits in the `///` doc comments of a `.bt` file; reported at the real line numbers."""
    src = text.split("\n")
    stripped = [re.sub(r"^\s*///\s?", "", ln) if re.match(r"^\s*///", ln) else None for ln in src]
    hits, run = [], []
    for idx, s in enumerate(stripped + [None]):
        if s is not None:
            run.append((idx, s))
            continue
        if run:
            body = [t for _, t in run]
            for first, blk in blocks_of(body):
                for h in check_block(path, first, blk):
                    hits.append(h._replace(line=run[h.line - 1][0] + 1))
            run = []
    return hits


def targets(root):
    md = glob.glob(os.path.join(root, "docs/**/*.md"), recursive=True)
    md += [os.path.join(root, "README.md")]
    md += glob.glob(os.path.join(root, "examples/*/AGENTS.md"))
    md += [p for p in glob.glob(os.path.join(root, "crates/beamtalk-cli/templates/*")) if os.path.isfile(p)]
    bt = glob.glob(os.path.join(root, "stdlib/src/*.bt"))
    return sorted(set(md)), sorted(bt)


def load_allowlist(root):
    entries = []
    p = os.path.join(root, ALLOWLIST)
    if not os.path.exists(p):
        return entries
    for n, raw in enumerate(open(p, encoding="utf-8"), 1):
        raw = raw.strip()
        if not raw or raw.startswith("#"):
            continue
        pat, sep, reason = raw.partition("|")
        if not sep or not reason.strip():
            raise SystemExit(f"{ALLOWLIST}:{n}: expected `<path or glob> | <reason>`")
        entries.append((pat.strip(), reason.strip()))
    return entries


def collect(root):
    md, bt = targets(root)
    hits = []
    for p in md:
        try:
            text = open(p, encoding="utf-8").read()
        except UnicodeDecodeError:
            continue
        hits += scan_markdown(os.path.relpath(p, root), text)
    for p in bt:
        hits += scan_doc_comments(os.path.relpath(p, root), open(p, encoding="utf-8").read())
    return hits


def apply_allowlist(hits, entries):
    """Return (remaining hits, stale entry patterns)."""
    used, rest = set(), []
    for h in hits:
        for pat, _ in entries:
            if fnmatch.fnmatch(h.path, pat):
                used.add(pat)
                break
        else:
            rest.append(h)
    return rest, [pat for pat, _ in entries if pat not in used]


def main(argv):
    root = subprocess.check_output(["git", "rev-parse", "--show-toplevel"], text=True).strip()
    hits = collect(root)
    if "--count" in argv:
        c = Counter(h.rule.id for h in hits)
        for r in RULES + [OBJECT_STATE]:
            print(f"{c.get(r.id, 0):5d}  {r.id}")
        print(f"{sum(c.values()):5d}  total")
        return 0
    rest, stale = apply_allowlist(hits, load_allowlist(root))
    for h in sorted(rest, key=lambda h: (h.path, h.line)):
        print(f"{h.path}:{h.line}: [{h.rule.id}] {h.rule.message}\n    {h.text}")
    for pat in stale:
        print(f"{ALLOWLIST}: stale entry `{pat}` suppresses nothing; remove it")
    if rest or stale:
        print(f"\nretired Beamtalk syntax: {len(rest)} hit(s), {len(stale)} stale allowlist entr(ies)."
              f" Fix the example, or mark an intentional old-syntax block with"
              f" `<!-- retired-syntax: <reason> -->` before its fence.", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
