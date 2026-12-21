# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Extract typed-parameter method signatures from stdlib/src/*.bt.

The compiler does not expose declared parameter types at run time (the
annotations are erased) and the CLI has no metadata dump, so this reads the
`.bt` sources. A method declaration starts at 2-space indent, and its
signature runs to the `=>` that ends it (it may span lines).
"""
import re
from dataclasses import dataclass, field
from pathlib import Path

HEADER = re.compile(
    r"^(?:(?:sealed|abstract|typed|internal|final|native)\s+)*"
    r"(?P<super>[A-Za-z_]\w*)(?:\([^)]*\))?\s+subclass:\s+(?P<name>\w+)"
)
UNCHECKED = re.compile(r"@unchecked\(\s*([A-Za-z_]\w*)\s*\)")
MODS = {"class", "sealed", "internal", "private", "final", "abstract", "native"}


@dataclass
class Param:
    name: str
    type: str


@dataclass
class Method:
    cls: str
    selector: str
    class_side: bool
    params: list = field(default_factory=list)
    ret: str = ""
    primitive: bool = False
    internal: bool = False
    file: str = ""
    line: int = 0
    # parameters named by a method-level `@unchecked(param)` marker (ADR 0160 decision 9)
    unchecked: frozenset = frozenset()
    # the body is exactly `self subclassResponsibility`: an abstract method (BT-6635)
    abstract: bool = False


def split_top(s, sep):
    """Split on `sep` outside (), [] and {}."""
    out, depth, cur = [], 0, ""
    for ch in s:
        if ch in "([{":
            depth += 1
        elif ch in ")]}":
            depth -= 1
        if ch == sep and depth == 0:
            out.append(cur)
            cur = ""
        else:
            cur += ch
    out.append(cur)
    return out


def parse_sig(sig):
    """sig = text before `=>` (modifiers stripped). Returns (selector, params, ret)."""
    ret = ""
    m = re.search(r"\s->\s(?!.*\s->\s)", sig)
    # the return arrow is the last top-level ` -> ` that is not inside Block(...)
    depth, idx = 0, -1
    for i, ch in enumerate(sig):
        if ch in "([{":
            depth += 1
        elif ch in ")]}":
            depth -= 1
        elif depth == 0 and sig.startswith(" -> ", i):
            idx = i
    if idx >= 0:
        ret = sig[idx + 4 :].strip()
        sig = sig[:idx]
    sig = sig.strip()
    toks = sig.split()
    if not toks:
        return None
    # keyword: `kw: name :: Type kw2: name2 :: Type2`
    if re.match(r"^[A-Za-z_]\w*:", toks[0]):
        parts = re.findall(r"([A-Za-z_]\w*:)\s+(\w+)(?:\s*::\s*(.+?))?(?=\s+[A-Za-z_]\w*:\s|$)", sig)
        if not parts:
            return None
        return "".join(p[0] for p in parts), [Param(p[1], (p[2] or "").strip()) for p in parts], ret
    # binary: `+ other :: Type`
    if not re.match(r"^[A-Za-z_]", toks[0]) or (len(toks) >= 2 and not re.match(r"^[A-Za-z_]", toks[0])):
        m = re.match(r"^(\S+)\s+(\w+)(?:\s*::\s*(.+))?$", sig)
        if m:
            return m.group(1), [Param(m.group(2), (m.group(3) or "").strip())], ret
        return None
    # unary
    if len(toks) == 1:
        return toks[0], [], ret
    return None


def parse_file(path):
    text = path.read_text().splitlines()
    cls = None
    for ln in text:
        s = ln.strip()
        if s.startswith("//") or not s:
            continue
        m = HEADER.match(s)
        if m:
            cls = m.group("name")
            break
    if not cls:
        return []
    methods = []
    i = 0
    while i < len(text):
        ln = text[i]
        # a method decl is at exactly 2-space indent, not a comment/state decl
        if re.match(r"^  \S", ln) and not ln.lstrip().startswith(("//", "state:", "field", "@", "uses:", "classState")):
            start = i
            buf = ln.strip()
            j = i
            # accumulate until `=>` seen at depth 0
            while "=>" not in re.sub(r"\[[^\]]*\]", "", buf) and j + 1 < len(text) and j - i < 8 and re.match(r"^\s{4,}\S", text[j + 1]):
                j += 1
                buf += " " + text[j].strip()
            if "=>" in buf:
                head, _, body = buf.partition("=>")
                # first `=>` outside brackets
                depth, cut = 0, -1
                for k, ch in enumerate(buf):
                    if ch in "([{":
                        depth += 1
                    elif ch in ")]}":
                        depth -= 1
                    elif depth == 0 and buf.startswith("=>", k):
                        cut = k
                        break
                if cut >= 0:
                    head, body = buf[:cut], buf[cut + 2 :]
                    words = head.split()
                    class_side, internal = False, False
                    while words and words[0] in MODS:
                        if words[0] == "class":
                            class_side = True
                        if words[0] in ("internal", "private"):
                            internal = True
                        words.pop(0)
                    head_text = " ".join(words)
                    unchecked = frozenset(UNCHECKED.findall(head_text))
                    parsed = parse_sig(UNCHECKED.sub("", head_text).strip())
                    if parsed:
                        sel, params, ret = parsed
                        body = body.strip()
                        if not body and j + 1 < len(text):
                            body = text[j + 1].strip()
                        methods.append(
                            Method(cls, sel, class_side, params, ret, body.startswith("@primitive"), internal, path.name, start + 1,
                                   unchecked, re.sub(r"^\^\s*", "", body) == "self subclassResponsibility")
                        )
            i = j
        i += 1
    return methods


def all_methods(stdlib_src):
    out = []
    for p in sorted(Path(stdlib_src).glob("*.bt")):
        out.extend(parse_file(p))
    return out


if __name__ == "__main__":
    import sys
    ms = all_methods(sys.argv[1])
    typed = [m for m in ms if any(p.type for p in m.params)]
    print(len(ms), "methods;", len(typed), "with a typed parameter;", sum(m.primitive for m in typed), "primitive")
    for m in typed[:15]:
        print(m.cls, "class" if m.class_side else "", m.selector, [(p.name, p.type) for p in m.params], m.primitive)
