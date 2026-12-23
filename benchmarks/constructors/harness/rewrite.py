#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Rewrite the fixture's Core Erlang into the code ADR 0170 proposes.

usage: rewrite.py SRC_EBIN OUT_DIR

Every substitution must apply; a compiler change that moves the text fails here
instead of measuring today's code twice.
"""
import pathlib
import re
import sys

src, out = map(pathlib.Path, sys.argv[1:])
out.mkdir(parents=True, exist_ok=True)
PRE = "bt@constructors@"
POINT, COUNTER = f"'{PRE}cb_point'", f"'{PRE}cb_counter'"


def read(name):
    return (src / f"{PRE}{name}.core").read_text()


def write(name, text):
    (out / f"{PRE}{name}.core").write_text(text)


def sub(text, old, new, count=1):
    assert text.count(old) >= 1, f"not found: {old}"
    assert count is None or text.count(old) == count, f"{text.count(old)} x {old}"
    return text.replace(old, new)


def in_function(text, fun, edit):
    start = text.index(f"\n'{fun}'/") + 1
    end = text.find("\n\n", start)
    return text[:start] + edit(text[start:end]) + text[end:]


# The call sites.
bench = read("cb_bench")
new, spawn = f"call {POINT}:'new'()", f"call {COUNTER}:'spawn'()"
for fun, old, repl in [
    ("class_protoNewLiteral:", new, f"call {POINT}:'__allocate'()"),
    ("class_protoNewWithLiteral:", new,
     f"call 'ctor_proto':'new_with'('CbPoint', 'new:', call {POINT}:'__allocate'(), ~{{'x' => 1, 'y' => 2}}~)"),
    ("class_protoSpawnByModule:", spawn, f"call 'ctor_proto':'spawn_instance'('CbCounter', {COUNTER}, ~{{}}~)"),
    ("class_protoSpawnByClass:", spawn, "call 'ctor_proto':'spawn_instance'('CbCounter', ~{}~)"),
]:
    # The site's guard names the function it calls, so a module without an allocator
    # (compiled before the change) never satisfies it.
    bench = in_function(bench, fun, lambda body: sub(body, old, repl).replace(
        f"{{{POINT}, 'new', 'CbPoint class'}}", f"{{{POINT}, '__allocate', 'CbPoint class'}}"))
write("cb_bench", bench)

# A module with both names, so that today's and the proposed call sites run on one build.
point = sub(read("cb_point"), f"module {POINT} [", f"module {POINT} ['__allocate'/0, ")
alloc = re.search(r"^'new'/0 = (.*?)\n\n", point, re.S | re.M).group(1)
write("cb_point", sub(point, "\n'new'/0 =", f"\n'__allocate'/0 = {alloc}\n\n'new'/0 ="))

# `@intrinsic basicNew` compiles to a direct call, not to an FFI trampoline.
base = read("cb_proto_base")
base, n = re.subn(
    r"call 'beamtalk_erlang_proxy':'direct_call'\('ctor_proto', '(\w+)', \[([^\]]*)\], 'stock'\)",
    r"call 'ctor_proto':'\1'(\2)", base)
assert n == 2, n
write("cb_proto_base", base)

# The modules as the compiler would emit them after the change (`after/`), for
# compat.sh: no generated `new`, `new:` or `spawn` function, and a constructor called
# from Erlang goes through the `'$handle_undefined_function'/2` every module has today.
after = out.parent / "after"
after.mkdir(exist_ok=True)


def drop(text, name, arity):
    text = re.sub(rf"'{name}'/{arity}(, |(?=\]))", "", text, count=1)
    text, n = re.subn(rf"^'{name}'/{arity} = .*?(?=^'[^'\n]+'/\d+ =|^end\b)", "", text, count=1, flags=re.S | re.M)
    assert n == 1, f"{name}/{arity}"
    return text


for name in ["cb_point", "cb_point3"]:
    module = f"'{PRE}{name}'"
    text = sub(read(name), "'new'/0 = fun", "'__allocate'/0 = fun")
    text = sub(text, f"module {module} ['new'/0, ", f"module {module} ['__allocate'/0, ")
    # A subclass builds on its parent's defaults.
    text = text.replace(f"call {POINT}:'new'()", f"call {POINT}:'__allocate'()")
    for fun, arity in [("new", 1), ("__new_unchecked", 1)]:
        text = drop(text, fun, arity)
    (after / f"{PRE}{name}.core").write_text(text)

text = read("cb_counter")
for name in ["spawn", "spawn_monitored", "spawn_monitored_async", "new"]:
    for arity in (0, 1):
        text = drop(text, name, arity)
(after / f"{PRE}cb_counter.core").write_text(text)
