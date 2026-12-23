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

from thin import thin_actor, thin_value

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
    ("class_protoNewWithLiteral:", new,
     f"call 'ctor_proto':'new_with'('CbPoint', 'new:', call {POINT}:'new'(), ~{{'x' => 1, 'y' => 2}}~)"),
    ("class_protoSpawnThin:", spawn, f"call {COUNTER}:'spawn_thin'()"),
    ("class_protoSpawnByModule:", spawn, f"call 'ctor_proto':'spawn_instance'('CbCounter', {COUNTER}, ~{{}}~)"),
    ("class_protoSpawnByClass:", spawn, "call 'ctor_proto':'spawn_instance'('CbCounter', ~{}~)"),
]:
    bench = in_function(bench, fun, lambda body: sub(body, old, repl))
write("cb_bench", bench)

# `spawn_thin/0` is the body the ADR gives `spawn/0`.
counter = sub(read("cb_counter"), f"module {COUNTER} [", f"module {COUNTER} ['spawn_thin'/0, ")
write("cb_counter", sub(
    counter, "\n'spawn'/0 =",
    f"\n'spawn_thin'/0 = fun () -> call 'ctor_proto':'spawn_instance'('CbCounter', {COUNTER}, ~{{}}~)\n\n'spawn'/0 ="))

# `@intrinsic basicNew` compiles to a direct call, not to an FFI trampoline.
base = read("cb_proto_base")
base, n = re.subn(
    r"call 'beamtalk_erlang_proxy':'direct_call'\('ctor_proto', '(\w+)', \[([^\]]*)\], 'stock'\)",
    r"call 'ctor_proto':'\1'(\2)", base)
assert n == 2, n
write("cb_proto_base", base)

# The modules as the compiler would emit them after the change (`after/`), for
# compat.sh: thin `new/1` and `spawn` functions. `new/0` stays.
after = out.parent / "after"
after.mkdir(exist_ok=True)
for name, cls in [("cb_point", "CbPoint"), ("cb_point3", "CbPoint3")]:
    (after / f"{PRE}{name}.core").write_text(thin_value(read(name), f"{PRE}{name}", cls))
(after / f"{PRE}cb_counter.core").write_text(thin_actor(read("cb_counter"), f"{PRE}cb_counter", "CbCounter"))
