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

from thin import thin_actor

src, out = map(pathlib.Path, sys.argv[1:])
out.mkdir(parents=True, exist_ok=True)
PRE = "bt@constructors@"
COUNTER = f"'{PRE}cb_counter'"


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


# The call sites. The module of a spawn is looked up at the send (#7232), except where the
# class alone is passed.
def respawn(text, old, new):
    text, count = re.subn(old, new, text)
    assert count == 1, f"{count} x {old}"
    return text


bench = read("cb_bench")
spawn = r"call (_SpawnMod@\d+):'spawn'\(\)"
for fun, old, repl in [
    ("class_protoSpawnThin:", spawn, r"call \1:'spawn_thin'()"),
    ("class_protoSpawnByModule:", spawn, r"call 'ctor_proto':'spawn_instance'('CbCounter', \1, ~{}~)"),
    ("class_protoSpawnByClass:", r"let (_SpawnMod@\d+) = case .*? end in call \1:'spawn'\(\)",
     "call 'ctor_proto':'spawn_instance'('CbCounter', ~{}~)"),
]:
    bench = in_function(bench, fun, lambda body: respawn(body, old, repl))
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

# The actor as the compiler would emit it with thin `spawn` functions (`after/`), for compat.sh.
after = out.parent / "after"
after.mkdir(exist_ok=True)
(after / f"{PRE}cb_counter.core").write_text(thin_actor(read("cb_counter"), f"{PRE}cb_counter", "CbCounter"))
