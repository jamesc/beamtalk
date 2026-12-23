#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""usage: drop_constructors.py TODAY_DIR AFTER_DIR

Remove the generated constructor functions from every .core file, as ADR 0170 would:
an actor loses its `new` and `spawn` functions; any other class keeps its `new/0` under
the allocator's name and loses `new/1` and `__new_unchecked/1`. A lower bound: classes
that cannot be built (their `new/0` only raises) keep an allocator here.
"""
import pathlib
import re
import sys

today, after = map(pathlib.Path, sys.argv[1:])
SPAWN = ["spawn", "spawn_monitored", "spawn_monitored_async"]
counts = {"actor": 0, "other": 0, "no constructor": 0}
dropped = {}


def drop(text, name, arity):
    head, body = text.split("\n", 1)
    if f"'{name}'/{arity}" not in head:
        return text
    head = re.sub(rf"'{name}'/{arity}(, |(?=\]))", "", head, count=1)
    body, n = re.subn(
        rf"^'{name}'/{arity} =.*?(?=^'[^'\n]+'/\d+ ?=|^end\b)", "", body, count=1, flags=re.S | re.M)
    assert n == 1, (name, arity)
    dropped[f"{name}/{arity}"] = dropped.get(f"{name}/{arity}", 0) + 1
    return head + "\n" + body


for path in sorted(today.glob("*.core")):
    text = path.read_text()
    head = text.split("\n", 1)[0]
    if "'spawn'/0" in head:
        counts["actor"] += 1
        names = [(n, a) for n in SPAWN + ["new"] for a in (0, 1)]
    elif "'new'/0" in head:
        counts["other"] += 1
        names = [("new", 1), ("__new_unchecked", 1)]
        text = re.sub(r"'new'/0", "'__allocate'/0", text)
        text = re.sub(r"(call 'bt@[^']+':)'new'\(\)", r"\1'__allocate'()", text)
    else:
        counts["no constructor"] += 1
        names = []
    for name, arity in names:
        text = drop(text, name, arity)
    (after / path.name).write_text(text)
print(f"modules: {counts}")
print("functions removed:", ", ".join(f"{k} x{v}" for k, v in sorted(dropped.items())))
