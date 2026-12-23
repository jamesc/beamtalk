#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""usage: size_variants.py TODAY_DIR THIN_DIR NONE_DIR

Every .core file of TODAY_DIR with its constructor functions made thin, as ADR 0170
proposes, and with none left but the allocator. Every class with a `new/0` keeps an
allocator here, also one that cannot be built, so the gains are a lower bound.
"""
import pathlib
import re
import sys

from thin import SPAWN, replace_function, thin_actor, thin_value

today, thin, none = map(pathlib.Path, sys.argv[1:])
counts = {"spawn functions": 0, "other": 0}
for path in sorted(today.glob("*.core")):
    text = path.read_text()
    module = path.name[: -len(".core")]
    actor = "'spawn'/0" in text.split("\n", 1)[0]
    counts["spawn functions" if actor else "other"] += 1
    if actor:
        small, removed = thin_actor(text, module, module), [(n, a) for n, _ in SPAWN for a in (0, 1)] + [("new", 0), ("new", 1)]
    else:
        small, removed = thin_value(text, module, module), [("new", 0), ("new", 1)]
        small = re.sub(r"(call 'bt@[^']+':)'new'\(\)", r"\1'__allocate'()", small)
    (thin / path.name).write_text(small)
    for name, arity in removed:
        small = replace_function(small, name, arity, None)
    (none / path.name).write_text(small)
print(f"modules: {counts}")
