# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""What ADR 0170 does to one module's constructor functions, as Core Erlang text."""
import re

SPAWN = [("spawn", "plain"), ("spawn_monitored", "monitored"), ("spawn_monitored_async", "monitored_async")]


def replace_function(text, name, arity, new):
    """Put `new` (a function body, or None to remove the function) in place of name/arity."""
    head, body = text.split("\n", 1)
    if f"'{name}'/{arity}" not in head:
        return text
    if new is None:
        head = re.sub(rf"'{name}'/{arity}(, |(?=\]))", "", head, count=1)
    repl = "" if new is None else f"'{name}'/{arity} = {new}\n\n"
    body, n = re.subn(
        rf"^'{name}'/{arity} =.*?(?=^'[^'\n]+'/\d+ ?=|^end\b)", lambda _: repl, body, count=1, flags=re.S | re.M)
    assert n == 1, (name, arity)
    return head + "\n" + body


def thin_value(text, module, cls):
    # Only a checked `new/1` has the unchecked twin (BT-6058), which stays. The others
    # raise or answer their argument, and keep their bodies.
    if "'__new_unchecked'/1" not in text.split("\n", 1)[0]:
        return text
    return replace_function(
        text, "new", 1,
        f"fun (Args) -> call 'ctor_proto':'new_with'('{cls}', 'new:', apply 'new'/0 (), Args)")


def thin_actor(text, module, cls):
    for name, variant in SPAWN:
        extra = "" if variant == "plain" else f", '{variant}'"
        for arity, params, args in [(0, "", "~{}~"), (1, "Args", "Args")]:
            text = replace_function(
                text, name, arity,
                f"fun ({params}) -> call 'ctor_proto':'spawn_instance'('{cls}', '{module}', {args}{extra})")
    text = replace_function(text, "new", 0, f"fun () -> call 'ctor_proto':'no_new'('{cls}', 'new')")
    return replace_function(text, "new", 1, f"fun (_A) -> call 'ctor_proto':'no_new'('{cls}', 'new:')")
