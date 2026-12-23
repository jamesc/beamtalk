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
    head, body = text.split("\n", 1)
    new0 = re.search(r"^'new'/0 =(.*?)(?=^'[^'\n]+'/\d+ ?=|^end\b)", body, re.S | re.M).group(1).strip()
    text = head.replace("[", "['__allocate'/0, ", 1) + "\n" + body
    text = replace_function(text, "new", 0, "fun () -> apply '__allocate'/0 ()")
    text = replace_function(
        text, "new", 1,
        f"fun (Args) -> call 'ctor_proto':'new_with'('{cls}', 'new:', apply '__allocate'/0 (), Args)")
    text = replace_function(text, "__new_unchecked", 1, None)
    return re.sub(r"^'new'/0 =", lambda _: f"'__allocate'/0 = {new0}\n\n'new'/0 =", text, count=1, flags=re.M)


def thin_actor(text, module, cls):
    for name, variant in SPAWN:
        extra = "" if variant == "plain" else f", '{variant}'"
        for arity, params, args in [(0, "", "~{}~"), (1, "Args", "Args")]:
            text = replace_function(
                text, name, arity,
                f"fun ({params}) -> call 'ctor_proto':'spawn_instance'('{cls}', '{module}', {args}{extra})")
    text = replace_function(text, "new", 0, f"fun () -> call 'ctor_proto':'no_new'('{cls}', 'new')")
    return replace_function(text, "new", 1, f"fun (_A) -> call 'ctor_proto':'no_new'('{cls}', 'new:')")
