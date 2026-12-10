#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""BT-3695: turn profile.escript eprof/cprof dumps into the ranked tables in the report.

  summarize.py eprof <eprof file> [top_n]
  summarize.py cprof <cprof file> [top_n]

eprof columns are own time per {M,F,A} summed over every traced process. Categories (by
module and, for class dispatch, function) decide the shares; the table is the single place
that says what each category contains, so the report and the numbers cannot drift apart.
"""
import re
import sys

# The class-side self-send guard and fall-back walk (BT-3666 / BT-3690): the machinery whose
# remaining ~1.8x microbenchmark cost the issue asks about.
SCOPE_FUNS = {
    ("beamtalk_class_dispatch", "class_self_direct_ok"),
    ("beamtalk_class_dispatch", "class_self_send"),
    ("beamtalk_class_dispatch", "class_self_dispatch_local"),
    ("beamtalk_class_dispatch", "shadow_free"),
    ("beamtalk_class_dispatch", "direct_call_ok"),
    ("beamtalk_class_dispatch", "class_side_dispatch_found"),
    ("beamtalk_class_dispatch", "find_class_side_method_from_class"),
}
SCOPE_MODS = {"beamtalk_class_dispatch_self", "beamtalk_class_shadow_flags"}

ACTOR_MODS = {"beamtalk_actor", "beamtalk_actor_state", "beamtalk_actor_send", "beamtalk_actor_ctx",
              "beamtalk_actor_start", "beamtalk_actor_registry", "gen_server", "gen", "proc_lib",
              "beamtalk_future", "beamtalk_trace_store", "beamtalk_refactor_support"}
DISPATCH_MODS = {"beamtalk_message_dispatch", "beamtalk_dispatch", "beamtalk_method_resolver",
                 "beamtalk_primitive", "beamtalk_object_ops", "beamtalk_collection_selectors"}
ERROR_MODS = {"beamtalk_error", "beamtalk_exception_handler", "beamtalk_guard_return"}
VM_MODS = {"erlang", "maps", "lists", "ets", "persistent_term", "atomics", "counters", "binary",
           "string", "unicode", "proplists", "sets", "gb_trees", "queue", "array", "re", "timer",
           "os", "code", "application", "supervisor"}


def split_mfa(name):
    m = re.match(r"^'?([^:']+)'?:(.+)/(\d+)$", name.strip())
    if m:
        return m.group(1), m.group(2).strip("'"), m.group(3)
    m = re.match(r"^\{?([^,]+),([^,]+),(\d+)\}?$", name.strip())
    if m:
        return m.group(1), m.group(2), m.group(3)
    return name, "?", "0"


def category(mod, fun):
    if (mod, fun) in SCOPE_FUNS or mod in SCOPE_MODS:
        return "class-side self-send scope"
    if mod.startswith("bt@stdlib@"):
        return "generated stdlib code"
    if mod.startswith("bt@"):
        return "generated program code"
    if mod in ACTOR_MODS:
        return "actor / gen_server machinery"
    if mod in DISPATCH_MODS:
        return "message dispatch + primitives"
    if mod in ERROR_MODS:
        return "errors / exceptions"
    if mod.startswith("beamtalk_class") or mod.startswith("beamtalk_object_class"):
        return "class dispatch (other)"
    if mod in VM_MODS:
        return "VM / OTP libraries"
    return "other runtime"


def parse_eprof(path):
    rows = []
    rx = re.compile(r"^(\S.*?)\s+(\d+)\s+([\d.]+)\s+(\d+)\s+\[\s*([\d.]+)\]\s*$")
    for line in open(path, errors="replace"):
        m = rx.match(line.rstrip("\n"))
        if m and not line.startswith("Total"):
            rows.append((m.group(1), int(m.group(2)), int(m.group(4))))
    return rows


def parse_cprof(path):
    rows = []
    for line in open(path):
        m = re.match(r"^(\d+) \{(.+),(.+),(\d+)\}$", line.strip())
        if m:
            rows.append((f"{m.group(2)}:{m.group(3)}/{m.group(4)}", int(m.group(1)), 0))
    return rows


def shares(rows, key):
    tot = sum(r[key] for r in rows) or 1
    cat = {}
    for name, calls, us in rows:
        mod, fun, _ = split_mfa(name)
        c = category(mod, fun)
        cat[c] = cat.get(c, 0) + (calls if key == 1 else us)
    return tot, sorted(cat.items(), key=lambda kv: -kv[1])


def main():
    kind, path = sys.argv[1], sys.argv[2]
    top = int(sys.argv[3]) if len(sys.argv) > 3 else 12
    rows = parse_eprof(path) if kind == "eprof" else parse_cprof(path)
    key = 2 if kind == "eprof" else 1
    unit = "own µs" if kind == "eprof" else "calls"
    tot, cats = shares(rows, key)
    print(f"total {unit}: {tot}")
    print("\n| category | share |\n|---|---|")
    for c, v in cats:
        print(f"| {c} | {100 * v / tot:.1f}% |")
    print(f"\n| rank | function | {unit} | share | calls |\n|---|---|---|---|---|")
    for i, (name, calls, us) in enumerate(sorted(rows, key=lambda r: -r[key])[:top], 1):
        v = us if kind == "eprof" else calls
        print(f"| {i} | `{name}` | {v} | {100 * v / tot:.1f}% | {calls} |")


if __name__ == "__main__":
    main()
