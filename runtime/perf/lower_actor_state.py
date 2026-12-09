#!/usr/bin/env python3
# BT-5918: hand-lowering of REAL compiler output (.core) to ADR 0156's Option 1 and
# Option 2 shapes, so a real gen_server can be timed without a compiler change.
#
# It rewrites the text of one status-quo .core module (built with
# BEAMTALK_CORE_SNAPSHOT_DIR=<dir> beamtalk build) and renames the module and class so
# the three variants can live in one VM. It only touches the `dispatch/4` clauses'
# straight-line idioms the compiler emits today (see comments per rule); anything it does
# not recognise is left alone and REPORTED, and the bench's state-agreement check
# (every variant must answer the same values and end in the same state) catches a wrong
# lowering. Variants:
#
#   ctl rename only (control: isolates the cost of the rename from the cost of the lowering)
#   o1  Option 1, inline cell on today's {Owner, Map} cell:
#         maps:get(K, StateN)            -> maps:get(K, element(2, erlang:get(Cell)))
#         let StateM = maps:put(K,V,SN)  -> erlang:put(Cell, {Owner, maps:put(K,V,Map)})
#         (`__local__*` keys: locals a StateAcc loop carries are NOT actor fields; they stay threaded)
#         store(S) / take() brackets     -> removed ('ok')
#         {reply, R, StateN} (exit)      -> {reply, R, take()}
#       A self-send keeps its `State` argument and its `{reply, R, S}` unpack (both dead);
#       the callee ignores the argument.
#   o2  Option 2, syntactic regions: the cell is the home, `StateN` a local cache.
#         method entry                   -> State = take()
#         every self-send                -> store(StateK) before it, State = take() after it
#         every other unbracketed send   -> same (a `send` is a region boundary)
#         guarded operators              -> unchanged: their slow path already stores/takes
#         exit                           -> unchanged: `store(_ExitState)` is already there
#
# Usage: lower_actor_state.py <in.core> <ctl|o1|o2> <suffix> <out.core>
import re
import sys

CELL = "'$bt_actor_state'"
SEND = "call 'beamtalk_message_dispatch':'send'("
STORE = "call 'beamtalk_actor_state':'store'"
TAKE = "call 'beamtalk_actor_state':'take'()"
STATE = r"State(?:Acc)?\d*"


def rename(src, suffix):
    m = re.match(r"module '([^']+)'", src)
    mod = m.group(1)
    src = src.replace(f"'{mod}'", f"'{mod}{suffix}'")
    # class name: the quoted CamelCase atom the module registers under.
    cls = re.search(r"'class_name'/0 = fun \(\) ->\s*'(\w+)'", src).group(1)
    src = src.replace(f"'{cls}'", f"'{cls}{suffix.upper().replace('_', '')}'")
    return src


def split_dispatch(src):
    a = src.index("'dispatch'/4 = fun")
    b = src.index("\n'method_table'/0")
    return src[:a], src[a:b], src[b:]


def lower_o1(d, report):
    cell_map = f"call 'erlang':'element'(2, call 'erlang':'get'({CELL}))"
    d, n_get = re.subn(rf"call 'maps':'get'\(('(?!__local__)[\w:]+'), {STATE}\)", rf"call 'maps':'get'(\1, {cell_map})", d)

    counter = [0]

    def put(m):
        counter[0] += 1
        i = counter[0]
        return (
            f"let {m.group(1)} = case call 'erlang':'get'({CELL}) of "
            f"<{{_PO{i}, _PM{i}}}> when 'true' -> "
            f"let _PW{i} = call 'erlang':'put'({CELL}, {{_PO{i}, call 'maps':'put'({m.group(2)}, {m.group(3)}, _PM{i})}}) in {m.group(4)} end in"
        )

    d, n_put = re.subn(
        rf"let ({STATE}) = call 'maps':'put'\(('(?!__local__)[\w:]+'), ([\w@]+), ({STATE})\) in", put, d
    )
    d, n_store = re.subn(rf"{re.escape(STORE)}\([^()]*\)", "'ok'", d)
    d, n_take = re.subn(re.escape(TAKE), "'ok'", d)
    d, n_reply = re.subn(
        rf"(?<!<)\{{'reply', ([\w@]+), ({STATE}|_ExitState@\d+)\}}",
        rf"{{'reply', \1, {TAKE}}}",
        d,
    )
    left = len(re.findall(r"call 'maps':'put'\([^)]*State", d)) + len(re.findall(rf"call 'maps':'get'\('[\w:]+', {STATE}\)", d))
    report.append(f"o1: {n_get} reads, {n_put} writes, {n_store} stores and {n_take} takes dropped, {n_reply} exits -> take(); unlowered state accesses left: {left}")
    return d


def lower_o2(d, report):
    # Method entry: `<'sel'> when 'true' ->` clauses of dispatch/4 take the cell first.
    d, n_entry = re.subn(
        r"^(        <'(?!true'|false')[^']+'> when 'true' ->\n)(\s+)",
        lambda m: m.group(1) + m.group(2) + f"let _O2Entry = {TAKE} in\n" + m.group(2),
        d,
        flags=re.M,
    )
    # entry shadow: rebind `State` to the taken cell. Core allows `let State = ...` shadowing.
    d = d.replace("let _O2Entry = " + TAKE + " in", "let State = " + TAKE + " in")
    # Self-sends (SD blocks): store the caller's current State before, take after.
    sd = re.compile(
        rf"let (_SD@\d+) = (case let _SDArgs@\d+ = .*? end) in let ({STATE}) = call 'erlang':'element'\(2, \1\) in"
    )

    def ss(m):
        # the State version in scope before the send is the one passed to safe_dispatch.
        cur = re.search(rf"safe_dispatch'\('[^']+', _SDArgs@\d+, Self, ({STATE})\)", m.group(2)).group(1)
        return f"let _O2St = {STORE}({cur}) in let {m.group(1)} = {m.group(2)} in let {m.group(3)} = {TAKE} in"

    d, n_self = sd.subn(ss, d)

    # Exit: a method with no `_ExitReply` store (the compiler only stores at the exit of a
    # method that has a bracketed call) must store its answered State, or the caller's
    # `take()` after a self-send reads a cell that is behind.
    n_exit = [0]

    def exit_store(clause):
        if "_ExitReply" in clause:
            return clause

        def w(m):
            n_exit[0] += 1
            return f"let _O2Exit = {STORE}({m.group(2)}) in {{'reply', {m.group(1)}, {m.group(2)}}}"

        return re.sub(rf"(?<!<)\{{'reply', ([\w@]+), ({STATE})\}}", w, clause)

    parts = re.split(r"(?m)^(?=        <'(?!true'|false')[^']+'> when 'true' ->\n)", d)
    d = "".join(exit_store(p) if p.startswith("        <'") else p for p in parts)
    report.append(f"o2: {n_entry} method entries take(), {n_self} self-sends bracketed, {n_exit[0]} exits store")
    return d


def main(a):
    inp, mode, suffix, out = a
    src = open(inp).read()
    src = rename(src, suffix)
    head, d, tail = split_dispatch(src)
    rep = []
    if mode == "o1":
        d = lower_o1(d, rep)
    elif mode == "o2":
        d = lower_o2(d, rep)
    else:
        rep.append("ctl: rename only")
    open(out, "w").write(head + d + tail)
    print(f"{out}: " + "; ".join(rep))


if __name__ == "__main__":
    main(sys.argv[1:])
