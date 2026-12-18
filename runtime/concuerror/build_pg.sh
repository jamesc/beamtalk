#!/bin/sh
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# BT-6418: build the scaffolding for cc_pg_tests into $1: the real beamtalk_local_pg and
# a copy of OTP's own pg (from the `erl` on PATH) with its `net_kernel:monitor_nodes`
# and `nodes()` calls dropped (Concuerror supports neither; a local scope has no peer, so nothing else changes).
set -e
OUT=$1; D=$(dirname "$0"); mkdir -p "$OUT"
KERNEL=$(erl -noshell -eval 'io:format("~s", [code:lib_dir(kernel)]), halt().')
sed -e 's/ok = net_kernel:monitor_nodes(true),/ok,/' \
    -e 's/broadcast(\[{Scope, Node} || Node <- nodes()\], {discover, self()}),/ok,/' \
    "$KERNEL/src/pg.erl" > "$OUT/pg.erl"
if grep -q 'net_kernel:monitor_nodes\|<- nodes()' "$OUT/pg.erl"; then
    echo "build_pg.sh: the monitor_nodes/nodes() calls in pg.erl changed; update the sed" >&2
    exit 1
fi
# pg is a gen_server, and gen:do_call monitors with an alias (erlang:monitor/3), which
# Concuerror does not support. Concuerror instruments the stdlib's own gen, so pg runs on
# renamed copies (cc_gen_server, cc_gen) whose call uses a plain monitor, the monitor
# reference being the reply tag.
STDLIB=$(erl -noshell -eval 'io:format("~s", [code:lib_dir(stdlib)]), halt().')
sed -i 's/\bgen_server\b/cc_gen_server/g' "$OUT/pg.erl"
# A way to read the scope's state and its table in one step (sys:get_state's system
# message is not explored).
sed -i 's/^handle_call({join_local, Group, PidOrPids}/handle_call(cc_state, _From, #state{scope = S} = State) -> {reply, {State, ets:tab2list(S)}, State};\n&/' "$OUT/pg.erl"
grep -q '^handle_call(cc_state' "$OUT/pg.erl" || { echo "build_pg.sh: handle_call({join_local, ...}) in pg.erl changed; update the sed" >&2; exit 1; }
sed -e 's/\bgen_server\b/cc_gen_server/g' "$STDLIB/src/gen_server.erl" > "$OUT/cc_gen_server.erl"
sed -e 's/-module(gen)/-module(cc_gen)/' -e 's/\bgen_server\b/cc_gen_server/g' \
    -e 's/erlang:monitor(process, Process, \[{alias,demonitor}\]),/erlang:monitor(process, Process),/' \
    -e 's/Tag = \[alias | Mref\],/Tag = Mref,/' \
    -e 's/{\[alias | Mref\], Reply}/{Mref, Reply}/' \
    "$STDLIB/src/gen.erl" > "$OUT/cc_gen.erl"
sed -i 's/\bgen:/cc_gen:/g' "$OUT/cc_gen_server.erl" "$OUT/cc_gen.erl"
if grep -q 'alias,demonitor\|\[alias | Mref\]' "$OUT/cc_gen.erl"; then
    echo "build_pg.sh: the alias monitor in gen:do_call changed; update the sed" >&2
    exit 1
fi
erlc +debug_info -I "$KERNEL/include" -I "$STDLIB/include" -o "$OUT" "$OUT/cc_gen.erl" "$OUT/cc_gen_server.erl"
erlc +debug_info -o "$OUT" "$D/cc_pg_tests.erl" "$D/../apps/beamtalk_runtime/src/beamtalk_local_pg.erl" "$OUT/pg.erl"
