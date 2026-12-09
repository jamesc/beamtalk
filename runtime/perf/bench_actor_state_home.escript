#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%% Relative to this script (epp resolves it from the script's directory).
-include("../apps/beamtalk_runtime/include/beamtalk_sentinel_tags.hrl").

%% BT-5918: what does one home for actor state cost per field access?
%%
%% Compares, in one VM, interleaved, on field-heavy loops:
%%   sq      status quo: `State` is threaded as a map through the method; the cell is
%%           stored and taken only around calls that may run user code (SyncedCall).
%%   o1_api  option 1 (cell only), every access through the runtime's own
%%           `beamtalk_actor_state:get/2` / `put/3`: the path closures use today, with
%%           its `at_home` pid and owner check.
%%   o1_tag  option 1, inline: `erlang:get(Cell)` on today's owner-tagged `{Owner, Map}`
%%           cell; a write re-tags the map. No home check.
%%   o1_bare option 1, inline, the cell holds the bare map. The floor for any
%%           process-dictionary cell.
%%   o2      option 2 (cell home, `State` a local cache): take() at region entry, thread
%%           locally, store() before a call that may run user code and at region exit,
%%           take() after the call.
%%
%% The modules are HAND-WRITTEN Erlang generated from the tables below, in the shape
%% the generated Core Erlang has (precedent: `bench_adr0137_gates.escript`). The status
%% quo shape was read off `beamtalk build` output of `runtime/perf/self_send_bench`
%% (`SsbUntypedCounterActor loop:`: a `StateAcc` loop, one `maps:get` per read, one
%% `maps:put` per write, an `is_number` guard before each arithmetic operator).
%% `counter` is a SIMPLIFIED model of that loop: the compiled loop also allocates a
%% condition closure per iteration and unpacks a `{Bool, StateAcc}` tuple with two
%% `element/2`, which this script's loop does not. Every variant keeps the same guard and arithmetic, so only state access
%% differs. The "user code" call is `bench_ucode:send/3` (an external call to
%% `erlang:max/2`), much cheaper than `beamtalk_message_dispatch:send/3`, so the
%% relative cost of a bracket measured here is an UPPER bound.
%%
%% Every variant must end in the same state or the run aborts.
%%
%% Usage (the runtime ebin is needed for `o1_api` and for store/take):
%%   ERL_FLAGS="+S 1" escript runtime/perf/bench_actor_state_home.escript \
%%       /usr/local/lib/beamtalk/lib/beamtalk_runtime/ebin 31 100000
%%   args: <runtime ebin dir> <batches> <iterations per timed call> [min heap words]
%% Each timed call runs in a fresh process and the GCs column is the median number of
%% garbage collections inside it. The default heap (0) is what an actor process starts
%% with. A call of 100,000 iterations allocates a few million words, so only a heap
%% of about 16,000,000 words (-> 0 GCs) takes garbage collection out of the
%% measurement; 1,000,000 words still collects 1 to 8 times per call. Check the GCs column.
%% `escript ... <ebin> prims` times the isolated pdict primitives instead. The threaded loops are GC-sensitive (see the
%% BT-5918 ADR, "Measurement caveats"), so report both.
-define(VARIANTS, [sq, o1_api, o1_tag, o1_bare, o2]).

main([Ebin, "prims"]) ->
    true = code:add_patha(Ebin),
    prims();
main([Ebin, BatchesS, RepsS]) ->
    main([Ebin, BatchesS, RepsS, "0"]);
main([Ebin, BatchesS, RepsS, HeapS]) ->
    true = code:add_patha(Ebin),
    put(heap, list_to_integer(HeapS)),
    Batches = list_to_integer(BatchesS),
    Reps = list_to_integer(RepsS),
    Dir = filename:join(os:getenv("TMPDIR", "/tmp"), "bench_actor_state_home"),
    ok = filelib:ensure_dir(filename:join(Dir, "x")),
    ok = load_ucode(Dir),
    [ok = load_module(Dir, W, V) || W <- workloads(), V <- ?VARIANTS],
    io:format("OTP ~s, schedulers_online ~p, batches ~p, iterations per call ~p~n", [
        erlang:system_info(otp_release), erlang:system_info(schedulers_online), Batches, Reps
    ]),
    io:format("~-13s ~-8s ~8s ~8s ~8s ~8s ~8s ~8s ~8s ~6s~n", [
        workload, variant, "med ns", "min", "max", "p25", "p75", "vs sq", "+ns/it", "GCs"
    ]),
    [report(W, Reps, Batches) || W <- workloads()],
    semantics().

workloads() -> [counter, wide_rw, wide_live, wide_big_map, read_only, ucall, self_send].

%%% Workload tables. A statement is one of
%%%   {get, Var, Field}          Var = self.Field
%%%   {put, Field, Expr}         self.Field := Expr        (Expr over local variables)
%%%   {assert, Expr}             true = Expr               (keeps a read live)
%%%   {ucall, Var, AExpr, BExpr} Var = a send that may run user code
%%%   {self, Method}             a self-send to a compiled method of this actor
%%% `add/2` is the guarded `+` (bare BIF for numbers, else a send), as generated.

body(counter) ->
    %% `[self.count < n] whileTrue: [self.count := self.count + 1]`
    [{get, "X", count}, {assert, "X < N"}, {get, "C", count}, {put, count, "add(C, 1)"}];
body(wide_live) ->
    %% Ten reads and three LIVE writes: each written field is read back and its value
    %% changes every iteration, so every `maps:put` allocates (as the body of
    %% `ssb_field_probe_actor.bt` does). `wide_rw` below writes the same value every
    %% iteration, which allocates nothing: keep it only as the no-allocation bound.
    [{get, "A", f1}, {get, "B", f2}, {get, "C", f3}, {get, "D", f4}, {get, "E", f5},
     {get, "F", f6}, {get, "G", f7}, {get, "H", f8}, {get, "J", f1}, {get, "K", f2},
     {put, f6, "add(F, add(A, B))"}, {put, f7, "add(G, add(C, D))"},
     {put, f8, "add(H, add(E, add(J, K)))"}];
body(W) when W =:= wide_rw; W =:= wide_big_map ->
    %% ADR 0137 gate 1 shape: ten reads and three writes, intrinsics only. The writes
    %% store an unchanged value each iteration (no allocation); see `wide_live`.
    [{get, "A", f1}, {get, "B", f2}, {get, "C", f3}, {get, "D", f4}, {get, "E", f5},
     {get, "F", f1}, {get, "G", f2}, {get, "H", f3}, {get, "J", f4}, {get, "K", f5},
     {put, f6, "add(A, B)"}, {put, f7, "add(C, D)"},
     {put, f8, "add(add(E, F), add(add(G, H), add(J, K)))"}];
body(read_only) ->
    [{get, "A", f1}, {get, "B", f2}, {get, "C", f3}, {get, "D", f4}, {get, "E", f5},
     {get, "F", f6}, {get, "G", f7}, {get, "H", f8}, {get, "J", f1}, {get, "K", f2},
     {put, f6, "add(add(A, B), add(add(C, D), add(add(E, F), add(add(G, H), add(J, K)))))"}];
body(ucall) ->
    %% Two reads, two writes and one send that may run user code, per iteration.
    [{get, "A", f1}, {get, "B", f2}, {ucall, "R", "A", "B"}, {put, f6, "add(R, 1)"},
     {get, "C", f6}, {put, f7, "add(C, 1)"}];
body(self_send) ->
    %% A self-send to a compiled method that bumps a field, then a read and a write.
    [{self, bump}, {get, "A", f1}, {put, f6, "add(A, 1)"}].

bump_body() -> [{get, "A", f1}, {put, f1, "add(A, 1)"}].

initial_state(wide_big_map) ->
    maps:merge(initial_state(wide_rw), maps:from_list([{list_to_atom("g" ++ integer_to_list(I)), I} || I <- lists:seq(1, 40)]));
initial_state(_) ->
    #{?BT_CLASS_MOD_KEY => bench, count => 0, f1 => 1, f2 => 2, f3 => 3, f4 => 4, f5 => 5, f6 => 0, f7 => 0, f8 => 0}.

%%% Source generation ----------------------------------------------------------

modname(W, V) -> list_to_atom("bench_ash_" ++ atom_to_list(W) ++ "_" ++ atom_to_list(V)).

load_ucode(Dir) ->
    Src = "-module(bench_ucode).\n-export([send/3]).\nsend(R, _Sel, [A]) -> erlang:max(R, A).\n",
    compile_load(Dir, bench_ucode, Src).

load_module(Dir, W, V) -> compile_load(Dir, modname(W, V), module_source(modname(W, V), W, V)).

compile_load(Dir, Mod, Src) ->
    File = filename:join(Dir, atom_to_list(Mod) ++ ".erl"),
    ok = file:write_file(File, Src),
    case compile:file(File, [binary, return_errors, {outdir, Dir}]) of
        {ok, Mod, Bin} ->
            {module, Mod} = code:load_binary(Mod, File, Bin),
            ok;
        Err ->
            io:format("compile failed ~p~n~s~n", [Err, Src]),
            halt(2)
    end.

module_source(Mod, W, V) ->
    Body = body(W),
    HasCall = lists:any(fun(S) -> lists:member(element(1, S), [ucall, self]) end, Body),
    HasSelf = lists:any(fun(S) -> element(1, S) =:= self end, Body),
    iolist_to_binary([
        io_lib:format(
            "-module(~s).~n-export([run/3]).~n-compile(nowarn_unused_vars).~n"
            "add(A, B) -> case is_number(A) andalso is_number(B) of true -> A + B; false -> bench_ucode:send(A, '+', [B]) end.~n",
            [Mod]
        ),
        run_source(V, Body, HasCall),
        case HasSelf of true -> bump_source(V); false -> "" end
    ]).

%% Statement emitter. Returns {Code, NextVersion}; `Ver` is the version of the
%% threaded `State` map (`S<Ver>`), unused by the o1 variants.
emit(V, Stmts, Ver0) ->
    {Codes, Ver} = lists:mapfoldl(fun(S, Ver) -> emit1(V, S, Ver) end, Ver0, Stmts),
    {Codes, Ver}.

sv(Ver) -> "S" ++ integer_to_list(Ver).

emit1(V, {get, Var, F}, Ver) -> {[Var, " = ", get_code(V, F, Ver), ",\n"], Ver};
emit1(_, {assert, E}, Ver) -> {["true = ", E, ",\n"], Ver};
emit1(V, {put, F, E}, Ver) when V =:= sq; V =:= o2 ->
    {[sv(Ver + 1), " = maps:put(", atom_to_list(F), ", ", E, ", ", sv(Ver), "),\n"], Ver + 1};
emit1(o1_api, {put, F, E}, Ver) ->
    {["ok = beamtalk_actor_state:put(Self, ", atom_to_list(F), ", ", E, "),\n"], Ver};
emit1(o1_tag, {put, F, E}, Ver) ->
    FS = atom_to_list(F),
    {["PV_", FS, " = ", E, ",\n{PO_", FS, ", PM_", FS, "} = erlang:get('$bt_actor_state'),\n",
      "erlang:put('$bt_actor_state', {PO_", FS, ", maps:put(", FS, ", PV_", FS, ", PM_", FS, ")}),\n"], Ver};
emit1(o1_bare, {put, F, E}, Ver) ->
    FS = atom_to_list(F),
    {["PV_", FS, " = ", E, ",\nerlang:put(cell, maps:put(", FS, ", PV_", FS, ", erlang:get(cell))),\n"], Ver};
%% A call that may run user code: status quo and option 2 bracket it.
emit1(V, {ucall, Var, A, B}, Ver) when V =:= sq; V =:= o2 ->
    {["_ = beamtalk_actor_state:store(", sv(Ver), "),\n",
      Var, " = bench_ucode:send(", A, ", 'max:', [", B, "]),\n",
      sv(Ver + 1), " = beamtalk_actor_state:take(),\n"], Ver + 1};
emit1(_, {ucall, Var, A, B}, Ver) ->
    {[Var, " = bench_ucode:send(", A, ", 'max:', [", B, "]),\n"], Ver};
%% A self-send: sq threads State into the callee and takes the answer (ADR 0137 section 2,
%% the exception); o1 passes nothing (the callee works on the cell); o2 brackets it.
emit1(sq, {self, M}, Ver) ->
    {["{reply, _, ", sv(Ver + 1), "} = ", atom_to_list(M), "(", sv(Ver), "),\n"], Ver + 1};
emit1(o2, {self, M}, Ver) ->
    {["_ = beamtalk_actor_state:store(", sv(Ver), "),\n_ = ", atom_to_list(M), "(Self),\n",
      sv(Ver + 1), " = beamtalk_actor_state:take(),\n"], Ver + 1};
emit1(_, {self, M}, Ver) ->
    {["_ = ", atom_to_list(M), "(Self),\n"], Ver}.

get_code(V, F, Ver) when V =:= sq; V =:= o2 -> ["maps:get(", atom_to_list(F), ", ", sv(Ver), ")"];
get_code(o1_api, F, _) -> ["beamtalk_actor_state:get(Self, ", atom_to_list(F), ")"];
get_code(o1_tag, F, _) -> ["maps:get(", atom_to_list(F), ", element(2, erlang:get('$bt_actor_state')))"];
get_code(o1_bare, F, _) -> ["maps:get(", atom_to_list(F), ", erlang:get(cell))"].

seed(o1_bare) -> "erlang:put(cell, S0)";
seed(_) -> "erlang:put('$bt_actor_state', {self(), S0})".

final(o1_bare) -> "erlang:get(cell)";
final(_) -> "element(2, erlang:get('$bt_actor_state'))".

run_source(sq, Body, _) ->
    {Code, Ver} = emit(sq, Body, 0),
    io_lib:format(
        "run(Reps, S0, Self) -> loop(0, Reps, S0, Self).~n"
        "loop(I, N, S0, Self) when I < N ->~n~s loop(I + 1, N, ~s, Self);~n"
        "loop(_, _, S, _) -> S.~n",
        [Code, sv(Ver)]
    );
run_source(V, Body, _) when V =:= o1_api; V =:= o1_tag; V =:= o1_bare ->
    {Code, _} = emit(V, Body, 0),
    io_lib:format(
        "run(Reps, S0, Self) -> ~s, loop(0, Reps, Self), ~s.~n"
        "loop(I, N, Self) when I < N ->~n~s loop(I + 1, N, Self);~n"
        "loop(_, _, _) -> ok.~n",
        [seed(V), final(V), Code]
    );
%% Option 2. A body with no call is one region: take() at entry, store() at exit.
%% A body with a call is split by it: take() at the top of each iteration, store()
%% before the call (emitted by `emit1`) and at the back edge.
run_source(o2, Body, false) ->
    {Code, Ver} = emit(o2, Body, 0),
    io_lib:format(
        "run(Reps, S0, Self) -> ~s, SA = beamtalk_actor_state:take(),~n"
        " SB = loop(0, Reps, SA, Self), _ = beamtalk_actor_state:store(SB), ~s.~n"
        "loop(I, N, S0, Self) when I < N ->~n~s loop(I + 1, N, ~s, Self);~n"
        "loop(_, _, S, _) -> S.~n",
        [seed(o2), final(o2), Code, sv(Ver)]
    );
run_source(o2, Body, true) ->
    {Code, Ver} = emit(o2, Body, 0),
    io_lib:format(
        "run(Reps, S0, Self) -> ~s, loop(0, Reps, Self), ~s.~n"
        "loop(I, N, Self) when I < N ->~n S0 = beamtalk_actor_state:take(),~n~s"
        " _ = beamtalk_actor_state:store(~s),~n loop(I + 1, N, Self);~n"
        "loop(_, _, _) -> ok.~n",
        [seed(o2), final(o2), Code, sv(Ver)]
    ).

%% The compiled callee of a self-send. sq threads State through it. o1 works on the
%% cell. o2: a method like any other takes the cell at entry and stores it at exit.
bump_source(sq) ->
    {Code, Ver} = emit(sq, bump_body(), 0),
    io_lib:format("bump(S0) ->~n~s {reply, ok, ~s}.~n", [Code, sv(Ver)]);
bump_source(o2) ->
    {Code, Ver} = emit(o2, bump_body(), 0),
    io_lib:format("bump(_Self) -> S0 = beamtalk_actor_state:take(),~n~s _ = beamtalk_actor_state:store(~s), ok.~n", [Code, sv(Ver)]);
bump_source(V) ->
    {Code, _} = emit(V, bump_body(), 0),
    io_lib:format("bump(Self) ->~n~s ok.~n", [Code]).

%%% Measurement ---------------------------------------------------------------

report(W, Reps, Batches) ->
    State = initial_state(W),
    Self = {beamtalk_object, 'Bench', bench, self()},
    Variants = ?VARIANTS,
    %% Check agreement once, and warm every module up.
    Finals = [{V, (modname(W, V)):run(Reps, State, Self)} || V <- Variants],
    [{_, Ref} | _] = Finals,
    [begin
         case F =:= Ref of
             true -> ok;
             false ->
                 io:format("STATE MISMATCH ~p ~p~n", [W, V]),
                 halt(3)
         end
     end || {V, F} <- Finals],
    Rotations = [rotate(Variants, I rem length(Variants)) || I <- lists:seq(0, Batches - 1)],
    Samples = lists:foldl(
        fun(Order, Acc) ->
            lists:foldl(
                fun(V, A) ->
                    erlang:garbage_collect(),
                    Mod = modname(W, V),
                    {Ns, Gcs} = timed(Mod, Reps, State, Self),
                    maps:update_with(
                        V, fun({L, G}) -> {[Ns / Reps | L], [Gcs | G]} end, {[Ns / Reps], [Gcs]}, A
                    )
                end,
                Acc,
                Order
            )
        end,
        #{},
        Rotations
    ),
    SqMed = median(element(1, maps:get(sq, Samples))),
    [begin
         {L0, Gs} = maps:get(V, Samples),
         L = lists:sort(L0),
         Med = median(L),
         io:format("~-13s ~-8s ~8.1f ~8.1f ~8.1f ~8.1f ~8.1f ~7.2fx ~8.1f ~6w~n", [
             W, V, Med, hd(L), lists:last(L), pct(L, 0.25), pct(L, 0.75), Med / SqMed, Med - SqMed,
             median(Gs)
         ])
     end || V <- Variants],
    ok.

%% One timed call in a fresh process, so the heap starts the same every time.
timed(Mod, Reps, State, Self0) ->
    Parent = self(),
    Ref = make_ref(),
    Opts = case get(heap) of 0 -> []; H -> [{min_heap_size, H}] end,
    {Pid, MRef} = spawn_opt(
        fun() ->
            Self = setelement(4, Self0, self()),
            {G0, _, _} = erlang:statistics(garbage_collection),
            T0 = erlang:monotonic_time(nanosecond),
            _ = Mod:run(Reps, State, Self),
            T1 = erlang:monotonic_time(nanosecond),
            {G1, _, _} = erlang:statistics(garbage_collection),
            Parent ! {Ref, {T1 - T0, G1 - G0}}
        end,
        [monitor | Opts]
    ),
    receive
        {Ref, Ns} ->
            erlang:demonitor(MRef, [flush]),
            Ns;
        {'DOWN', MRef, process, Pid, Why} ->
            io:format("worker died: ~p~n", [Why]),
            halt(4)
    end.

rotate(L, N) -> {A, B} = lists:split(N, L), B ++ A.
median(L) -> pct(lists:sort(L), 0.5).
pct(Sorted, P) -> lists:nth(max(1, round(P * length(Sorted))), Sorted).

%%% Semantics ------------------------------------------------------------------
%%% What a handler, an ensure: cleanup and a `^` see after a field write and an error,
%%% under each home. A threaded state that is not committed rolls back; a cell write persists.

prims() ->
    %% Isolated cost of each cell primitive, 1M-word heap (a 16M-word heap makes the
    %% allocating primitives slower, from first-touch page faults, not faster).
    N = 3000000,
    M = #{a => 1, b => 2},
    Rows = [
        {"empty loop", fun() -> p_empty(N) end},
        {"beamtalk_actor_state:take()", fun() -> p_take(N) end},
        {"erlang:put(K, V), same term", fun() -> p_put(N, {x, M}) end},
        {"erlang:put(K, {self(), M})", fun() -> p_put_new(N, M) end},
        {"erlang:get + put, re-tag {O, M}", fun() -> p_getput(N) end},
        {"beamtalk_actor_state:store/1", fun() -> p_store(N, M) end},
        {"bare put+get pair (bench_adr0137_gates pair_cell)", fun() -> p_pair_bare(N, M) end},
        {"API pair: store/1 + take()", fun() -> p_pair_api(N, M) end}
    ],
    Samples = lists:foldl(
        fun(_, Acc) ->
            lists:foldl(
                fun({L, F}, A) ->
                    maps:update_with(L, fun(X) -> [prim_timed(F) / N | X] end, [prim_timed(F) / N], A)
                end,
                Acc,
                Rows
            )
        end,
        #{},
        lists:seq(1, 15)
    ),
    io:format("~-54s ~9s ~9s ~9s~n", [primitive, "med ns", "min", "max"]),
    [begin
         S = lists:sort(maps:get(L, Samples)),
         io:format("~-54s ~9.1f ~9.1f ~9.1f~n", [L, lists:nth(8, S), hd(S), lists:last(S)])
     end || {L, _} <- Rows],
    ok.

p_empty(0) -> ok;
p_empty(N) -> p_empty(N - 1).
p_take(0) -> ok;
p_take(N) -> _ = beamtalk_actor_state:take(), p_take(N - 1).
p_put(0, _) -> ok;
p_put(N, V) -> erlang:put('$bt_actor_state', V), p_put(N - 1, V).
p_put_new(0, _) -> ok;
p_put_new(N, M) -> erlang:put('$bt_actor_state', {self(), M}), p_put_new(N - 1, M).
p_getput(0) -> ok;
p_getput(N) ->
    {O, M} = erlang:get('$bt_actor_state'),
    erlang:put('$bt_actor_state', {O, M}),
    p_getput(N - 1).
p_store(0, _) -> ok;
p_store(N, M) -> _ = beamtalk_actor_state:store(M), p_store(N - 1, M).
p_pair_bare(0, S) -> S;
p_pair_bare(N, S) ->
    erlang:put('$bt_actor_state', S),
    S1 = erlang:get('$bt_actor_state'),
    p_pair_bare(N - 1, maps:put(x, N, S1)).
p_pair_api(0, _) -> ok;
p_pair_api(N, M) -> _ = beamtalk_actor_state:store(M), _ = beamtalk_actor_state:take(), p_pair_api(N - 1, M).

prim_timed(F) ->
    Parent = self(),
    Ref = make_ref(),
    {Pid, MRef} = spawn_opt(
        fun() ->
            erlang:put('$bt_actor_state', {self(), #{a => 1}}),
            T0 = erlang:monotonic_time(nanosecond),
            _ = F(),
            Parent ! {Ref, erlang:monotonic_time(nanosecond) - T0}
        end,
        [monitor, {min_heap_size, 1000000}]
    ),
    receive
        {Ref, T} -> erlang:demonitor(MRef, [flush]), T;
        {'DOWN', MRef, process, Pid, Why} -> io:format("worker died: ~p~n", [Why]), halt(4)
    end.

%% What a handler sees after a field write and an error, under each home. Models
%% `on:do:` only; `ensure:` and `^` are discussed in the ADR and checked against the
%% compiler there, not here.
semantics() ->
    io:format("~nSemantics (field x starts 0; protected body writes x := 1, then raises):~n"),
    S0 = #{x => 0},
    %% status quo / threaded: the handler continues with the State from before the body.
    Threaded =
        try
            _S1 = maps:put(x, 1, S0),
            error(boom)
        catch
            error:boom -> S0
        end,
    io:format("  threaded StateN, on:do: continues with entry State: x = ~p (write rolled back)~n", [maps:get(x, Threaded)]),
    %% cell only, no restore: the write persists.
    erlang:put(cell, S0),
    try
        erlang:put(cell, maps:put(x, 1, erlang:get(cell))),
        error(boom)
    catch
        error:boom -> ok
    end,
    io:format("  cell only, no snapshot: handler sees x = ~p (write persists)~n", [maps:get(x, erlang:get(cell))]),
    %% cell only with OnDoCatch snapshot/restore (what ADR 0137 section 5 already emits).
    erlang:put(cell, S0),
    Snap = erlang:get(cell),
    try
        erlang:put(cell, maps:put(x, 1, erlang:get(cell))),
        error(boom)
    catch
        error:boom -> erlang:put(cell, Snap)
    end,
    io:format("  cell only + on:do: snapshot/restore: handler sees x = ~p (rolled back, one get + one put)~n", [maps:get(x, erlang:get(cell))]).
