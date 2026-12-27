%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_derived_cache_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
Unit tests for `beamtalk_class_derived_cache` (BT-4064): memoisation, the
`nocache` opt-out, the generation guard against a write racing a compute, and
invalidation by every `beamtalk_class_metadata` write.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk_class_derived_cache.hrl").

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok.

cleanup(_) ->
    ok.

derived_cache_test_() ->
    {setup, fun setup/0, fun cleanup/1, [
        {"a cached value is served without recomputing", fun memoises/0},
        {"a nocache answer is not stored", fun nocache_is_not_stored/0},
        {"a write that lands during a compute makes its result stale",
            fun write_during_compute_is_not_served/0},
        {"a hit failing the validity check is recomputed and repaired",
            fun invalid_hit_is_recomputed/0},
        {"fetch_cold/3 repairs an invalid hit without a warm-tier write (BT-5989)",
            fun cold_invalid_hit_is_repaired_cold/0},
        {"insert, merge_identity, set_runtime_class_methods, put_process_bound_selectors and delete each invalidate",
            fun metadata_writes_invalidate/0},
        {"a superclass cycle terminates (BT-4065)", fun superclass_cycle_terminates/0}
    ]}.

%% BT-6629: every tier is tagged with the memo generation, one
%% `persistent_term:get/2`, so a hit reads no `atomics` counter.
single_generation_test_() ->
    {setup, fun setup/0, fun cleanup/1, [
        {"a warm hit reads the entry and the memo generation, and no atomics",
            fun warm_hit_reads_one_generation/0},
        {"an ETS-tier fetch_cold hit reads the memo generation, and no atomics",
            fun cold_hit_reads_one_generation/0},
        {"a write in another process is seen by the next fetch_cold/2",
            fun other_process_write_seen_by_cold/0},
        {"a write in another process is seen by the next fetch_cold/3",
            fun other_process_write_seen_by_cold_valid/0},
        {"a write in another process is seen by the next ETS-tier fetch/2",
            fun other_process_write_seen_by_ets_tier/0},
        {"a write in another process is seen by the next warm-tier fetch/2",
            fun other_process_write_seen_by_warm_tier/0},
        {"a re-registration in another process is seen by the next fetch_cold/2",
            fun other_process_reregistration_seen/0},
        {"no generation: fetch and fetch_cold compute every time and store nothing",
            fun no_generation_computes_every_time/0},
        {"a warm entry tagged by an older version is never served, and is replaced",
            fun older_version_warm_entry_is_not_served/0},
        {"invalidate/0 still bumps the retired counter an unupgraded caller compares (hot upgrade)",
            fun invalidate_bumps_retired_counter/0}
    ]}.

warm_hit_reads_one_generation() ->
    Key = key(),
    Warm = ?DERIVED_CACHE_WARM_KEY(Key),
    ok = promote(Key),
    ?assertEqual(
        {[Warm, ?DERIVED_CACHE_GENERATION_KEY], 0},
        reads(fun() ->
            beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end)
        end)
    ).

cold_hit_reads_one_generation() ->
    Key = key(),
    _ = beamtalk_class_derived_cache:fetch_cold(Key, fun() -> {cache, a} end),
    ?assertEqual(
        {[?DERIVED_CACHE_GENERATION_KEY], 0},
        reads(fun() ->
            beamtalk_class_derived_cache:fetch_cold(Key, fun() -> error(recomputed) end)
        end)
    ),
    ?assertEqual(
        {[?DERIVED_CACHE_GENERATION_KEY], 0},
        reads(fun() ->
            beamtalk_class_derived_cache:fetch_cold(
                Key, fun() -> error(recomputed) end, fun(_) -> true end
            )
        end)
    ).

other_process_write_seen_by_cold() ->
    Key = key(),
    ?assertEqual(old, beamtalk_class_derived_cache:fetch_cold(Key, fun() -> {cache, old} end)),
    ?assertEqual(
        old, beamtalk_class_derived_cache:fetch_cold(Key, fun() -> error(recomputed) end)
    ),
    write_in_other_process('DerivedCacheOtherCold'),
    ?assertEqual(new, beamtalk_class_derived_cache:fetch_cold(Key, fun() -> {cache, new} end)).

other_process_write_seen_by_cold_valid() ->
    Key = key(),
    Valid = fun(_) -> true end,
    ?assertEqual(
        old, beamtalk_class_derived_cache:fetch_cold(Key, fun() -> {cache, old} end, Valid)
    ),
    ?assertEqual(
        old,
        beamtalk_class_derived_cache:fetch_cold(Key, fun() -> error(recomputed) end, Valid)
    ),
    write_in_other_process('DerivedCacheOtherColdValid'),
    ?assertEqual(
        new, beamtalk_class_derived_cache:fetch_cold(Key, fun() -> {cache, new} end, Valid)
    ).

other_process_write_seen_by_ets_tier() ->
    %% Stored once and hit once (a hit would promote; the quiet window after
    %% the write below keeps the next fetch on the ETS tier too).
    Key = key(),
    ?assertEqual(old, beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, old} end)),
    write_in_other_process('DerivedCacheOtherEts'),
    ?assertEqual(new, beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, new} end)).

other_process_write_seen_by_warm_tier() ->
    Key = key(),
    ok = promote(Key),
    write_in_other_process('DerivedCacheOtherWarm'),
    ?assertEqual(new, beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, new} end)),
    ?assertEqual(
        new,
        beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end, fun(_) -> true end)
    ).

other_process_reregistration_seen() ->
    %% A class registered, memoised, then re-registered (a redefinition) by
    %% another process.
    Class = 'DerivedCacheReregistered',
    ok = beamtalk_test_class_row:insert(Class, rereg_mod1, [], none, false),
    try
        Key = key(),
        Lookup = fun() -> {cache, beamtalk_class_metadata:lookup_module(Class)} end,
        ?assertEqual({ok, rereg_mod1}, beamtalk_class_derived_cache:fetch_cold(Key, Lookup)),
        ?assertEqual({ok, rereg_mod1}, beamtalk_class_derived_cache:fetch_cold(Key, Lookup)),
        in_other_process(fun() ->
            ok = beamtalk_test_class_row:insert(Class, rereg_mod2, [], none, false)
        end),
        ?assertEqual({ok, rereg_mod2}, beamtalk_class_derived_cache:fetch_cold(Key, Lookup))
    after
        beamtalk_test_class_row:delete(Class)
    end.

no_generation_computes_every_time() ->
    %% The state after a hot upgrade from a version without the memo
    %% generation, until the next invalidate/0 creates it.
    Key = key(),
    beamtalk_test_module:without_generation(fun() ->
        ?assertEqual(a, beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, a} end)),
        ?assertEqual(b, beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, b} end)),
        ?assertEqual(c, beamtalk_class_derived_cache:fetch_cold(Key, fun() -> {cache, c} end)),
        ?assertEqual(
            d,
            beamtalk_class_derived_cache:fetch_cold(Key, fun() -> {cache, d} end, fun(_) -> true end)
        ),
        ?assertEqual(
            e, beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, e} end, fun(_) -> true end)
        ),
        ?assertEqual(undefined, beamtalk_class_derived_cache:generation())
    end),
    %% Nothing was stored against the missing generation.
    ?assertEqual(f, beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, f} end)).

older_version_warm_entry_is_not_served() ->
    %% An older version tagged warm entries with its counter, a non-negative
    %% integer. The current counter value is what its reader would accept.
    Key = key(),
    PtKey = ?DERIVED_CACHE_WARM_KEY(Key),
    Counter = atomics:get(persistent_term:get(?DERIVED_CACHE_GEN_KEY), ?DERIVED_CACHE_GEN_SLOT),
    ?assert(Counter >= 0),
    persistent_term:put(PtKey, {Counter, from_older_version}),
    ?assertEqual(new, beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, new} end)),
    %% The fetch above stored its row in ETS; this hit promotes it, replacing
    %% the older version's entry (older = a non-negative tag, never `=< Gen`).
    ?assertEqual(new, beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end)),
    ok = beamtalk_test_wait:until(fun() ->
        _ = beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end),
        persistent_term:get(PtKey) =:= {beamtalk_class_derived_cache:generation(), new}
    end).

invalidate_bumps_retired_counter() ->
    %% A caller module not yet upgraded in place inlines the old hit rule,
    %% which compares a warm entry's tag with slot 1. Until a later release
    %% drops that slot, every write must still move it.
    Ref = persistent_term:get(?DERIVED_CACHE_GEN_KEY),
    Before = atomics:get(Ref, ?DERIVED_CACHE_GEN_SLOT),
    ok = beamtalk_class_derived_cache:invalidate(),
    ?assert(atomics:get(Ref, ?DERIVED_CACHE_GEN_SLOT) > Before).

%% Promote `Key` into the warm tier and wait for it.
promote(Key) ->
    _ = beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, old} end),
    PtKey = ?DERIVED_CACHE_WARM_KEY(Key),
    beamtalk_test_wait:until(fun() ->
        _ = beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end),
        persistent_term:get(PtKey, undefined) =/= undefined
    end).

%% A class write made by a process that is gone before the caller's next fetch.
write_in_other_process(Class) ->
    in_other_process(fun() ->
        ok = beamtalk_test_class_row:insert(Class, other_process_mod, [], none, false),
        ok = beamtalk_test_class_row:delete(Class)
    end).

in_other_process(Fun) ->
    {Pid, MRef} = spawn_monitor(Fun),
    receive
        {'DOWN', MRef, process, Pid, normal} -> ok;
        {'DOWN', MRef, process, Pid, Reason} -> erlang:error({other_process_failed, Reason})
    end.

%% The `persistent_term:get/2` keys read, in order, and the number of
%% `atomics:get/2` calls, by `Fun` in a fresh process after one warm-up call.
reads(Fun) ->
    Self = self(),
    Worker = spawn_link(fun() ->
        _ = Fun(),
        Self ! {warm, self()},
        receive
            go -> ok
        end,
        _ = Fun(),
        Self ! {done, self()}
    end),
    receive
        {warm, Worker} -> ok
    end,
    Session = trace:session_create(bt6629_reads, self(), []),
    try
        1 = trace:process(Session, Worker, true, [call]),
        _ = trace:function(Session, {persistent_term, get, 2}, true, [local]),
        _ = trace:function(Session, {atomics, get, 2}, true, [local]),
        Worker ! go,
        receive
            {done, Worker} -> ok
        end,
        TraceRef = erlang:trace_delivered(Worker),
        receive
            {trace_delivered, Worker, TraceRef} -> ok
        end
    after
        trace:session_destroy(Session)
    end,
    collect_reads(Worker, [], 0).

collect_reads(Worker, Keys, Atomics) ->
    receive
        {trace, Worker, call, {persistent_term, get, [Key, _Default]}} ->
            collect_reads(Worker, [Key | Keys], Atomics);
        {trace, Worker, call, {atomics, get, _}} ->
            collect_reads(Worker, Keys, Atomics + 1)
    after 0 ->
        {lists:reverse(Keys), Atomics}
    end.

memoises() ->
    Key = key(),
    ?assertEqual(a, beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, a} end)),
    ?assertEqual(a, beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end)).

nocache_is_not_stored() ->
    Key = key(),
    ?assertEqual(a, beamtalk_class_derived_cache:fetch(Key, fun() -> {nocache, a} end)),
    ?assertEqual(b, beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, b} end)).

write_during_compute_is_not_served() ->
    %% The compute read state from before a metadata write that lands while it
    %% is running; its result is tagged with the pre-write generation and must
    %% never be served afterwards.
    Key = key(),
    Stale = fun() ->
        ok = beamtalk_class_derived_cache:invalidate(),
        {cache, stale}
    end,
    ?assertEqual(stale, beamtalk_class_derived_cache:fetch(Key, Stale)),
    ?assertEqual(fresh, beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, fresh} end)),
    ?assertEqual(fresh, beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end)).

invalid_hit_is_recomputed() ->
    %% fetch/3's Valid gate (used by tagged_class_dispatch/1's
    %% module-loaded check and class_of_object_by_name/1's pid-liveness
    %% check): a cached value that fails it is recomputed, and the
    %% recomputation overwrites the stale entry.
    Key = key(),
    ?assertEqual(stale, beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, stale} end)),
    ?assertEqual(
        fresh,
        beamtalk_class_derived_cache:fetch(
            Key, fun() -> {cache, fresh} end, fun(V) -> V =:= fresh end
        )
    ),
    ?assertEqual(
        fresh, beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end)
    ).

cold_invalid_hit_is_repaired_cold() ->
    Key = key(),
    Warm = {beamtalk_class_derived_cache, warm, Key},
    Valid = fun(V) -> V =:= fresh end,
    ?assertEqual(
        stale, beamtalk_class_derived_cache:fetch_cold(Key, fun() -> {cache, stale} end, Valid)
    ),
    ?assertEqual(
        fresh, beamtalk_class_derived_cache:fetch_cold(Key, fun() -> {cache, fresh} end, Valid)
    ),
    %% a valid hit and the repair both stay out of persistent_term
    ?assertEqual(
        fresh, beamtalk_class_derived_cache:fetch_cold(Key, fun() -> error(recomputed) end, Valid)
    ),
    ?assertEqual(undefined, persistent_term:get(Warm, undefined)).

metadata_writes_invalidate() ->
    Class = 'DerivedCacheTestClass',
    Writes = [
        fun() -> beamtalk_test_class_row:insert(Class, m1, [], none, false) end,
        fun() -> beamtalk_test_class_row:merge_identity(Class, m2, [], none, false) end,
        %% ADR 0142 §2 (BT-4299): a runtime fun at an ancestor changes a
        %% descendant's resolved owner, so it must drop derived facts too.
        fun() ->
            %% The gate follows the installed funs (whole-row write, BT-5941).
            ok = beamtalk_class_metadata:put_class_method_fun(Class, foo, #{
                block => fun(_, CV) -> CV end, arity => 2
            }),
            beamtalk_test_class_row:set_runtime_class_methods(Class, [foo])
        end,
        %% BT-4299: so must a change to the process-bound list (it feeds the
        %% in-caller owner memo).
        fun() -> beamtalk_test_class_row:put_facts(Class, #{process_bound_selectors => [new]}) end,
        fun() ->
            beamtalk_test_class_row:put_facts(Class, #{process_bound_selectors => [new, spawn]})
        end,
        fun() -> beamtalk_test_class_row:delete(Class) end
    ],
    lists:foreach(
        fun(Write) ->
            Key = key(),
            old = beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, old} end),
            ok = Write(),
            ?assertEqual(new, beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, new} end))
        end,
        Writes
    ).

superclass_cycle_terminates() ->
    %% `isKindOf:` walks the hierarchy on a hot path; a corrupt cyclic chain
    %% must answer, not loop.
    A = 'DerivedCacheCycleA',
    B = 'DerivedCacheCycleB',
    ok = beamtalk_test_class_row:insert(A, ma, [], B, false),
    ok = beamtalk_test_class_row:insert(B, mb, [], A, false),
    try
        ?assert(beamtalk_class_derived_cache:inherits_from(A, B)),
        ?assertNot(beamtalk_class_derived_cache:inherits_from(A, 'DerivedCacheCycleMissing'))
    after
        beamtalk_test_class_row:delete(A),
        beamtalk_test_class_row:delete(B)
    end.

key() ->
    {?MODULE, make_ref()}.

%% BT-4416: generation/0 is what per-process memos (beamtalk_equality's
%% `equals:` fast path) tag themselves with, so every invalidate/0 must move it.
generation_moves_on_invalidate_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Gen0 = beamtalk_class_derived_cache:generation(),
    ?assert(is_integer(Gen0)),
    ok = beamtalk_class_derived_cache:invalidate(),
    ?assertNotEqual(Gen0, beamtalk_class_derived_cache:generation()).

%% A writer that found no pause, and puts its generation only after one has begun, leaves none
%% (BT-6956). Another put makes the writer wait for its turn, and it is suspended there. Without
%% the writer's second look at the pauses half of the rounds or more end with a generation.
pause_overtakes_a_write_test_() ->
    overtaken(fun(Resume) ->
        Before = beamtalk_class_derived_cache:generation(),
        Load = beamtalk_test_module:hold_load(),
        ok = Resume(),
        ?assertEqual(undefined, beamtalk_class_derived_cache:generation()),
        ok = beamtalk_test_module:finish_load(Load),
        After = beamtalk_class_derived_cache:generation(),
        ?assert(is_integer(After)),
        ?assertNotEqual(Before, After)
    end).

%% Nor does it leave its own generation when the pause has ended too by the time it looks again.
%% Had it shown during the pause, an answer from the old code could carry it. A later generation
%% is a lower number.
load_overtakes_a_write_test_() ->
    overtaken(fun(Resume) ->
        ok = beamtalk_test_module:finish_load(beamtalk_test_module:hold_load()),
        AfterLoad = beamtalk_class_derived_cache:generation(),
        ok = Resume(),
        ?assert(beamtalk_class_derived_cache:generation() < AfterLoad)
    end).

overtaken(Round) ->
    {setup, fun() -> ok end,
        fun(_) ->
            persistent_term:erase({?MODULE, busy})
        end,
        fun() ->
            ok = beamtalk_class_derived_cache:new(),
            Waited = [overtake_a_write(Round) || _ <- lists:seq(1, 20)],
            ?assert(lists:member(true, Waited)),
            ?assertNot(beamtalk_class_derived_cache:is_paused())
        end}.

%% Whether the writer was suspended while it waited to put its generation. `Round` gets a fun that
%% lets the writer go on, and returns when it is done.
overtake_a_write(Round) ->
    %% One put a round. The node wakes all who wait for their turn at once, and a process that
    %% puts in a loop is nearly always first again: a round could then take seconds.
    {Other, OtherRef} = spawn_monitor(fun() ->
        persistent_term:put({?MODULE, busy}, {make_ref()})
    end),
    {Writer, Ref} = spawn_monitor(fun beamtalk_class_derived_cache:invalidate/0),
    Suspended = suspend_waiting(put_helper(Writer)),
    Resume = fun() ->
        [erlang:resume_process(Pid) || Pid <- Suspended],
        receive
            {'DOWN', Ref, process, Writer, Reason} -> ?assertEqual(normal, Reason)
        end,
        receive
            {'DOWN', OtherRef, process, Other, OtherReason} -> ?assertEqual(normal, OtherReason)
        end,
        ok
    end,
    case Suspended of
        [] ->
            %% Too late to be overtaken.
            ok = Resume(),
            false;
        [_] ->
            ok = Round(Resume),
            true
    end.

%% The process that puts the generation for `Writer`, which monitors it.
put_helper(Writer) ->
    case process_info(Writer, monitors) of
        {monitors, [{process, Helper}]} -> Helper;
        {monitors, []} -> put_helper(Writer);
        undefined -> none
    end.

%% The node suspends a process that waits for its turn to put.
suspend_waiting(none) ->
    [];
suspend_waiting(Pid) ->
    case process_info(Pid, status) of
        {status, suspended} -> suspended(Pid);
        {status, _} -> suspend_waiting(Pid);
        undefined -> []
    end.

%% `badarg`: the process had ended before the call. `exited`: it ended while the call waited for it.
suspended(Pid) ->
    try erlang:suspend_process(Pid) of
        true -> [Pid]
    catch
        error:Reason when Reason =:= badarg; Reason =:= exited -> []
    end.

%% BT-6608, BT-6917: writers advance the memo generation without a lock, so no value
%% may ever come back: a reader sampling it throughout sees each value over one
%% stretch only, and no writer returns to the value it started from.
memo_generation_never_reuses_a_value_under_concurrent_writers_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Gen0 = beamtalk_class_derived_cache:generation(),
    ?assert(Gen0 < 0),
    Parent = self(),
    Sampler = spawn_link(fun() -> sample_generation(Parent, Gen0, #{Gen0 => true}) end),
    Pids = [
        spawn_link(fun() ->
            Seen = [
                begin
                    Before = beamtalk_class_derived_cache:generation(),
                    ok = beamtalk_class_derived_cache:invalidate(),
                    beamtalk_class_derived_cache:generation() =/= Before
                end
             || _ <- lists:seq(1, 50)
            ],
            Parent ! {written, self(), lists:all(fun(Moved) -> Moved end, Seen)}
        end)
     || _ <- lists:seq(1, 8)
    ],
    [?awaitMessage({written, P, true}) || P <- Pids],
    Sampler ! {stop, self()},
    ?awaitMessage({sampled, Sampler, Outcome}),
    ?assertEqual(ok, Outcome).

sample_generation(Parent, Last, Seen) ->
    receive
        {stop, Parent} -> Parent ! {sampled, self(), ok}
    after 0 ->
        case beamtalk_class_derived_cache:generation() of
            Last -> sample_generation(Parent, Last, Seen);
            Gen when is_map_key(Gen, Seen) -> Parent ! {sampled, self(), {came_back, Gen}};
            Gen -> sample_generation(Parent, Gen, Seen#{Gen => true})
        end
    end.

%% BT-6608: a writer killed in the middle of `invalidate/0` cannot block a later
%% class write.
killed_writer_does_not_block_the_memo_generation_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    [
        begin
            Pid = spawn(fun() -> beamtalk_class_derived_cache:invalidate() end),
            exit(Pid, kill)
        end
     || _ <- lists:seq(1, 100)
    ],
    Gen = beamtalk_class_derived_cache:generation(),
    ok = beamtalk_class_derived_cache:invalidate(),
    ?assertNotEqual(Gen, beamtalk_class_derived_cache:generation()).

%% BT-6608: after a hot upgrade from a version without the memo generation
%% there is none: nothing is memoised against it, and the next class write
%% creates it.
missing_memo_generation_is_created_by_the_next_invalidate_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    try
        persistent_term:erase(?DERIVED_CACHE_GENERATION_KEY),
        ?assertEqual(undefined, beamtalk_class_derived_cache:generation()),
        ok = beamtalk_class_derived_cache:invalidate(),
        ?assert(beamtalk_class_derived_cache:generation() < 0)
    after
        %% Every advance takes an unused value, so no memo tagged during the test
        %% (or before it) can match.
        ok = beamtalk_class_derived_cache:invalidate()
    end.
