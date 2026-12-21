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

%% BT-6608: the memo generation is a `persistent_term` read-then-put, not an
%% atomic add, so it is advanced under a lock. Concurrent writers must never
%% leave it at an older value: each advance moves it down by exactly one, and
%% a reader sampling it throughout never sees it go back up.
memo_generation_never_moves_back_under_concurrent_writers_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Gen0 = beamtalk_class_derived_cache:generation(),
    ?assert(Gen0 < 0),
    Parent = self(),
    Sampler = spawn_link(fun() -> sample_generation(Parent, Gen0, 0) end),
    Writers = 8,
    PerWriter = 50,
    Pids = [
        spawn_link(fun() ->
            [ok = beamtalk_class_derived_cache:invalidate() || _ <- lists:seq(1, PerWriter)],
            Parent ! {written, self()}
        end)
     || _ <- lists:seq(1, Writers)
    ],
    [?awaitMessage({written, P}) || P <- Pids],
    Sampler ! {stop, self()},
    ?awaitMessage({sampled, Sampler, Outcome, _Samples}),
    ?assertEqual(ok, Outcome),
    %% Other processes may invalidate meanwhile; they only move it further.
    ?assert(beamtalk_class_derived_cache:generation() =< Gen0 - Writers * PerWriter).

sample_generation(Parent, Last, N) ->
    receive
        {stop, Parent} -> Parent ! {sampled, self(), ok, N}
    after 0 ->
        Gen = beamtalk_class_derived_cache:generation(),
        case Gen =< Last of
            true -> sample_generation(Parent, Gen, N + 1);
            false -> Parent ! {sampled, self(), {moved_back, Last, Gen}, N}
        end
    end.

%% BT-6608: the lock is a registered name held by a short-lived process, not
%% by the writer, so a writer killed in the middle of `invalidate/0` cannot
%% leave it held and block every later class write.
killed_writer_does_not_hold_the_memo_generation_lock_test() ->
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
    ?assert(beamtalk_class_derived_cache:generation() < Gen).

%% BT-6608: after a hot upgrade from a version without the memo generation
%% there is none: nothing is memoised against it, and the next class write
%% creates it.
missing_memo_generation_is_created_by_the_next_invalidate_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Gen0 = beamtalk_class_derived_cache:generation(),
    try
        persistent_term:erase(?DERIVED_CACHE_GENERATION_KEY),
        ?assertEqual(undefined, beamtalk_class_derived_cache:generation()),
        ok = beamtalk_class_derived_cache:invalidate(),
        ?assertEqual(-1, beamtalk_class_derived_cache:generation())
    after
        %% Restore it below every value it has had, so no memo tagged during
        %% the test (or before it) can match.
        persistent_term:put(?DERIVED_CACHE_GENERATION_KEY, Gen0),
        ok = beamtalk_class_derived_cache:invalidate()
    end.
