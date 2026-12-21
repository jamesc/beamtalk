%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_derived_cache_warm_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
BT-5987: the `persistent_term` warm tier of `beamtalk_class_derived_cache`.

A key fetched twice in one generation is served without touching the ETS
table; a class write (a generation bump) makes it stale at once, with no
`persistent_term` write by the writer; a `fetch/3` `Valid` failure is repaired
in both tiers.
""".

-include_lib("eunit/include/eunit.hrl").

-define(TABLE, beamtalk_class_derived_cache).

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok.

warm_tier_test_() ->
    {setup, fun setup/0, fun cleanup/1, [
        {"a promoted key is served with the ETS table emptied", fun served_without_ets/0},
        {"a generation bump makes a warm entry stale", fun bump_makes_stale/0},
        {"a class write invalidates a warm entry and writes no persistent_term",
            fun class_write_invalidates/0},
        {"a failed validity check repairs the warm entry", fun valid_failure_repairs/0},
        {"a fetch makes no persistent_term write; the warm entry is written off-caller (BT-6104)",
            fun stale_replaced_off_caller/0},
        {"a key fetched once per generation is not promoted", fun single_fetch_not_promoted/0},
        {"an unpromoted key still works with the table gone", fun table_gone_still_computes/0},
        {"no promotion starts in the quiet window after an invalidate (BT-6608)",
            fun no_promotion_in_quiet_window/0},
        {"writes faster than the quiet window still let a promotion through (BT-6608)",
            fun promotion_under_sustained_writes/0}
    ]}.

served_without_ets() ->
    Key = key(),
    ?assertEqual(a, beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, a} end)),
    %% Second fetch: ETS hit, promotes.
    ?assertEqual(a, beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end)),
    %% The promotion is made off the caller (BT-6104): wait until it lands.
    ok = await_warm(Key),
    true = ets:delete_all_objects(?TABLE),
    %% Third fetch can only be answered by the warm tier.
    ?assertEqual(a, beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end)),
    ?assertEqual(
        a,
        beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end, fun(_) -> true end)
    ).

bump_makes_stale() ->
    Key = key(),
    _ = beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, old} end),
    _ = beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end),
    ok = beamtalk_class_derived_cache:invalidate(),
    ?assertEqual(new, beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, new} end)),
    ?assertEqual(new, beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end)),
    ?assertEqual(new, beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end)).

class_write_invalidates() ->
    Key = key(),
    Class = 'WarmTierTestClass',
    _ = beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, old} end),
    _ = beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end),
    PtKey = {beamtalk_class_derived_cache, warm, Key},
    ok = await_warm(Key),
    Warm = persistent_term:get(PtKey),
    beamtalk_test_class_row:insert(Class, warm_tier_mod, [], none, false),
    try
        %% The writer did not touch the warm entry (no global GC): it is the
        %% same term, now stale by generation.
        ?assertEqual(Warm, persistent_term:get(PtKey)),
        ?assertEqual(new, beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, new} end))
    after
        beamtalk_test_class_row:delete(Class)
    end.

valid_failure_repairs() ->
    Key = key(),
    _ = beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, stale} end),
    _ = beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end),
    ?assertEqual(
        fresh,
        beamtalk_class_derived_cache:fetch(
            Key, fun() -> {cache, fresh} end, fun(V) -> V =:= fresh end
        )
    ),
    %% Repaired in both tiers: neither a plain fetch nor an emptied table
    %% brings the stale value back.
    true = ets:delete_all_objects(?TABLE),
    ?assertEqual(fresh, beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end)).

%% BT-6104: replacing a `persistent_term` blocks its writer until every process
%% has been GC-scanned (hundreds of ms on a busy node), and the first fetch of a
%% hot key after a class write is a dispatch path. That fetch must be served
%% from ETS and leave the replacement to another process: the calling process
%% makes no `persistent_term:put/2` call, yet the entry still ends up current.
stale_replaced_off_caller() ->
    Key = key(),
    PtKey = {beamtalk_class_derived_cache, warm, Key},
    _ = beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, old} end),
    _ = beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end),
    ok = await_warm(Key),
    {Gen0, old} = persistent_term:get(PtKey),
    ok = beamtalk_class_derived_cache:invalidate(),
    %% Refill ETS at the new generation (a miss: the fetcher is the writer of
    %% the ETS row only), then trace the fetch that finds the stale warm entry.
    ?assertEqual(new, beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, new} end)),
    Tracer = spawn_tracer(),
    1 = erlang:trace_pattern({persistent_term, put, 2}, true, [global]),
    1 = erlang:trace(self(), true, [call, {tracer, Tracer}]),
    Canary = {beamtalk_class_derived_cache, warm, {warm_tier_test, canary}},
    try
        %% Proves the trace sees a put made by this process, so an empty
        %% answer below means "no put", not "no tracing".
        persistent_term:put(Canary, canary),
        ?assertEqual(new, beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end))
    after
        erlang:trace(self(), false, [call]),
        erlang:trace_pattern({persistent_term, put, 2}, false, [global])
    end,
    Puts = stop_tracer(Tracer),
    ?assertEqual([Canary], Puts),
    %% The replacement still happens, in another process. A fetch whose claim
    %% lost to one still in flight does nothing, so keep fetching.
    ok = beamtalk_test_wait:until(
        fun() ->
            new = beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end),
            case persistent_term:get(PtKey, undefined) of
                %% The generation counts down (BT-6629): newer is smaller.
                {Gen, new} when Gen < Gen0 -> true;
                _ -> false
            end
        end
    ).

%% BT-6608: `invalidate/0` advances the memo generation with a
%% `persistent_term:put/2`, which would queue behind a promotion's global GC.
%% So a hot key fetched right after an invalidation stays ETS-only for the
%% quiet window (100 ms), and is promoted by a fetch after it.
no_promotion_in_quiet_window() ->
    no_promotion_in_quiet_window(3).

%% A run only proves something if its fetches and the check all happened
%% inside the window; a test process held up past it may legitimately
%% promote, so retry, and fail if no run could check.
no_promotion_in_quiet_window(0) ->
    erlang:error(quiet_window_never_checked);
no_promotion_in_quiet_window(Attempts) ->
    Key = key(),
    PtKey = {beamtalk_class_derived_cache, warm, Key},
    %% The window holds only while a promotion has started within the last
    %% second (`?PROMOTION_MAX_GAP_MS`): promote a throwaway key first, so the
    %% test does not depend on what ran before it.
    Throwaway = key(),
    _ = beamtalk_class_derived_cache:fetch(Throwaway, fun() -> {cache, t} end),
    ok = await_warm(Throwaway),
    ok = beamtalk_class_derived_cache:invalidate(),
    T0 = erlang:monotonic_time(millisecond),
    _ = beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, v} end),
    Fetches = fetch_for(Key, T0 + 30),
    Warm = persistent_term:get(PtKey, undefined),
    case erlang:monotonic_time(millisecond) - T0 < 60 of
        true ->
            ?assert(Fetches > 0),
            ?assertEqual(undefined, Warm),
            ok = await_warm(Key);
        false ->
            no_promotion_in_quiet_window(Attempts - 1)
    end.

%% BT-6608: the quiet window restarts with every `invalidate/0`, so writes
%% that keep coming faster than it must not switch the warm tier off: one
%% promotion still starts when none has for a second.
promotion_under_sustained_writes() ->
    Key = key(),
    PtKey = {beamtalk_class_derived_cache, warm, Key},
    _ = beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, v} end),
    Deadline = erlang:monotonic_time(millisecond) + 3000,
    ?assert(write_and_fetch_until_warm(Key, PtKey, Deadline)).

write_and_fetch_until_warm(Key, PtKey, Deadline) ->
    case persistent_term:get(PtKey, undefined) of
        {_, v} ->
            true;
        undefined ->
            case erlang:monotonic_time(millisecond) >= Deadline of
                true ->
                    false;
                false ->
                    ok = beamtalk_class_derived_cache:invalidate(),
                    v = beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, v} end),
                    v = beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, v} end),
                    %% sleep: class writes 50 ms apart, inside the 100 ms quiet window.
                    timer:sleep(50),
                    write_and_fetch_until_warm(Key, PtKey, Deadline)
            end
    end.

%% Fetch `Key` (each an ETS hit that would promote it) until `Until` ms.
fetch_for(Key, Until) ->
    fetch_for(Key, Until, 0).

fetch_for(Key, Until, N) ->
    case erlang:monotonic_time(millisecond) >= Until of
        true ->
            N;
        false ->
            v = beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end),
            %% sleep: spread the fetches over the window; each would start a promotion.
            timer:sleep(5),
            fetch_for(Key, Until, N + 1)
    end.

%% Wait for the off-caller promotion of `Key` to land (BT-6104).
await_warm(Key) ->
    PtKey = {beamtalk_class_derived_cache, warm, Key},
    beamtalk_test_wait:until(
        fun() ->
            _ = beamtalk_class_derived_cache:fetch(Key, fun() -> error(recomputed) end),
            persistent_term:get(PtKey, undefined) =/= undefined
        end
    ).

%% Collects the keys of the `persistent_term:put/2` calls the traced process
%% made, until `stop_tracer/1`.
spawn_tracer() ->
    Parent = self(),
    spawn_link(fun() -> tracer_loop(Parent, []) end).

tracer_loop(Parent, Acc) ->
    receive
        {trace, Parent, call, {persistent_term, put, [PtKey | _]}} ->
            tracer_loop(Parent, [PtKey | Acc]);
        {done, From} ->
            From ! {puts, lists:reverse(Acc)}
    end.

stop_tracer(Tracer) ->
    Tracer ! {done, self()},
    receive
        {puts, Puts} -> Puts
    end.

single_fetch_not_promoted() ->
    Key = key(),
    _ = beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, a} end),
    true = ets:delete_all_objects(?TABLE),
    ?assertEqual(b, beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, b} end)).

table_gone_still_computes() ->
    Key = key(),
    true = ets:delete_all_objects(?TABLE),
    ?assertEqual(c, beamtalk_class_derived_cache:fetch(Key, fun() -> {nocache, c} end)).

%% Erase every warm entry these tests promoted, so they do not spend the
%% tier's key budget for later suites.
cleanup(_) ->
    [
        persistent_term:erase(K)
     || {{beamtalk_class_derived_cache, warm, {warm_tier_test, _}} = K, _} <-
            persistent_term:get()
    ],
    ok.

key() ->
    {warm_tier_test, make_ref()}.
