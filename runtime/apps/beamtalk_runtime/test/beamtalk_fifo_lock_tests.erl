%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_fifo_lock_tests).

-moduledoc """
EUnit tests for `beamtalk_fifo_lock` (BT-3994): waiters are served in arrival
order and promptly on release, a dead holder hands the lock on, a raising
critical section releases it, and a bounded wait gives up with
`{error, timeout}` without wedging the queue.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% Every test runs with the table owned by a process that outlives it, as the
%% runtime app arranges at start.
fifo_lock_test_() ->
    {setup, fun beamtalk_supervisor_test_helper:ensure_lock_table/0, [
        fun uncontended_runs_fun/0,
        fun waiters_are_served_in_arrival_order_and_promptly/0,
        fun dead_holder_hands_the_lock_on/0,
        fun dead_head_waiter_is_skipped/0,
        fun raising_critical_section_releases/0,
        fun bounded_wait_times_out_and_leaves_the_queue/0,
        fun timed_out_waiter_does_not_strand_the_next/0,
        fun recursive_lock_raises/0,
        fun late_inserter_waits_for_the_holder/0,
        fun late_inserter_waits_for_a_holder_that_dies/0,
        fun concurrent_callers_never_overlap/0
    ]}.

%% If the table disappears (its owner died with no heir) while a caller
%% waits, the waiter answers `{error, lost}` instead of crashing or running
%% unprotected, and the holder's release does not raise.
lost_table_is_an_error_test() ->
    beamtalk_supervisor_test_helper:ensure_lock_table(),
    Key = key(),
    Test = self(),
    Holder = spawn(fun() ->
        R = beamtalk_fifo_lock:with_lock(Key, 1000, fun() ->
            Test ! {holding, self()},
            receive
                release -> ok
            end
        end),
        Test ! {holder, R}
    end),
    ?awaitMessage({holding, Holder}, 2000),
    Waiter = spawn(fun() ->
        Test ! {waiter, beamtalk_fifo_lock:with_lock(Key, 5000, fun() -> ran end)}
    end),
    beamtalk_test_wait:until(fun() -> lists:member(Waiter, beamtalk_fifo_lock:queue(Key)) end),
    try
        %% White-box on purpose: drops the lock table under a queued waiter to pin the `{error, lost}` outcome.
        ets:delete(beamtalk_fifo_locks),
        ?awaitMessage({waiter, R}, 2000),
        ?assertEqual({error, lost}, R),
        Holder ! release,
        ?awaitMessage({holder, HR}, 2000),
        ?assertEqual({ok, ok}, HR)
    after
        beamtalk_supervisor_test_helper:ensure_lock_table()
    end.

uncontended_runs_fun() ->
    ?assertEqual({ok, 42}, beamtalk_fifo_lock:with_lock(key(), 1000, fun() -> 42 end)).

waiters_are_served_in_arrival_order_and_promptly() ->
    Key = key(),
    Test = self(),
    Holder = hold(Key),
    Waiters = [
        begin
            W = spawn_link(fun() ->
                {ok, ok} = beamtalk_fifo_lock:with_lock(Key, 5000, fun() ->
                    Test ! {acquired, self(), now_ms()},
                    ok
                end)
            end),
            %% Queued before the next one arrives.
            beamtalk_test_wait:until(fun() -> lists:member(W, beamtalk_fifo_lock:queue(Key)) end),
            W
        end
     || _ <- lists:seq(1, 3)
    ],
    ?assertEqual([Holder | Waiters], beamtalk_fifo_lock:queue(Key)),
    Released = now_ms(),
    Holder ! release,
    Order = [
        begin
            ?awaitMessage({acquired, W, At}, 2000),
            {W, At}
        end
     || W <- Waiters
    ],
    ?assertEqual(Waiters, [W || {W, _} <- Order]),
    %% Served on notification, not after a poll interval or back-off.
    [{_, FirstAt} | _] = Order,
    ?assert(FirstAt - Released < 150),
    beamtalk_test_wait:until(fun() -> beamtalk_fifo_lock:queue(Key) =:= [] end).

dead_holder_hands_the_lock_on() ->
    Key = key(),
    Holder = hold(Key),
    unlink(Holder),
    Test = self(),
    spawn_link(fun() ->
        Test ! {result, beamtalk_fifo_lock:with_lock(Key, 5000, fun() -> got_it end)}
    end),
    beamtalk_test_wait:until(fun() -> length(beamtalk_fifo_lock:queue(Key)) =:= 2 end),
    exit(Holder, kill),
    ?awaitMessage({result, R}, 2000),
    ?assertEqual({ok, got_it}, R).

%% A waiter killed while queued is skipped when it reaches the head.
dead_head_waiter_is_skipped() ->
    Key = key(),
    Test = self(),
    Holder = hold(Key),
    Doomed = spawn(fun() -> beamtalk_fifo_lock:with_lock(Key, 5000, fun() -> ok end) end),
    beamtalk_test_wait:until(fun() -> lists:member(Doomed, beamtalk_fifo_lock:queue(Key)) end),
    spawn_link(fun() ->
        Test ! {result, beamtalk_fifo_lock:with_lock(Key, 5000, fun() -> got_it end)}
    end),
    beamtalk_test_wait:until(fun() -> length(beamtalk_fifo_lock:queue(Key)) =:= 3 end),
    exit(Doomed, kill),
    Holder ! release,
    ?awaitMessage({result, R}, 2000),
    ?assertEqual({ok, got_it}, R).

recursive_lock_raises() ->
    Key = key(),
    ?assertError(
        {recursive_lock, Key},
        beamtalk_fifo_lock:with_lock(Key, 1000, fun() ->
            beamtalk_fifo_lock:with_lock(Key, 1000, fun() -> ok end)
        end)
    ),
    ?assertEqual([], beamtalk_fifo_lock:queue(Key)).

raising_critical_section_releases() ->
    Key = key(),
    ?assertError(boom, beamtalk_fifo_lock:with_lock(Key, 1000, fun() -> error(boom) end)),
    ?assertEqual([], beamtalk_fifo_lock:queue(Key)),
    ?assertEqual({ok, ok}, beamtalk_fifo_lock:with_lock(Key, 1000, fun() -> ok end)).

bounded_wait_times_out_and_leaves_the_queue() ->
    Key = key(),
    Holder = hold(Key),
    Start = now_ms(),
    ?assertEqual(
        {error, timeout}, beamtalk_fifo_lock:with_lock(Key, 150, fun() -> error(ran) end)
    ),
    Waited = now_ms() - Start,
    ?assert(Waited >= 150),
    ?assert(Waited < 1000),
    %% The timed-out waiter is gone; the holder still holds the lock.
    ?assertEqual([Holder], beamtalk_fifo_lock:queue(Key)),
    Holder ! release,
    beamtalk_test_wait:until(fun() -> beamtalk_fifo_lock:queue(Key) =:= [] end).

timed_out_waiter_does_not_strand_the_next() ->
    %% Holder, then a short-wait caller, then a long-wait caller: when the
    %% short one gives up and the holder releases, the long one still gets in.
    Key = key(),
    Test = self(),
    Holder = hold(Key),
    Short = spawn_link(fun() ->
        Test ! {short, beamtalk_fifo_lock:with_lock(Key, 100, fun() -> short end)}
    end),
    beamtalk_test_wait:until(fun() -> lists:member(Short, beamtalk_fifo_lock:queue(Key)) end),
    spawn_link(fun() ->
        Test ! {long, beamtalk_fifo_lock:with_lock(Key, 5000, fun() -> long end)}
    end),
    ?awaitMessage({short, S}, 2000),
    ?assertEqual({error, timeout}, S),
    Holder ! release,
    ?awaitMessage({long, L}, 2000),
    ?assertEqual({ok, long}, L).

%% BT-5745: a caller that takes its sequence number, then is descheduled
%% before queueing, arrives with a smaller number than a caller that queued
%% and took the lock in the meantime. It must still wait for that holder, not
%% become a second one. The hook parks the early caller at exactly that point,
%% so the interleaving is replayed, not hoped for.
late_inserter_waits_for_the_holder() ->
    Key = key(),
    Test = self(),
    Early = park_after_seq(Key, fun() ->
        Test ! {early_in, self()},
        ok
    end),
    Late = hold(Key),
    Early ! go,
    await_in_lock_or_waiting(Early),
    ?assertNot(has_message({early_in, Early})),
    %% It queued ahead of the holder (smaller number) but did not get in.
    ?assertEqual([Early, Late], beamtalk_fifo_lock:queue(Key)),
    Late ! release,
    ?awaitMessage({early_in, Early}, 2000),
    ?awaitMessage({early_done, Early, {ok, ok}}, 2000),
    beamtalk_test_wait:until(fun() -> beamtalk_fifo_lock:queue(Key) =:= [] end).

%% The same interleaving, but the holder dies inside its critical section:
%% the parked caller takes the lock once the dead holder is cleared.
late_inserter_waits_for_a_holder_that_dies() ->
    Key = key(),
    Test = self(),
    Early = park_after_seq(Key, fun() ->
        Test ! {early_in, self()},
        ok
    end),
    Late = hold(Key),
    unlink(Late),
    Early ! go,
    await_in_lock_or_waiting(Early),
    ?assertNot(has_message({early_in, Early})),
    exit(Late, kill),
    ?awaitMessage({early_in, Early}, 2000),
    ?awaitMessage({early_done, Early, {ok, ok}}, 2000),
    beamtalk_test_wait:until(fun() -> beamtalk_fifo_lock:queue(Key) =:= [] end).

%% Many callers at once: never two inside the critical section together.
concurrent_callers_never_overlap() ->
    Key = key(),
    Test = self(),
    Inside = counters:new(1, [atomics]),
    Overlaps = counters:new(1, [atomics]),
    Callers = 20,
    Rounds = 25,
    Pids = [
        spawn_link(fun() ->
            [
                {ok, ok} = beamtalk_fifo_lock:with_lock(Key, 10000, fun() ->
                    counters:add(Inside, 1, 1),
                    case counters:get(Inside, 1) of
                        1 -> ok;
                        _ -> counters:add(Overlaps, 1, 1)
                    end,
                    erlang:yield(),
                    counters:sub(Inside, 1, 1)
                end)
             || _ <- lists:seq(1, Rounds)
            ],
            Test ! {stress_done, self()}
        end)
     || _ <- lists:seq(1, Callers)
    ],
    [?awaitMessage({stress_done, P}, 20000) || P <- Pids],
    ?assertEqual(0, counters:get(Overlaps, 1)),
    ?assertEqual([], beamtalk_fifo_lock:queue(Key)).

%%% Helpers

%% Spawn a caller of `with_lock(Key, ..., Fun)` that parks after taking its
%% sequence number until sent `go`. Returns once it is parked. It reports
%% `{early_done, Pid, Result}` when `with_lock/3` returns.
%% White-box: plants the `beamtalk_fifo_lock_after_seq` process-dictionary hook that `with_lock/3` calls after taking its sequence number, to park a caller deterministically.
park_after_seq(Key, Fun) ->
    Test = self(),
    Pid = spawn_link(fun() ->
        put(beamtalk_fifo_lock_after_seq, fun(_) ->
            Test ! {seq_taken, self()},
            receive
                go -> ok
            end
        end),
        R = beamtalk_fifo_lock:with_lock(Key, 5000, Fun),
        Test ! {early_done, self(), R}
    end),
    ?awaitMessage({seq_taken, Pid}, 2000),
    Pid.

%% Wait until `Pid` has either run its critical section (it sent a message
%% here) or is blocked waiting for the lock. No sleeps: the outcome is decided
%% by state, not by how long we wait.
await_in_lock_or_waiting(Pid) ->
    beamtalk_test_wait:until(fun() ->
        has_message({early_in, Pid}) orelse waiting_for_lock(Pid)
    end).

waiting_for_lock(Pid) ->
    case erlang:process_info(Pid, [status, current_function]) of
        [{status, waiting}, {current_function, {beamtalk_fifo_lock, wait, 3}}] -> true;
        _ -> false
    end.

has_message(Msg) ->
    {messages, Ms} = erlang:process_info(self(), messages),
    lists:member(Msg, Ms).

key() ->
    {?MODULE, make_ref()}.

%% A process that takes `Key` and holds it until sent `release`.
hold(Key) ->
    Test = self(),
    Pid = spawn_link(fun() ->
        beamtalk_fifo_lock:with_lock(Key, 1000, fun() ->
            Test ! {holding, self()},
            receive
                release -> ok
            end
        end)
    end),
    ?awaitMessage({holding, Pid}, 2000),
    Pid.

now_ms() ->
    erlang:monotonic_time(millisecond).
