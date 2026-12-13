%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_future_tests).

-moduledoc """
EUnit tests for beamtalk_future module

Tests all future behaviors:
- Basic resolve/await
- Basic reject/await
- Multiple waiters
- Callbacks
- Timeout handling
- Edge cases
""".
-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%% Basic resolve/await tests

resolve_then_await_test() ->
    Future = beamtalk_future:new(),
    beamtalk_future:resolve(Future, 42),
    Result = beamtalk_future:await(Future),
    ?assertEqual(42, Result).

await_then_resolve_test() ->
    Future = beamtalk_future:new(),
    Parent = self(),

    %% Spawn a process that waits on the future
    Waiter = spawn(fun() ->
        Result = beamtalk_future:await(Future),
        Parent ! {result, Result}
    end),

    %% Wait until the waiter is blocked in await and the future has queued it
    ok = beamtalk_test_wait:idle(Waiter),
    ok = beamtalk_test_wait:idle(beamtalk_future:pid(Future)),

    %% Now resolve the future
    beamtalk_future:resolve(Future, hello),

    %% Check that the waiter got the result
    ?awaitMessage({result, Value}, 1000),
    ?assertEqual(hello, Value).

%%% Basic reject/await tests

reject_then_await_test() ->
    Future = beamtalk_future:new(),
    beamtalk_future:reject(Future, test_error),

    ?assertThrow({future_rejected, test_error}, beamtalk_future:await(Future)).

await_then_reject_test() ->
    Future = beamtalk_future:new(),
    Parent = self(),

    %% Spawn a process that waits on the future
    Waiter = spawn(fun() ->
        try
            beamtalk_future:await(Future)
        catch
            throw:{future_rejected, Reason} ->
                Parent ! {rejected, Reason}
        end
    end),

    %% Wait until the waiter is blocked in await and the future has queued it
    ok = beamtalk_test_wait:idle(Waiter),
    ok = beamtalk_test_wait:idle(beamtalk_future:pid(Future)),

    %% Now reject the future
    beamtalk_future:reject(Future, oops),

    %% Check that the waiter got the rejection
    ?awaitMessage({rejected, Reason}, 1000),
    ?assertEqual(oops, Reason).

%%% Multiple waiters tests

multiple_waiters_resolved_test() ->
    Future = beamtalk_future:new(),
    Parent = self(),

    %% Spawn 5 waiters
    NumWaiters = 5,
    Waiters = lists:map(
        fun(N) ->
            spawn(fun() ->
                Result = beamtalk_future:await(Future),
                Parent ! {waiter, N, Result}
            end)
        end,
        lists:seq(1, NumWaiters)
    ),

    %% Wait until every waiter is blocked in await and the future has queued them
    ok = beamtalk_test_wait:idle(Waiters),
    ok = beamtalk_test_wait:idle(beamtalk_future:pid(Future)),

    %% Resolve the future
    beamtalk_future:resolve(Future, shared_value),

    %% Collect results from all waiters
    Results = lists:map(
        fun(_) ->
            receive
                {waiter, _, Value} -> Value
            after 1000 ->
                timeout
            end
        end,
        lists:seq(1, NumWaiters)
    ),

    %% All waiters should have received the value
    ?assertEqual([shared_value, shared_value, shared_value, shared_value, shared_value], Results).

multiple_waiters_rejected_test() ->
    Future = beamtalk_future:new(),
    Parent = self(),

    %% Spawn 3 waiters
    NumWaiters = 3,
    Waiters = lists:map(
        fun(N) ->
            spawn(fun() ->
                try
                    beamtalk_future:await(Future)
                catch
                    throw:{future_rejected, Reason} ->
                        Parent ! {waiter, N, {rejected, Reason}}
                end
            end)
        end,
        lists:seq(1, NumWaiters)
    ),

    %% Wait until every waiter is blocked in await and the future has queued them
    ok = beamtalk_test_wait:idle(Waiters),
    ok = beamtalk_test_wait:idle(beamtalk_future:pid(Future)),

    %% Reject the future
    beamtalk_future:reject(Future, shared_error),

    %% Collect results from all waiters
    Results = lists:map(
        fun(_) ->
            receive
                {waiter, _, Result} -> Result
            after 1000 ->
                timeout
            end
        end,
        lists:seq(1, NumWaiters)
    ),

    %% All waiters should have received the rejection
    Expected = [{rejected, shared_error}, {rejected, shared_error}, {rejected, shared_error}],
    ?assertEqual(Expected, Results).

%%% Callback tests

callback_after_resolve_test() ->
    Future = beamtalk_future:new(),
    beamtalk_future:resolve(Future, 100),

    Parent = self(),
    beamtalk_future:when_resolved(Future, fun(Value) ->
        Parent ! {callback_called, Value}
    end),

    %% Callback should execute immediately since future is already resolved
    ?awaitMessage({callback_called, Value}, 1000),
    ?assertEqual(100, Value).

callback_before_resolve_test() ->
    Future = beamtalk_future:new(),

    Parent = self(),
    beamtalk_future:when_resolved(Future, fun(Value) ->
        Parent ! {callback_called, Value}
    end),

    %% Resolve the future
    beamtalk_future:resolve(Future, 200),

    %% Callback should execute now
    ?awaitMessage({callback_called, Value}, 1000),
    ?assertEqual(200, Value).

callback_rejected_test() ->
    Future = beamtalk_future:new(),

    Parent = self(),
    beamtalk_future:when_rejected(Future, fun(Reason) ->
        Parent ! {error_callback_called, Reason}
    end),

    %% Reject the future
    beamtalk_future:reject(Future, error_reason),

    %% Error callback should execute
    ?awaitMessage({error_callback_called, Reason}, 1000),
    ?assertEqual(error_reason, Reason).

callback_wrong_state_test() ->
    Future = beamtalk_future:new(),

    Parent = self(),
    %% Register a rejected callback
    beamtalk_future:when_rejected(Future, fun(Reason) ->
        Parent ! {error_callback_called, Reason}
    end),

    %% But resolve instead of rejecting
    beamtalk_future:resolve(Future, success),

    %% The rejected callback should NOT be called
    %% sleep: proves the rejected callback is not called
    receive
        % Should not happen
        {error_callback_called, _} -> ?assert(false)
    after 100 ->
        % Expected - callback wasn't called
        ok
    end.

%%% Timeout tests

await_with_timeout_resolved_test() ->
    Future = beamtalk_future:new(),

    %% Spawn a task that resolves the future after 50ms
    spawn(fun() ->
        %% sleep: simulates slow work in helper (delayed resolve under test)
        timer:sleep(50),
        beamtalk_future:resolve(Future, quick)
    end),

    %% Await with a 500ms timeout (should succeed)
    Result = beamtalk_future:await(Future, 500),
    ?assertEqual(quick, Result).

await_with_timeout_expired_test() ->
    Future = beamtalk_future:new(),

    %% Don't resolve the future
    %% Await with a 50ms timeout (should timeout with structured error)
    ?assertThrow(
        #beamtalk_error{
            kind = timeout,
            class = 'Future',
            message = {beamtalk_string, <<"Await timed out">>}
        },
        beamtalk_future:await(Future, 50)
    ).

await_with_timeout_rejected_test() ->
    Future = beamtalk_future:new(),

    %% Spawn a task that rejects the future after 50ms
    spawn(fun() ->
        %% sleep: simulates slow work in helper (delayed resolve under test)
        timer:sleep(50),
        beamtalk_future:reject(Future, failed)
    end),

    %% Await with a 500ms timeout (should get rejection, not timeout)
    ?assertThrow({future_rejected, failed}, beamtalk_future:await(Future, 500)).

await_default_timeout_test() ->
    Future = beamtalk_future:new(),

    %% Spawn a task that resolves the future after 100ms
    spawn(fun() ->
        %% sleep: simulates slow work in helper (delayed resolve under test)
        timer:sleep(100),
        beamtalk_future:resolve(Future, within_default_timeout)
    end),

    %% Await without explicit timeout (should use 30s default and succeed)
    Result = beamtalk_future:await(Future),
    ?assertEqual(within_default_timeout, Result).

await_forever_test() ->
    Future = beamtalk_future:new(),
    Parent = self(),

    %% Spawn a task that resolves after 200ms
    spawn(fun() ->
        %% sleep: simulates slow work in helper (delayed resolve under test)
        timer:sleep(200),
        beamtalk_future:resolve(Future, late_value)
    end),

    %% Spawn awaiter with await_forever (should wait indefinitely)
    spawn(fun() ->
        Result = beamtalk_future:await_forever(Future),
        Parent ! {result, Result}
    end),

    %% Should receive the result even though it takes a while
    receive
        {result, Value} -> ?assertEqual(late_value, Value)
    after 500 ->
        ?assert(false andalso "Test failed - should have received result")
    end.

%%% Edge cases

double_resolve_test() ->
    Future = beamtalk_future:new(),
    beamtalk_future:resolve(Future, first),
    % Should be ignored
    beamtalk_future:resolve(Future, second),

    Result = beamtalk_future:await(Future),
    % Should get the first value
    ?assertEqual(first, Result).

resolve_after_reject_test() ->
    Future = beamtalk_future:new(),
    beamtalk_future:reject(Future, error),
    % Should be ignored
    beamtalk_future:resolve(Future, value),

    ?assertThrow({future_rejected, error}, beamtalk_future:await(Future)).

reject_after_resolve_test() ->
    Future = beamtalk_future:new(),
    beamtalk_future:resolve(Future, value),
    % Should be ignored
    beamtalk_future:reject(Future, error),

    Result = beamtalk_future:await(Future),
    ?assertEqual(value, Result).

%%% Garbage collection test

future_gc_test() ->
    %% Create a future and let it go out of scope
    Future = beamtalk_future:new(),
    ?assert(is_process_alive(beamtalk_future:pid(Future))),

    %% Resolve it
    beamtalk_future:resolve(Future, done),

    %% The process should still be alive (in resolved state)
    ?assert(is_process_alive(beamtalk_future:pid(Future))),

    %% When all references are dropped, the process will be GC'd by BEAM
    %% We can't directly test this, but we can verify the process exists
    %% and behaves correctly

    %% Await should still work
    Result = beamtalk_future:await(Future),
    ?assertEqual(done, Result),
    ?assert(is_process_alive(beamtalk_future:pid(Future))).

%%% Stress test

stress_test_many_futures_test() ->
    %% Create many futures and verify they all work
    NumFutures = 100,
    Futures = [beamtalk_future:new() || _ <- lists:seq(1, NumFutures)],

    %% Resolve all of them with their index
    lists:foreach(
        fun({Future, Index}) ->
            beamtalk_future:resolve(Future, Index)
        end,
        lists:zip(Futures, lists:seq(1, NumFutures))
    ),

    %% Await all of them
    Results = [beamtalk_future:await(F) || F <- Futures],

    %% Verify results
    ?assertEqual(lists:seq(1, NumFutures), Results).

%%% Additional edge case tests

multiple_awaiters_on_same_future_test() ->
    %% Test multiple processes awaiting the same future
    Future = beamtalk_future:new(),
    Parent = self(),
    NumWaiters = 10,

    %% Spawn multiple processes that wait on the same future
    Pids = [
        spawn(fun() ->
            Result = beamtalk_future:await(Future),
            Parent ! {waiter_done, self(), Result}
        end)
     || _ <- lists:seq(1, NumWaiters)
    ],

    %% Wait until every waiter is blocked in await and the future has queued them
    ok = beamtalk_test_wait:idle(Pids),
    ok = beamtalk_test_wait:idle(beamtalk_future:pid(Future)),

    %% Now resolve the future
    beamtalk_future:resolve(Future, shared_value),

    %% All waiters should receive the same value
    Results = [
        receive
            {waiter_done, Pid, R} -> R
        after 2000 -> timeout
        end
     || Pid <- Pids
    ],

    ?assertEqual(lists:duplicate(NumWaiters, shared_value), Results).

concurrent_resolve_await_race_test() ->
    %% Test race condition: resolve and await happening concurrently
    NumIterations = 50,

    Results = [
        begin
            Future = beamtalk_future:new(),
            Parent = self(),

            %% Spawn resolver
            spawn(fun() -> beamtalk_future:resolve(Future, iteration_value) end),

            %% Spawn awaiter
            spawn(fun() ->
                Result = beamtalk_future:await(Future, 1000),
                Parent ! {result, Result}
            end),

            %% Collect result
            receive
                {result, R} -> R
            after 2000 ->
                timeout
            end
        end
     || _ <- lists:seq(1, NumIterations)
    ],

    %% All should have resolved successfully (no timeouts)
    ?assertEqual(lists:duplicate(NumIterations, iteration_value), Results).

future_chaining_with_callbacks_test() ->
    %% Test chaining futures via callbacks
    Future1 = beamtalk_future:new(),
    Future2 = beamtalk_future:new(),

    %% Chain: when Future1 resolves, resolve Future2 with transformed value
    beamtalk_future:when_resolved(Future1, fun(Value) ->
        beamtalk_future:resolve(Future2, Value * 2)
    end),

    %% Resolve first future
    beamtalk_future:resolve(Future1, 21),

    Result = beamtalk_future:await(Future2),
    ?assertEqual(42, Result).

error_propagation_through_callbacks_test() ->
    %% Test error propagation from one future to another
    Future1 = beamtalk_future:new(),
    Future2 = beamtalk_future:new(),

    %% Chain errors: when Future1 rejects, reject Future2
    beamtalk_future:when_rejected(Future1, fun(Reason) ->
        beamtalk_future:reject(Future2, {propagated, Reason})
    end),

    %% Reject first future
    beamtalk_future:reject(Future1, original_error),

    ?assertThrow(
        {future_rejected, {propagated, original_error}}, beamtalk_future:await(Future2, 1000)
    ).

process_cleanup_when_future_abandoned_test() ->
    %% Test that future process stays alive even if creator crashes
    Parent = self(),

    %% Create future in a separate process that will die
    CreatorPid = spawn(fun() ->
        F = beamtalk_future:new(),
        Parent ! {future, F},
        %% Process exits, but future should remain
        exit(normal)
    end),

    %% Receive the future reference
    FutureRef =
        begin
            ?awaitMessage({future, F}, 1000),
            F
        end,

    %% Wait for the creator to exit
    ok = beamtalk_test_wait:dead(CreatorPid),

    %% Future process should still be alive
    ?assert(is_process_alive(beamtalk_future:pid(FutureRef))),

    %% Should still be usable
    beamtalk_future:resolve(FutureRef, still_alive),
    Result = beamtalk_future:await(FutureRef),
    ?assertEqual(still_alive, Result).

%%% Additional state transition edge cases

resolve_after_reject_in_rejected_state_test() ->
    %% Resolve after reject should be silently ignored
    Future = beamtalk_future:new(),
    beamtalk_future:reject(Future, first_error),
    beamtalk_future:resolve(Future, should_be_ignored),

    %% Should still get the rejection
    ?assertThrow({future_rejected, first_error}, beamtalk_future:await(Future)).

stray_timeout_in_resolved_state_test() ->
    %% Timeout messages in resolved state should be ignored
    Future = beamtalk_future:new(),
    beamtalk_future:resolve(Future, 42),

    %% Send a stray timeout message directly to the future process
    beamtalk_future:pid(Future) ! {timeout, self()},

    ?assertEqual(42, beamtalk_future:await(Future)).

stray_timeout_in_rejected_state_test() ->
    %% Timeout messages in rejected state should be ignored
    Future = beamtalk_future:new(),
    beamtalk_future:reject(Future, error),

    %% Send a stray timeout message
    beamtalk_future:pid(Future) ! {timeout, self()},

    ?assertThrow({future_rejected, error}, beamtalk_future:await(Future)).

rejected_callback_on_resolved_future_test() ->
    %% Register a rejected callback on a resolved future — should be ignored
    Future = beamtalk_future:new(),
    beamtalk_future:resolve(Future, 42),

    Parent = self(),
    beamtalk_future:when_rejected(Future, fun(Reason) ->
        Parent ! {unexpected_callback, Reason}
    end),

    %% Let the future process handle the callback registration
    ok = beamtalk_test_wait:idle(beamtalk_future:pid(Future)),

    %% Callback should NOT fire
    %% sleep: proves the ignored callback never fires
    receive
        {unexpected_callback, _} -> ?assert(false)
    after 100 ->
        % Expected — callback was ignored
        ok
    end.

resolved_callback_on_rejected_future_test() ->
    %% Register a resolved callback on a rejected future — should be ignored
    Future = beamtalk_future:new(),
    beamtalk_future:reject(Future, error),

    Parent = self(),
    beamtalk_future:when_resolved(Future, fun(Value) ->
        Parent ! {unexpected_callback, Value}
    end),

    %% Let the future process handle the callback registration
    ok = beamtalk_test_wait:idle(beamtalk_future:pid(Future)),

    %% Callback should NOT fire
    %% sleep: proves the ignored callback never fires
    receive
        {unexpected_callback, _} -> ?assert(false)
    after 100 ->
        % Expected — callback was ignored
        ok
    end.

callback_exception_does_not_crash_future_test() ->
    %% A callback that throws should not crash the future process
    Future = beamtalk_future:new(),

    %% Register a callback that will crash
    beamtalk_future:when_resolved(Future, fun(_Value) ->
        error(callback_crash)
    end),

    %% Also register a well-behaved callback to verify the future still works
    Parent = self(),
    beamtalk_future:when_resolved(Future, fun(Value) ->
        Parent ! {good_callback, Value}
    end),

    %% Resolve — crashing callback runs in separate process
    beamtalk_future:resolve(Future, 42),

    %% Good callback should still fire
    ?awaitMessage({good_callback, Value}, 1000),
    ?assertEqual(42, Value),

    %% Future process should still be alive
    ok = beamtalk_test_wait:idle(beamtalk_future:pid(Future)),
    ?assert(is_process_alive(beamtalk_future:pid(Future))),

    %% Subsequent await should work
    ?assertEqual(42, beamtalk_future:await(Future)).

await_infinity_resolves_test() ->
    %% await with infinity timeout should not trigger the after clause
    Future = beamtalk_future:new(),
    spawn(fun() ->
        %% sleep: simulates slow work in helper (delayed resolve under test)
        timer:sleep(100),
        beamtalk_future:resolve(Future, done)
    end),
    Result = beamtalk_future:await(Future, infinity),
    ?assertEqual(done, Result).

await_on_already_resolved_future_multiple_times_test() ->
    %% Test that already resolved future can be awaited multiple times
    Future = beamtalk_future:new(),
    beamtalk_future:resolve(Future, persistent_value),

    %% Await multiple times
    ?assertEqual(persistent_value, beamtalk_future:await(Future)),
    ?assertEqual(persistent_value, beamtalk_future:await(Future)),
    ?assertEqual(persistent_value, beamtalk_future:await(Future)),

    %% With timeout too
    ?assertEqual(persistent_value, beamtalk_future:await(Future, 100)).

future_with_large_value_test() ->
    %% Test future with large data value
    LargeValue = lists:duplicate(10000, {complex, data, structure, with, many, elements}),

    Future = beamtalk_future:new(),
    beamtalk_future:resolve(Future, LargeValue),

    Result = beamtalk_future:await(Future),
    ?assertEqual(LargeValue, Result).

concurrent_callback_registration_test() ->
    %% Test concurrent registration of callbacks
    Future = beamtalk_future:new(),
    Parent = self(),
    NumCallbacks = 10,

    %% Register multiple callbacks concurrently
    Registrars = [
        spawn(fun() ->
            beamtalk_future:when_resolved(Future, fun(Value) ->
                Parent ! {callback_fired, Value}
            end)
        end)
     || _ <- lists:seq(1, NumCallbacks)
    ],

    %% Wait until every registrar has sent its callback and the future has queued them
    ok = beamtalk_test_wait:dead(Registrars),
    ok = beamtalk_test_wait:idle(beamtalk_future:pid(Future)),

    %% Resolve the future
    beamtalk_future:resolve(Future, callback_value),

    %% All callbacks should fire
    Notifications = [
        receive
            {callback_fired, V} -> V
        after 1000 -> timeout
        end
     || _ <- lists:seq(1, NumCallbacks)
    ],

    ?assertEqual(lists:duplicate(NumCallbacks, callback_value), Notifications).

reject_without_await_no_crash_test() ->
    %% Test that rejecting a future without anyone waiting doesn't crash
    Future = beamtalk_future:new(),
    beamtalk_future:reject(Future, unhandled_error),

    %% Future process should still be alive
    ?assert(is_process_alive(beamtalk_future:pid(Future))),

    %% Later await should get the rejection
    ?assertThrow({future_rejected, unhandled_error}, beamtalk_future:await(Future, 100)).

%%% ============================================================================
%%% Stacktrace preservation tests
%%% ============================================================================

callback_crash_log_includes_stacktrace_test() ->
    %% Capture log events to verify the stacktrace is logged
    beamtalk_test_log:with_capture(error, fun() ->
        %% Create a future and add a callback that crashes
        Future = beamtalk_future:new(),
        beamtalk_future:when_resolved(Future, fun(_Value) ->
            erlang:error(deliberate_callback_crash)
        end),

        %% Resolve the future — this triggers the crashing callback in a spawned process
        beamtalk_future:resolve(Future, some_value),

        %% Find the specific callback failure with stacktrace
        Found = beamtalk_test_log:await(
            fun
                (#{msg := {string, "Error in future callback"}, meta := #{stacktrace := _}}) ->
                    true;
                (_) ->
                    false
            end,
            2000
        ),
        ?assertMatch({ok, _}, Found),
        {ok, #{meta := #{stacktrace := ST}}} = Found,
        ?assert(is_list(ST)),
        ?assert(length(ST) > 0)
    end).

%%% ============================================================================
%%% is_future/1 tests
%%% ============================================================================

is_future_with_future_test() ->
    Future = beamtalk_future:new(),
    ?assert(beamtalk_future:is_future(Future)).

is_future_with_non_future_test() ->
    ?assertNot(beamtalk_future:is_future(42)),
    ?assertNot(beamtalk_future:is_future(hello)),
    ?assertNot(beamtalk_future:is_future({beamtalk_future, not_a_pid})),
    ?assertNot(beamtalk_future:is_future({wrong_tag, self()})),
    ?assertNot(beamtalk_future:is_future(undefined)).

%%% ============================================================================
%%% maybe_await/1 tests
%%% ============================================================================

maybe_await_future_test() ->
    Future = beamtalk_future:new(),
    beamtalk_future:resolve(Future, 42),
    ?assertEqual(42, beamtalk_future:maybe_await(Future)).

maybe_await_non_future_test() ->
    ?assertEqual(hello, beamtalk_future:maybe_await(hello)),
    ?assertEqual(42, beamtalk_future:maybe_await(42)),
    ?assertEqual([1, 2, 3], beamtalk_future:maybe_await([1, 2, 3])).

%%% ============================================================================
%%% Raw pid API tests
%%% ============================================================================

resolve_with_raw_pid_test() ->
    {beamtalk_future, Pid} = beamtalk_future:new(),
    beamtalk_future:resolve(Pid, raw_value),
    ?assertEqual(raw_value, beamtalk_future:await(Pid, 1000)).

reject_with_raw_pid_test() ->
    {beamtalk_future, Pid} = beamtalk_future:new(),
    beamtalk_future:reject(Pid, raw_error),
    ?assertThrow({future_rejected, raw_error}, beamtalk_future:await(Pid, 1000)).

when_resolved_with_raw_pid_test() ->
    {beamtalk_future, Pid} = beamtalk_future:new(),
    Parent = self(),
    beamtalk_future:when_resolved(Pid, fun(Value) ->
        Parent ! {raw_cb, Value}
    end),
    beamtalk_future:resolve(Pid, raw_cb_value),
    ?awaitMessage({raw_cb, Value}, 1000),
    ?assertEqual(raw_cb_value, Value).

when_rejected_with_raw_pid_test() ->
    {beamtalk_future, Pid} = beamtalk_future:new(),
    Parent = self(),
    beamtalk_future:when_rejected(Pid, fun(Reason) ->
        Parent ! {raw_rej_cb, Reason}
    end),
    beamtalk_future:reject(Pid, raw_rej_reason),
    ?awaitMessage({raw_rej_cb, Reason}, 1000),
    ?assertEqual(raw_rej_reason, Reason).

%%% ============================================================================
%%% Await on non-future values (compatibility)
%%% ============================================================================

await_non_future_value_passthrough_test() ->
    %% sync-by-default means await may receive non-future values
    ?assertEqual(42, beamtalk_future:await(42, 1000)),
    ?assertEqual(hello, beamtalk_future:await(hello, 500)),
    ?assertEqual([1, 2], beamtalk_future:await([1, 2], 100)),
    ?assertEqual(#{a => 1}, beamtalk_future:await(#{a => 1}, 100)).

%%% ============================================================================
%%% Timeout edge cases
%%% ============================================================================

await_with_zero_timeout_test() ->
    %% 0ms timeout should throw immediately if not already resolved
    Future = beamtalk_future:new(),
    ?assertThrow(
        #beamtalk_error{kind = timeout, class = 'Future'},
        beamtalk_future:await(Future, 0)
    ).

await_very_short_timeout_already_resolved_test() ->
    %% Very short timeout on an already-resolved future should return value
    %% because the resolved state responds immediately to {await, ...}
    Future = beamtalk_future:new(),
    beamtalk_future:resolve(Future, fast),
    ok = beamtalk_test_wait:idle(beamtalk_future:pid(Future)),
    %% Use 100ms — enough for the resolved process to reply
    ?assertEqual(fast, beamtalk_future:await(Future, 100)).

timeout_and_resolve_race_test() ->
    %% Test the race between timeout firing and resolve arriving.
    %% Run multiple iterations to exercise both orderings.
    Parent = self(),
    NumIterations = 20,
    lists:foreach(
        fun(_) ->
            Future = beamtalk_future:new(),
            spawn(fun() ->
                %% Resolve at roughly the same time as the timeout
                %% sleep: simulates slow work in helper (resolve races the timeout)
                timer:sleep(5),
                beamtalk_future:resolve(Future, raced)
            end),
            spawn(fun() ->
                Result =
                    try
                        {ok, beamtalk_future:await(Future, 5)}
                    catch
                        throw:#beamtalk_error{kind = timeout} -> {error, timeout}
                    end,
                Parent ! {race_result, Result}
            end)
        end,
        lists:seq(1, NumIterations)
    ),
    %% All results should be either resolved or timed out — no crashes
    Results = [
        begin
            ?awaitMessage({race_result, R}, 2000),
            R
        end
     || _ <- lists:seq(1, NumIterations)
    ],
    lists:foreach(
        fun(R) ->
            ?assert(R =:= {ok, raced} orelse R =:= {error, timeout})
        end,
        Results
    ).

%%% ============================================================================
%%% Idempotence: double reject
%%% ============================================================================

double_reject_test() ->
    Future = beamtalk_future:new(),
    beamtalk_future:reject(Future, first_error),
    %% Second reject should be silently ignored
    beamtalk_future:reject(Future, second_error),
    ?assertThrow({future_rejected, first_error}, beamtalk_future:await(Future)).

%%% ============================================================================
%%% Callback ordering: all registered callbacks fire
%%% ============================================================================

callback_ordering_all_fire_test() ->
    %% All registered callbacks should fire when the future resolves.
    %% Since each callback runs in a spawned process, delivery order is
    %% non-deterministic — we verify all three arrive, not their order.
    Future = beamtalk_future:new(),
    Parent = self(),

    beamtalk_future:when_resolved(Future, fun(_) ->
        Parent ! {cb_order, 1}
    end),
    beamtalk_future:when_resolved(Future, fun(_) ->
        Parent ! {cb_order, 2}
    end),
    beamtalk_future:when_resolved(Future, fun(_) ->
        Parent ! {cb_order, 3}
    end),

    beamtalk_future:resolve(Future, go),

    %% Collect all callback notifications (order may vary)
    Received = lists:sort([
        begin
            ?awaitMessage({cb_order, N}, 1000),
            N
        end
     || _ <- lists:seq(1, 3)
    ]),
    ?assertEqual([1, 2, 3], Received).

%%% ============================================================================
%%% Multiple crashing callbacks don't affect each other
%%% ============================================================================

multiple_crashing_callbacks_isolation_test() ->
    Future = beamtalk_future:new(),
    Parent = self(),

    %% Register alternating crashing and good callbacks
    beamtalk_future:when_resolved(Future, fun(_) ->
        error(crash_1)
    end),
    beamtalk_future:when_resolved(Future, fun(V) ->
        Parent ! {good_1, V}
    end),
    beamtalk_future:when_resolved(Future, fun(_) ->
        error(crash_2)
    end),
    beamtalk_future:when_resolved(Future, fun(V) ->
        Parent ! {good_2, V}
    end),

    beamtalk_future:resolve(Future, 99),

    %% Both good callbacks should fire despite interleaved crashes
    Results = lists:sort([
        receive
            {good_1, V1} -> {good_1, V1};
            {good_2, V2} -> {good_2, V2}
        after 1000 -> error(timeout)
        end
     || _ <- lists:seq(1, 2)
    ]),
    ?assertEqual([{good_1, 99}, {good_2, 99}], Results),

    %% Future should still be alive and functional
    ok = beamtalk_test_wait:idle(beamtalk_future:pid(Future)),
    ?assert(is_process_alive(beamtalk_future:pid(Future))),
    ?assertEqual(99, beamtalk_future:await(Future)).

%%% ============================================================================
%%% Multiple callbacks on already-completed future
%%% ============================================================================

multiple_callbacks_on_already_resolved_test() ->
    %% Callbacks added after resolve should each fire immediately
    Future = beamtalk_future:new(),
    beamtalk_future:resolve(Future, done),
    ok = beamtalk_test_wait:idle(beamtalk_future:pid(Future)),

    Parent = self(),
    beamtalk_future:when_resolved(Future, fun(V) -> Parent ! {late_1, V} end),
    beamtalk_future:when_resolved(Future, fun(V) -> Parent ! {late_2, V} end),
    beamtalk_future:when_resolved(Future, fun(V) -> Parent ! {late_3, V} end),

    Results = lists:sort([
        begin
            ?awaitMessage({late_1, V}, 1000),
            {late_1, V}
        end,
        begin
            ?awaitMessage({late_2, V}, 1000),
            {late_2, V}
        end,
        begin
            ?awaitMessage({late_3, V}, 1000),
            {late_3, V}
        end
    ]),
    ?assertEqual([{late_1, done}, {late_2, done}, {late_3, done}], Results).

multiple_callbacks_on_already_rejected_test() ->
    %% Rejected callbacks added after reject should each fire immediately
    Future = beamtalk_future:new(),
    beamtalk_future:reject(Future, oops),
    ok = beamtalk_test_wait:idle(beamtalk_future:pid(Future)),

    Parent = self(),
    beamtalk_future:when_rejected(Future, fun(R) -> Parent ! {late_err_1, R} end),
    beamtalk_future:when_rejected(Future, fun(R) -> Parent ! {late_err_2, R} end),

    Results = lists:sort([
        begin
            ?awaitMessage({late_err_1, R}, 1000),
            {late_err_1, R}
        end,
        begin
            ?awaitMessage({late_err_2, R}, 1000),
            {late_err_2, R}
        end
    ]),
    ?assertEqual([{late_err_1, oops}, {late_err_2, oops}], Results).

%%% ============================================================================
%%% pid/1 extraction
%%% ============================================================================

pid_extraction_test() ->
    Future = beamtalk_future:new(),
    Pid = beamtalk_future:pid(Future),
    ?assert(is_pid(Pid)),
    ?assert(is_process_alive(Pid)).

%%% BT-5020: dead / orphaned futures

await_on_exited_future_fails_immediately_test() ->
    Future = beamtalk_future:new(),
    Pid = beamtalk_future:pid(Future),
    Mon = erlang:monitor(process, Pid),
    exit(Pid, kill),
    ?awaitMessage({'DOWN', Mon, process, Pid, _}),
    %% Both finite and infinite awaits must fail at once, not wait out the timeout.
    {Micros, _} = timer:tc(fun() ->
        ?assertThrow(
            {future_rejected, #beamtalk_error{kind = future_expired}},
            beamtalk_future:await(Future, 5000)
        ),
        ?assertThrow(
            {future_rejected, #beamtalk_error{kind = future_expired}},
            beamtalk_future:await_forever(Future)
        )
    end),
    ?assert(Micros < 1000000).

orphaned_pending_future_is_rejected_after_cap_test() ->
    Future = beamtalk_future:new_with_cap(50),
    Parent = self(),
    beamtalk_future:when_rejected(Future, fun(E) -> Parent ! {rejected, E} end),
    ?awaitMessage({rejected, #beamtalk_error{kind = future_expired}}),
    ?assertThrow(
        {future_rejected, #beamtalk_error{kind = future_expired}},
        beamtalk_future:await_forever(Future)
    ).

future_with_producer_is_not_capped_test() ->
    Future = beamtalk_future:new_with_cap(50),
    beamtalk_future:pid(Future) ! {producer, self()},
    Pid = beamtalk_future:pid(Future),
    %% sleep: outlive the 50 ms cap several times over to prove it was lifted
    timer:sleep(300),
    ?assert(is_process_alive(Pid)),
    beamtalk_future:resolve(Future, 7),
    ?assertEqual(7, beamtalk_future:await(Future, 1000)).

producer_is_told_when_future_settles_test() ->
    Future = beamtalk_future:new(),
    Pid = beamtalk_future:pid(Future),
    Pid ! {producer, self()},
    beamtalk_future:resolve(Future, 1),
    ?awaitMessage({future_settled, Pid}).

producer_registering_after_settle_is_told_test() ->
    Future = beamtalk_future:new(),
    Pid = beamtalk_future:pid(Future),
    beamtalk_future:resolve(Future, 1),
    Pid ! {producer, self()},
    ?awaitMessage({future_settled, Pid}).

producer_death_restores_orphan_cap_test() ->
    Future = beamtalk_future:new_with_cap(100),
    Producer = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    beamtalk_future:pid(Future) ! {producer, Producer},
    Producer ! stop,
    ?assertThrow(
        {future_rejected, #beamtalk_error{kind = future_expired}},
        beamtalk_future:await_forever(Future)
    ).

polled_orphan_still_expires_at_absolute_deadline_test() ->
    Future = beamtalk_future:new_with_cap(150),
    %% Keep polling the orphan with short awaits; each poll must not extend its life.
    Result = poll_until_expired(Future, 40),
    ?assertMatch({future_rejected, #beamtalk_error{kind = future_expired}}, Result).

poll_until_expired(_Future, 0) ->
    still_pending;
poll_until_expired(Future, N) ->
    try beamtalk_future:await(Future, 20) of
        V -> {resolved, V}
    catch
        throw:#beamtalk_error{kind = timeout} -> poll_until_expired(Future, N - 1);
        throw:{future_rejected, _} = R -> R
    end.
