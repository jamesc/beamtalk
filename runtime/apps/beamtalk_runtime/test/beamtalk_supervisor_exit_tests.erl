%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Actor System Context

-module(beamtalk_supervisor_exit_tests).

-moduledoc """
A supervisor that is gone before a handle call, or exits while it is under way,
answers `stale_handle` with the exit reason (BT-6778).

The pool's child start reports that it has started and then waits, so the
moment the supervisor is killed or stopped is decided by the test, not by
timing.
""".
-behaviour(supervisor).

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([init/1, start_waiting_child/1, start_failing_child/0]).

%% White-box: the pool's child class, which `dynamic_init/3` stores for `startChild`.
init(waiting_pool) ->
    put('$beamtalk_child_class', {'BT6778Child', ?MODULE, actor}),
    {ok,
        {
            #{strategy => simple_one_for_one},
            [#{id => child, start => {?MODULE, start_waiting_child, []}, restart => temporary}]
        }};
%% White-box: as above.
init(failing_pool) ->
    put('$beamtalk_child_class', {'BT6778Child', ?MODULE, actor}),
    {ok,
        {
            #{strategy => simple_one_for_one},
            [#{id => child, start => {?MODULE, start_failing_child, []}, restart => temporary}]
        }}.

%% Runs in the supervisor. The test process is the `startChild:` argument.
start_waiting_child(Test) ->
    Test ! {child_starting, self()},
    receive
        finish_start ->
            {ok,
                spawn_link(fun() ->
                    receive
                        stop -> ok
                    end
                end)}
    end.

start_failing_child() ->
    {error, child_said_no}.

start_pool(Kind) ->
    {ok, Pid} = supervisor:start_link(?MODULE, Kind),
    unlink(Pid),
    {beamtalk_supervisor, 'BT6778Pool', ?MODULE, Pid}.

%% Run `Call` in its own process; `answer/1` collects what it did.
async(Call) ->
    Test = self(),
    Ref = make_ref(),
    _ = spawn_monitor(fun() ->
        Result =
            try Call() of
                Value -> {returned, Value}
            catch
                Class:Reason -> {raised, Class, Reason}
            end,
        Test ! {Ref, Result}
    end),
    Ref.

answer(Ref) ->
    receive
        {Ref, Result} -> Result
    after 2000 -> error(no_answer)
    end.

queued(Pid, Count) ->
    beamtalk_test_wait:until(fun() ->
        {message_queue_len, Len} = erlang:process_info(Pid, message_queue_len),
        Len >= Count
    end).

assert_stale(Selector, Reason, Result) ->
    {returned, {error, Error}} = Result,
    ?assertMatch(
        #beamtalk_error{
            kind = stale_handle,
            class = 'BT6778Pool',
            selector = Selector,
            details = #{reason := Reason}
        },
        Error
    ).

start_calls(Pool) ->
    [
        {startChild, fun() -> beamtalk_supervisor:startChild(Pool) end},
        {'startChild:', fun() -> beamtalk_supervisor:startChild(Pool, self()) end},
        {'startChild:name:', fun() -> beamtalk_supervisor:startChild(Pool, self(), bt6778) end}
    ].

dead_before_the_call_test() ->
    {beamtalk_supervisor, _, _, Pid} = Pool = start_pool(waiting_pool),
    gen_server:stop(Pid),
    lists:foreach(
        fun({Selector, Call}) -> assert_stale(Selector, noproc, answer(async(Call))) end,
        start_calls(Pool)
    ).

killed_during_start_child_test() ->
    Test = self(),
    {beamtalk_supervisor, _, _, Pid} = Pool = start_pool(waiting_pool),
    Ref = async(fun() -> beamtalk_supervisor:startChild(Pool, Test) end),
    ?awaitMessage({child_starting, Pid}, 2000),
    exit(Pid, kill),
    assert_stale('startChild:', killed, answer(Ref)).

stopped_normally_during_start_child_test() ->
    Test = self(),
    {beamtalk_supervisor, _, _, Pid} = Pool = start_pool(waiting_pool),
    First = async(fun() -> beamtalk_supervisor:startChild(Pool, Test) end),
    ?awaitMessage({child_starting, Pid}, 2000),
    %% Queue a normal stop, then a second start behind it.
    Stop = async(fun() -> gen_server:stop(Pid) end),
    queued(Pid, 1),
    Second = async(fun() -> beamtalk_supervisor:startChild(Pool, Test) end),
    queued(Pid, 2),
    Pid ! finish_start,
    ?assertMatch({returned, {ok, {beamtalk_object, 'BT6778Child', _, _}}}, answer(First)),
    ?assertEqual({returned, ok}, answer(Stop)),
    assert_stale('startChild:', normal, answer(Second)).

stop_of_a_supervisor_killed_meanwhile_test_() ->
    [
        ?_test(killed_while_stopping(Selector, Stop))
     || {Selector, Stop} <- [
            {stop, fun beamtalk_supervisor:stop/1},
            {'stopWithin:', fun(Pool) -> beamtalk_supervisor:stopWithin(Pool, infinity) end}
        ]
    ].

killed_while_stopping(Selector, Stop) ->
    Test = self(),
    {beamtalk_supervisor, _, _, Pid} = Pool = start_pool(waiting_pool),
    Start = async(fun() -> beamtalk_supervisor:startChild(Pool, Test) end),
    ?awaitMessage({child_starting, Pid}, 2000),
    Stopping = async(fun() -> Stop(Pool) end),
    queued(Pid, 1),
    exit(Pid, kill),
    assert_stale(Selector, killed, answer(Stopping)),
    assert_stale('startChild:', killed, answer(Start)).

killed_during_other_calls_test_() ->
    Child = {beamtalk_object, 'BT6778Child', ?MODULE, self()},
    [
        ?_test(killed_while_suspended(Selector, Call))
     || {Selector, Call} <- [
            {'terminateChild:', fun(P) -> beamtalk_supervisor:terminateChild(P, Child) end},
            {'terminateChild:', fun(P) -> beamtalk_supervisor:terminateChildId(P, a) end},
            {'childWithId:', fun(P) -> beamtalk_supervisor:childWithId(P, a) end},
            {'restartChild:', fun(P) -> beamtalk_supervisor:restartChild(P, a) end},
            {'deleteChild:', fun(P) -> beamtalk_supervisor:deleteChild(P, a) end},
            {count, fun beamtalk_supervisor:countChildren/1},
            {children, fun beamtalk_supervisor:dynamicChildren/1},
            {whichChildren, fun beamtalk_supervisor:childInfos/1}
        ]
    ].

%% A suspended supervisor leaves the call in its mailbox until it is killed.
killed_while_suspended(Selector, Call) ->
    {beamtalk_supervisor, _, _, Pid} = Pool = start_pool(waiting_pool),
    ok = sys:suspend(Pid),
    Ref = async(fun() -> Call(Pool) end),
    queued(Pid, 1),
    exit(Pid, kill),
    assert_stale(Selector, killed, answer(Ref)).

failing_child_start_is_unchanged_test() ->
    {beamtalk_supervisor, _, _, Pid} = Pool = start_pool(failing_pool),
    ?assertMatch(
        {error, #beamtalk_error{kind = child_start_failed}},
        beamtalk_supervisor:startChild(Pool)
    ),
    gen_server:stop(Pid).
