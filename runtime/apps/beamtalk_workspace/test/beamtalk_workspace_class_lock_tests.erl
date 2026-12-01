%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_class_lock_tests).

%%% **DDD Context:** Workspace Context

-moduledoc "BT-5415: the per-class edit lock.".

-include_lib("eunit/include/eunit.hrl").

no_server_runs_the_fun_test() ->
    beamtalk_test_proc:stop_registered(beamtalk_workspace_class_lock),
    ?assertEqual(undefined, whereis(beamtalk_workspace_class_lock)),
    ?assertEqual(42, beamtalk_workspace_class_lock:with_class(<<"Foo">>, fun() -> 42 end)).

lock_test_() ->
    {foreach, fun start/0, fun stop/1, [
        fun serialises_one_class/1,
        fun waiters_are_served_in_order/1,
        fun other_classes_do_not_wait/1,
        fun is_reentrant/1,
        fun dead_holder_releases/1,
        fun raising_fun_releases/1
    ]}.

start() ->
    beamtalk_test_proc:stop_registered(beamtalk_workspace_class_lock),
    {ok, Pid} = beamtalk_workspace_class_lock:start_link(),
    unlink(Pid),
    Pid.

stop(Pid) ->
    beamtalk_test_proc:stop(Pid).

%% Many concurrent holders of one class never overlap.
serialises_one_class(_) ->
    fun() ->
        Counter = atomics:new(2, []),
        Self = self(),
        Pids = [
            spawn(fun() ->
                beamtalk_workspace_class_lock:with_class(<<"Foo">>, fun() ->
                    In = atomics:add_get(Counter, 1, 1),
                    atomics:put(Counter, 2, max(In, atomics:get(Counter, 2))),
                    erlang:yield(),
                    atomics:sub(Counter, 1, 1)
                end),
                Self ! {done, self()}
            end)
         || _ <- lists:seq(1, 20)
        ],
        [
            receive
                {done, P} -> ok
            after 5000 -> error(timeout)
            end
         || P <- Pids
        ],
        ?assertEqual(1, atomics:get(Counter, 2))
    end.

waiters_are_served_in_order(_) ->
    fun() ->
        Self = self(),
        Holder = hold(<<"Foo">>),
        Waiters = [
            begin
                W = spawn(fun() ->
                    beamtalk_workspace_class_lock:with_class(<<"Foo">>, fun() -> Self ! {got, N} end)
                end),
                wait_queued(W),
                W
            end
         || N <- lists:seq(1, 5)
        ],
        ?assertEqual(5, length(Waiters)),
        Holder ! release,
        Order = [
            receive
                {got, N} -> N
            after 5000 -> error(timeout)
            end
         || _ <- lists:seq(1, 5)
        ],
        ?assertEqual([1, 2, 3, 4, 5], Order)
    end.

other_classes_do_not_wait(_) ->
    fun() ->
        Holder = hold(<<"Foo">>),
        ?assertEqual(ok, beamtalk_workspace_class_lock:with_class(<<"Bar">>, fun() -> ok end)),
        Holder ! release
    end.

is_reentrant(_) ->
    fun() ->
        ?assertEqual(
            inner,
            beamtalk_workspace_class_lock:with_class(<<"Foo">>, fun() ->
                beamtalk_workspace_class_lock:with_classes(['Foo', <<"Bar">>], fun() -> inner end)
            end)
        ),
        %% Fully released: another process gets it at once.
        ?assertEqual(ok, in_other_process(<<"Foo">>))
    end.

dead_holder_releases(_) ->
    fun() ->
        Holder = hold(<<"Foo">>),
        exit(Holder, kill),
        ?assertEqual(ok, in_other_process(<<"Foo">>))
    end.

raising_fun_releases(_) ->
    fun() ->
        ?assertError(
            boom,
            beamtalk_workspace_class_lock:with_class(<<"Foo">>, fun() -> error(boom) end)
        ),
        ?assertEqual(ok, in_other_process(<<"Foo">>))
    end.

%%% Helpers

%% A process holding `Class` until it is sent `release`.
hold(Class) ->
    Self = self(),
    Pid = spawn(fun() ->
        beamtalk_workspace_class_lock:with_class(Class, fun() ->
            Self ! {holding, self()},
            receive
                release -> ok
            end
        end)
    end),
    receive
        {holding, Pid} -> Pid
    after 5000 -> error(holder_timeout)
    end.

%% Wait until `Pid` is blocked in its acquire call (queued behind the holder).
wait_queued(Pid) ->
    wait_queued(Pid, 200).

wait_queued(_Pid, 0) ->
    error(not_queued);
wait_queued(Pid, N) ->
    case erlang:process_info(Pid, current_function) of
        {current_function, {gen, do_call, 4}} ->
            ok;
        _ ->
            erlang:yield(),
            %% sleep: polling until the waiter's acquire call is in flight
            timer:sleep(5),
            wait_queued(Pid, N - 1)
    end.

in_other_process(Class) ->
    Self = self(),
    _ = spawn(fun() ->
        Self ! {other, beamtalk_workspace_class_lock:with_class(Class, fun() -> ok end)}
    end),
    receive
        {other, R} -> R
    after 5000 -> timeout
    end.
