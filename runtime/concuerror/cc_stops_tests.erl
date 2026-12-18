%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
-module(cc_stops_tests).
-export([cancel_vs_blocking_run/0, cancel_vs_finishing_run/0]).

%% The "stop before start" protocol of `beamtalk_repl_test_runs` and
%% `beamtalk_repl_test_stops` (BT-6416): the request process (this one) runs a stoppable
%% run, a second process sends `cancel-tests` for the same id. The two requests are not
%% ordered, so the cancel can land before the run registers, between its registration and
%% its start, while it works, or after it finished. Both modules are the real ones; only
%% the `pg` scope and the error constructors are stubs.
%%
%% Checked on every schedule:
%%  - no run starts once its stop was recorded: a cancel that found no member read the
%%    group before the run joined, so the stop was already recorded and the run must see it;
%%  - every started run is stopped or reported finished (never `failed`, never hangs);
%%  - cancel's reply matches: it counts the run it killed, and never more than one;
%%  - no stop record is left behind, except for a run that finished by itself before the
%%    stop (documented in the module doc: it stays for its period).

%% A run that works until killed: the cancel always ends it.
cancel_vs_blocking_run() ->
    check(fun() ->
        ets:insert(cc_started, {started}),
        receive
            never -> ok
        end
    end, blocking).

%% A run that finishes by itself, racing the cancel.
cancel_vs_finishing_run() ->
    check(fun() ->
        ets:insert(cc_started, {started}),
        {value, done}
    end, finishing).

check(Work, Kind) ->
    ets:new(cc_pg, [public, named_table, bag]),
    ets:new(cc_started, [public, named_table, bag]),
    {ok, Server} = beamtalk_repl_test_stops:start_link(),
    Me = self(),
    spawn(fun() -> Me ! {cancel, beamtalk_repl_test_runs:cancel(<<"r1">>)} end),
    Res = beamtalk_repl_test_runs:run(<<"r1">>, Work),
    N = receive
        {cancel, {value, #{<<"stopped">> := Stopped}}} -> Stopped
    end,
    Started = ets:lookup(cc_started, started) =/= [],
    Left = beamtalk_repl_test_stops:is_stopped(<<"r1">>),
    true = N =:= 0 orelse N =:= 1,
    %% A cancel that saw no run read the group before the run joined.
    true = N =/= 0 orelse not (Started andalso Res =:= {error, {err, interrupted}}),
    case {Kind, Res} of
        {_, {error, {err, interrupted}}} -> false = Left;
        {finishing, {value, done}} -> true = Started;
        _ -> error({unexpected_result, Res, N, Started, Left})
    end,
    %% The server is linked, not supervised: end it so it is not left waiting.
    exit(Server, kill),
    ok.
