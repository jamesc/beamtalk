%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
-module(cc_class_tests).
-export([define_vs_remove/0, define_vs_kill_during_start/0, define_vs_kill_of_loaded/0]).

%% The real `beamtalk_class_builder:start_or_update/2` against a removal or a kill of the same
%% class (BT-6440; BT-6430 and BT-6433 are the contracts). The class is a model
%% (stubs/beamtalk_object_class.erl): a process that registers its name, publishes a row,
%% then answers. Every scenario asserts, on every schedule:
%%  - the define answers `{ok, _}`: neither order of the calls answers an error, and one
%%    kill or one removal can break at most one attempt, so the retry succeeds;
%%  - no half-started class: every row names its class's live process or, after a kill
%%    that came after the define, a dead one; no row is left by a start that failed.
-define(N, cc_cls).
-define(V1, #{v => 1}).
-define(V2, #{v => 2}).
-define(V2P, #{v := 2}).

setup() ->
    ets:new(cc_rows, [set, public, named_table]),
    ok.

%% A class v1 is loaded. One process defines it again (v2) while another removes it.
%% Orders: define then remove leaves nothing; remove then define leaves v2.
define_vs_remove() ->
    setup(),
    {ok, _} = beamtalk_object_class:start(?N, ?V1),
    Me = self(),
    spawn(fun() -> Me ! {defined, beamtalk_class_builder:start_or_update(?N, ?V2)} end),
    beamtalk_object_class:remove(?N),
    {ok, _} = receive {defined, R} -> R end,
    case {whereis(?N), ets:lookup(cc_rows, ?N)} of
        {undefined, []} -> ok;
        {Pid, [{?N, Pid, ?V2P}]} when is_pid(Pid) -> ok
    end,
    beamtalk_object_class:remove(?N).

%% No class exists. One process defines it while another kills "the class" at one point of
%% the start: before the name, after the name and before the row, after the row. The
%% kill-then-define order and every in-between answer `ok`; a killed `init/1` is retried.
define_vs_kill_during_start() ->
    setup(),
    Me = self(),
    spawn(fun() -> Me ! {defined, beamtalk_class_builder:start_or_update(?N, ?V2)} end),
    kill_registered(),
    {ok, _} = receive {defined, R} -> R end,
    killed_or_live(),
    %% A class still alive would block the run at its end: stop it.
    beamtalk_object_class:remove(?N).

%% A class v1 is loaded and killed while a define reloads it. Kill then define finds the
%% name free (a start); define then kill leaves the dead class's row.
define_vs_kill_of_loaded() ->
    setup(),
    {ok, V1} = beamtalk_object_class:start(?N, ?V1),
    Me = self(),
    spawn(fun() -> Me ! {defined, beamtalk_class_builder:start_or_update(?N, ?V2)} end),
    exit(V1, kill),
    {ok, _} = receive {defined, R} -> R end,
    killed_or_live(),
    %% A class still alive would block the run at its end: stop it.
    beamtalk_object_class:remove(?N).

%% Kill whatever the name is registered to, once, at this point of the run.
kill_registered() ->
    case whereis(?N) of
        undefined -> ok;
        Pid -> exit(Pid, kill)
    end.

%% After a kill: the row, if any, names the live class or one the kill took (a define that
%% finished before the kill). A row whose owner was never a class process of this run, or
%% two rows, would be a leak: the table is a set keyed by name, so one row at most.
killed_or_live() ->
    case ets:lookup(cc_rows, ?N) of
        [] -> undefined = whereis(?N);
        [{?N, Owner, ?V2P}] ->
            case whereis(?N) of
                undefined -> ok;
                Owner -> ok
            end
    end.
