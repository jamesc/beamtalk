%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
-module(cc_shim).
%% Concuerror does not support process_info(Pid, parent): the test records the
%% job's parent (its owner) in ETS and this answers from there.
-export([parent/1, call/2]).
parent(Pid) ->
    case ets:lookup(cc_pg, {parent, Pid}) of
        [{_, Owner}] -> {parent, Owner};
        [] -> undefined
    end.

%% Concuerror does not support the monitor/3 that OTP 28's gen_server:call uses. This is
%% the same protocol with monitor/2: a '$gen_call' to the server, its reply, or its 'DOWN'
%% as the same `exit` the real call raises.
call(Pid, Request) ->
    Ref = erlang:monitor(process, Pid),
    Pid ! {'$gen_call', {self(), Ref}, Request},
    receive
        {Ref, Reply} ->
            erlang:demonitor(Ref, [flush]),
            Reply;
        {'DOWN', Ref, process, Pid, Reason} ->
            exit({Reason, {gen_server, call, [Pid, Request]}})
    end.
