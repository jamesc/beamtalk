%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
-module(cc_pg_tests).
-export([join_twice_leave_once/0, join_once_leave_once/0, member_dies_during_join_leave/0,
         reader_during_changes/0]).

%% The real `beamtalk_local_pg` over a real `pg` scope (BT-6418; build_pg.sh builds both).
%% The scope is started here, not under kernel_safe_sup, and its name put where
%% `beamtalk_local_pg` looks it up, so join/leave/local_members run unchanged. For every
%% schedule, at every snapshot of the scope (`snapshot/1`: its monitors and its table,
%% read in one step):
%%  - the join count: the table lists a member once per `join` that has run, minus once
%%    per `leave` that returned `ok`;
%%  - the table and the monitors agree: a member is listed exactly when the scope monitors
%%    it with that group, so a member whose `'DOWN'` the scope has handled is never listed
%%    and no monitor outlives the member's last group.
%% A snapshot cannot wait for a dying member's `'DOWN'` to arrive (Concuerror starves a
%% retry loop), so "the dead member is gone" is checked as that agreement.
-define(G, grp).

%% A member joins twice (one process) while another process leaves it once; then a second
%% leave.
join_twice_leave_once() ->
    {Scope, M} = setup(),
    Me = self(),
    spawn(fun() -> ok = beamtalk_local_pg:join(?G, M), ok = beamtalk_local_pg:join(?G, M), Me ! joined end),
    Left = beamtalk_local_pg:leave(?G, M),
    receive joined -> ok end,
    Count = case Left of ok -> 1; not_joined -> 2 end,
    Count = joins(snapshot(Scope), M),
    Count = length(beamtalk_local_pg:local_members(?G)),
    %% Both joins have run, so a second leave always finds the member.
    ok = beamtalk_local_pg:leave(?G, M),
    1 = Count - joins(snapshot(Scope), M),
    teardown(Scope, M).

%% A member joins once (one process) while another process leaves it once: the scope keeps
%% no monitor of a member that has no group left.
join_once_leave_once() ->
    {Scope, M} = setup(),
    Me = self(),
    spawn(fun() -> ok = beamtalk_local_pg:join(?G, M), Me ! joined end),
    Left = beamtalk_local_pg:leave(?G, M),
    receive joined -> ok end,
    Snapshot = snapshot(Scope),
    Count = case Left of ok -> 0; not_joined -> 1 end,
    Count = joins(Snapshot, M),
    Count = length(beamtalk_local_pg:local_members(?G)),
    %% `Count =:= 0` is a member with no monitor; with a join left, one with a monitor.
    Monitored = maps:is_key(M, element(3, element(1, Snapshot))),
    Monitored = (Count > 0),
    teardown(Scope, M).

%% A member dies while a join and a leave for it are in flight.
member_dies_during_join_leave() ->
    {Scope, M} = setup(),
    Me = self(),
    spawn(fun() -> ok = beamtalk_local_pg:join(?G, M), Me ! joined end),
    spawn(fun() -> Me ! {left, beamtalk_local_pg:leave(?G, M)} end),
    Ref = monitor(process, M),
    M ! stop,
    receive {'DOWN', Ref, process, M, _} -> ok end,
    receive joined -> ok end,
    receive {left, _} -> ok end,
    N = joins(snapshot(Scope), M),
    true = N =< 1,
    teardown(Scope, M).

%% A reader lists members while a join and the member's death happen.
reader_during_changes() ->
    {Scope, M} = setup(),
    Me = self(),
    spawn(fun() -> ok = beamtalk_local_pg:join(?G, M), Me ! joined end),
    spawn(fun() -> Me ! {read, beamtalk_local_pg:local_members(?G)} end),
    Ref = monitor(process, M),
    M ! stop,
    receive {'DOWN', Ref, process, M, _} -> ok end,
    receive joined -> ok end,
    receive {read, Seen} -> true = lists:all(fun(P) -> P =:= M end, Seen), true = length(Seen) =< 1 end,
    N = joins(snapshot(Scope), M),
    true = N =< 1,
    teardown(Scope, M).

setup() ->
    Scope = cc_scope,
    {ok, _} = pg:start_link(Scope),
    persistent_term:put({beamtalk_local_pg, scope}, Scope),
    M = spawn(fun() -> receive stop -> ok end end),
    {Scope, M}.

%% Kill the member and the scope (a gen_server never ends by itself, and Concuerror
%% reports a process left blocked as a deadlock).
teardown(Scope, M) ->
    Pid = whereis(Scope),
    unlink(Pid),
    exit(Pid, kill),
    exit(M, kill),
    ok.

%% The scope's state (`#state.local`: member => {monitor, groups it joined}) and its table
%% (`{Group, All, Local}`), read in one step by the `cc_state` call build_pg.sh adds to pg.
%% Checks they agree and answers how many times `M` is a member of `?G`.
joins(Scope, M) ->
    {State, Tab} = Scope,
    Local = element(3, State),
    Monitored = [{P, G} || {P, {_Ref, Gs}} <- maps:to_list(Local), G <- Gs],
    Listed = [{P, G} || {G, _All, Ps} <- Tab, P <- Ps],
    true = lists:sort(Monitored) =:= lists:sort(Listed),
    true = lists:all(fun({_Ref, Gs}) -> Gs =/= [] end, maps:values(Local)),
    true = lists:all(fun({P, _}) -> P =:= M end, Listed),
    length([x || {P, ?G} <- Listed, P =:= M]).

snapshot(Scope) -> cc_gen_server:call(Scope, cc_state, infinity).
