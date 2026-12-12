%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_local_pg_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
In-node tests for the public API of `beamtalk_local_pg` (BT-6029).

`beamtalk_dist_local_pg_tests` covers the scope's lifecycle on a throwaway
peer node, which the cover tool does not instrument. These tests run on the
shared test node, so none of them stops or restarts the scope: that would
drop every class registration. Each test joins a group of its own (a fresh
reference) so tests cannot see one another's members.
""".

-include_lib("eunit/include/eunit.hrl").

new_group() ->
    {bt6029_group, make_ref()}.

%% A process that stays alive until told to stop.
spawn_member() ->
    spawn(fun() ->
        receive
            stop -> ok
        end
    end).

stop_member(Pid) ->
    Ref = monitor(process, Pid),
    Pid ! stop,
    receive
        {'DOWN', Ref, process, Pid, _} -> ok
    end.

scope_test() ->
    ok = beamtalk_local_pg:ensure_started(),
    Scope = beamtalk_local_pg:scope(),
    ?assert(is_atom(Scope)),
    ?assertEqual(Scope, beamtalk_local_pg:scope()),
    ?assertMatch(<<"beamtalk_local_pg_", _/binary>>, atom_to_binary(Scope, utf8)),
    ?assertEqual(whereis(Scope), beamtalk_local_pg:whereis_scope()),
    ?assert(is_pid(beamtalk_local_pg:whereis_scope())).

ensure_started_is_idempotent_test() ->
    ok = beamtalk_local_pg:ensure_started(),
    Pid = beamtalk_local_pg:whereis_scope(),
    ?assertEqual(ok, beamtalk_local_pg:ensure_started()),
    ?assertEqual(Pid, beamtalk_local_pg:whereis_scope()).

start_reports_running_scope_test() ->
    ok = beamtalk_local_pg:ensure_started(),
    Pid = beamtalk_local_pg:whereis_scope(),
    ?assertEqual({error, {already_started, Pid}}, beamtalk_local_pg:start()).

join_and_leave_test() ->
    ok = beamtalk_local_pg:ensure_started(),
    Group = new_group(),
    Member = spawn_member(),
    ?assertEqual([], beamtalk_local_pg:local_members(Group)),
    ?assertEqual(ok, beamtalk_local_pg:join(Group, Member)),
    ?assertEqual([Member], beamtalk_local_pg:local_members(Group)),
    ?assertEqual(ok, beamtalk_local_pg:leave(Group, Member)),
    ?assertEqual([], beamtalk_local_pg:local_members(Group)),
    stop_member(Member).

leave_non_member_test() ->
    ok = beamtalk_local_pg:ensure_started(),
    Group = new_group(),
    Member = spawn_member(),
    ?assertEqual(not_joined, beamtalk_local_pg:leave(Group, Member)),
    %% Leaving twice: the second leave is not a membership either.
    ok = beamtalk_local_pg:join(Group, Member),
    ?assertEqual(ok, beamtalk_local_pg:leave(Group, Member)),
    ?assertEqual(not_joined, beamtalk_local_pg:leave(Group, Member)),
    stop_member(Member).

unknown_group_has_no_members_test() ->
    ok = beamtalk_local_pg:ensure_started(),
    ?assertEqual([], beamtalk_local_pg:local_members(new_group())).

multiple_members_test() ->
    ok = beamtalk_local_pg:ensure_started(),
    Group = new_group(),
    A = spawn_member(),
    B = spawn_member(),
    ok = beamtalk_local_pg:join(Group, A),
    ok = beamtalk_local_pg:join(Group, B),
    ?assertEqual(lists:sort([A, B]), lists:sort(beamtalk_local_pg:local_members(Group))),
    ok = beamtalk_local_pg:leave(Group, A),
    ?assertEqual([B], beamtalk_local_pg:local_members(Group)),
    stop_member(A),
    stop_member(B).

member_removed_when_process_exits_test() ->
    ok = beamtalk_local_pg:ensure_started(),
    Group = new_group(),
    Member = spawn_member(),
    ok = beamtalk_local_pg:join(Group, Member),
    ?assertEqual([Member], beamtalk_local_pg:local_members(Group)),
    stop_member(Member),
    %% `pg` drops the member when it handles the process's 'DOWN', which is
    %% asynchronous to this test's own 'DOWN'.
    beamtalk_test_wait:until(fun() -> beamtalk_local_pg:local_members(Group) =:= [] end).

default_scope_test() ->
    ?assertEqual(ok, beamtalk_local_pg:ensure_default_started()),
    ?assertEqual(ok, beamtalk_local_pg:ensure_default_started()),
    ?assert(is_boolean(beamtalk_local_pg:owns_default_scope())).
