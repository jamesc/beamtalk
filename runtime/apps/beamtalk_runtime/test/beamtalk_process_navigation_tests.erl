%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Actor System Context

-module(beamtalk_process_navigation_tests).

-moduledoc """
Unit tests for `beamtalk_process_navigation` — the ADR 0092 supervision-tree
introspection shim.

Phase 1 coverage:
- snapshot of a known small tree (root + worker, adjacency via parent_pid)
- a Beamtalk actor child classified `#beamtalkActor` with its behaviour class
- a deny-listed process excluded from `default` but present in `system`
- a `restarting` child represented (`kind => restarting`, `pid => nil`) without
  calling `process_info` on the `restarting` atom
- a worker pid (not a supervisor) walked without crashing
- the infra deny-list contents and `is_infra/1` predicate

Phase 2 coverage:
- foreign supervisor `#otpSupervisor` / foreign worker `#otpProcess`
- the dynamic-supervisor child cap (truncation marker + opt-in full expansion)
- `from/1,2` accepting a pid and a Supervisor handle, a non-supervisor pid
  yielding a single-node result, and structured `stale_handle` / `type_error`
- lazy guarded `status/1` (nil for a dead pid, a map for a live sys process)
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% OTP supervisor callback + worker/child start functions.
-export([init/1, start_worker/1, start_actor_worker/2, start_named_worker/2, start_child_sup/1]).
-export([start_proc_worker/0, start_proc_worker_with_child/1]).

%%====================================================================
%% Supervisor callback / worker start functions
%%====================================================================

%% Generic supervisor: init arg is {SupFlags, ChildSpecs}.
init({SupFlags, ChildSpecs}) ->
    {ok, {SupFlags, ChildSpecs}}.

%% Plain worker: links, signals readiness, then idles.
start_worker(ParentPid) ->
    Pid = erlang:spawn_link(fun() ->
        ParentPid ! {worker_ready, self()},
        idle()
    end),
    {ok, Pid}.

%% Worker that plants the `'$beamtalk_actor'` marker so it classifies as a
%% Beamtalk actor of class `ClassName`.
start_actor_worker(ParentPid, ClassName) ->
    Pid = erlang:spawn_link(fun() ->
        %% White-box: fakes the `'$beamtalk_actor'` process-dictionary marker of an actor.
        erlang:put('$beamtalk_actor', ClassName),
        ParentPid ! {worker_ready, self()},
        idle()
    end),
    {ok, Pid}.

%% Worker started as OTP starts one: `proc_lib` records its ancestors.
start_proc_worker() ->
    {ok, proc_lib:spawn_link(fun idle/0)}.

%% The same, with a process of its own that no supervisor knows.
start_proc_worker_with_child(ParentPid) ->
    {ok,
        proc_lib:spawn_link(fun() ->
            ParentPid ! {started_child, proc_lib:spawn(fun idle/0)},
            idle()
        end)}.

%% Start a nested (foreign OTP) supervisor with one plain worker child, so a
%% parent supervisor can carry a supervisor child for the nested test.
start_child_sup(_ParentPid) ->
    SupFlags = #{strategy => one_for_one, intensity => 1, period => 5},
    %% Signal readiness to THIS process (the supervisor's start fun), not the
    %% outer test pid — the inner worker's child spec links to us, so we receive
    %% its readiness here before returning {ok, SupPid}.
    Me = self(),
    {ok, SupPid} = supervisor:start_link(
        ?MODULE, {SupFlags, [worker_spec(w1, start_worker, [Me])]}
    ),
    ?awaitMessage({worker_ready, _}, 1000),
    {ok, SupPid}.

%% Worker that registers itself under `Name` before idling.
start_named_worker(ParentPid, Name) ->
    Pid = erlang:spawn_link(fun() ->
        erlang:register(Name, self()),
        ParentPid ! {worker_ready, self()},
        idle()
    end),
    {ok, Pid}.

idle() ->
    receive
        stop -> ok
    end.

%%====================================================================
%% Helpers
%%====================================================================

%% Start an anonymous one_for_one supervisor with the given child specs and wait
%% for each child to report ready.
start_supervisor(ChildSpecs) ->
    SupFlags = #{strategy => one_for_one, intensity => 1, period => 5},
    {ok, Pid} = supervisor:start_link(?MODULE, {SupFlags, ChildSpecs}),
    lists:foreach(
        fun(_) ->
            ?awaitMessage({worker_ready, _}, 1000)
        end,
        ChildSpecs
    ),
    Pid.

worker_spec(Id, StartFn, Args) ->
    #{
        id => Id,
        start => {?MODULE, StartFn, Args},
        restart => temporary,
        shutdown => brutal_kill,
        type => worker,
        modules => []
    }.

%% A fake supervisor process that answers `supervisor:which_children/1`
%% (a plain `gen_server:call(Pid, which_children, infinity)`) with a fixed
%% child list — used to deterministically exercise the `restarting` branch.
%% White-box: plants the `'$initial_call'` process-dictionary marker that makes the fake process look like an OTP supervisor to the shim's probe.
spawn_fake_supervisor(Children) ->
    spawn(fun() ->
        %% Plant the OTP supervisor marker so the shim's message-free probe
        %% (`looks_like_supervisor/1`) recognises this process and issues the
        %% `which_children` call it answers below.
        erlang:put('$initial_call', {supervisor, fake_sup, 1}),
        fake_sup_loop(Children)
    end).

fake_sup_loop(Children) ->
    receive
        {'$gen_call', From, which_children} ->
            gen_server:reply(From, Children),
            fake_sup_loop(Children);
        {'$gen_call', From, count_children} ->
            Active = length([P || {_Id, P, _T, _M} <- Children, is_pid(P)]),
            gen_server:reply(From, [
                {specs, length(Children)}, {active, Active}, {supervisors, 0}, {workers, Active}
            ]),
            fake_sup_loop(Children);
        stop ->
            ok
    end.

node_with_pid(Nodes, Pid) ->
    case lists:filter(fun(N) -> maps:get(pid, N) =:= Pid end, Nodes) of
        [Node] -> Node;
        [] -> not_found
    end.

%%====================================================================
%% Tests: flat snapshot of a known small tree
%%====================================================================

snapshot_small_tree_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Self = self(),
    SupPid = start_supervisor([worker_spec(w1, start_worker, [Self])]),
    try
        Nodes = beamtalk_process_navigation:snapshot_from_pids([SupPid], default),
        %% Root supervisor + one worker child.
        ?assertEqual(2, length(Nodes)),
        %% Pre-order: the root comes first.
        [Root | _] = Nodes,
        ?assertEqual(SupPid, maps:get(pid, Root)),
        ?assertEqual(nil, maps:get(parent_pid, Root)),
        ?assertEqual(otpSupervisor, maps:get(kind, Root)),
        ?assertEqual(1, maps:get(childCount, Root)),
        ?assertEqual('SupervisionNode', maps:get('$beamtalk_class', Root)),
        %% The worker child links back to the root via parent_pid.
        WorkerNodes = [N || N <- Nodes, maps:get(parent_pid, N) =:= SupPid],
        ?assertEqual(1, length(WorkerNodes)),
        [Worker] = WorkerNodes,
        ?assertEqual(otpProcess, maps:get(kind, Worker)),
        ?assertEqual(0, maps:get(childCount, Worker))
    after
        gen_server:stop(SupPid)
    end.

%%====================================================================
%% Tests: Beamtalk actor classification
%%====================================================================

beamtalk_actor_classified_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Self = self(),
    %% The test registers its own class, so behaviourClass resolves to a real
    %% class object without depending on stdlib state left by earlier modules.
    ClassName = start_nav_class(),
    SupPid = start_supervisor([worker_spec(a1, start_actor_worker, [Self, ClassName])]),
    try
        Nodes = beamtalk_process_navigation:snapshot_from_pids([SupPid], default),
        [Actor] = [N || N <- Nodes, maps:get(parent_pid, N) =:= SupPid],
        ?assertEqual(beamtalkActor, maps:get(kind, Actor)),
        BClass = maps:get(behaviourClass, Actor),
        ?assert(beamtalk_class_object:is_class(BClass))
    after
        gen_server:stop(SupPid),
        beamtalk_test_class:stop(ClassName)
    end.

beamtalk_actor_unknown_class_has_nil_behaviour_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Self = self(),
    SupPid = start_supervisor([
        worker_spec(a1, start_actor_worker, [Self, 'NotARegisteredClassXYZ'])
    ]),
    try
        Nodes = beamtalk_process_navigation:snapshot_from_pids([SupPid], default),
        [Actor] = [N || N <- Nodes, maps:get(parent_pid, N) =:= SupPid],
        ?assertEqual(beamtalkActor, maps:get(kind, Actor)),
        ?assertEqual(nil, maps:get(behaviourClass, Actor))
    after
        gen_server:stop(SupPid)
    end.

%%====================================================================
%% Tests: infra deny-list
%%====================================================================

infra_deny_list_contents_test() ->
    DenyList = beamtalk_process_navigation:infra_deny_list(),
    ?assert(sets:is_element(beamtalk_xref, DenyList)),
    ?assert(sets:is_element(beamtalk_workspace_changelog, DenyList)),
    ?assert(sets:is_element(beamtalk_runtime_sup, DenyList)),
    ?assert(sets:is_element(beamtalk_constructor_owner_sup, DenyList)),
    ?assertNot(sets:is_element(some_user_actor, DenyList)).

is_infra_predicate_test() ->
    %% An unregistered pid is never infra.
    ?assertNot(beamtalk_process_navigation:is_infra(self())),
    ?assertNot(beamtalk_process_navigation:is_infra(not_a_pid)).

deny_listed_process_excluded_from_default_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Self = self(),
    %% beamtalk_workspace_changelog lives in the (unstarted) workspace app, so
    %% its registered name is free in the runtime-only EUnit harness. Register a
    %% child under it: `default` must exclude it, `system` must include it.
    DenyName = beamtalk_workspace_changelog,
    case erlang:whereis(DenyName) of
        undefined ->
            SupPid = start_supervisor([
                worker_spec(plain, start_worker, [Self]),
                worker_spec(infra, start_named_worker, [Self, DenyName])
            ]),
            try
                DefaultNodes = beamtalk_process_navigation:snapshot_from_pids(
                    [SupPid], default
                ),
                SystemNodes = beamtalk_process_navigation:snapshot_from_pids(
                    [SupPid], system
                ),
                InfraPid = erlang:whereis(DenyName),
                ?assertEqual(not_found, node_with_pid(DefaultNodes, InfraPid)),
                ?assertNotEqual(not_found, node_with_pid(SystemNodes, InfraPid)),
                %% default is a strict subset here (root + plain worker).
                ?assertEqual(2, length(DefaultNodes)),
                ?assertEqual(3, length(SystemNodes))
            after
                gen_server:stop(SupPid)
            end;
        _Running ->
            %% Name already taken in this environment — skip rather than fail.
            ok
    end.

%%====================================================================
%% Tests: deny-list parity — default ⊆ system, infra filtered
%%====================================================================

%% This is the ownership mechanism (ADR 0092 Implementation §4): a new runtime
%% supervisor that should be hidden from `default` but is missing from the
%% deny-list fails CI here rather than leaking into the user-facing snapshot.
deny_list_parity_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    DefaultPids = sets:from_list(
        [maps:get(pid, N) || N <- beamtalk_process_navigation:default_snapshot()],
        [{version, 2}]
    ),
    SystemPids = sets:from_list(
        [maps:get(pid, N) || N <- beamtalk_process_navigation:system_snapshot()],
        [{version, 2}]
    ),
    %% default's node set is a subset of system's.
    ?assert(sets:is_subset(DefaultPids, SystemPids)),
    %% Each currently-running internal supervisor/worker is in `system` but
    %% filtered from `default`.
    InfraNames = [
        beamtalk_runtime_sup,
        beamtalk_ets_heir,
        beamtalk_xref,
        beamtalk_stdlib,
        beamtalk_trace_store,
        beamtalk_reactive_subprocess_sup,
        beamtalk_constructor_owner_sup,
        beamtalk_class_registrar
    ],
    lists:foreach(
        fun(Name) ->
            case erlang:whereis(Name) of
                undefined ->
                    ok;
                Pid ->
                    case Name =:= beamtalk_runtime_sup orelse under_runtime_sup(Pid) of
                        true -> ?assert(sets:is_element(Pid, SystemPids));
                        %% Started outside the supervision tree by an earlier
                        %% test module (e.g. `beamtalk_xref:start_link/0` from
                        %% a test process): not reachable from a snapshot root.
                        false -> ok
                    end,
                    ?assertNot(sets:is_element(Pid, DefaultPids))
            end
        end,
        InfraNames
    ).

%% Register the class the navigation tests above and below classify actors as.
-define(NAV_CLASS, 'BT4892NavTestClass').
-spec start_nav_class() -> atom().
start_nav_class() ->
    beamtalk_test_boot:registry(),
    beamtalk_test_class:start_or_get(?NAV_CLASS, #{
        name => ?NAV_CLASS,
        module => test_class,
        superclass => 'Object',
        instance_methods => #{},
        instance_variables => []
    }),
    ?NAV_CLASS.

%% True when `Pid` was started under `beamtalk_runtime_sup` (proc_lib records
%% the starting supervisors, by registered name, in `$ancestors`).
-spec under_runtime_sup(pid()) -> boolean().
%% White-box: reads the process's `'$ancestors'` from its dictionary to check it runs under the runtime supervisor; no public reader.
under_runtime_sup(Pid) ->
    case process_info(Pid, dictionary) of
        {dictionary, Dict} ->
            lists:member(beamtalk_runtime_sup, proplists:get_value('$ancestors', Dict, []));
        undefined ->
            false
    end.

%%====================================================================
%% Tests: order of the standalone roots
%%====================================================================

%% BT-7214: a nested supervisor that is also a standalone root (a registered
%% child of a `spawn`ed one) was walked first, and so lost its parent.
a_supervisor_is_walked_before_one_it_holds_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Parent = start_supervisor([]),
    {ok, Child} = supervisor:start_child(Parent, #{
        id => nested,
        start => {?MODULE, start_child_sup, [self()]},
        type => supervisor,
        restart => temporary
    }),
    try
        Roots = beamtalk_process_navigation:parents_first([Child, Parent]),
        ?assertEqual([Parent, Child], Roots),
        Nodes = beamtalk_process_navigation:snapshot_from_pids(Roots, system),
        ?assertEqual(Parent, maps:get(parent_pid, node_with_pid(Nodes, Child)))
    after
        beamtalk_test_proc:stop(Parent)
    end.

%% The `system` roots are the registered supervisors, in whatever order
%% `registered/0` gives. A chain of eight leaves one order in 40320 that would
%% keep every parent without the sort.
system_snapshot_keeps_the_parent_of_a_registered_supervisor_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    [Top | _] = Chain = supervisor_chain(8),
    try
        lists:foreach(
            fun(Pid) -> true = register(beamtalk_test_unique:atom("bt7214_nav"), Pid) end,
            Chain
        ),
        assert_chain_kept(Chain, beamtalk_process_navigation:system_snapshot())
    after
        beamtalk_test_proc:stop(Top)
    end.

%% The `default` roots include every supervisor instance in the `pg` group, in
%% the group's own order. Joined parent by parent, or child by child, a chain
%% keeps its parents only when the roots are sorted.
default_snapshot_keeps_the_parent_of_a_supervisor_instance_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    lists:foreach(
        fun(Order) ->
            [Top | _] = Chain = supervisor_chain(3),
            try
                lists:foreach(
                    fun(Pid) ->
                        ok = beamtalk_local_pg:join(beamtalk_supervisor_instances, Pid)
                    end,
                    Order(Chain)
                ),
                assert_chain_kept(Chain, beamtalk_process_navigation:default_snapshot())
            after
                beamtalk_test_proc:stop(Top)
            end
        end,
        [fun(Chain) -> Chain end, fun lists:reverse/1]
    ).

%% `Length` supervisors, each a child of the one before, top first.
supervisor_chain(Length) ->
    Top = start_supervisor([]),
    lists:reverse(
        lists:foldl(
            fun(N, [Parent | _] = Acc) ->
                {ok, Child} = supervisor:start_child(Parent, #{
                    id => N,
                    start => {?MODULE, start_child_sup, [self()]},
                    type => supervisor,
                    restart => temporary
                }),
                [Child | Acc]
            end,
            [Top],
            lists:seq(2, Length)
        )
    ).

assert_chain_kept([Parent, Child | Rest], Nodes) ->
    ?assertMatch(#{parent_pid := Parent}, node_with_pid(Nodes, Child)),
    assert_chain_kept([Child | Rest], Nodes);
assert_chain_kept([_], _Nodes) ->
    ok.

%%====================================================================
%% Tests: partial tree under mid-walk mutation
%%====================================================================

%% A supervisor whose child died (the snapshot's non-atomic construction races
%% with the live tree) yields a *partial* tree — the dead child is represented
%% as a leaf, never a raise (ADR 0092 §4).
partial_tree_does_not_raise_test() ->
    Dead = spawn(fun() -> ok end),
    _ = beamtalk_test_wait:dead(Dead),
    FakeSup = spawn_fake_supervisor([{child_a, Dead, worker, [some_mod]}]),
    try
        Nodes = beamtalk_process_navigation:snapshot_from_pids([FakeSup], system),
        %% No raise: the root plus the dead child both appear.
        ?assert(length(Nodes) >= 1),
        DeadNode = node_with_pid(Nodes, Dead),
        ?assertNotEqual(not_found, DeadNode),
        ?assertEqual(0, maps:get(childCount, DeadNode))
    after
        FakeSup ! stop
    end.

%%====================================================================
%% Tests: restarting child (ADR 0092 §3)
%%====================================================================

restarting_child_represented_test() ->
    FakeSup = spawn_fake_supervisor([{child_a, restarting, worker, [some_mod]}]),
    try
        Nodes = beamtalk_process_navigation:snapshot_from_pids([FakeSup], system),
        %% Root (the fake supervisor) + the restarting child.
        Restarting = [N || N <- Nodes, maps:get(kind, N) =:= restarting],
        ?assertEqual(1, length(Restarting)),
        [Node] = Restarting,
        ?assertEqual(nil, maps:get(pid, Node)),
        ?assertEqual(nil, maps:get(registeredName, Node)),
        ?assertEqual(FakeSup, maps:get(parent_pid, Node)),
        ?assertEqual(0, maps:get(childCount, Node))
    after
        FakeSup ! stop
    end.

%%====================================================================
%% Tests: a plain worker pid does not crash the walk
%%====================================================================

worker_root_does_not_crash_test() ->
    Self = self(),
    {ok, WorkerPid} = start_worker(Self),
    ?awaitMessage({worker_ready, _}, 1000),
    try
        Nodes = beamtalk_process_navigation:snapshot_from_pids([WorkerPid], system),
        ?assertEqual(1, length(Nodes)),
        [Node] = Nodes,
        ?assertEqual(otpProcess, maps:get(kind, Node)),
        ?assertEqual(0, maps:get(childCount, Node))
    after
        WorkerPid ! stop
    end.

%%====================================================================
%% Tests: foreign classification
%%====================================================================

foreign_supervisor_and_worker_classified_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Self = self(),
    %% A raw OTP supervisor (no Beamtalk class) with a plain worker child.
    SupPid = start_supervisor([worker_spec(w1, start_worker, [Self])]),
    try
        Nodes = beamtalk_process_navigation:snapshot_from_pids([SupPid], system),
        [Root | _] = Nodes,
        %% Foreign supervisor: #otpSupervisor, no Beamtalk class, no strategy.
        ?assertEqual(otpSupervisor, maps:get(kind, Root)),
        ?assertEqual(nil, maps:get(behaviourClass, Root)),
        ?assertEqual(nil, maps:get(strategy, Root)),
        ?assertEqual(nil, maps:get(restartIntensity, Root)),
        ?assertEqual(false, maps:get(truncated, Root)),
        %% Foreign worker: #otpProcess.
        [Worker] = [N || N <- Nodes, maps:get(parent_pid, N) =:= SupPid],
        ?assertEqual(otpProcess, maps:get(kind, Worker))
    after
        gen_server:stop(SupPid)
    end.

%%====================================================================
%% Tests: dynamic-supervisor child cap
%%====================================================================

child_cap_truncates_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Self = self(),
    SupPid = start_supervisor([
        worker_spec(w1, start_worker, [Self]),
        worker_spec(w2, start_worker, [Self])
    ]),
    try
        %% Limit 1 with 2 live children: the supervisor is reported truncated and
        %% its children are NOT materialised — only the root node appears.
        Nodes = beamtalk_process_navigation:snapshot_from_pids([SupPid], system, 1),
        ?assertEqual(1, length(Nodes)),
        [Root] = Nodes,
        ?assertEqual(true, maps:get(truncated, Root)),
        ?assertEqual(2, maps:get(childCount, Root)),
        %% A generous limit fully materialises the children (opt-in expansion).
        Full = beamtalk_process_navigation:snapshot_from_pids([SupPid], system, 100),
        ?assertEqual(3, length(Full)),
        [FullRoot | _] = Full,
        ?assertEqual(false, maps:get(truncated, FullRoot))
    after
        gen_server:stop(SupPid)
    end.

%%====================================================================
%% Tests: from/1,2
%%====================================================================

from_accepts_pid_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Self = self(),
    SupPid = start_supervisor([worker_spec(w1, start_worker, [Self])]),
    try
        ?assertMatch({ok, [_ | _]}, beamtalk_process_navigation:from(SupPid))
    after
        gen_server:stop(SupPid)
    end.

from_accepts_supervisor_handle_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Self = self(),
    SupPid = start_supervisor([worker_spec(w1, start_worker, [Self])]),
    Handle = {beamtalk_supervisor, 'FakeSup', fake_mod, SupPid},
    try
        {ok, Nodes} = beamtalk_process_navigation:from(Handle),
        ?assertEqual(SupPid, maps:get(pid, hd(Nodes)))
    after
        gen_server:stop(SupPid)
    end.

from_non_supervisor_pid_is_single_node_test() ->
    Self = self(),
    {ok, WorkerPid} = start_worker(Self),
    ?awaitMessage({worker_ready, _}, 1000),
    try
        {ok, Nodes} = beamtalk_process_navigation:from(WorkerPid),
        ?assertEqual(1, length(Nodes)),
        ?assertEqual(otpProcess, maps:get(kind, hd(Nodes)))
    after
        WorkerPid ! stop
    end.

from_dead_supervisor_is_stale_handle_test() ->
    DeadPid = spawn(fun() -> ok end),
    %% Ensure it is dead before the call.
    _ = beamtalk_test_wait:dead(DeadPid),
    {error, Err} = beamtalk_process_navigation:from(DeadPid),
    ?assertEqual(stale_handle, Err#beamtalk_error.kind),
    ?assertEqual('ProcessNavigation', Err#beamtalk_error.class).

from_wrong_type_is_type_error_test() ->
    {error, Err} = beamtalk_process_navigation:from(42),
    ?assertEqual(type_error, Err#beamtalk_error.kind),
    ?assertEqual('ProcessNavigation', Err#beamtalk_error.class).

%% Wait until `Pid` presents the OTP supervisor marker (`$initial_call`) in its
%% process dictionary — the message-free probe `beamtalk_process_navigation` uses
%% to recognise a supervisor. The fake supervisor plants this asynchronously, so
%% a test that lists its children must wait for the marker first.
%% White-box: reads the fake supervisor's `'$initial_call'` dictionary marker to wait until it is planted; no public reader.
wait_until_supervisor(Pid) ->
    beamtalk_test_wait:until(fun() ->
        case erlang:process_info(Pid, dictionary) of
            {dictionary, Dict} ->
                case lists:keyfind('$initial_call', 1, Dict) of
                    {'$initial_call', {supervisor, _, _}} -> true;
                    _ -> false
                end;
            _ ->
                false
        end
    end).

%%====================================================================
%% Tests: lazy guarded status
%%====================================================================

status_nil_for_dead_pid_test() ->
    DeadPid = spawn(fun() -> ok end),
    _ = beamtalk_test_wait:dead(DeadPid),
    ?assertEqual(nil, beamtalk_process_navigation:status(DeadPid)).

status_nil_for_non_pid_test() ->
    ?assertEqual(nil, beamtalk_process_navigation:status(not_a_pid)).

status_map_for_live_sys_process_test() ->
    %% A supervisor is a `sys`-compliant gen_server, so get_status returns a map.
    SupPid = start_supervisor([]),
    try
        Status = beamtalk_process_navigation:status(SupPid),
        ?assert(is_map(Status)),
        ?assertEqual(running, maps:get(sysState, Status)),
        ?assert(maps:is_key(module, Status))
    after
        gen_server:stop(SupPid)
    end.

%%====================================================================
%% Tests: node / tree accessors
%%====================================================================

%% A hand-built lite node map (the shape the shim mints), for testing the
%% adjacency accessors without a live tree.
lite_node(Pid, ParentPid, Kind) ->
    #{
        '$beamtalk_class' => 'SupervisionNode',
        pid => Pid,
        registeredName => nil,
        kind => Kind,
        behaviourClass => nil,
        childCount => 0,
        strategy => nil,
        restartIntensity => nil,
        truncated => false,
        parent_pid => ParentPid
    }.

%% A small fixed tree: root <- childA, childB; childA <- grandchild.
sample_flat_tree() ->
    Root = self(),
    ChildA = list_to_pid("<0.1.0>"),
    ChildB = list_to_pid("<0.2.0>"),
    Grand = list_to_pid("<0.3.0>"),
    [
        lite_node(Root, nil, otpSupervisor),
        lite_node(ChildA, Root, otpSupervisor),
        lite_node(ChildB, Root, otpProcess),
        lite_node(Grand, ChildA, otpProcess)
    ].

root_of_returns_parentless_node_test() ->
    Flat = sample_flat_tree(),
    Root = beamtalk_process_navigation:rootOf(Flat),
    ?assertEqual(self(), maps:get(pid, Root)),
    ?assertEqual(nil, maps:get(parent_pid, Root)),
    %% The returned root is enriched (carries the sibling set) so it navigates.
    ?assert(maps:is_key(siblings, Root)).

root_of_empty_is_nil_test() ->
    ?assertEqual(nil, beamtalk_process_navigation:rootOf([])).

enrich_attaches_siblings_test() ->
    Flat = sample_flat_tree(),
    Enriched = beamtalk_process_navigation:enrich(Flat),
    ?assertEqual(length(Flat), length(Enriched)),
    ?assert(lists:all(fun(N) -> maps:is_key(siblings, N) end, Enriched)).

children_of_returns_direct_children_test() ->
    Flat = sample_flat_tree(),
    Root = beamtalk_process_navigation:rootOf(Flat),
    Children = beamtalk_process_navigation:children(Root),
    ChildPids = lists:sort([maps:get(pid, C) || C <- Children]),
    Expected = lists:sort([list_to_pid("<0.1.0>"), list_to_pid("<0.2.0>")]),
    ?assertEqual(Expected, ChildPids),
    %% Children are enriched, so navigation chains (childA has a grandchild).
    [GrandParent] = [C || C <- Children, maps:get(pid, C) =:= list_to_pid("<0.1.0>")],
    Grandchildren = beamtalk_process_navigation:children(GrandParent),
    ?assertEqual([list_to_pid("<0.3.0>")], [maps:get(pid, G) || G <- Grandchildren]).

children_of_leaf_is_empty_test() ->
    Flat = sample_flat_tree(),
    Enriched = beamtalk_process_navigation:enrich(Flat),
    [Leaf] = [N || N <- Enriched, maps:get(pid, N) =:= list_to_pid("<0.2.0>")],
    ?assertEqual([], beamtalk_process_navigation:children(Leaf)).

parent_of_returns_parent_test() ->
    Flat = sample_flat_tree(),
    Enriched = beamtalk_process_navigation:enrich(Flat),
    [ChildA] = [N || N <- Enriched, maps:get(pid, N) =:= list_to_pid("<0.1.0>")],
    Parent = beamtalk_process_navigation:parent(ChildA),
    ?assertEqual(self(), maps:get(pid, Parent)).

parent_of_root_is_nil_test() ->
    Flat = sample_flat_tree(),
    Root = beamtalk_process_navigation:rootOf(Flat),
    ?assertEqual(nil, beamtalk_process_navigation:parent(Root)).

parent_pid_of_returns_parent_pid_directly_test() ->
    Flat = sample_flat_tree(),
    Enriched = beamtalk_process_navigation:enrich(Flat),
    [ChildA] = [N || N <- Enriched, maps:get(pid, N) =:= list_to_pid("<0.1.0>")],
    %% Direct adjacency key: the parent's pid, without resolving the parent node.
    ?assertEqual(self(), beamtalk_process_navigation:parentPid(ChildA)),
    Root = beamtalk_process_navigation:rootOf(Flat),
    ?assertEqual(nil, beamtalk_process_navigation:parentPid(Root)).

node_field_accessors_test() ->
    Node = #{
        '$beamtalk_class' => 'SupervisionNode',
        pid => self(),
        registeredName => nil,
        kind => beamtalkSupervisor,
        behaviourClass => nil,
        childCount => 2,
        strategy => oneForOne,
        restartIntensity => #{maxRestarts => 10, window => 60},
        truncated => true,
        parent_pid => nil
    },
    ?assertEqual(oneForOne, beamtalk_process_navigation:strategy(Node)),
    ?assertEqual(
        #{maxRestarts => 10, window => 60}, beamtalk_process_navigation:restartIntensity(Node)
    ),
    ?assertEqual(true, beamtalk_process_navigation:truncated(Node)).

%%====================================================================
%% Tests: supervision/1
%%====================================================================

%% Whether a supervisor starts a child again depends on how it was told to hold
%% it, for a fixed child and for one of a pool (which has no id).
supervision_says_whether_it_starts_again_test() ->
    lists:foreach(
        fun({Strategy, Restart, Expected}) ->
            Spec = (worker_spec(w1, start_proc_worker, []))#{restart => Restart},
            {ok, Sup} = supervisor:start_link(
                ?MODULE, {#{strategy => Strategy, intensity => 1, period => 5}, [Spec]}
            ),
            _ = [{ok, _} = supervisor:start_child(Sup, []) || Strategy =:= simple_one_for_one],
            [{_, Pid, _, _}] = supervisor:which_children(Sup),
            try
                ?assertEqual(
                    #{
                        <<"registeredName">> => null,
                        <<"supervisor">> => <<"process">>,
                        <<"startsAgain">> => Expected
                    },
                    beamtalk_process_navigation:supervision(Pid)
                )
            after
                gen_server:stop(Sup)
            end
        end,
        [
            {Strategy, Restart, Expected}
         || Strategy <- [one_for_one, simple_one_for_one],
            {Restart, Expected} <- [{permanent, true}, {transient, true}, {temporary, false}]
        ]
    ).

%% A process started from a supervised one is not itself held by the supervisor.
supervision_of_a_process_no_supervisor_holds_test() ->
    Self = self(),
    {ok, Sup} = supervisor:start_link(
        ?MODULE,
        {#{strategy => one_for_one, intensity => 1, period => 5}, [
            worker_spec(w1, start_proc_worker_with_child, [Self])
        ]}
    ),
    ?awaitMessage({started_child, Child}, 1000),
    try
        ?assertMatch(
            #{<<"supervisor">> := null, <<"startsAgain">> := false},
            beamtalk_process_navigation:supervision(Child)
        )
    after
        exit(Child, kill),
        gen_server:stop(Sup)
    end.

%%====================================================================
%% Tests: child_handles/1 — Inspector supervisor-aware inspection
%%====================================================================

%% A live supervisor's direct children come back as drillable rows: a Beamtalk
%% actor child carries a live `{beamtalk_object, Class, Module, Pid}` handle so
%% the Inspector can follow it as its own reference (ADR 0095).
child_handles_beamtalk_actor_child_has_live_handle_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Self = self(),
    %% The test registers its own class (see start_nav_class/0).
    ClassName = start_nav_class(),
    SupPid = start_supervisor([worker_spec(a1, start_actor_worker, [Self, ClassName])]),
    try
        {ok, Rows} = beamtalk_process_navigation:child_handles(pid_to_list(SupPid)),
        ?assertEqual(1, length(Rows)),
        [Row] = Rows,
        ?assertEqual(<<"beamtalkActor">>, maps:get(<<"kind">>, Row)),
        ?assertEqual(atom_to_binary(ClassName, utf8), maps:get(<<"className">>, Row)),
        ?assertEqual(false, maps:get(<<"isSupervisor">>, Row)),
        %% The pid is the textual form, and a live drillable handle is minted.
        ?assert(is_binary(maps:get(<<"pid">>, Row))),
        Handle = maps:get(<<"handle">>, Row),
        {ok, Module} = beamtalk_class_metadata:lookup_module(ClassName),
        ?assertMatch({beamtalk_object, ClassName, Module, _Pid}, Handle),
        {beamtalk_object, _, _, HandlePid} = Handle,
        ?assert(is_pid(HandlePid))
    after
        gen_server:stop(SupPid),
        beamtalk_test_class:stop(ClassName)
    end.

%% A supervisor whose child is itself a (foreign) supervisor lists that child
%% with the supervisor kind and a non-zero child count — the row a user would
%% drill to descend a level. With no Beamtalk class it is #otpSupervisor (handle
%% null); the live-handle minting for a Beamtalk supervisor child is asserted by
%% the actor-child test (same `child_handle/3` code path keyed on the kind tag).
child_handles_nested_supervisor_child_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Self = self(),
    OuterFlags = #{strategy => one_for_one, intensity => 1, period => 5},
    %% `start_child_sup/1` boots its inner worker and drains that worker's
    %% readiness itself before returning {ok, SupPid}, so the outer start blocks
    %% until the whole nested tree is up — no extra wait needed here.
    {ok, OuterSup} = supervisor:start_link(
        ?MODULE,
        {OuterFlags, [
            #{
                id => inner,
                start => {?MODULE, start_child_sup, [Self]},
                restart => temporary,
                shutdown => infinity,
                type => supervisor,
                modules => [?MODULE]
            }
        ]}
    ),
    try
        {ok, Rows} = beamtalk_process_navigation:child_handles(pid_to_list(OuterSup)),
        [Row] = Rows,
        ?assertEqual(<<"otpSupervisor">>, maps:get(<<"kind">>, Row)),
        ?assertEqual(true, maps:get(<<"isSupervisor">>, Row)),
        ?assertEqual(1, maps:get(<<"childCount">>, Row)),
        ?assertEqual(null, maps:get(<<"handle">>, Row))
    after
        gen_server:stop(OuterSup)
    end.

%% A foreign OTP supervisor's children render but are not drillable: no Beamtalk
%% class → `handle => null`, `className => null`.
child_handles_foreign_child_not_drillable_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Self = self(),
    SupPid = start_supervisor([worker_spec(w1, start_worker, [Self])]),
    try
        {ok, Rows} = beamtalk_process_navigation:child_handles(pid_to_list(SupPid)),
        ?assertEqual(1, length(Rows)),
        [Row] = Rows,
        ?assertEqual(<<"otpProcess">>, maps:get(<<"kind">>, Row)),
        ?assertEqual(null, maps:get(<<"handle">>, Row)),
        ?assertEqual(null, maps:get(<<"className">>, Row)),
        %% The textual pid is still carried for display.
        ?assert(is_binary(maps:get(<<"pid">>, Row)))
    after
        gen_server:stop(SupPid)
    end.

%% A child caught mid-restart is a first-class, non-drillable row: `kind =>
%% restarting`, `pid => null`, `handle => null` — never a crash on the
%% `restarting` atom (uses the fake supervisor to force the state).
child_handles_restarting_child_row_test() ->
    FakeSup = spawn_fake_supervisor([{child_a, restarting, worker, [some_mod]}]),
    %% The fake supervisor plants its `$initial_call` marker asynchronously after
    %% spawn; wait until the message-free supervisor probe (`which_children`)
    %% recognises it, so `child_handles/1` does not read an empty dictionary.
    ok = wait_until_supervisor(FakeSup),
    try
        {ok, Rows} = beamtalk_process_navigation:child_handles(pid_to_list(FakeSup)),
        ?assertEqual(1, length(Rows)),
        [Row] = Rows,
        ?assertEqual(<<"restarting">>, maps:get(<<"kind">>, Row)),
        ?assertEqual(null, maps:get(<<"pid">>, Row)),
        ?assertEqual(null, maps:get(<<"handle">>, Row)),
        ?assertEqual(false, maps:get(<<"isSupervisor">>, Row))
    after
        FakeSup ! stop
    end.

%% BT-5728: `child_handles/2` builds at most `Limit` rows and says whether it
%% cut. A not-started (`undefined`) child has no row, so it is not a cut.
child_handles_limit_builds_at_most_limit_rows_test() ->
    FakeSup = spawn_fake_supervisor([
        {child_a, restarting, worker, [some_mod]},
        {child_b, restarting, worker, [some_mod]},
        {child_c, restarting, worker, [some_mod]},
        {child_d, undefined, worker, [some_mod]}
    ]),
    ok = wait_until_supervisor(FakeSup),
    try
        PidStr = pid_to_list(FakeSup),
        {ok, Two, true} = beamtalk_process_navigation:child_handles(PidStr, 2),
        ?assertEqual(2, length(Two)),
        {ok, Three, false} = beamtalk_process_navigation:child_handles(PidStr, 3),
        ?assertEqual(3, length(Three)),
        ?assertMatch({ok, [], true}, beamtalk_process_navigation:child_handles(PidStr, 0)),
        {ok, All, false} = beamtalk_process_navigation:child_handles(PidStr, infinity),
        ?assertEqual(3, length(All))
    after
        FakeSup ! stop
    end.

%% A DynamicSupervisor (simple_one_for_one) lists its live children uniformly:
%% `which_children` returns running pids, so each becomes a child row exactly like
%% a static supervisor's child (treat static and dynamic alike).
child_handles_dynamic_supervisor_children_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Self = self(),
    SupFlags = #{strategy => simple_one_for_one, intensity => 5, period => 5},
    ChildSpec = #{
        id => dyn_worker,
        start => {?MODULE, start_worker, [Self]},
        restart => temporary,
        shutdown => brutal_kill,
        type => worker,
        modules => []
    },
    {ok, SupPid} = supervisor:start_link(?MODULE, {SupFlags, [ChildSpec]}),
    {ok, _C1} = supervisor:start_child(SupPid, []),
    {ok, _C2} = supervisor:start_child(SupPid, []),
    %% Drain readiness signals from the two started children.
    [
        ?awaitMessage({worker_ready, _}, 1000)
     || _ <- [1, 2]
    ],
    try
        {ok, Rows} = beamtalk_process_navigation:child_handles(pid_to_list(SupPid)),
        ?assertEqual(2, length(Rows)),
        lists:foreach(
            fun(Row) ->
                ?assertEqual(<<"otpProcess">>, maps:get(<<"kind">>, Row)),
                ?assert(is_binary(maps:get(<<"pid">>, Row)))
            end,
            Rows
        )
    after
        gen_server:stop(SupPid)
    end.

%% A supervisor with no running children yields an empty children list (the
%% clean empty-state path) — not an error.
child_handles_no_children_is_empty_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    SupFlags = #{strategy => one_for_one, intensity => 1, period => 5},
    {ok, SupPid} = supervisor:start_link(?MODULE, {SupFlags, []}),
    try
        ?assertEqual({ok, []}, beamtalk_process_navigation:child_handles(pid_to_list(SupPid)))
    after
        gen_server:stop(SupPid)
    end.

%% A dead/unreachable supervisor degrades to a structured `stale_handle` error —
%% never a crash (graceful handling).
child_handles_dead_supervisor_is_error_test() ->
    Dead = spawn(fun() -> ok end),
    _ = beamtalk_test_wait:dead(Dead),
    Result = beamtalk_process_navigation:child_handles(pid_to_list(Dead)),
    ?assertMatch({error, #beamtalk_error{kind = stale_handle}}, Result).

%% A malformed pid string is a structured `type_error`, guarded against the
%% `list_to_pid/1` `badarg`.
child_handles_bad_pid_is_type_error_test() ->
    Result = beamtalk_process_navigation:child_handles("not-a-pid"),
    ?assertMatch({error, #beamtalk_error{kind = type_error}}, Result).

%% A worker pid (not a supervisor) has no children — an empty list, never a
%% crash (the `which_children` probe short-circuits a non-supervisor).
child_handles_worker_pid_is_empty_test() ->
    Self = self(),
    {ok, WorkerPid} = start_worker(Self),
    ?awaitMessage({worker_ready, _}, 1000),
    try
        ?assertEqual({ok, []}, beamtalk_process_navigation:child_handles(pid_to_list(WorkerPid)))
    after
        WorkerPid ! stop
    end.
