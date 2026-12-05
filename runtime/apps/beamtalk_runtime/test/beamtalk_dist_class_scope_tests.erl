%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_dist_class_scope_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
Two-node EUnit tests for node-local class, supervisor-instance and REPL-shell
groups (BT-5192, BT-5729).

The `beamtalk_repl_shells` group uses `pg`'s default scope, which `pg`
synchronises with every connected node, so its reads take the local members
only. The `beamtalk_classes` and `beamtalk_supervisor_instances` groups live in
the node-local scope (`beamtalk_local_pg`), which no peer replicates:

1. `all_classes/0`, `live_class_entries/0` and `user_classes/0` on this node
   list none of the peer's class processes (before BT-5192 they listed them and
   resolved each with a blocking `gen_server:call`), and `SystemNavigation`'s
   liveness probe (`beamtalk_interface:liveClassName/1`) does not call into a
   peer's class process.
2. A class removal published on this node does not reach a shell that joined
   `beamtalk_repl_shells` on the peer (before BT-5192 it was broadcast to it).
3. Class and supervisor-instance membership is not replicated in either
   direction (BT-5729): before, both groups were in the default scope, so every
   class pid was copied to every peer and re-sent at each connect.

A test that needs `pg` to have synced first waits on a probe the peer joins to
a default-scope group after its own joins: `pg` delivers one scope's updates
from a node in order, so once the probe is visible every earlier default-scope
join is too, and a pass cannot come from `pg` not having caught up yet. The
probe says nothing about the node-local scope; test 3 first asserts that the
two nodes' node-local scopes have different names, which is what keeps `pg`
from ever syncing them (no peer runs a scope of this node's name).
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").
-include("beamtalk_supervisor_internal.hrl").

-export([remote_shell_loop/1, remote_member_loop/2]).

%% A default-scope group the sync probes join (see the moduledoc).
-define(SYNC_GROUP, bt5729_sync_probe).

setup() ->
    {ok, Peer, PeerNode} = beamtalk_dist_test_helper:start_peer("bt5192_class_scope"),
    {ok, _Started} = beamtalk_test_boot:start_app(beamtalk_runtime),
    {Peer, PeerNode}.

cleanup({Peer, _PeerNode}) ->
    beamtalk_dist_test_helper:stop_peer(Peer).

class_scope_test_() ->
    {timeout, 60,
        {setup, fun setup/0, fun cleanup/1, fun({_Peer, PeerNode}) ->
            [
                {"class enumeration on this node excludes the peer's classes", fun() ->
                    class_enumeration_excludes_peer_classes(PeerNode)
                end},
                {"a class removal here is not broadcast to the peer's REPL shells", fun() ->
                    class_removal_does_not_reach_peer_shells(PeerNode)
                end},
                {"class and supervisor groups are not replicated to or from the peer", fun() ->
                    class_groups_not_replicated(PeerNode)
                end}
            ]
        end}}.

%%====================================================================
%% 1. Class enumeration is node-local
%%====================================================================

class_enumeration_excludes_peer_classes(PeerNode) ->
    ClassName = 'BT5192PeerOnlyClass',
    ClassInfo = #{superclass => none, methods => #{}, class_methods => #{}},
    %% `start/2` puts the class under the peer's `beamtalk_class_sup`, so it
    %% outlives the rpc process.
    {ok, RemotePid} = rpc:call(PeerNode, beamtalk_object_class, start, [ClassName, ClassInfo]),
    try
        ?assertEqual(PeerNode, node(RemotePid)),
        %% Readiness: everything the peer joined before its probe has synced.
        await_peer_sync(PeerNode),
        ?assertNot(lists:member(RemotePid, beamtalk_class_registry:all_classes())),
        ?assertEqual(
            [],
            [
                E
             || {_, _, Pid} = E <- beamtalk_class_registry:live_class_entries(),
                node(Pid) =/= node()
            ]
        ),
        %% `user_classes/0` filters `all_classes/0` (a peer class with no source
        %% file would be dropped by it either way, so it is covered through
        %% `all_classes/0` above, not asserted separately).
        %% SystemNavigation's per-class liveness probe never calls into a
        %% peer's class process: before BT-5192 it answered the peer class's
        %% name by `gen_server:call`.
        RemoteClassObj = #beamtalk_object{
            class = 'BT5192PeerOnlyClass class', class_mod = undefined, pid = RemotePid
        },
        ?assertEqual(nil, beamtalk_interface:liveClassName(RemoteClassObj)),
        %% And every member listed is this node's own.
        ?assertEqual(
            [], [P || P <- beamtalk_class_registry:all_classes(), node(P) =/= node()]
        )
    after
        rpc:call(PeerNode, gen_server, stop, [RemotePid])
    end.

%%====================================================================
%% 2. Class-removed broadcast is node-local
%%====================================================================

class_removal_does_not_reach_peer_shells(PeerNode) ->
    RemoteShell = rpc:call(PeerNode, erlang, spawn, [?MODULE, remote_shell_loop, [self()]]),
    ?assert(is_pid(RemoteShell)),
    ?awaitMessage({joined, RemoteShell}),
    try
        %% Readiness: pg on this node has synced the peer's shell.
        ok = beamtalk_test_wait:until(fun() ->
            lists:member(RemoteShell, pg:get_members(beamtalk_repl_shells))
        end),
        ok = beamtalk_behaviour_intrinsics:publish_class_removed(
            'BT5192RemovedClass', bt5192_removed_class
        ),
        %% Signals from one process to another arrive in send order, so the
        %% marker reaches the peer shell after any broadcast this process sent
        %% it; the shell forwards everything it gets, in order.
        RemoteShell ! marker,
        receive
            {forwarded, RemoteShell, marker} ->
                ok;
            {forwarded, RemoteShell, {class_removed, _, _} = Msg} ->
                erlang:error({class_removed_reached_peer_shell, Msg})
        after 5000 ->
            erlang:error(peer_shell_marker_timeout)
        end
    after
        RemoteShell ! stop
    end.

%%====================================================================
%% 3. Class and supervisor-instance groups are not replicated (BT-5729)
%%====================================================================

class_groups_not_replicated(PeerNode) ->
    %% The node-local scopes cannot sync only because their names differ.
    PeerScope = rpc:call(PeerNode, beamtalk_local_pg, scope, []),
    ?assertNotEqual(beamtalk_local_pg:scope(), PeerScope),
    %% Peer → here: a class process and a top-level supervisor instance on the
    %% peer, each joined by the runtime's own code.
    ClassInfo = #{superclass => none, methods => #{}, class_methods => #{}},
    {ok, RemoteClass} = rpc:call(
        PeerNode, beamtalk_object_class, start, ['BT5729PeerClass', ClassInfo]
    ),
    RemoteSup = rpc:call(PeerNode, erlang, spawn, [?MODULE, remote_member_loop, [self(), sup]]),
    ?awaitMessage({joined, RemoteSup}),
    try
        %% Sanity: the peer lists both in its own (node-local) groups.
        ?assert(
            lists:member(
                RemoteClass, rpc:call(PeerNode, beamtalk_class_registry, all_classes, [])
            )
        ),
        ?assert(
            lists:member(RemoteSup, rpc:call(PeerNode, beamtalk_supervisor, instance_pids, []))
        ),
        await_peer_sync(PeerNode),
        %% Nothing of the peer's reached this node, in any scope it could be in.
        Here = [
            pg:get_members(beamtalk_classes),
            pg:get_members(?INSTANCES_GROUP),
            pg:get_members(beamtalk_local_pg:scope(), beamtalk_classes),
            pg:get_members(beamtalk_local_pg:scope(), ?INSTANCES_GROUP)
        ],
        ?assertEqual([[], [], [], []], [[P || P <- Ps, node(P) =:= PeerNode] || Ps <- Here]),

        %% Here → peer: this node's own classes (the runtime's stub classes at
        %% least) never reach the peer's view.
        Local = beamtalk_class_registry:all_classes(),
        ?assertNotEqual([], Local),
        await_sync_on(PeerNode),
        There = [
            rpc:call(PeerNode, pg, get_members, [beamtalk_classes]),
            rpc:call(PeerNode, pg, get_members, [PeerScope, beamtalk_classes])
        ],
        Node = node(),
        ?assertEqual([[], []], [[P || P <- Ps, node(P) =:= Node] || Ps <- There])
    after
        RemoteSup ! stop,
        rpc:call(PeerNode, gen_server, stop, [RemoteClass])
    end.

%% Wait until this node has synced every default-scope join the peer made
%% before this call: the peer joins a fresh probe, which `pg` delivers after
%% them.
await_peer_sync(PeerNode) ->
    Probe = rpc:call(PeerNode, erlang, spawn, [?MODULE, remote_member_loop, [self(), probe]]),
    ?awaitMessage({joined, Probe}),
    try
        ok = beamtalk_test_wait:until(fun() ->
            lists:member(Probe, pg:get_members(?SYNC_GROUP))
        end)
    after
        Probe ! stop
    end.

%% The same in the other direction: the peer has synced this node's earlier
%% default-scope joins.
await_sync_on(PeerNode) ->
    Probe = spawn(fun() ->
        ok = pg:join(?SYNC_GROUP, self()),
        receive
            stop -> ok
        end
    end),
    try
        ok = beamtalk_test_wait:until(fun() ->
            lists:member(Probe, rpc:call(PeerNode, pg, get_members, [?SYNC_GROUP]))
        end)
    after
        Probe ! stop
    end.

-doc """
A process on the peer that joins a group, reports `{joined, Self}` and waits
for `stop`: `probe` joins the default-scope sync group; `sup` joins the
supervisor-instance group the way a top-level supervisor's `init/1` does.
""".
-spec remote_member_loop(pid(), probe | sup) -> ok.
remote_member_loop(Collector, Kind) ->
    case Kind of
        probe ->
            ok = pg:join(?SYNC_GROUP, self());
        sup ->
            _ = beamtalk_supervisor_init_config:begin_init(
                ?MODULE, 'BT5729PeerSup', {?TOP_LEVEL_TAG, []}
            )
    end,
    Collector ! {joined, self()},
    receive
        stop -> ok
    end.

-doc "A stand-in REPL shell on the peer: joins the group, forwards every message.".
-spec remote_shell_loop(pid()) -> ok.
remote_shell_loop(Collector) ->
    ok = pg:join(beamtalk_repl_shells, self()),
    Collector ! {joined, self()},
    remote_shell_forward(Collector).

remote_shell_forward(Collector) ->
    receive
        stop ->
            ok;
        Msg ->
            Collector ! {forwarded, self(), Msg},
            remote_shell_forward(Collector)
    end.
