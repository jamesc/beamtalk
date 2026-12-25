%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_guard_node_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
The guards of `beamtalk_class_guard` over the life of a node (BT-7120): two connected nodes, a node that starts again,
and an upgrade of the runtime's modules in a running node.
""".

-include_lib("eunit/include/eunit.hrl").

-export([upgrade/1]).

-define(CLASS, 'ClassGuardNodeFx').
%% There is no such module, so the fact doesn't hold.
-define(FACT, {class_side, ?CLASS, make, bt@class_guard_node_fx, class_make}).

%% Each node has its own classes, so each has its own guards. The nodes stay connected.
connected_nodes_test_() ->
    {setup,
        fun() ->
            _ = beamtalk_dist_test_helper:ensure_distribution(),
            [start() || _ <- [1, 2]]
        end,
        fun(Peers) -> [beamtalk_dist_test_helper:stop_peer(Peer) || {Peer, _} <- Peers] end, fun(
            [
                {_, One}, {_, Two}
            ]
        ) ->
            {inorder, [
                ?_assert(rpc:call(One, net_kernel, connect_node, [Two])),
                ?_assertEqual({none, none}, {changed(One), changed(Two)}),
                ?_assertEqual(ok, rpc:call(One, beamtalk_class_assumptions, record, [[?FACT]])),
                ?_assertEqual({true, none}, {changed(One), changed(Two)}),
                ?_assertEqual(ok, guarded(Two)),
                ?_assertEqual({true, false}, {changed(One), changed(Two)}),
                ?_assertEqual(ok, rpc:call(Two, beamtalk_class_guard, change, [?CLASS, test])),
                ?_assertEqual({true, true}, {changed(One), changed(Two)})
            ]}
        end}.

%% Nothing of the change is kept: the modules that load give their facts again.
restart_test_() ->
    {timeout, 60, fun() ->
        _ = beamtalk_dist_test_helper:ensure_distribution(),
        lists:foreach(
            fun(_) ->
                {Peer, Node} = start(),
                try
                    ?assertEqual(none, changed(Node)),
                    ok = rpc:call(Node, beamtalk_class_assumptions, record, [[?FACT]]),
                    ?assert(changed(Node))
                after
                    beamtalk_dist_test_helper:stop_peer(Peer)
                end
            end,
            [first, again]
        )
    end}.

%% What `release_handler` does with the instructions of an `.appup`. The guards aren't in any
%% application, so none can list them, and loading what makes them changes no answer.
upgrade_test_() ->
    {setup,
        fun() ->
            _ = beamtalk_dist_test_helper:ensure_distribution(),
            {Peer, Node} = start(),
            {ok, _} = rpc:call(Node, application, ensure_all_started, [sasl]),
            {Peer, Node}
        end,
        fun({Peer, _}) -> beamtalk_dist_test_helper:stop_peer(Peer) end, fun({_, Node}) ->
            Modules = [
                beamtalk_class_guard, beamtalk_class_assumptions, beamtalk_superclass_module
            ],
            {inorder, [
                ?_assertEqual(ok, guarded(Node)),
                ?_assertEqual({ok, []}, upgrade(Node, Modules)),
                ?_assertEqual(false, changed(Node)),
                ?_assertEqual(ok, rpc:call(Node, beamtalk_class_guard, change, [?CLASS, test])),
                ?_assertEqual({ok, []}, upgrade(Node, Modules)),
                ?_assert(changed(Node)),
                ?_assertEqual(ok, guarded(Node)),
                ?_assert(changed(Node))
            ]}
        end}.

start() ->
    {ok, Peer, Node} = beamtalk_dist_test_helper:start_peer("beamtalk_class_guard"),
    {Peer, Node}.

changed(Node) -> rpc:call(Node, beamtalk_class_guard, has_changed, [?CLASS]).

%% A module is loaded that relies on where the class is.
guarded(Node) -> rpc:call(Node, beamtalk_class_assumptions, record, [[{module, ?CLASS}]]).

upgrade(Node, Modules) -> rpc:call(Node, ?MODULE, upgrade, [Modules]).

upgrade(Modules) ->
    App = beamtalk_runtime,
    {ok, Vsn} = application:get_key(App, vsn),
    Dir = filename:dirname(filename:dirname(filename:absname(code:which(beamtalk_runtime_app)))),
    Load = [{load, {Module, brutal_purge, brutal_purge}} || Module <- Modules],
    Script = [{load_object_code, {App, Vsn, Modules}}, point_of_no_return | Load],
    %% A failed instruction is a value here, not an exit.
    case release_handler:eval_appup_script(App, Vsn, Dir, Script) of
        {'EXIT', {'EXIT', {Why, _Stack}}} -> {failed, Why};
        Answer -> Answer
    end.
