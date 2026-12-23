%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_process_limit).

%%% **DDD Context:** Test Support

-moduledoc """
Run code on a node that has no room for another process (BT-6884, BT-6917).

`at_limit/3` takes every free process slot, so `spawn` really raises `system_limit`, runs one
thing, and frees the slots again. Call it on a peer node with a low `+P`, never on the node
that runs the tests: `start_peer/1` starts one without distribution, and
`beamtalk_dist_test_helper:start_peer/2` takes `peer_args/0` for one with it.
""".

-export([start_peer/1, peer_args/0, at_limit/3, take_all/0, free/1]).

-doc "The `erl` arguments that give a peer the lowest process limit there is.".
-spec peer_args() -> [string()].
peer_args() ->
    ["+P", "1024"].

-doc "Start a peer with a low process limit, this node's code path and `Apps`. Not distributed.".
-spec start_peer([atom()]) -> peer:server_ref().
start_peer(Apps) ->
    Paths = lists:append([["-pa", Dir] || Dir <- code:get_path()]),
    {ok, Peer, _Node} = peer:start(#{connection => standard_io, args => peer_args() ++ Paths}),
    lists:foreach(
        fun(App) ->
            {ok, _} = peer:call(Peer, application, ensure_all_started, [App], 30000)
        end,
        Apps
    ),
    Peer.

-doc """
`{Arg, Fun(Arg)}` for `Arg = Setup()`, with room for only `Free` more processes on this
node while `Fun` runs. Another process of the node can end and make room meanwhile: such
a run proves nothing, so it is done again, with a new `Setup()`. `Fun` itself may end the
processes that `Arg` names.
""".
-spec at_limit(non_neg_integer(), fun(() -> Arg), fun((Arg) -> Result)) -> {Arg, Result}.
at_limit(Free, Setup, Fun) ->
    at_limit(Free, Setup, Fun, 50).

at_limit(_Free, _Setup, _Fun, 0) ->
    error(limit_never_held);
at_limit(Free, Setup, Fun, Attempts) ->
    Arg = Setup(),
    {Freed, Held} = lists:split(Free, take_all()),
    ok = free(Freed),
    %% All that hold a slot now, those that are exiting included. If `Free` slots are free
    %% and none of these ends, `Fun` has no more room than that.
    Present = processes(),
    Others = (Present -- Held) -- pids_in(Arg),
    Limit = erlang:system_info(process_limit),
    try {Fun(Arg), take_all()} of
        {Result, Room} ->
            Full =
                length(Present) =:= Limit - Free andalso
                    length(Room) =< Free andalso
                    lists:all(fun is_process_alive/1, Others),
            ok = free(Room ++ Held),
            case Full of
                true -> {Arg, Result};
                false -> at_limit(Free, Setup, Fun, Attempts - 1)
            end
    catch
        Class:Reason:Stack ->
            ok = free(Held),
            erlang:raise(Class, Reason, Stack)
    end.

-spec pids_in(term()) -> [pid()].
pids_in(Pid) when is_pid(Pid) -> [Pid];
pids_in([Head | Tail]) -> pids_in(Head) ++ pids_in(Tail);
pids_in(Tuple) when is_tuple(Tuple) -> pids_in(tuple_to_list(Tuple));
pids_in(_) -> [].

-doc "Take every free process slot of this node. Answers the processes that hold them.".
-spec take_all() -> [pid()].
take_all() ->
    take_all([]).

take_all(Held) ->
    try spawn(fun hold/0) of
        Pid -> take_all([Pid | Held])
    catch
        error:system_limit -> Held
    end.

-doc "End the processes `take_all/0` answered, and wait until their slots are free.".
-spec free([pid()]) -> ok.
free(Pids) ->
    Monitors = [monitor(process, Pid) || Pid <- Pids],
    [exit(Pid, kill) || Pid <- Pids],
    [
        receive
            {'DOWN', Ref, process, _, _} -> ok
        end
     || Ref <- Monitors
    ],
    ok.

hold() ->
    receive
        never -> ok
    end.
