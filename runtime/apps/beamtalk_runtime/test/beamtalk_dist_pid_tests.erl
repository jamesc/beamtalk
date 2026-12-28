%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_dist_pid_tests).

-moduledoc """
Two-node tests for messages about a pid of another node (BT-6868):
`Pid>>isAlive` and `Pid>>mailboxSize`, `memory` and `stackTrace` (BT-7267), sent through the compiled stdlib class, and
`ProcessNavigation class>>from:`'s runtime entry point.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

%% The peer boots in `setup`, which has no per-test timeout.
two_node_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun({_Peer, PeerNode}) ->
        [
            {"isAlive of a living remote pid is true", fun() -> living_pid(PeerNode) end},
            {"isAlive of a dead remote pid is false", fun() -> dead_pid(PeerNode) end},
            {"mailboxSize asks the remote pid's node", fun() -> mailbox_size(PeerNode) end},
            {"memory and stackTrace ask the remote pid's node", fun() -> looks(PeerNode) end},
            {"from: a remote pid is a Result error", fun() -> from_pid(PeerNode) end},
            {"from: a remote Supervisor handle is a Result error", fun() ->
                from_supervisor(PeerNode)
            end}
        ]
    end}.

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    _ = beamtalk_dist_test_helper:ensure_distribution(),
    {ok, Peer, PeerNode} = beamtalk_dist_test_helper:start_peer("bt6868_pid"),
    {Peer, PeerNode}.

cleanup({Peer, _PeerNode}) ->
    beamtalk_dist_test_helper:stop_peer(Peer).

living_pid(PeerNode) ->
    Pid = remote_process(PeerNode),
    ?assertEqual(true, beamtalk_primitive:send(Pid, isAlive, [])),
    exit(Pid, kill).

dead_pid(PeerNode) ->
    Pid = remote_process(PeerNode),
    Ref = monitor(process, Pid),
    exit(Pid, kill),
    ?awaitMessage({'DOWN', Ref, process, Pid, killed}, 2000),
    ?assertEqual(false, beamtalk_primitive:send(Pid, isAlive, [])).

mailbox_size(PeerNode) ->
    Pid = remote_process(PeerNode),
    Size = fun() -> beamtalk_primitive:send(Pid, mailboxSize, []) end,
    ?assertEqual(0, Size()),
    Pid ! one,
    Pid ! two,
    %% The question travels the same connection as the messages, but another
    %% process of the node answers it.
    beamtalk_test_wait:until(fun() -> Size() =:= 2 end),
    Ref = monitor(process, Pid),
    exit(Pid, kill),
    ?awaitMessage({'DOWN', Ref, process, Pid, killed}, 2000),
    ?assertEqual(nil, Size()).

looks(PeerNode) ->
    Pid = remote_process(PeerNode),
    ?assert(beamtalk_primitive:send(Pid, memory, []) > 0),
    %% The process may not have reached its sleep yet.
    beamtalk_test_wait:until(fun() ->
        case beamtalk_primitive:send(Pid, stackTrace, []) of
            [#{'$beamtalk_class' := 'StackFrame', module := timer, function := sleep} | _] -> true;
            _ -> false
        end
    end),
    Ref = monitor(process, Pid),
    exit(Pid, kill),
    ?awaitMessage({'DOWN', Ref, process, Pid, killed}, 2000),
    ?assertEqual(nil, beamtalk_primitive:send(Pid, memory, [])),
    ?assertEqual(nil, beamtalk_primitive:send(Pid, stackTrace, [])).

from_pid(PeerNode) ->
    Pid = remote_process(PeerNode),
    assert_local_only(PeerNode, beamtalk_process_navigation:from(Pid)),
    exit(Pid, kill).

from_supervisor(PeerNode) ->
    SupPid = erpc:call(PeerNode, erlang, whereis, [kernel_sup]),
    Handle = {beamtalk_supervisor, 'RemoteSup', remote_sup_mod, SupPid},
    assert_local_only(PeerNode, beamtalk_process_navigation:from(Handle)).

%% A node that cannot be reached: the same answer as `anActor isAlive` gives.
unreachable_pid_is_alive_raises_node_down_test() ->
    Pid = beamtalk_dist_test_helper:unreachable_pid(bt6868_unreachable),
    ?assertBtError(node_down, 'Pid', isAlive, beamtalk_primitive:send(Pid, isAlive, [])).

unreachable_pid_raises_node_down_test() ->
    Pid = beamtalk_dist_test_helper:unreachable_pid(bt7267_unreachable),
    [
        ?assertBtError(node_down, 'Pid', Selector, beamtalk_primitive:send(Pid, Selector, []))
     || Selector <- [mailboxSize, memory, stackTrace]
    ].

%% `from:` never contacts the node, so one that is gone gives the same error.
unreachable_root_is_local_only_error_test() ->
    Pid = beamtalk_dist_test_helper:unreachable_pid(bt6868_unreachable),
    assert_local_only(node(Pid), beamtalk_process_navigation:from(Pid)).

assert_local_only(Node, Answer) ->
    ?assertMatch(
        {error, #beamtalk_error{
            kind = unsupported_operation,
            class = 'ProcessNavigation',
            selector = 'from:',
            details = #{node := Node}
        }},
        Answer
    ),
    {error, #beamtalk_error{hint = {beamtalk_string, Hint}}} = Answer,
    ?assertNotEqual(nomatch, binary:match(Hint, atom_to_binary(Node))).

remote_process(PeerNode) ->
    erlang:spawn(PeerNode, timer, sleep, [infinity]).
