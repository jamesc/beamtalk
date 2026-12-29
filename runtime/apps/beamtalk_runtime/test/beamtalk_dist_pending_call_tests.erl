%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_dist_pending_call_tests).

%%% **DDD Context:** Actor System Context

-moduledoc """
A `PendingCall` (ADR 0168) to compiled actors on another, connected node, and what
it answers when that node goes away. The requests take the wire encoding of a sync
send, so its codec is covered by `beamtalk_dist_wire_compiled_actor_tests`.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

-export([handle_cast/2]).

setup() ->
    {ok, Peer, PeerNode} = beamtalk_dist_test_helper:start_peer("bt6742_pending"),
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    [
        ok = rpc:call(Node, beamtalk_dist_wire_tests, ensure_fixture_loaded, [Base, Class])
     || {Base, Class} <- [
            {arithmetic_actor, 'ArithmeticActor'},
            {wire_block_actor, 'WireBlockActor'},
            {shape_chain_cart, 'ShapeChainCart'}
        ],
        Node <- [node(), PeerNode]
    ],
    {Peer, PeerNode}.

cleanup({Peer, PeerNode}) ->
    try
        beamtalk_dist_test_helper:heal(Peer, PeerNode)
    catch
        _:_ -> ok
    end,
    beamtalk_dist_test_helper:stop_peer(Peer).

pending_call_test_() ->
    {timeout, 60,
        {setup, fun setup/0, fun cleanup/1, fun({Peer, PeerNode}) ->
            [
                {"value, state and error of a compiled actor", fun() -> answers(PeerNode) end},
                {"a name on the other node, held and not", fun() -> names(PeerNode) end},
                {"an argument that can't leave this node raises at once", fun() ->
                    unencodable_argument(PeerNode)
                end},
                {"an answer that can't be sent or decoded is an error", fun() ->
                    unencodable_answer(PeerNode)
                end},
                {"the receiver stops while it works", fun() -> stopped(PeerNode) end},
                {"an actor asks one on the other node", fun() -> asked(PeerNode) end},
                {"the node goes away: node_down, and no late answer", fun() ->
                    partitioned(Peer, PeerNode)
                end},
                {"a node that never answered", fun unreachable/0}
            ]
        end}}.

remote(PeerNode, Class) ->
    {ok, Pid} = beamtalk_actor_remote:remote_spawn(PeerNode, Class, undefined, 'spawnOn:'),
    ?assertEqual(PeerNode, node(Pid)),
    Pid.

actor(Ref) -> #beamtalk_object{class = 'ArithmeticActor', class_mod = none, pid = Ref}.

answer(Call) ->
    receive
        Msg -> beamtalk_pending_call:'answerIn'(Call, Msg)
    after 4000 -> no_message
    end.

ask(Ref, Selector, Args) ->
    answer(beamtalk_pending_call:send(Selector, actor(Ref), Args)).

error_of(#{'isOk' := false, 'errReason' := #{error := #beamtalk_error{} = Error}}) -> Error.

answers(PeerNode) ->
    Pid = remote(PeerNode, 'ArithmeticActor'),
    ?assertMatch(#{'isOk' := true, 'okValue' := 1}, ask(Pid, increment, [])),
    ?assertMatch(#{'isOk' := true, 'okValue' := 2}, ask(Pid, increment, [])),
    ?assertMatch(#{'isOk' := false}, ask(Pid, 'divide:', [0])),
    ?assertMatch(
        #beamtalk_error{kind = does_not_understand}, error_of(ask(Pid, 'noSuchThing', []))
    ),
    ?assertMatch(#{'okValue' := 2}, ask(Pid, getValue, [])),
    rpc:call(PeerNode, gen_server, stop, [Pid]).

names(PeerNode) ->
    Pid = remote(PeerNode, 'ArithmeticActor'),
    Name = beamtalk_test_unique:atom("pending_call_remote"),
    true = rpc:call(PeerNode, erlang, register, [Name, Pid]),
    ?assertMatch(#{'okValue' := 1}, ask({registered, Name, PeerNode}, increment, [])),
    rpc:call(PeerNode, gen_server, stop, [Pid]),
    ?assertMatch(
        #beamtalk_error{kind = no_such_process},
        error_of(ask({registered, Name, PeerNode}, increment, []))
    ).

unencodable_argument(PeerNode) ->
    Pid = remote(PeerNode, 'ArithmeticActor'),
    Local = beamtalk_pending_call:send(getValue, actor(Pid)),
    %% A PendingCall is itself bound to its process.
    ?assertBtError(not_serialisable, beamtalk_pending_call:send('divide:', actor(Pid), [Local])),
    ?assertMatch(#{'okValue' := 0}, answer(Local)),
    ?assertNoMessage(_, 0),
    rpc:call(PeerNode, gen_server, stop, [Pid]).

unencodable_answer(PeerNode) ->
    Pid = remote(PeerNode, 'WireBlockActor'),
    ?assertMatch(#beamtalk_error{kind = not_serialisable}, error_of(ask(Pid, makeHandle, []))),
    rpc:call(PeerNode, gen_server, stop, [Pid]),
    %% A value of a newer shape version than this node knows.
    {ok, Ahead} = rpc:call(PeerNode, test_wire_actor, start, [0]),
    ?assertMatch(
        #beamtalk_error{kind = shape_version_ahead, details = #{direction := reply}},
        error_of(ask(Ahead, shapeAheadReply, []))
    ),
    rpc:call(PeerNode, gen_server, stop, [Ahead]).

stopped(PeerNode) ->
    Pid = remote(PeerNode, 'ArithmeticActor'),
    %% Not `erlang:suspend_process/1`: it ends with the process that called it, here the `rpc` one.
    ok = sys:suspend(Pid),
    Call = beamtalk_pending_call:send(getValue, actor(Pid)),
    exit(Pid, kill),
    ?assertMatch(#beamtalk_error{kind = actor_dead}, error_of(answer(Call))).

%% `(self ask: actor then: #answered:) getValue` (ADR 0172 §4), this process as the
%% actor. The lost node is `partitioned/2`: both read the answer with the same code.
asked(PeerNode) ->
    Pid = remote(PeerNode, 'ArithmeticActor'),
    Me = #beamtalk_object{class = 'Asker', class_mod = ?MODULE, pid = self()},
    State = #{?BT_CLASS_TAG_KEY => 'Asker', ?BT_CLASS_MOD_KEY => ?MODULE},
    Ask = fun(Selector, Args) ->
        %% White-box: a method of the actor runs while its state is installed.
        Saved = beamtalk_actor_state:install(State),
        try
            beamtalk_pending_call:ask(Me, actor(Pid), 'answered:', [], Selector, Args)
        after
            beamtalk_actor_state:uninstall(Saved)
        end
    end,
    Answered = fun() ->
        receive
            Msg ->
                {noreply, {handled, 'answered:', [Answer]}} =
                    beamtalk_actor:handle_info(Msg, State),
                Answer
        after 4000 -> error(no_message)
        end
    end,
    Call = Ask(increment, []),
    ?assertMatch(#{'isOk' := true, 'okValue' := 1}, Answered()),
    %% A question is bound to its actor, as any PendingCall.
    ?assertBtError(not_serialisable, Ask('divide:', [Call])),
    ok = sys:suspend(Pid),
    _ = Ask(getValue, []),
    exit(Pid, kill),
    ?assertMatch(#beamtalk_error{kind = actor_dead}, error_of(Answered())),
    ?assertNoMessage(_, 0).

handle_cast({cast, Selector, Args, _Ctx}, _State) ->
    {noreply, {handled, Selector, Args}}.

partitioned(Peer, PeerNode) ->
    Pid = remote(PeerNode, 'ArithmeticActor'),
    %% `sys:suspend` leaves the request in the actor's mailbox until it resumes.
    ok = sys:suspend(Pid),
    Call = beamtalk_pending_call:send(getValue, actor(Pid)),
    ok = beamtalk_dist_test_helper:partition(PeerNode),
    ?assertMatch(#beamtalk_error{kind = node_down}, error_of(answer(Call))),
    ok = beamtalk_dist_test_helper:heal(Peer, PeerNode),
    ok = sys:resume(Pid),
    %% Answered after the request that waited, so a late answer would be here first.
    ?assertMatch(#{'okValue' := 0}, ask(Pid, getValue, [])),
    ?assertNoMessage(_, 0),
    rpc:call(PeerNode, gen_server, stop, [Pid]).

unreachable() ->
    Pid = beamtalk_dist_test_helper:unreachable_pid(bt6742_never_started),
    ?assertMatch(#beamtalk_error{kind = node_down}, error_of(ask(Pid, getValue, []))),
    ?assertMatch(
        #beamtalk_error{kind = node_down},
        error_of(ask({registered, some_name, node(Pid)}, getValue, []))
    ).

%% Loading a compiled class defines classes that must not outlive this suite.
eunit_wrapper_(Tests) -> beamtalk_test_class_teardown:leak_free(Tests).
