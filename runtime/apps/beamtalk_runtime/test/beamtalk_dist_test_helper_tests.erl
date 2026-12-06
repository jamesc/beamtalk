%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_dist_test_helper_tests).

-moduledoc """
`beamtalk_dist_test_helper` itself (BT-5185): a peer is started with a
throwaway cookie, never this node's own, which `ps` would otherwise show.
""".

-include_lib("eunit/include/eunit.hrl").

peer_never_gets_this_nodes_cookie_test_() ->
    {timeout, 90, fun() ->
        beamtalk_dist_test_helper:ensure_distribution(),
        Own = atom_to_list(erlang:get_cookie()),
        {ok, Peer, PeerNode} = beamtalk_dist_test_helper:start_peer("bt5185_cookie"),
        try
            {ok, Args} = rpc:call(PeerNode, init, get_argument, [setcookie], 10000),
            ?assertNotEqual([], Args),
            ?assertNot(lists:member([Own], Args)),
            %% The connection works with the peer's cookie on both sides.
            ?assertEqual(pong, net_adm:ping(PeerNode))
        after
            beamtalk_dist_test_helper:stop_peer(Peer)
        end
    end}.

%% BT-5365. `heal/2` reconnects although the peer, the node with the greater
%% name, still counts a dial it made during the partition as pending: the dial
%% this node's handshake rejected, but which the peer has not reaped yet. The
%% scenario holds that state open: this node's accept loop is held while the
%% peer dials, so the peer's attempt stops at its first exchange; the peer's
%% setup process is then suspended there, and this node's half is killed. The peer releases its
%% dial (it dies on the closed socket and is reaped) only 300 ms into the
%% heal. Before the fix `heal` pinged from this node: the peer answered `nok`
%% (its pending dial wins the simultaneous connect), and the ping waited out
%% `net_setuptime` (7 s) for a dial that never came, past the 6 s budget.
heal_reconnects_past_a_pending_peer_dial_test_() ->
    {timeout, 60, fun() ->
        beamtalk_dist_test_helper:ensure_distribution(),
        %% `z`: the peer must be the node with the greater name.
        {ok, Peer, PeerNode} = beamtalk_dist_test_helper:start_peer("zbt5365_heal"),
        try
            ?assert(PeerNode > node()),
            ok = beamtalk_dist_test_helper:partition(PeerNode),
            Dial = hold_peer_dial(Peer, PeerNode),
            _ = spawn(fun() ->
                %% sleep: the peer gets round to its dead dial only later.
                timer:sleep(300),
                peer:call(Peer, erlang, send, [Dial, release])
            end),
            ok = beamtalk_dist_test_helper:heal(Peer, PeerNode),
            ?assert(lists:member(PeerNode, nodes())),
            ?assert(lists:member(node(), peer:call(Peer, erlang, nodes, [])))
        after
            beamtalk_dist_test_helper:stop_peer(Peer)
        end
    end}.

%% Leave the peer with a pending dial to this node that never reaches it, and
%% no trace of that dial here. Returns the peer-side holder; sending it
%% `release` resumes the dial, which then fails on its closed socket.
hold_peer_dial(Peer, PeerNode) ->
    Self = node(),
    Accept = accept_loop(),
    erlang:suspend_process(Accept),
    Holder =
        try
            peer:call(Peer, erlang, apply, [fun() -> spawn_dial_holder(Self) end, []])
        after
            erlang:resume_process(Accept)
        end,
    %% This node now accepts the held dial: its half (the accepting handshake,
    %% which owns the pending connection) waits for a reply the suspended peer
    %% side never sends. Kill it, as a rejected handshake ends.
    Half = beamtalk_test_wait:value(
        fun() ->
            case ets:lookup(sys_dist, PeerNode) of
                [Conn] when element(1, Conn) =:= connection, element(4, Conn) =:= pending ->
                    Owner = element(5, Conn),
                    case in_call(Owner, handshake_other_started) of
                        true -> {ok, Owner};
                        false -> pending
                    end;
                _ ->
                    pending
            end
        end,
        6000
    ),
    exit(Half, kill),
    ok = beamtalk_test_wait:until(fun() ->
        case ets:lookup(sys_dist, PeerNode) of
            [Conn] -> element(5, Conn) =/= Half;
            [] -> true
        end
    end),
    Holder.

%% Runs on the peer: dial `Node` and suspend the setup process once it waits
%% for this node's status reply (this node's accept loop is held, so it gets
%% no further). The holder keeps it suspended: a suspension ends with the
%% process that made it.
spawn_dial_holder(Node) ->
    Caller = self(),
    Holder = spawn(fun() ->
        _ = spawn(net_kernel, connect_node, [Node]),
        Setup = beamtalk_test_wait:value(
            fun() ->
                case ets:lookup(sys_dist, Node) of
                    [Conn] when element(1, Conn) =:= connection, element(4, Conn) =:= pending ->
                        Owner = element(5, Conn),
                        case in_call(Owner, recv_status) of
                            true -> {ok, Owner};
                            false -> pending
                        end;
                    _ ->
                        pending
                end
            end,
            6000
        ),
        true = erlang:suspend_process(Setup),
        Caller ! {held, self()},
        receive
            release -> erlang:resume_process(Setup)
        end
    end),
    receive
        {held, Holder} -> Holder
    end.

%% Whether `Pid` is inside `dist_util:Function`.
in_call(Pid, Function) ->
    case process_info(Pid, current_stacktrace) of
        {current_stacktrace, Stack} ->
            lists:any(fun({M, F, _, _}) -> {M, F} =:= {dist_util, Function} end, Stack);
        undefined ->
            false
    end.

%% This node's distribution accept loop (a process linked to `net_kernel`).
accept_loop() ->
    {links, Links} = process_info(whereis(net_kernel), links),
    [Accept] = [
        P
     || P <- Links,
        is_pid(P),
        {initial_call, {_, accept_loop, _}} <- [process_info(P, initial_call)]
    ],
    Accept.

%% BT-5729: two-node tests use a private epmd, never the host's shared 4369,
%% and every peer is started on the same private port.
private_epmd_port_test_() ->
    [
        ?_assertEqual(4373, beamtalk_dist_test_helper:epmd_port_from({ok, [["4373"]]})),
        ?_assertError(
            {shared_epmd_port, _}, beamtalk_dist_test_helper:epmd_port_from({ok, [["4369"]]})
        ),
        ?_assertError({shared_epmd_port, _}, beamtalk_dist_test_helper:epmd_port_from(error))
    ].

peer_uses_the_private_epmd_port_test_() ->
    {timeout, 90, fun() ->
        Port = beamtalk_dist_test_helper:epmd_port(),
        ?assertNotEqual(4369, Port),
        {ok, Peer, PeerNode} = beamtalk_dist_test_helper:start_peer("bt5729_epmd"),
        try
            %% `erl` may list it twice (from ERL_EPMD_PORT and from the
            %% argument the harness passes); every entry is the private port.
            {ok, Args} = rpc:call(PeerNode, init, get_argument, [epmd_port], 10000),
            ?assertEqual([[integer_to_list(Port)]], lists:usort(Args))
        after
            beamtalk_dist_test_helper:stop_peer(Peer)
        end
    end}.

%% BT-5865: starting a private epmd returns once that epmd answers on its
%% port, on every OS. `epmd -daemon` does not detach on Windows (erlexec
%% detaches it itself when it starts one), so starting it through os:cmd/1
%% waited on epmd forever and hung the whole EUnit run there. The test
%% starts an epmd on a port nothing listens on, so the start path runs even
%% when the suite's own epmd is already up, then stops it.
ensure_epmd_returns_once_a_new_epmd_answers_test_() ->
    {timeout, 30, fun() ->
        Port = free_port(),
        ?assertNot(beamtalk_dist_test_helper:epmd_answers(Port)),
        try
            ?assertEqual(ok, beamtalk_dist_test_helper:ensure_epmd(Port)),
            ?assert(beamtalk_dist_test_helper:epmd_answers(Port)),
            %% Idempotent: a second call finds it answering.
            ?assertEqual(ok, beamtalk_dist_test_helper:ensure_epmd(Port))
        after
            _ = os:cmd("epmd -port " ++ integer_to_list(Port) ++ " -kill")
        end
    end}.

free_port() ->
    {ok, L} = gen_tcp:listen(0, [{ip, {127, 0, 0, 1}}]),
    {ok, Port} = inet:port(L),
    ok = gen_tcp:close(L),
    Port.
