%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_dist_failure_class_tests).

%%% **DDD Context:** Actor System Context

-moduledoc """
BT-5729: one error class for a remote failure, whatever the selector, the
send path or tracing (ADR 0126 §7.1).

A table of sends to an actor on a peer node, by remote pid and by
`{registered, Name, Node}` ref: `isAlive`, `kill`, `stop`, `monitor` and an
ordinary send. Every row runs
under each failure condition, with dispatch events off and on (`Tracing
enable` turns them on, and a direct registered send then resolves first):

- the peer is **silent** (its OS process is stopped with `SIGSTOP`, so the
  connection stays up and nothing answers) → `timeout`;
- the peer is **partitioned** (`beamtalk_dist_test_helper:partition/1`) →
  `node_down`.

Each condition's rows run in parallel, so the silent rows cost one remote
timeout, not one each.

`monitor` on a remote pid makes no remote call (the `'DOWN'` carries
`noconnection`), so it has no row; on a ref it resolves the name first.
`SIGSTOP` needs a Unix host; these tests are skipped on Windows.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").

setup() ->
    {ok, Peer, PeerNode} = beamtalk_dist_test_helper:start_peer("bt5729_failure_class"),
    {ok, _Started} = beamtalk_test_boot:start_app(beamtalk_runtime),
    OsPid = rpc:call(PeerNode, os, getpid, []),
    {Peer, PeerNode, OsPid}.

cleanup({Peer, PeerNode, OsPid}) ->
    %% A failed test can leave the peer stopped or partitioned; never leak it.
    resume(OsPid),
    _ = beamtalk_telemetry:disable_dispatch_events(),
    try
        beamtalk_dist_test_helper:heal(Peer, PeerNode)
    catch
        _:_ -> ok
    end,
    beamtalk_dist_test_helper:stop_peer(Peer).

failure_class_test_() ->
    case os:type() of
        {win32, _} ->
            [];
        _ ->
            {timeout, 300,
                {setup, fun setup/0, fun cleanup/1, fun({Peer, PeerNode, OsPid}) ->
                    [
                        {timeout, 120,
                            {"a silent node is timeout for every selector and path", fun() ->
                                silent_node_is_timeout(PeerNode, OsPid)
                            end}},
                        {timeout, 120,
                            {"a partitioned node is node_down for every selector and path", fun() ->
                                    partitioned_node_is_node_down(Peer, PeerNode)
                                end}}
                    ]
                end}}
    end.

%%====================================================================
%% The table
%%====================================================================

%% Every row: {Label, Send}. `Send` gets the target (a remote pid or a
%% `{registered, Name, Node}` ref) and answers its result or raises.
rows() ->
    [
        {"sync isAlive", fun(T) -> beamtalk_actor:sync_send(T, isAlive, []) end},
        {"sync kill", fun(T) -> beamtalk_actor:sync_send(T, kill, []) end},
        {"sync stop", fun(T) -> beamtalk_actor:sync_send(T, stop, []) end},
        {"sync stopWith:", fun(T) -> beamtalk_actor:sync_send(T, 'stopWith:', [normal]) end},
        {"sync stopWith:timeout:", fun(T) ->
            beamtalk_actor:sync_send(T, 'stopWith:timeout:', [normal, 5000])
        end},
        {"sync send", fun(T) -> beamtalk_actor:sync_send(T, getValue, []) end},
        {"sync send with timeout", fun(T) ->
            beamtalk_actor:sync_send(T, getValue, [], 5000)
        end}
    ].

%% Rows that only a ref has: on a pid, `monitor` makes no remote call.
ref_only_rows() ->
    [
        {"sync monitor", fun(T) -> beamtalk_actor:sync_send(T, monitor, []) end}
    ].

%% One fresh, named actor on the peer per row and target, so a kill or stop
%% that lands after the condition clears cannot affect another row.
cases(PeerNode) ->
    Rows =
        [{L, pid, S} || {L, S} <- rows()] ++
            [{L, ref, S} || {L, S} <- rows() ++ ref_only_rows()],
    [
        {Mode, Label, Kind, target(Kind, PeerNode), Send}
     || Mode <- [off, on], {Label, Kind, Send} <- Rows
    ].

target(Kind, PeerNode) ->
    Name = beamtalk_test_unique:atom("bt5729_row"),
    {ok, Pid} = rpc:call(PeerNode, test_counter, start, [0]),
    true = rpc:call(PeerNode, erlang, register, [Name, Pid]),
    case Kind of
        pid -> Pid;
        ref -> {registered, Name, PeerNode}
    end.

%% Run every case with dispatch events as its mode says: first all `off`
%% rows in parallel, then all `on` rows. Answers [{Mode, Label, Kind, Class}].
run_cases(Cases) ->
    lists:append([run_mode(M, [C || {CM, _, _, _, _} = C <- Cases, CM =:= M]) || M <- [off, on]]).

run_mode(Mode, Cases) ->
    ok =
        case Mode of
            off -> beamtalk_telemetry:disable_dispatch_events();
            on -> beamtalk_telemetry:enable_dispatch_events()
        end,
    try
        Self = self(),
        Refs = [
            begin
                Ref = make_ref(),
                _ = spawn(fun() -> Self ! {Ref, outcome(fun() -> Send(Target) end)} end),
                {Ref, {Mode, Label, Kind}}
            end
         || {_, Label, Kind, Target, Send} <- Cases
        ],
        [
            receive
                {Ref, Class} -> {M, L, K, Class}
            after 60000 -> {M, L, K, no_answer}
            end
         || {Ref, {M, L, K}} <- Refs
        ]
    after
        ok = beamtalk_telemetry:disable_dispatch_events()
    end.

%% The kind of the error a send raised, or `{answered, Value}`. Both kinds here must be
%% a `ConcurrencyError` (BT-7308); `{Kind, Class}` says that one is not.
outcome(Fun) ->
    Key = make_ref(),
    case beamtalk_test_assert:raised_error(fun() -> put(Key, Fun()) end) of
        #beamtalk_error{kind = Kind} = Error ->
            case beamtalk_exception_handler:wrap(Error) of
                #{?BT_CLASS_TAG_KEY := 'ConcurrencyError'} -> Kind;
                #{?BT_CLASS_TAG_KEY := Class} -> {Kind, Class}
            end;
        no_error ->
            {answered, erase(Key)}
    end.

assert_all(Expected, Results) ->
    Wrong = [R || {_, _, _, Class} = R <- Results, Class =/= Expected],
    ?assertEqual({Expected, []}, {Expected, Wrong}).

%%====================================================================
%% Conditions
%%====================================================================

silent_node_is_timeout(PeerNode, OsPid) ->
    Cases = cases(PeerNode),
    silence(OsPid),
    Results =
        try
            ?assertEqual(stopped, os_state(OsPid)),
            R = run_cases(Cases),
            %% The condition held for the whole run.
            ?assertEqual(stopped, os_state(OsPid)),
            ?assert(lists:member(PeerNode, nodes(connected))),
            R
        after
            resume(OsPid)
        end,
    assert_all(timeout, Results).

partitioned_node_is_node_down(Peer, PeerNode) ->
    Cases = cases(PeerNode),
    ok = beamtalk_dist_test_helper:partition(PeerNode),
    Results =
        try
            R = run_cases(Cases),
            %% The condition held for the whole run.
            ?assertNot(lists:member(PeerNode, nodes(connected))),
            R
        after
            ok = beamtalk_dist_test_helper:heal(Peer, PeerNode)
        end,
    assert_all(node_down, Results).

%% Stop the peer's OS process: the connection stays up and nothing answers,
%% as across a partition the net tick has not noticed yet.
%%
%% BT-6108: returns only once the peer's OS process is observed `stopped`, so
%% no send starts against a peer that is still running. `kill` returns once
%% the signal is queued, and its output was never looked at: a nightly saw a
%% silent-node send answered `ok`, so the peer was not stopped. If the peer
%% is not stopped within the bound, fail with the command output and the
%% state seen, which says whether the signal never took effect or was undone.
silence(OsPid) ->
    Out = os:cmd("kill -STOP " ++ OsPid),
    try
        beamtalk_test_wait:until(fun() -> os_state(OsPid) =:= stopped end, 5000)
    catch
        error:{wait_timeout, _} ->
            error(
                {silence_failed, #{
                    os_pid => OsPid,
                    kill_output => Out,
                    os_state => os_state(OsPid)
                }}
            )
    end.

resume(OsPid) ->
    _ = os:cmd("kill -CONT " ++ OsPid),
    ok.

%% Whether the peer's OS process is `stopped` (state `T`) or `running`.
os_state(OsPid) ->
    case string:trim(os:cmd("ps -o stat= -p " ++ OsPid)) of
        "T" ++ _ -> stopped;
        Other -> {running, Other}
    end.
