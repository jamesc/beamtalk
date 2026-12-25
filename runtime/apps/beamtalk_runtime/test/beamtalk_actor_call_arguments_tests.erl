%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_actor_call_arguments_tests).

%%% **DDD Context:** Actor System Context

-moduledoc """
BT-6770: the arguments of an actor send that fails are in nothing the caller
leaves behind.

`gen_server:call` exits with the whole request in its reason. Each test sends a
secret selector of a compiled actor (`secret_vault_actor.bt`) that is dead,
dies during the call, or does not answer, from a process that does not catch
the failure. The planted argument must be in neither that process's exit reason,
nor any log event (its crash report included), nor any dispatch telemetry event.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").

-export([forward_event/4]).

-define(PLANTED, "zqxv-planted-argument").
-define(ARGS, [{beamtalk_string, <<?PLANTED>>}]).
-define(SEL, 'unlock:').

%%% ----------------------------------------------------------------------
%%% Local actors
%%% ----------------------------------------------------------------------

local_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {Name ++ Suffix, fun() -> with_events(Events, Test) end}
     || {Events, Suffix} <- [{false, ""}, {true, ", dispatch events on"}],
        {Name, Test} <- [
            {"dead", fun dead/0},
            {"dies during the call", fun dying/0},
            {"no answer", fun stuck/0},
            {"perform: with a timeout", fun stuck_perform/0},
            {"beamtalk_primitive:send/3, dead", fun primitive_dead/0}
        ]
    ]}.

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok.

dead() ->
    Vault = vault(),
    ok = gen_server:stop(pid_of(Vault)),
    assert_clean(actor_dead, fun() -> beamtalk_message_dispatch:send(Vault, ?SEL, ?ARGS) end).

dying() ->
    Vault = vault(),
    Pid = pid_of(Vault),
    ok = sys:suspend(Pid),
    %% Kill it only once the call is in its mailbox.
    Killer = spawn_link(fun() ->
        beamtalk_test_wait:until(fun() ->
            process_info(Pid, message_queue_len) =:= {message_queue_len, 1}
        end),
        exit(Pid, kill)
    end),
    assert_clean(actor_dead, fun() -> beamtalk_message_dispatch:send(Vault, ?SEL, ?ARGS) end),
    beamtalk_test_wait:dead(Killer).

stuck() ->
    with_stuck(fun(Vault) -> beamtalk_message_dispatch:send(Vault, ?SEL, ?ARGS, 50) end).

stuck_perform() ->
    with_stuck(fun(Vault) ->
        beamtalk_message_dispatch:send(Vault, 'perform:withArguments:timeout:', [?SEL, ?ARGS, 50])
    end).

with_stuck(Send) ->
    Vault = vault(),
    ok = sys:suspend(pid_of(Vault)),
    try
        assert_clean(timeout, fun() -> Send(Vault) end)
    after
        exit(pid_of(Vault), kill)
    end.

primitive_dead() ->
    Vault = vault(),
    ok = gen_server:stop(pid_of(Vault)),
    assert_clean(actor_dead, fun() -> beamtalk_primitive:send(Vault, ?SEL, ?ARGS) end).

%% The runtime's own sends reach an actor through the dispatcher, so the reply
%% is the method's value, not the `{ok, Value}` a compiled actor answers with.
primitive_send_answers_the_value_test() ->
    ok = setup(),
    Vault = vault(),
    try
        ?assertEqual(7, beamtalk_primitive:send(Vault, count, []))
    after
        gen_server:stop(pid_of(Vault))
    end.

%%% ----------------------------------------------------------------------
%%% An actor on another node
%%% ----------------------------------------------------------------------

remote_test_() ->
    {setup,
        fun() ->
            {ok, Peer, Node} = beamtalk_dist_test_helper:start_peer("bt6770_arguments"),
            ok = setup(),
            {Peer, Node}
        end,
        fun({Peer, _Node}) -> beamtalk_dist_test_helper:stop_peer(Peer) end, fun({Peer, Node}) ->
            [
                {timeout, 30, fun() -> with_events(false, fun() -> remote(Node) end) end},
                {timeout, 30, fun() -> with_events(true, fun() -> remote(Node) end) end},
                {timeout, 30, fun() -> with_events(true, fun() -> node_down(Peer, Node) end) end}
            ]
        end}.

remote(Node) ->
    Vault = remote_vault(Node),
    ok = sys:suspend(pid_of(Vault)),
    assert_clean(timeout, fun() -> beamtalk_message_dispatch:send(Vault, ?SEL, ?ARGS, 200) end),
    exit(pid_of(Vault), kill),
    ok = beamtalk_test_wait:dead(pid_of(Vault)),
    assert_clean(actor_dead, fun() -> beamtalk_message_dispatch:send(Vault, ?SEL, ?ARGS) end),
    Unregistered = Vault#beamtalk_object{pid = {registered, bt6770_no_such_name, Node}},
    assert_clean(no_such_process, fun() ->
        beamtalk_message_dispatch:send(Unregistered, ?SEL, ?ARGS)
    end).

node_down(Peer, Node) ->
    Vault = remote_vault(Node),
    ok = beamtalk_dist_test_helper:partition(Node),
    try
        assert_clean(node_down, fun() -> beamtalk_message_dispatch:send(Vault, ?SEL, ?ARGS) end)
    after
        beamtalk_dist_test_helper:heal(Peer, Node)
    end.

%%% ----------------------------------------------------------------------
%%% Helpers
%%% ----------------------------------------------------------------------

vault() -> (beamtalk_test_class:fixture('bt@secret_vault_actor')):spawn().

%% Not linked to a process of this call: the actor outlives it.
remote_vault(Node) -> rpc:call(Node, 'bt@secret_vault_actor', spawn, []).

pid_of(#beamtalk_object{pid = Pid}) -> Pid.

%% Run `Send` in a process that does not catch its failure, and look for the
%% planted argument in everything the failure leaves behind.
assert_clean(Kind, Send) ->
    {Caller, Reason, Logged} = beamtalk_test_log:with_capture(fun() ->
        {Pid, MRef} = proc_lib:spawn_opt(Send, [monitor]),
        receive
            {'DOWN', MRef, process, Pid, Why} -> {Pid, Why, beamtalk_test_log:drain()}
        after 10000 -> error(caller_did_not_exit)
        end
    end),
    ?assertMatch({#{error := #beamtalk_error{kind = Kind}}, _Stack}, Reason),
    %% The caller's crash report is there, so an empty log cannot pass, nor one that
    %% holds only the crash of another process.
    ?assert(lists:any(fun(Event) -> is_crash_report_of(Caller, Event) end, Logged)),
    assert_not_planted(Reason),
    assert_not_planted(Logged),
    assert_not_planted(telemetry_events()).

is_crash_report_of(Pid, #{msg := {report, #{label := {proc_lib, crash}}}, meta := #{pid := Pid}}) ->
    true;
is_crash_report_of(_Pid, _Event) ->
    false.

assert_not_planted(Term) ->
    Text = lists:flatten(io_lib:format("~p", [Term])),
    ?assertEqual(nomatch, string:find(Text, ?PLANTED)).

with_events(false, Test) ->
    Test();
with_events(true, Test) ->
    Events = [[beamtalk, actor, dispatch, E] || E <- [start, stop, exception]],
    ok = telemetry:attach_many(?MODULE, Events, fun ?MODULE:forward_event/4, self()),
    ok = beamtalk_telemetry:enable_dispatch_events(),
    try
        Test()
    after
        ok = beamtalk_telemetry:disable_dispatch_events(),
        _ = telemetry:detach(?MODULE),
        telemetry_events()
    end.

forward_event(Event, _Measurements, Metadata, Owner) ->
    Owner ! {?MODULE, Event, Metadata}.

telemetry_events() ->
    receive
        {?MODULE, Event, Metadata} -> [{Event, Metadata} | telemetry_events()]
    after 0 -> []
    end.
