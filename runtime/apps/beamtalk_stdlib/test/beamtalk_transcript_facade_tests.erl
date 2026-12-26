%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_transcript_facade_tests).

-moduledoc """
Unit tests for `beamtalk_transcript_facade` (ADR 0129 §5, BT-3642).

Covers the two routes (registered `TranscriptStream` vs the Logger fallback),
the guard that a user process registered as `'Transcript'` cannot capture the
output, the `no_workspace` refusal of `recent`/`clear`, and the runtime's
`beamtalk_transcript_log` handler + default-handler domain filter.
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% logger handler callback (the capture handler below)
-export([log/2]).
%% run in the peer node of `stdout_test_/0`
-export([print_many/1, print_past_failures/0]).
%% run in the peers of `remote_leader_test_/0`
-export([
    start_leader/0,
    start_mute_leader/0,
    print_under/2,
    led_from_beside_others/1,
    print_with_no_room_to_spawn/1,
    led_from/2,
    print_each/1,
    print_in_order/1,
    print_unicode/1
]).

-define(CAPTURE, beamtalk_transcript_facade_capture).

%%% ============================================================================
%%% Fixtures
%%% ============================================================================

facade_test_() ->
    {setup, fun() -> ok = beamtalk_test_boot:boot_transcript_stream() end, fun(_) -> ok end, [
        {foreach, fun setup/0, fun cleanup/1, [
            t("show: logs one notice event", fun show_logs_notice/0),
            t("show: renders non-strings", fun show_renders_printstring/0),
            t("showCr: logs one event", fun show_cr_logs_one_event/0),
            t("the node's log level does not drop it", fun show_ignores_log_level/0),
            t("turning a debug target off does not drop it", fun show_survives_debug_off/0),
            t("cr is a no-op on the Logger route", fun cr_is_noop_without_stream/0),
            t("recent raises no_workspace", fun recent_raises_no_workspace/0),
            t("clear raises no_workspace", fun clear_raises_no_workspace/0),
            t(
                "a user process named Transcript cannot capture output",
                fun user_process_not_captured/0
            ),
            t("routes to the registered TranscriptStream", fun routes_to_stream/0),
            t("recent and clear use the stream", fun recent_and_clear_use_stream/0),
            t("dead stream falls back to Logger", fun dead_stream_falls_back/0)
        ]}
    ]}.

%% eunit runs the test body in a different process from `setup/0`, so the
%% capture handler delivers to whichever process called `capture/0` last.
t(Name, Fun) ->
    fun(_) ->
        {Name, fun() ->
            capture(self()),
            Fun()
        end}
    end.

capture(Pid) ->
    persistent_term:put(?CAPTURE, Pid).

handler_test_() ->
    {setup, fun() -> beamtalk_logging_config:install_transcript_handler() end, fun(_) -> ok end, [
        {"transcript handler is installed with the domain filter", fun handler_installed/0},
        {"default handler stops the transcript domain", fun default_handler_filters_domain/0},
        {"install is idempotent", fun install_idempotent/0},
        {"flush_transcript returns ok", fun flush_returns_ok/0}
    ]}.

setup() ->
    ok = beamtalk_logging_config:install_transcript_handler(),
    %% Other suites may have raised the primary level; notice must pass.
    #{level := OldLevel} = logger:get_primary_config(),
    ok = logger:set_primary_config(level, notice),
    ok = logger:add_handler(?CAPTURE, ?MODULE, #{
        level => all,
        filter_default => stop,
        filters => [
            {domain, {
                fun logger_filters:domain/2, {log, sub, beamtalk_logging_config:transcript_domain()}
            }}
        ],
        config => #{}
    }),
    unregister_transcript(),
    OldLevel.

cleanup(OldLevel) ->
    unregister_transcript(),
    _ = logger:remove_handler(?CAPTURE),
    _ = persistent_term:erase(?CAPTURE),
    ok = logger:set_primary_config(level, OldLevel),
    ok.

unregister_transcript() ->
    case whereis('Transcript') of
        undefined ->
            ok;
        Pid ->
            unlink(Pid),
            exit(Pid, kill),
            wait_gone('Transcript')
    end.

wait_gone(Name) ->
    beamtalk_test_wait:until(fun() -> whereis(Name) =:= undefined end).

%%% Own handler kept (not beamtalk_test_log): it tests the transcript handler
%%% installation itself, with a domain-filtered handler and a persistent_term claim.
%%% logger handler callback

log(#{msg := Msg, level := Level, meta := Meta}, _Config) ->
    case persistent_term:get(?CAPTURE, undefined) of
        undefined -> ok;
        Pid -> Pid ! {transcript_event, Level, Meta, format(Msg)}
    end,
    ok.

format({string, S}) -> iolist_to_binary(S);
format({Fmt, Args}) -> iolist_to_binary(io_lib:format(Fmt, Args));
format(Other) -> Other.

next_event() ->
    receive
        {transcript_event, Level, Meta, Text} -> {Level, Meta, Text}
    after 1000 -> timeout
    end.

no_event() ->
    %% sleep: proves the event is NOT delivered; the log handler runs in the caller, so 100 ms is a margin
    receive
        {transcript_event, _, _, _} = Ev -> erlang:error({unexpected_event, Ev})
    after 100 -> ok
    end.

%%% ============================================================================
%%% Logger route
%%% ============================================================================

show_logs_notice() ->
    ?assertEqual(nil, beamtalk_transcript_facade:show(<<"hello">>)),
    {Level, Meta, Text} = next_event(),
    ?assertEqual(notice, Level),
    ?assertEqual([beamtalk, user, transcript], maps:get(domain, Meta)),
    ?assertEqual(<<"hello">>, Text),
    ok = no_event().

%% BT-7186: what a program prints is its output, not a log message. `setup/0`
%% put the level at `notice` and `cleanup/1` restores it.
show_ignores_log_level() ->
    lists:foreach(
        fun(Level) ->
            ok = logger:set_primary_config(level, Level),
            beamtalk_transcript_facade:show(<<"printed">>),
            ?assertMatch({notice, _, <<"printed">>}, next_event()),
            %% An ordinary message of this domain still follows the level.
            ?LOG_NOTICE("logged", #{domain => beamtalk_logging_config:transcript_domain()}),
            ok = no_event()
        end,
        [warning, none]
    ).

%% `#runtime` traces every module of the stdlib application, and turning it off
%% takes their module levels away.
show_survives_debug_off() ->
    _ = application:load(beamtalk_stdlib),
    {ok, Modules} = application:get_key(beamtalk_stdlib, modules),
    ?assert(lists:member(beamtalk_transcript_facade, Modules)),
    ok = logger:set_primary_config(level, warning),
    nil = beamtalk_logging_config:'enableDebug'(runtime),
    nil = beamtalk_logging_config:'disableDebug'(runtime),
    beamtalk_transcript_facade:show(<<"still printed">>),
    ?assertMatch({notice, _, <<"still printed">>}, next_event()).

show_renders_printstring() ->
    beamtalk_transcript_facade:show(42),
    ?assertMatch({notice, _, <<"42">>}, next_event()).

show_cr_logs_one_event() ->
    ?assertEqual(nil, beamtalk_transcript_facade:showCr(<<"line">>)),
    ?assertMatch({notice, _, <<"line">>}, next_event()),
    ok = no_event().

cr_is_noop_without_stream() ->
    ?assertEqual(nil, beamtalk_transcript_facade:cr()),
    ok = no_event().

recent_raises_no_workspace() ->
    ?assertBtError(no_workspace, 'Transcript', recent, beamtalk_transcript_facade:recent()).

clear_raises_no_workspace() ->
    ?assertBtError(no_workspace, 'Transcript', clear, beamtalk_transcript_facade:clear()).

%% A user actor registered as #Transcript must not capture the output.
user_process_not_captured() ->
    Self = self(),
    Impostor = spawn(fun() ->
        register('Transcript', self()),
        Self ! registered,
        %% sleep: bounds the impostor's life if the test dies before the kill below
        receive
            Msg -> Self ! {impostor_got, Msg}
        after 500 -> ok
        end
    end),
    ?awaitMessage(registered, 1000),
    beamtalk_transcript_facade:show(<<"secret">>),
    ?assertMatch({notice, _, <<"secret">>}, next_event()),
    ?assertBtError(no_workspace, beamtalk_transcript_facade:recent()),
    %% sleep: proves the impostor received nothing
    receive
        {impostor_got, _} -> erlang:error(impostor_captured_output)
    after 100 -> ok
    end,
    exit(Impostor, kill).

%%% ============================================================================
%%% Stream route
%%% ============================================================================

routes_to_stream() ->
    {ok, Pid} = 'bt@stdlib@transcript_stream':start_link({local, 'Transcript'}, #{maxBuffer => 100}),
    try
        ?assertEqual(nil, beamtalk_transcript_facade:show(<<"to stream">>)),
        ?assertEqual(nil, beamtalk_transcript_facade:cr()),
        ok = no_event(),
        ?assertEqual(
            [{beamtalk_string, <<"to stream">>}, {beamtalk_string, <<"\n">>}],
            beamtalk_actor:sync_send(Pid, recent, [])
        )
    after
        unlink(Pid),
        gen_server:stop(Pid)
    end.

recent_and_clear_use_stream() ->
    {ok, Pid} = 'bt@stdlib@transcript_stream':start_link({local, 'Transcript'}, #{maxBuffer => 100}),
    try
        beamtalk_transcript_facade:showCr(<<"a">>),
        ?assertEqual(
            [{beamtalk_string, <<"a">>}, {beamtalk_string, <<"\n">>}],
            beamtalk_transcript_facade:recent()
        ),
        ?assertEqual(nil, beamtalk_transcript_facade:clear()),
        ?assertEqual([], beamtalk_transcript_facade:recent()),
        ok = no_event()
    after
        unlink(Pid),
        gen_server:stop(Pid)
    end.

dead_stream_falls_back() ->
    {ok, Pid} = 'bt@stdlib@transcript_stream':start_link({local, 'Transcript'}, #{maxBuffer => 100}),
    unlink(Pid),
    gen_server:stop(Pid),
    beamtalk_transcript_facade:show(<<"after">>),
    ?assertMatch({notice, _, <<"after">>}, next_event()).

%%% ============================================================================
%%% Runtime handler
%%% ============================================================================

handler_installed() ->
    {ok, Config} = logger:get_handler_config(beamtalk_transcript_log),
    ?assertEqual(beamtalk_transcript_handler, maps:get(module, Config)),
    ?assertEqual(stop, maps:get(filter_default, Config)),
    ?assertMatch(
        {logger_formatter, #{template := [msg, "\n"]}}, maps:get(formatter, Config)
    ),
    ?assertMatch([{_, _}], maps:get(filters, Config)).

default_handler_filters_domain() ->
    case logger:get_handler_config(default) of
        {ok, #{filters := Filters}} ->
            ?assert(lists:keymember(beamtalk_transcript_domain, 1, Filters));
        {error, _} ->
            ok
    end.

install_idempotent() ->
    ?assertEqual(ok, beamtalk_logging_config:install_transcript_handler()),
    ?assertEqual(ok, beamtalk_logging_config:install_transcript_handler()).

flush_returns_ok() ->
    beamtalk_transcript_facade:show(<<"flushed">>),
    ?assertEqual(ok, beamtalk_logging_config:flush_transcript()),
    %% The harness flushes every std handler, including the transcript one,
    %% before it halts the node.
    ?assertEqual(ok, beamtalk_script_harness:flush_loggers()).

%%% ============================================================================
%%% What reaches stdout (BT-7140)
%%%
%%% In a node of its own, where a process of the test takes the place of `user`:
%%% it decides when a write is answered and how, on every platform.
%%% ============================================================================

-define(LINES, 3000).

stdout_test_() ->
    {setup, fun start_peer/0, fun peer:stop/1, fun(Peer) ->
        [
            {"every line arrives in order, each written before the next is printed", fun() ->
                Expected = [line(N) || N <- lists:seq(1, ?LINES)],
                ?assertEqual({Expected, 0}, peer:call(Peer, ?MODULE, print_many, [?LINES]))
            end},
            {"a write that fails loses only its own line", fun() ->
                ?assertEqual(
                    [<<"refused\n">>, <<"unanswered\n">>, <<"after\n">>],
                    peer:call(Peer, ?MODULE, print_past_failures, [])
                )
            end},
            {"ordinary log messages keep their overload protection", fun() ->
                {ok, #{module := Module, config := Config}} =
                    peer:call(Peer, logger, get_handler_config, [default]),
                ?assertEqual(logger_std_h, Module),
                ?assertMatch(#{burst_limit_enable := true, drop_mode_qlen := 200}, Config)
            end}
        ]
    end}.

start_peer() ->
    {ok, Peer, _Node} = peer:start_link(#{
        name => peer:random_name("bt7140"),
        connection => standard_io,
        args => lists:append([["-pa", P] || P <- code:get_path()]),
        wait_boot => 60000
    }),
    ok = peer:call(Peer, beamtalk_logging_config, install_transcript_handler, []),
    Peer.

line(N) ->
    <<"line ", (integer_to_binary(N))/binary, "\n">>.

%% Prints `Count` lines from another process. Answers what `user` was asked to
%% write, and the most requests that waited behind the one it was answering.
print_many(Count) ->
    as_user(fun() ->
        {_, Ref} = spawn_monitor(fun() ->
            [beamtalk_transcript_facade:showCr(string:trim(line(N))) || N <- lists:seq(1, Count)]
        end),
        answer_until_down(Ref, [], 0)
    end).

answer_until_down(Ref, Written, MaxWaiting) ->
    receive
        {io_request, From, ReplyAs, Request} ->
            {message_queue_len, Waiting} = process_info(self(), message_queue_len),
            From ! {io_reply, ReplyAs, ok},
            answer_until_down(Ref, [text(Request) | Written], max(Waiting, MaxWaiting));
        {'DOWN', Ref, process, _, normal} ->
            {lists:reverse(Written), MaxWaiting}
    end.

%% One line for each way a write can fail, then one that can be written.
print_past_failures() ->
    %% There is no `user`.
    as_user(fun() ->
        unregister(user),
        nil = beamtalk_transcript_facade:showCr(<<"nowhere">>)
    end),
    [
        %% It refuses the text.
        show_to_user({error, {no_translation, unicode, latin1}}, <<"refused">>),
        %% It ends before it answers.
        show_to_user(none, <<"unanswered">>),
        show_to_user(ok, <<"after">>)
    ].

%% Prints `Text` while `user` is a process that handles one write with `Reply`.
%% Answers what that process was asked to write.
show_to_user(Reply, Text) ->
    as_user(fun() ->
        {_, Ref} = spawn_monitor(fun() -> nil = beamtalk_transcript_facade:showCr(Text) end),
        receive
            {io_request, _From, _ReplyAs, Request} when Reply =:= none ->
                text(Request);
            {io_request, From, ReplyAs, Request} ->
                From ! {io_reply, ReplyAs, Reply},
                receive
                    {'DOWN', Ref, process, _, normal} -> text(Request)
                end;
            {'DOWN', Ref, process, _, _} ->
                nothing_written
        end
    end).

text({put_chars, unicode, Chars}) ->
    unicode:characters_to_binary(Chars).

%% Runs `Fun` in a process that is registered as `user` meanwhile.
as_user(Fun) ->
    Self = self(),
    User = whereis(user),
    unregister(user),
    {Pid, Ref} = spawn_monitor(fun() ->
        register(user, self()),
        Self ! {self(), Fun()}
    end),
    Result =
        receive
            {Pid, Answer} ->
                erlang:demonitor(Ref, [flush]),
                {ok, Answer};
            {'DOWN', Ref, process, _, Reason} ->
                {error, Reason}
        end,
    beamtalk_test_wait:until(fun() -> whereis(user) =:= undefined end),
    register(user, User),
    {ok, Value} = Result,
    Value.

%%% ============================================================================
%%% A process whose group leader is on another node (BT-7143)
%%%
%%% The program's node and the leader's are peers. The leader is a process that
%%% records what it is asked to write. `logger_proxy`, OTP's route between the
%%% two, drops events once very many wait, so the lines must not take it.
%%%
%%% The two are connected first, as they are for any program: a process has a
%%% leader on another node because that node started it. They come from
%%% `beamtalk_dist_test_helper`, which names them on `localhost` with a shared
%%% cookie: the machine's own host name need not resolve.
%%% ============================================================================

remote_leader_test_() ->
    %% Every peer is booted here: a boot can outlast a test's own time limit.
    {setup,
        fun() ->
            {Program, _} = start_dist_peer(),
            {Leader, LeaderNode} = start_dist_peer(),
            {Small, _} = start_dist_peer(beamtalk_test_process_limit:peer_args()),
            {Gone, _} = start_dist_peer(),
            true = peer:call(Program, net_kernel, connect_node, [LeaderNode]),
            true = peer:call(Small, net_kernel, connect_node, [LeaderNode]),
            {Program, Leader, Small, Gone}
        end,
        fun({Program, Leader, Small, Gone}) ->
            %% `Gone` was stopped by its test; stopping it again does nothing.
            [beamtalk_dist_test_helper:stop_peer(Peer) || Peer <- [Program, Leader, Small, Gone]]
        end,
        fun({Program, Leader, Small, Gone}) ->
            Expected = [line(N) || N <- lists:seq(1, ?LINES)],
            LedFrom = fun(Printer) ->
                Pid = peer:call(Leader, ?MODULE, start_leader, []),
                peer:call(Program, ?MODULE, led_from, [Pid, Printer])
            end,
            [
                {"every line of many processes at once reaches the leader", fun() ->
                    ?assertEqual(lists:sort(Expected), lists:sort(LedFrom(print_each)))
                end},
                {"the lines of one process reach the leader in order", fun() ->
                    ?assertEqual(Expected, LedFrom(print_in_order))
                end},
                {"text outside latin-1 arrives as printed", fun() ->
                    Pid = peer:call(Leader, ?MODULE, start_leader, []),
                    ?assertEqual(
                        [<<"é λ 🙂\n"/utf8>>],
                        peer:call(Program, ?MODULE, led_from, [Pid, print_unicode])
                    )
                end},
                {"a leader that does not answer does not hold the printing process", fun() ->
                    Pid = peer:call(Leader, ?MODULE, start_mute_leader, []),
                    ?assertEqual(
                        printed, peer:call(Program, ?MODULE, print_under, [Pid, print_unicode])
                    )
                end},
                {"a line that cannot be sent leaves the handler installed", fun() ->
                    Pid = peer:call(Leader, ?MODULE, start_leader, []),
                    ?assertMatch(
                        {ok, _}, peer:call(Small, ?MODULE, print_with_no_room_to_spawn, [Pid])
                    )
                end},
                {"only the lines of processes the leader leads reach it", fun() ->
                    Pid = peer:call(Leader, ?MODULE, start_leader, []),
                    ?assertEqual(
                        [<<"é λ 🙂\n"/utf8>>],
                        peer:call(Program, ?MODULE, led_from_beside_others, [Pid])
                    )
                end},
                {"with another module as transcript handler OTP's route is kept", fun() ->
                    Pid = peer:call(Leader, ?MODULE, start_leader, []),
                    Metadata = peer:call(Program, erlang, apply, [
                        fun() ->
                            true = group_leader(Pid, self()),
                            ok = logger:remove_handler(beamtalk_transcript_log),
                            ok = logger:add_handler(beamtalk_transcript_log, logger_std_h, #{}),
                            try
                                beamtalk_logging_config:transcript_leader_metadata()
                            after
                                ok = logger:remove_handler(beamtalk_transcript_log),
                                ok = beamtalk_logging_config:install_transcript_handler()
                            end
                        end,
                        []
                    ]),
                    ?assertEqual(#{}, Metadata)
                end},
                {"a leader whose node is gone is not written to", fun() ->
                    Pid = peer:call(Gone, ?MODULE, start_leader, []),
                    GoneNode = node(Pid),
                    true = peer:call(Program, net_kernel, connect_node, [GoneNode]),
                    beamtalk_dist_test_helper:stop_peer(Gone),
                    %% A process that lives on keeps that leader, and prints.
                    ?assertEqual(
                        printed, peer:call(Program, ?MODULE, print_under, [Pid, print_unicode])
                    ),
                    Metadata = peer:call(Program, erlang, apply, [
                        fun() ->
                            beamtalk_test_wait:until(fun() ->
                                not lists:member(GoneNode, nodes(connected))
                            end),
                            true = group_leader(Pid, self()),
                            beamtalk_logging_config:transcript_leader_metadata()
                        end,
                        []
                    ]),
                    ?assertEqual(#{}, Metadata)
                end}
            ]
        end}.

%% A node other peers can connect to, with the transcript handler installed.
%% The helper's peers log from `warning` up; `Transcript` logs at `notice`.
start_dist_peer() ->
    start_dist_peer([]).

start_dist_peer(ErlArgs) ->
    {ok, Peer, Node} = beamtalk_dist_test_helper:start_peer("bt7143", #{extra_args => ErlArgs}),
    ok = peer:call(Peer, logger, set_primary_config, [level, notice]),
    ok = peer:call(Peer, beamtalk_logging_config, install_transcript_handler, []),
    {Peer, Node}.

%% An io server that records each write until it is asked for them.
start_leader() ->
    spawn(fun() -> record_writes([]) end).

record_writes(Written) ->
    receive
        {io_request, From, ReplyAs, Request} ->
            From ! {io_reply, ReplyAs, ok},
            record_writes([text(Request) | Written]);
        {written, From} ->
            From ! {written, lists:reverse(Written)}
    end.

%% An io server that takes requests and answers none, as one does whose own
%% reader has stopped reading.
start_mute_leader() ->
    spawn(fun Mute() ->
        receive
            {io_request, _, _, _} -> Mute()
        end
    end).

%% Runs `Printer` in a process that `Leader` leads, and waits for it to end.
print_under(Leader, Printer) ->
    {_, Ref} = spawn_monitor(fun() ->
        true = group_leader(Leader, self()),
        ?MODULE:Printer(?LINES)
    end),
    receive
        {'DOWN', Ref, process, _, normal} -> printed
    end.

%% Prints one line that `Leader` leads while the process table is full, and
%% answers the transcript handler's configuration afterwards.
print_with_no_room_to_spawn(Leader) ->
    Own = group_leader(),
    true = group_leader(Leader, self()),
    try
        {none, Config} = beamtalk_test_process_limit:at_limit(0, fun() -> none end, fun(none) ->
            nil = show_line(1),
            logger:get_handler_config(beamtalk_transcript_log)
        end),
        Config
    after
        true = group_leader(Own, self())
    end.

%% `led_from/2` while a process that `Leader` does not lead prints as well.
led_from_beside_others(Leader) ->
    nil = show_line(1),
    led_from(Leader, print_unicode).

%% Prints with `Printer`, in processes that `Leader` leads, and answers what the
%% leader was asked to write. This node's own copy goes to a `user` that only
%% records it.
led_from(Leader, Printer) ->
    User = whereis(user),
    true = unregister(user),
    true = register(user, start_leader()),
    try
        {_, Ref} = spawn_monitor(fun() ->
            true = group_leader(Leader, self()),
            ?MODULE:Printer(?LINES)
        end),
        receive
            {'DOWN', Ref, process, _, Reason} -> normal = Reason
        end,
        LeaderRef = monitor(process, Leader),
        Leader ! {written, self()},
        receive
            {written, Written} -> Written;
            {'DOWN', LeaderRef, process, _, Down} -> error({leader_ended, Down})
        end
    after
        true = unregister(user),
        true = register(user, User)
    end.

print_each(Count) ->
    Refs = [
        element(2, spawn_monitor(fun() -> nil = show_line(N) end))
     || N <- lists:seq(1, Count)
    ],
    lists:foreach(
        fun(Ref) ->
            receive
                {'DOWN', Ref, process, _, normal} -> ok
            end
        end,
        Refs
    ).

print_in_order(Count) ->
    lists:foreach(fun(N) -> nil = show_line(N) end, lists:seq(1, Count)).

show_line(N) ->
    beamtalk_transcript_facade:showCr(string:trim(line(N))).

print_unicode(_Count) ->
    nil = beamtalk_transcript_facade:showCr(<<"é λ 🙂"/utf8>>).
