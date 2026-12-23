%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Runtime Context

-module(beamtalk_log_forwarder_tests).

-moduledoc """
What another node gets of this node's log events (BT-6958).

This node is the release. A peer is the console: a process here whose group
leader is there has its events sent to it. The peer's own redaction is taken
off, as a plain `erl -remsh` has none.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("kernel/include/logger.hrl").

%% A logger handler, on the peer.
-export([log/2]).
%% Called on the peer.
-export([logger_proxy_idle/0]).
%% `logger_proxy` with a held start, see `held_start/1`.
-export([start_held/1, init/1, handle_load/2]).

-define(SECRET, "zqxv-forwarded-secret-marker").

log(Event, #{config := #{to := Pid}}) ->
    Pid ! {forwarded, Event},
    ok.

console_test_() ->
    {setup, fun start_console/0, fun stop_console/1, fun({_, Node}) ->
        [
            {"an actor's crash", fun() -> actor_crash(Node) end},
            {"a supervisor's report", fun() -> supervisor_report(Node) end},
            {"a logged value", fun() -> logged_value(Node) end},
            {"a plain process's crash", fun() -> plain_crash(Node) end},
            {"text and an ordinary report", fun() -> no_secret(Node) end},
            {"after a reload", fun() ->
                ok = reload_keeps_it_test(),
                logged_value(Node)
            end},
            {"after a kill nothing is sent", fun() -> killed(Node) end},
            {"after a restart", fun() -> logged_value(Node) end},
            {"while it stops for overload", fun() -> overload(Node) end},
            {"while the next one starts", fun() -> held_start(Node) end}
        ]
    end}.

start_console() ->
    _ = beamtalk_dist_test_helper:ensure_distribution(),
    {ok, _} = application:ensure_all_started(beamtalk_runtime),
    {ok, Peer, Node} = beamtalk_dist_test_helper:start_peer(),
    #{filters := Filters} = erpc:call(Node, logger, get_primary_config, []),
    [ok = erpc:call(Node, logger, remove_primary_filter, [Id]) || {Id, _} <- Filters],
    {Peer, Node}.

stop_console({Peer, _}) ->
    beamtalk_dist_test_helper:stop_peer(Peer).

%% Run `Fun` here as a console on `Node` would: what it starts has its group
%% leader there. Answers what `Fun` does.
on_console(Node, Fun) ->
    ok = erpc:call(Node, logger, add_handler, [
        ?MODULE, ?MODULE, #{config => #{to => self()}, level => all}
    ]),
    Leader = group_leader(),
    true = group_leader(erpc:call(Node, erlang, whereis, [user]), self()),
    try
        Fun()
    after
        group_leader(Leader, self()),
        ok = erpc:call(Node, logger, remove_handler, [?MODULE])
    end.

%% The first forwarded event about `Pid` with a text that has `Part`.
await_forwarded(Pid, Part) ->
    receive
        {forwarded, #{meta := #{pid := Pid}} = Event} ->
            Text = unicode:characters_to_list(logger_formatter:format(Event, #{})),
            %% The whole event, not only what a formatter shows of it.
            ?assertEqual(nomatch, string:find(io_lib:format("~tp ~ts", [Event, Text]), ?SECRET)),
            case string:find(Text, Part) of
                nomatch -> await_forwarded(Pid, Part);
                _ -> Text
            end
    after 5000 -> error({not_forwarded, Pid, Part})
    end.

actor_crash(Node) ->
    on_console(Node, fun() ->
        {ok, Pid} = gen_server:start(
            beamtalk_actor_redaction_tests, #{token => <<?SECRET>>, count => 7}, []
        ),
        true = erlang:suspend_process(Pid),
        [gen_server:cast(Pid, {cast, 'login:', [<<?SECRET>>], #{}}) || _ <- [1, 2]],
        true = erlang:resume_process(Pid),
        Terminate = await_forwarded(Pid, "terminating"),
        ?assertNotEqual(nomatch, string:find(Terminate, "boom")),
        ?assertNotEqual(nomatch, string:find(Terminate, "[redacted]")),
        %% The second message is still queued.
        Crash = await_forwarded(Pid, "crasher"),
        ?assertNotEqual(nomatch, string:find(Crash, "login:"))
    end).

supervisor_report(Node) ->
    on_console(Node, fun() ->
        Start = {beamtalk_actor_redaction_tests, start_link, [#{token => <<?SECRET>>}]},
        {ok, Sup} = supervisor:start_link(
            beamtalk_actor_redaction_tests, {supervise, one_for_one, Start, infinity}
        ),
        [{child, Child, _, _}] = supervisor:which_children(Sup),
        exit(Child, boom),
        Text = await_forwarded(Sup, "child_terminated"),
        ?assertNotEqual(nomatch, string:find(Text, "boom")),
        ok = gen_server:stop(Sup)
    end).

secret_value() ->
    ok = beamtalk_test_class:ensure_fixture_loaded('SecretApiKey', 'bt@secret_api_key'),
    'bt@secret_api_key':'new'(#{
        owner => {beamtalk_string, <<"ann-owner-marker">>}, key => {beamtalk_string, <<?SECRET>>}
    }).

logged_value(Node) ->
    Value = secret_value(),
    on_console(Node, fun() ->
        ?LOG_ERROR("a value ~tp", [Value], #{also => Value}),
        Text = await_forwarded(self(), "a value"),
        ?assertNotEqual(nomatch, string:find(Text, "ann-owner-marker"))
    end).

%% The emulator reports this one, by a path of its own. It is still in this
%% node's log too, redacted, and only once.
plain_crash(Node) ->
    Value = secret_value(),
    Capture = beamtalk_test_log:start_capture(debug),
    try
        on_console(Node, fun() ->
            Pid = spawn(fun() -> error({plain_boom, Value}) end),
            _ = await_forwarded(Pid, "plain_boom"),
            ok = logger_proxy_idle(),
            Here = [E || #{meta := #{pid := P}} = E <- beamtalk_test_log:drain(), P =:= Pid],
            ?assertMatch([_], Here),
            ?assertEqual(nomatch, string:find(io_lib:format("~tp", [Here]), ?SECRET)),
            ok = erpc:call(Node, ?MODULE, logger_proxy_idle, []),
            receive
                {forwarded, #{meta := #{pid := Pid}} = Again} -> error({forwarded_twice, Again})
            after 0 -> ok
            end
        end)
    after
        beamtalk_test_log:stop_capture(Capture)
    end.

no_secret(Node) ->
    on_console(Node, fun() ->
        ?LOG_ERROR("plain text"),
        _ = await_forwarded(self(), "plain text"),
        ?LOG_ERROR([{a_key, a_value}]),
        _ = await_forwarded(self(), "a_value"),
        ?LOG_ERROR(#{map_key => map_value}),
        _ = await_forwarded(self(), "map_value")
    end).

%% OTP does not start its process again, so there is no time without redaction.
killed(Node) ->
    Value = secret_value(),
    Ref = monitor(process, logger_proxy),
    exit(whereis(logger_proxy), kill),
    receive
        {'DOWN', Ref, process, _, killed} -> ok
    end,
    try
        on_console(Node, fun() ->
            ?LOG_ERROR("a value ~tp", [Value]),
            ?assertEqual(undefined, whereis(logger_proxy)),
            ok = erpc:call(Node, ?MODULE, logger_proxy_idle, []),
            Self = self(),
            receive
                {forwarded, #{meta := #{pid := Self}} = Event} -> error({forwarded, Event})
            after 0 -> ok
            end
        end)
    after
        {ok, _} = beamtalk_log_forwarder:restart()
    end.

%% The process stops for overload, and others log until OTP has started the next
%% one and after: that one has events to forward from its first moment on.
overload(Node) ->
    Value = secret_value(),
    Config = logger:get_proxy_config(),
    First = whereis(logger_proxy),
    Ref = monitor(process, First),
    {ok, #{level := Level}} = logger:get_handler_config(default),
    ok = logger:set_handler_config(default, level, none),
    ok = logger:update_proxy_config(#{
        overload_kill_enable => true,
        overload_kill_qlen => 200,
        overload_kill_restart_after => 50
    }),
    try
        on_console(Node, fun() ->
            true = erlang:suspend_process(First),
            [?LOG_ERROR("queued") || _ <- lists:seq(1, 300)],
            true = erlang:resume_process(First),
            receive
                {'DOWN', Ref, process, _, Reason} ->
                    ?assertMatch({shutdown, {overloaded, _, _}}, Reason)
            end,
            Loggers = [
                spawn_monitor(fun() -> log_past_restart(Value, First) end)
             || _ <- [1, 2, 3, 4]
            ],
            [
                receive
                    {'DOWN', L, process, _, normal} -> ok
                end
             || {_, L} <- Loggers
            ],
            ok = logger_proxy_idle(),
            ok = erpc:call(Node, ?MODULE, logger_proxy_idle, []),
            ?assertNotEqual(0, no_secret_forwarded(0))
        end)
    after
        %% Only with the process there: OTP's `logger` crashes without it.
        ok = logger:set_proxy_config(Config),
        ok = logger:set_handler_config(default, level, Level)
    end.

log_past_restart(Value, First) ->
    ?LOG_ERROR("a value ~tp", [Value]),
    case whereis(logger_proxy) of
        Pid when is_pid(Pid), Pid =/= First ->
            %% OTP registers the name, then stores the reference that the log
            %% calls use. The process answers only after both (BT-6987).
            ok = logger_proxy_idle(),
            [?LOG_ERROR("a value ~tp", [Value]) || _ <- lists:seq(1, 10)],
            ok;
        _ ->
            log_past_restart(Value, First)
    end.

%% The next process has its name, but the log calls do not know it yet: it starts
%% only when the logger waits for it, or has logged everything too early.
held_start(Node) ->
    Value = secret_value(),
    First = whereis(logger_proxy),
    ok = supervisor:terminate_child(logger_sup, logger_proxy),
    try
        on_console(Node, fun() ->
            {Logger, Ref} = spawn_monitor(fun() -> log_past_restart(Value, First) end),
            {ok, _, _} = supervisor:start_child(logger_sup, #{
                id => logger_proxy,
                start => {?MODULE, start_held, [Logger]},
                restart => temporary
            }),
            receive
                {'DOWN', Ref, process, _, Reason} -> ?assertEqual(normal, Reason)
            end,
            ok = logger_proxy_idle(),
            ok = erpc:call(Node, ?MODULE, logger_proxy_idle, []),
            ?assertEqual(10, no_secret_forwarded(0))
        end)
    after
        _ = supervisor:terminate_child(logger_sup, logger_proxy),
        {ok, _} = beamtalk_log_forwarder:restart()
    end.

start_held(Logger) ->
    logger_olp:start_link(logger_proxy, ?MODULE, Logger, logger:get_proxy_config()).

init(Logger) ->
    Ref = monitor(process, Logger),
    receive
        {system, _, _} = Request -> self() ! Request;
        {'DOWN', Ref, process, _, _} -> ok
    end,
    true = demonitor(Ref, [flush]),
    beamtalk_log_forwarder:init([]).

handle_load(Request, State) -> beamtalk_log_forwarder:handle_load(Request, State).

no_secret_forwarded(N) ->
    receive
        {forwarded, Event} ->
            ?assertEqual(nomatch, string:find(io_lib:format("~tp", [Event]), ?SECRET)),
            no_secret_forwarded(N + 1)
    after 0 -> N
    end.

%% `logger_proxy` has handled every event sent to it before this call.
logger_proxy_idle() ->
    %% White-box: any synchronous request to OTP's process will do.
    _ = sys:get_state(logger_proxy),
    ok.

proxy_module() ->
    %% White-box: the key `install/0` changes; OTP has no other view of it.
    maps:get(module, sys:get_state(logger_proxy)).

unknown_request_is_not_sent_test() ->
    ?assertEqual(st, beamtalk_log_forwarder:handle_load({remote, node(), {new_shape, x}}, st)).

%% Fails if OTP changes the state of its process.
install_test() ->
    ok = beamtalk_log_forwarder:install(),
    ok = beamtalk_log_forwarder:install(),
    ?assertEqual(beamtalk_log_forwarder, proxy_module()).

%% Another process has the name, so that ours cannot start.
not_installable_forwards_nothing_test() ->
    Capture = beamtalk_test_log:start_capture(debug),
    ok = supervisor:terminate_child(logger_sup, logger_proxy),
    true = register(logger_proxy, self()),
    try
        ok = beamtalk_log_forwarder:install(),
        ?assertEqual({error, not_found}, supervisor:get_childspec(logger_sup, logger_proxy)),
        ?assertNotEqual(
            nomatch, string:find(io_lib:format("~tp", [beamtalk_test_log:drain()]), "not sent")
        )
    after
        true = unregister(logger_proxy),
        beamtalk_test_log:stop_capture(Capture),
        {ok, _} = beamtalk_log_forwarder:restart()
    end.

%% OTP's own process, as before the runtime starts.
install_replaces_the_process_of_otp_test() ->
    ok = supervisor:terminate_child(logger_sup, logger_proxy),
    {ok, _} = logger_proxy:restart(),
    ?assertEqual(logger_proxy, proxy_module()),
    ok = beamtalk_log_forwarder:install(),
    ?assertEqual(beamtalk_log_forwarder, proxy_module()).

%% A hot upgrade loads the module twice at most before the old code goes.
reload_keeps_it_test() ->
    ok = beamtalk_log_forwarder:install(),
    Before = whereis(logger_proxy),
    [
        begin
            _ = code:purge(beamtalk_log_forwarder),
            {module, _} = code:load_file(beamtalk_log_forwarder)
        end
     || _ <- [1, 2]
    ],
    ?assertEqual(beamtalk_log_forwarder, proxy_module()),
    ?assertEqual(Before, whereis(logger_proxy)).
