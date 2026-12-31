%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_application_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
EUnit tests for beamtalk_workspace_application (BT-7373). This module is the
callback module of the application they start, too: what its start does is in
the environment variable `BT_TEST_SHOP`.
""".

-behaviour(application).

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("eunit/include/eunit.hrl").
-include_lib("kernel/include/logger.hrl").

-export([start/2, stop/1, init/1, start_counter/0, counter/1, start_broken/0]).

-define(APP, bt_test_shop).
-define(HOW, "BT_TEST_SHOP").

application_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun(Log) -> {atom_to_list(Name), fun() -> run_test(Name, Log) end} end
     || Name <- [
            starts,
            failure_leaves_the_node,
            failure_names_the_missing_variable,
            program_exit_leaves_the_node,
            port_in_use,
            unwrapped_port_in_use,
            port_named_by_the_application,
            port_with_a_long_message,
            message_of_another_package,
            needed_package_fails,
            only_needed_packages,
            only_needed_packages_required,
            needed_package_is_tried_again,
            message_that_is_no_text,
            required_raises,
            starts_later,
            half_started_one_leaves_nothing,
            start_outlives_its_caller,
            running_one_is_left_alone,
            asked_not_to_start,
            ended_the_node,
            one_that_ended_is_stopped,
            none,
            none_until_one_is_named,
            not_built,
            announces
        ]
    ]}.

%% The CLI's rule for `--env`, held to the same cases.
is_for_the_node_test() ->
    #{<<"for_the_node">> := Nodes, <<"of_the_project">> := Projects} =
        beamtalk_test_corpus:load_json_fixture([
            "tests", "conformance", "workspace_env_conformance.json"
        ]),
    ?assertEqual(
        {Nodes, []},
        lists:partition(fun beamtalk_workspace_application:is_for_the_node/1, Nodes)
    ),
    ?assertEqual(
        {[], Projects},
        lists:partition(fun beamtalk_workspace_application:is_for_the_node/1, Projects)
    ).

run_test(starts, Log) ->
    boot(optional, Log),
    ?assertMatch(
        #{state := running, name := <<"bt_test_shop">>, reason := undefined}, status()
    ),
    ?assertMatch(#{<<"state">> := <<"running">>, <<"unset">> := []}, file(Log));
run_test(failure_leaves_the_node, Log) ->
    shop("raise"),
    boot(optional, Log),
    ?assertMatch(#{state := failed, reason := <<"The shelves are empty">>}, status()),
    ?assertMatch(
        #{<<"state">> := <<"failed">>, <<"reason">> := <<"The shelves are empty">>}, file(Log)
    ),
    {ok, Written} = file:read_file(Log),
    ?assertMatch({_, _}, binary:match(Written, <<"\n  The shelves are empty\n">>));
run_test(failure_names_the_missing_variable, Log) ->
    os:putenv("BT_TEST_IS_SET", "a secret"),
    shop("log"),
    boot(optional, Log),
    ?assertMatch(
        #{
            state := failed,
            reason := <<"For HTTP, SHOP_ROOT is not set, but BT_TEST_IS_SET is">>,
            unset := [<<"HTTP">>, <<"SHOP_ROOT">>],
            missing := [<<"SHOP_ROOT">>]
        },
        status()
    ),
    {ok, Json} = file:read_file(json_path(Log)),
    ?assertEqual(nomatch, binary:match(Json, <<"a secret">>)),
    os:unsetenv("BT_TEST_IS_SET");
run_test(program_exit_leaves_the_node, Log) ->
    shop("exit"),
    boot(optional, Log),
    ?assertMatch(
        #{state := failed, reason := <<"It ended itself with status 3 while it started.">>},
        status()
    );
run_test(port_in_use, Log) ->
    shop("port"),
    boot(optional, Log),
    ?assertMatch(
        #{reason := <<"A port it wants to listen on is in use already (eaddrinuse).">>}, status()
    );
run_test(unwrapped_port_in_use, Log) ->
    %% What `unwrap` of a Result raises has the name only.
    shop("unwrapped port"),
    boot(optional, Log),
    ?assertMatch(
        #{reason := <<"A port it wants to listen on is in use already (eaddrinuse).">>}, status()
    );
run_test(port_named_by_the_application, Log) ->
    shop("named port"),
    boot(optional, Log),
    ?assertMatch(
        #{
            reason :=
                <<"The shop can't open port 4000. A port it wants to listen on is in use already (eaddrinuse).">>,
            report :=
                <<"The shop can't open port 4000\nA port it wants to listen on is in use already (eaddrinuse).">>
        },
        status()
    );
run_test(port_with_a_long_message, Log) ->
    shop("long port"),
    boot(optional, Log),
    #{reason := Reason} = status(),
    ?assertMatch(<<"The shop can't open xxx", _/binary>>, Reason),
    ?assertNotEqual(nomatch, binary:match(Reason, <<"(eaddrinuse)">>)),
    ?assertEqual(nomatch, binary:match(Reason, <<"second line">>));
run_test(message_of_another_package, Log) ->
    shop("port"),
    Config = config(optional, Log),
    ok = beamtalk_boot_report:capture(fun() ->
        ?LOG_ERROR("The cache is cold", [], #{domain => [beamtalk, user]}),
        beamtalk_workspace_application:boot(Config)
    end),
    #{reason := Reason, report := Report} = status(),
    ?assertEqual(nomatch, binary:match(Reason, <<"cache">>)),
    ?assertNotEqual(nomatch, binary:match(Report, <<"cache">>));
run_test(needed_package_fails, Log) ->
    shop("raise"),
    Config = (config(optional, Log))#{app := bt_test_front, needs := [?APP]},
    ok = beamtalk_workspace_application:boot(Config),
    ?assertMatch(
        #{
            name := <<"bt_test_front">>,
            reason :=
                <<"bt_test_shop, which the project needs, did not start: The shelves are empty">>
        },
        status()
    );
run_test(only_needed_packages, Log) ->
    no_application(optional, Log);
run_test(only_needed_packages_required, Log) ->
    no_application(required, Log);
run_test(needed_package_is_tried_again, Log) ->
    shop("raise"),
    Config = (config(optional, Log))#{app := undefined, needs := [?APP]},
    ok = beamtalk_workspace_application:boot(Config),
    ?assertMatch(#{state := failed, name := undefined}, status()),
    shop("run"),
    ?assertMatch(#{state := none}, beamtalk_workspace_application:start()),
    ?assert(lists:keymember(?APP, 1, application:which_applications()));
run_test(message_that_is_no_text, Log) ->
    shop("bytes"),
    boot(optional, Log),
    ?assertMatch(#{state := failed, reason := <<"Caf…"/utf8>>}, status()),
    ?assertMatch(#{<<"reason">> := <<"Caf…"/utf8>>}, file(Log));
run_test(required_raises, Log) ->
    shop("raise"),
    ?assertError(
        {badmatch, {error, _}}, beamtalk_workspace_application:boot(config(required, Log))
    );
run_test(starts_later, Log) ->
    shop("raise"),
    boot(optional, Log),
    ?assertMatch(#{state := failed}, beamtalk_workspace_application:start()),
    shop("run"),
    ?assertMatch(#{state := running, reason := undefined}, beamtalk_workspace_application:start()),
    ?assertMatch(#{<<"state">> := <<"running">>}, file(Log));
run_test(half_started_one_leaves_nothing, Log) ->
    %% The first process of the tree has its port when the second one fails.
    shop("half"),
    Config = (config(optional, Log))#{needs := [sasl]},
    ok = beamtalk_workspace_application:boot(Config),
    ?assertMatch(#{state := failed}, status()),
    Port = persistent_term:get({?MODULE, port}),
    ?assertEqual(undefined, whereis(bt_test_counter)),
    ?assertEqual({error, econnrefused}, gen_tcp:connect({127, 0, 0, 1}, Port, [])),
    %% What the project needs stays, and the next start uses it as it is.
    ?assert(lists:keymember(sasl, 1, application:which_applications())),
    ?assertMatch(#{state := failed}, beamtalk_workspace_application:start()),
    shop("whole"),
    ?assertMatch(#{state := running}, beamtalk_workspace_application:start()),
    {ok, Socket} = gen_tcp:connect({127, 0, 0, 1}, Port, []),
    ok = gen_tcp:close(Socket);
run_test(start_outlives_its_caller, Log) ->
    shop("raise"),
    boot(optional, Log),
    shop("slow"),
    Caller = spawn(fun() -> beamtalk_workspace_application:start() end),
    ok = beamtalk_test_wait:until(fun() -> whereis(bt_test_slow) =/= undefined end),
    exit(Caller, kill),
    ok = beamtalk_test_wait:dead(Caller),
    ?assertMatch(#{state := starting}, status()),
    ?assert(beamtalk_workspace_application:runs()),
    bt_test_slow ! go,
    ok = beamtalk_test_wait:until(fun() -> maps:get(state, status()) =:= running end),
    ok = application:stop(?APP),
    shop("raise"),
    ?assertMatch(#{state := failed}, beamtalk_workspace_application:start());
run_test(running_one_is_left_alone, Log) ->
    boot(optional, Log),
    Before = whereis(?MODULE),
    ?assertMatch(#{state := running}, beamtalk_workspace_application:start()),
    ?assertMatch({already, #{state := running}}, beamtalk_workspace_application:start(?APP)),
    ?assertEqual(Before, whereis(?MODULE));
run_test(asked_not_to_start, Log) ->
    boot(asked, Log),
    ?assertMatch(#{state := not_started, reason := undefined}, status()),
    ?assertEqual(undefined, whereis(?MODULE)),
    ?assertMatch(#{state := running}, beamtalk_workspace_application:start());
run_test(ended_the_node, Log) ->
    boot(ended, Log),
    ?assertMatch(
        #{state := failed, reason := <<"It ended the whole workspace while it started.">>},
        status()
    ),
    ?assertEqual(undefined, whereis(?MODULE));
run_test(one_that_ended_is_stopped, Log) ->
    boot(optional, Log),
    ok = application:stop(?APP),
    ?assertMatch(#{state := stopped}, status()),
    ?assertNot(beamtalk_workspace_application:runs()),
    ?assertMatch(#{state := running}, beamtalk_workspace_application:start());
run_test(none, _Log) ->
    ?assertMatch(#{state := none, name := undefined}, status()),
    ?assertMatch(#{state := none}, beamtalk_workspace_application:start());
run_test(none_until_one_is_named, Log) ->
    ok = beamtalk_workspace_application:boot((config(optional, Log))#{app := undefined}),
    ?assertNot(filelib:is_file(json_path(Log))),
    ?assertMatch(#{state := none}, status()),
    ?assertMatch({started, #{state := running}}, beamtalk_workspace_application:start(?APP)),
    ?assertMatch(#{<<"state">> := <<"running">>}, file(Log));
run_test(not_built, Log) ->
    ok = beamtalk_workspace_application:boot((config(optional, Log))#{app := bt_test_unbuilt}),
    #{state := failed, reason := Reason} = status(),
    ?assertMatch({_, _}, binary:match(Reason, <<"`beamtalk build`">>));
run_test(announces, Log) ->
    ok = beamtalk_repl_subscriptions:subscribe(classes, self()),
    boot(optional, Log),
    receive
        {beamtalk_announcement, _, 'ApplicationChanged', _, _} -> ok
    after 2000 -> ?assert(false)
    end,
    beamtalk_repl_subscriptions:unsubscribe(classes, self()).

%%% The application

start(_Type, _Args) ->
    case os:getenv(?HOW) of
        "raise" ->
            Error = beamtalk_error:new(user_error, 'ShopSupervisor'),
            {error, beamtalk_error:with_message(Error, <<"The shelves are empty">>)};
        "log" ->
            ?LOG_ERROR("For HTTP, SHOP_ROOT is not set, but BT_TEST_IS_SET is", [], #{
                domain => [beamtalk, user]
            }),
            throw({beamtalk_script_exit, 1});
        "exit" ->
            throw({beamtalk_script_exit, 3});
        "bytes" ->
            Error = beamtalk_error:new(user_error, 'ShopSupervisor'),
            {error, beamtalk_error:with_message(Error, <<"Caf", 233, " is closed">>)};
        "slow" ->
            true = register(bt_test_slow, self()),
            receive
                go -> supervisor:start_link({local, ?MODULE}, ?MODULE, [])
            end;
        "unwrapped port" ->
            Error = beamtalk_error:new(user_error, 'Result'),
            erlang:error(beamtalk_error:with_message(Error, <<"eaddrinuse">>));
        "long port" ->
            Long = lists:duplicate(400, $x),
            ?LOG_ERROR("The shop can't open ~ts\nsecond line", [Long], #{
                domain => [beamtalk, user]
            }),
            {error, eaddrinuse};
        "named port" ->
            ?LOG_ERROR("The shop can't open port 4000", [], #{domain => [beamtalk, user]}),
            {error, eaddrinuse};
        "port" ->
            {error, {shutdown, {failed_to_start_child, web, {listen_error, http, eaddrinuse}}}};
        _ ->
            supervisor:start_link({local, ?MODULE}, ?MODULE, [])
    end.

stop(_State) -> ok.

init([]) ->
    Counter = #{id => counter, start => {?MODULE, start_counter, []}},
    Broken = #{id => broken, start => {?MODULE, start_broken, []}},
    Children =
        case os:getenv(?HOW) of
            "half" -> [Counter, Broken];
            "whole" -> [Counter];
            _ -> []
        end,
    {ok, {#{}, Children}}.

%% A process with a port: any at first, and the same one each time after that.
start_counter() ->
    proc_lib:start_link(?MODULE, counter, [self()]).

counter(Parent) ->
    true = register(bt_test_counter, self()),
    {ok, Socket} = gen_tcp:listen(persistent_term:get({?MODULE, port}, 0), [
        {ip, {127, 0, 0, 1}}, {reuseaddr, true}
    ]),
    {ok, Port} = inet:port(Socket),
    persistent_term:put({?MODULE, port}, Port),
    proc_lib:init_ack(Parent, {ok, self()}),
    receive
        stop -> ok
    end.

start_broken() -> {error, broken}.

%%% Helpers

%% A project with packages to start and no application: nothing "runs", and one that it
%% gets later is started.
no_application(How, Log) ->
    ok = beamtalk_workspace_application:boot(
        (config(How, Log))#{app := undefined, needs := [sasl]}
    ),
    ?assertMatch(#{state := none, name := undefined}, status()),
    ?assertMatch(#{state := none}, beamtalk_workspace_application:start()),
    ?assertMatch({started, #{state := running}}, beamtalk_workspace_application:start(?APP)).

setup() ->
    {ok, _} = application:ensure_all_started(beamtalk_runtime),
    _ = application:load(beamtalk_workspace),
    [
        ok = application:load(
            {application, Name, [
                {description, ""},
                {vsn, "1"},
                {modules, []},
                {registered, []},
                {applications, [kernel, stdlib]},
                {mod, {?MODULE, []}}
            ]}
        )
     || Name <- [?APP, bt_test_front]
    ],
    application:unset_env(beamtalk_workspace, project_application),
    {beamtalk_string, Tmp} = beamtalk_file:'tempDirectory'(),
    Dir = filename:join(Tmp, "bt_application_" ++ beamtalk_test_unique:id()),
    ok = filelib:ensure_path(Dir),
    filename:join(Dir, "startup.log").

cleanup(Log) ->
    os:unsetenv(?HOW),
    persistent_term:erase({?MODULE, port}),
    [
        begin
            _ = application:stop(Name),
            application:unload(Name)
        end
     || Name <- [bt_test_front, ?APP]
    ],
    application:unset_env(beamtalk_workspace, project_application),
    file:del_dir_r(filename:dirname(Log)).

shop(How) -> os:putenv(?HOW, How).

config(How, Log) -> #{app => ?APP, needs => [], how => How, log => Log}.

%% As the start of a detached node does it: `beamtalk_boot_report` listens.
boot(How, Log) ->
    ok = beamtalk_boot_report:capture(fun() ->
        beamtalk_workspace_application:boot(config(How, Log))
    end).

status() -> beamtalk_workspace_application:status().

json_path(Log) -> filename:join(filename:dirname(Log), "application.json").

file(Log) ->
    {ok, Json} = file:read_file(json_path(Log)),
    #{<<"pid">> := Pid} = Status = json:decode(Json),
    ?assertEqual(os:getpid(), integer_to_list(Pid)),
    Status.
