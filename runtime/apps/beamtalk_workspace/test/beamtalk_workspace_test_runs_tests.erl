%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_test_runs_tests).

-moduledoc """
The test runs that the workspace keeps (BT-7497): how a run ends, who waits for it, what stops it, and
`start-tests` and `test-runs` with the tests of a project.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("eunit/include/eunit.hrl").

runs_test_() ->
    {foreach, fun servers/0, fun stop_servers/1, [
        {"a run tells what ended until now, and its result stays", fun progress/0},
        {"one who waits is answered at the end", fun waiting/0},
        {"one who stops waiting doesn't stop the run", fun waiter_gone/0},
        {"the same classes don't run twice at once", fun same_classes/0},
        {"the same classes with other options are refused", fun other_options/0},
        {"a run that is asked for without an owner loses its own", fun joined/0},
        {"a run ends when the last who wants it leaves", fun leaving/0},
        {"one who left before its request came doesn't hold the run", fun left_first/0},
        {"a run ends with the server", fun server_gone/0},
        {"cancel-tests stops a run, and what it found stays", fun cancelled/0},
        {"a run ends with its owner", fun owner/0},
        {"a run that breaks says why", fun broken/0},
        {"the last ten are kept, and all that run", fun last_ten/0},
        {"a request that says too little", fun bad_request/0}
    ]}.

project_test_() ->
    {setup, fun suite_setup/0, fun suite_teardown/1,
        {foreach, fun case_setup/0, fun case_teardown/1, [
            fun(_) -> {Title, Case} end
         || {Title, Case} <- [
                {"a run answers what test answers", fun same_answer/0},
                {"all tests, told class by class", fun all_tests/0},
                {"the scope and the options of test", fun scopes/0},
                {"a failed setUpOnce is a failure of each test", fun set_up_once/0},
                {"what is not there", fun not_there/0}
            ]
        ]}}.

%% `beamtalk-process` has them too.
flags_match_the_shared_fixture_test() ->
    Path = filename:join([
        beamtalk_exec_port:find_project_root(),
        "runtime/apps/beamtalk_runtime/test/fixtures/erl_flags_conformance.json"
    ]),
    {ok, Json} = file:read_file(Path),
    #{<<"flags">> := Flags} = json:decode(Json),
    ?assertEqual(Flags, beamtalk_workspace_test_node:flags()).

%% Each starts a second node.
own_program_test_() ->
    {setup, fun suite_setup/0, fun suite_teardown/1,
        {foreach, fun own_setup/0, fun own_teardown/1, [
            fun(Workspace) -> {Title, fun() -> Case(Workspace) end} end
         || {Title, Case} <- [
                {"tests in a program of their own", fun own_program/1},
                {"beside a running application they are in their own", fun beside_application/1},
                {"it says the same of a failure as the workspace", fun same_details/1},
                {"a program of tests that ends early", fun ended_early/1},
                {"a class that does not load there fails the run", fun not_loaded/1},
                {"a stopped run ends its program", fun own_stopped/1},
                {"without a helper it says where they can run", fun no_helper/1}
            ]
        ]}}.

%%====================================================================
%% The server
%%====================================================================

servers() ->
    [
        beamtalk_test_boot:ensure_server(Server)
     || Server <- [beamtalk_repl_test_stops, beamtalk_workspace_test_runs]
    ].

stop_servers(Servers) -> lists:foreach(fun beamtalk_test_boot:stop_server/1, Servers).

progress() ->
    [ok = beamtalk_repl_subscriptions:subscribe_test_runs(self()) || _ <- [1, 2]],
    {{started, #{number := Number, state := running, planned := 3}}, Worker} = start(
        <<"r1">>, #{<<"ATest">> => [<<"testA">>, <<"testB">>], <<"BTest">> => [<<"testC">>]}
    ),
    %% Told once.
    [Number] = heard_of(),
    Failed = #{name => testB, class => 'ATest', status => fail, error => <<"no">>},
    tell(Worker, {test, #{name => testA, class => 'ATest', status => pass}}),
    tell(Worker, {test, Failed}),
    #{state := running, classes_ended := [], result := Early} =
        beamtalk_workspace_test_runs:wait(Number, 0),
    ?assertMatch(#{total := 2, passed := 1, failed := 1, tests := [_, Failed]}, Early),
    %% The end of a class says it all again.
    tell(Worker, {class, 'ATest', [Failed]}),
    #{result := #{tests := [Failed]}, classes_ended := [<<"ATest">>]} =
        beamtalk_workspace_test_runs:wait(Number, 0),
    Result = beamtalk_test_runner:result_of([Failed], 1.5),
    finish(Worker, {test_results, Result}),
    Over = beamtalk_workspace_test_runs:wait(Number, 4000),
    ?assertMatch(#{state := finished, result := Result, classes_ended := [<<"ATest">>]}, Over),
    ?assertEqual(Over, beamtalk_workspace_test_runs:wait(Number, 4000)),
    ?assertEqual([Over], beamtalk_workspace_test_runs:known()),
    ?assertEqual(none, beamtalk_workspace_test_runs:wait(Number + 1, 4000)).

heard_of() ->
    receive
        {beamtalk_test_run_started, Number} -> [Number | heard_of()]
    after 0 -> []
    end.

waiting() ->
    {{started, #{number := Number}}, Worker} = start(<<"r1">>, plan(<<"ATest">>)),
    ?assertMatch(#{state := running}, beamtalk_workspace_test_runs:wait(Number, 20)),
    Asked = [ask(Number) || _ <- [1, 2]],
    finish(Worker, {test_results, beamtalk_test_runner:result_of([], 0.0)}),
    [?assertMatch(#{state := finished}, answer(One)) || One <- Asked].

waiter_gone() ->
    {{started, #{number := Number}}, Worker} = start(<<"r1">>, plan(<<"ATest">>)),
    {Pid, Ref} = ask(Number),
    exit(Pid, kill),
    receive
        {'DOWN', Ref, process, Pid, killed} -> ok
    end,
    ?assertMatch(#{state := running}, beamtalk_workspace_test_runs:wait(Number, 0)),
    finish(Worker, {test_results, beamtalk_test_runner:result_of([], 0.0)}),
    ?assertMatch(#{state := finished}, beamtalk_workspace_test_runs:wait(Number, 4000)).

same_classes() ->
    {{started, #{number := Number}}, Worker} = start(<<"r1">>, plan(<<"ATest">>)),
    Never = fun(_) -> error(started_twice) end,
    Asked = #{run => <<"r2">>, 'of' => all, plan => plan(<<"ATest">>), work => Never},
    ?assertMatch(
        {already, #{number := Number, run := <<"r1">>}}, beamtalk_workspace_test_runs:start(Asked)
    ),
    {{started, #{number := Other}}, Beside} = start(<<"r3">>, plan(<<"BTest">>)),
    Result = {test_results, beamtalk_test_runner:result_of([], 0.0)},
    [finish(W, Result) || W <- [Worker, Beside]],
    [beamtalk_workspace_test_runs:wait(N, 4000) || N <- [Number, Other]],
    {{started, #{number := Again}}, Last} = start(<<"r4">>, plan(<<"ATest">>)),
    ?assertNotEqual(Number, Again),
    finish(Last, Result).

other_options() ->
    {{started, #{number := Number}}, Worker} = start(
        <<"r1">>, plan(<<"ATest">>), #{options => #{<<"propertySeed">> => 1}}
    ),
    Asked = #{
        run => <<"r2">>, 'of' => all, plan => plan(<<"ATest">>), work => fun(_) -> error(no) end
    },
    {refused, #beamtalk_error{kind = tests_running}} = beamtalk_workspace_test_runs:start(Asked),
    ?assertMatch(
        {already, #{number := Number}},
        beamtalk_workspace_test_runs:start(Asked#{options => #{<<"propertySeed">> => 1}})
    ),
    finish(Worker, {test_results, beamtalk_test_runner:result_of([], 0.0)}),
    %% Two runs of nothing are two runs.
    {{started, #{number := One}}, First} = start(<<"r3">>, #{}),
    {{started, #{number := Two}}, Second} = start(<<"r4">>, #{}),
    ?assertNotEqual(One, Two),
    [finish(W, {error, no_tests}) || W <- [First, Second]].

joined() ->
    Owner = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    {{started, #{number := Number}}, Worker} = start(<<"r1">>, plan(<<"ATest">>), #{
        owner => Owner
    }),
    Again = #{
        run => <<"r2">>, 'of' => all, plan => plan(<<"ATest">>), work => fun(_) -> error(no) end
    },
    {already, _} = beamtalk_workspace_test_runs:start(Again),
    Owner ! stop,
    ok = beamtalk_test_wait:dead(Owner, 4000),
    ?assertMatch(#{state := running}, beamtalk_workspace_test_runs:wait(Number, 0)),
    finish(Worker, {test_results, beamtalk_test_runner:result_of([], 0.0)}),
    ?assertMatch(#{state := finished}, beamtalk_workspace_test_runs:wait(Number, 4000)).

leaving() ->
    [One, Two] = [
        spawn(fun() ->
            receive
                stop -> ok
            end
        end)
     || _ <- [1, 2]
    ],
    Leave = fun beamtalk_workspace_test_runs:leave/1,
    {{started, #{number := Number}}, Worker} = start(<<"r1">>, plan(<<"ATest">>), #{owner => One}),
    {already, _} = join(<<"r2">>, #{owner => Two}),
    %% Two agents of one client: each request counts.
    {already, _} = join(<<"r3">>, #{owner => Two}),
    ?assertEqual({left, false}, Leave(<<"r1">>)),
    ?assertEqual({left, false}, Leave(<<"r1">>)),
    ?assertEqual({left, false}, Leave(<<"r3">>)),
    ?assertMatch(#{state := running}, beamtalk_workspace_test_runs:wait(Number, 0)),
    ?assertEqual({left, true}, Leave(<<"r2">>)),
    ?assertMatch(#{state := stopped}, beamtalk_workspace_test_runs:wait(Number, 0)),
    ok = beamtalk_test_wait:dead(Worker, 4000),
    ?assertEqual({left, false}, Leave(<<"r2">>)),
    ?assertEqual(unknown, Leave(<<"r4">>)),
    %% A connection that ends takes all its requests along.
    {{started, #{number := Next}}, _} = start(<<"r5">>, plan(<<"ATest">>), #{owner => One}),
    {already, _} = join(<<"r6">>, #{owner => Two}),
    {already, _} = join(<<"r7">>, #{owner => Two}),
    One ! stop,
    ok = beamtalk_test_wait:dead(One, 4000),
    ?assertMatch(#{state := running}, beamtalk_workspace_test_runs:wait(Next, 0)),
    Two ! stop,
    ?assertMatch(#{state := stopped}, beamtalk_workspace_test_runs:wait(Next, 4000)),
    %% Who wants it to go on keeps it from every leaving.
    {{started, #{number := Last}}, Staying} = start(<<"r8">>, plan(<<"ATest">>), #{owner => self()}),
    {already, _} = join(<<"r9">>, #{}),
    ?assertEqual({value, #{<<"stopped">> => 0}}, leave(<<"r8">>)),
    ?assertMatch(#{state := running}, beamtalk_workspace_test_runs:wait(Last, 0)),
    finish(Staying, {test_results, beamtalk_test_runner:result_of([], 0.0)}).

%% Both are requests of one connection.
left_first() ->
    {{started, #{number := Number}}, _} = start(<<"r1">>, plan(<<"ATest">>), #{owner => self()}),
    ?assertEqual({value, #{<<"stopped">> => 0}}, leave(<<"r2">>)),
    {already, _} = join(<<"r2">>, #{owner => self()}),
    ?assertMatch(#{state := running}, beamtalk_workspace_test_runs:wait(Number, 0)),
    ?assertEqual({value, #{<<"stopped">> => 1}}, leave(<<"r1">>)),
    ?assertMatch(#{state := stopped}, beamtalk_workspace_test_runs:wait(Number, 0)).

leave(Run) ->
    Params = #{<<"run">> => Run, <<"leave">> => true},
    beamtalk_repl_ops_dev:handle_term(<<"cancel-tests">>, Params, msg(), self()).

join(Run, More) ->
    beamtalk_workspace_test_runs:start(
        maps:merge(
            #{
                run => Run,
                'of' => all,
                plan => plan(<<"ATest">>),
                work => fun(_) -> error(started_twice) end
            },
            More
        )
    ).

server_gone() ->
    {{started, _}, Worker} = start(<<"r1">>, plan(<<"ATest">>)),
    ok = beamtalk_test_proc:stop(whereis(beamtalk_workspace_test_runs)),
    ok = beamtalk_test_wait:dead(Worker, 4000).

cancelled() ->
    {{started, #{number := Number}}, Worker} = start(<<"r1">>, plan(<<"ATest">>)),
    tell(Worker, {test, #{name => testA, class => 'ATest', status => pass}}),
    ?assertEqual({value, #{<<"stopped">> => 1}}, beamtalk_repl_test_runs:cancel(<<"r1">>)),
    ?assertMatch(
        #{state := stopped, result := #{total := 1}},
        beamtalk_workspace_test_runs:wait(Number, 4000)
    ),
    ?assertNot(is_process_alive(Worker)),
    %% A stop that comes first.
    {value, #{<<"stopped">> := 0}} = beamtalk_repl_test_runs:cancel(<<"r2">>),
    Never = fun(_) -> error(started) end,
    {started, #{number := Second}} = beamtalk_workspace_test_runs:start(
        #{run => <<"r2">>, 'of' => all, plan => #{}, work => Never}
    ),
    ?assertMatch(#{state := stopped}, beamtalk_workspace_test_runs:wait(Second, 4000)).

owner() ->
    Owner = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    {{started, #{number := Number}}, Worker} = start(<<"r1">>, plan(<<"ATest">>), #{
        owner => Owner
    }),
    ?assertMatch(#{state := running}, beamtalk_workspace_test_runs:wait(Number, 0)),
    Owner ! stop,
    ?assertMatch(#{state := stopped}, beamtalk_workspace_test_runs:wait(Number, 4000)),
    ok = beamtalk_test_wait:dead(Worker, 4000),
    %% In a job, the owner is the connection and not the job.
    Self = self(),
    ?assertEqual(Self, beamtalk_repl_jobs:owner()),
    {ok, Job, _} = beamtalk_repl_jobs:start(Self, <<"m1">>, fun beamtalk_repl_jobs:owner/0),
    receive
        {request_job_done, Job, Told} -> ?assertEqual(Self, Told)
    end.

broken() ->
    {{started, #{number := Number}}, Worker} = start(<<"r1">>, plan(<<"ATest">>)),
    Error = beamtalk_repl_errors:make(no_tests, 'TestRunner', <<"There are none">>),
    finish(Worker, {error, Error}),
    ?assertMatch(
        #{state := failed, error := Error}, beamtalk_workspace_test_runs:wait(Number, 4000)
    ),
    {{started, #{number := Second}}, Crashing} = start(<<"r2">>, plan(<<"ATest">>)),
    exit(Crashing, broken),
    #{state := failed, error := #beamtalk_error{message = Said}} = beamtalk_workspace_test_runs:wait(
        Second, 4000
    ),
    ?assertEqual(<<"Test run failed: broken">>, beamtalk_text:to_binary(Said)).

last_ten() ->
    {{started, #{number := First}}, Running} = start(<<"long">>, plan(<<"ATest">>)),
    Result = {test_results, beamtalk_test_runner:result_of([], 0.0)},
    Numbers = [
        begin
            Run = integer_to_binary(N),
            {{started, #{number := Number}}, Worker} = start(Run, plan(<<"BTest">>)),
            finish(Worker, Result),
            #{state := finished} = beamtalk_workspace_test_runs:wait(Number, 4000),
            Number
        end
     || N <- lists:seq(1, 12)
    ],
    Known = [Number || #{number := Number} <- beamtalk_workspace_test_runs:known()],
    ?assertEqual(lists:reverse(lists:nthtail(2, Numbers)) ++ [First], Known),
    finish(Running, Result).

bad_request() ->
    [
        ?assertMatch({error, #beamtalk_error{kind = Kind}}, op(Op, Params))
     || {Op, Params, Kind} <- [
            {<<"start-tests">>, #{}, invalid_argument},
            {<<"start-tests">>, #{<<"run">> => <<>>}, invalid_argument},
            {<<"test-runs">>, #{<<"number">> => <<"1">>}, invalid_argument},
            {<<"test-runs">>, #{<<"number">> => 1, <<"wait">> => -1}, invalid_argument},
            {<<"test-runs">>, #{<<"number">> => 99}, not_found}
        ]
    ],
    ?assertEqual({value, #{<<"test_runs">> => []}}, op(<<"test-runs">>, #{})).

%%====================================================================
%% With the tests of a project
%%====================================================================

suite_setup() ->
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('TestCase'),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = application:set_env(beamtalk_runtime, root_package, <<"bt7497">>),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl).

suite_teardown(_) ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = application:unset_env(beamtalk_runtime, root_package),
    ok = beamtalk_capability:clear().

case_setup() ->
    Workspace =
        #{project := Dir} = beamtalk_test_fs:start_project_workspace("test_runs", "bt7497"),
    lists:foreach(
        fun({Name, Text}) ->
            Path = filename:join(Dir, Name),
            ok = filelib:ensure_dir(Path),
            ok = file:write_file(Path, Text)
        end,
        [
            {"test/one_test.bt",
                "TestCase subclass: Bt7497OneTest\n  testBad => self assert: 1 equals: 2\n"
                "  testGood => self assert: true\n"},
            {"test/two_test.bt",
                "TestCase subclass: Bt7497TwoTest\n  testSkip => self skip: \"later\"\n"},
            {"test/three_test.bt",
                "TestCase subclass: Bt7497ThreeTest\n  setUpOnce => self error: \"no\"\n"
                "  testA => self assert: true\n  testB => self assert: true\n"}
        ]
    ),
    {ok, #{errors := []}} = sync(Dir),
    Workspace#{servers => servers()}.

case_teardown(#{servers := Servers, project := Dir} = Workspace) ->
    stop_servers(Servers),
    [ok = file:delete(File) || File <- filelib:wildcard(filename:join(Dir, "test/*.bt"))],
    {ok, _} = sync(Dir),
    beamtalk_test_fs:stop_project_workspace(Workspace).

sync(Dir) -> beamtalk_workspace_project_sync:sync_project(Dir, #{include_tests => true}).

same_answer() ->
    Params = #{<<"class">> => <<"Bt7497OneTest">>},
    {test_results, Result} = beamtalk_repl_ops_dev:handle_term(<<"test">>, Params, msg(), self()),
    #{<<"tests">> := Tests} = beamtalk_repl_protocol:test_results_json(Result),
    Run = run(Params),
    ?assertMatch(
        #{
            <<"state">> := <<"finished">>,
            <<"of">> := [<<"Bt7497OneTest">>],
            <<"planned">> := 2,
            <<"total">> := 2,
            <<"passed">> := 1,
            <<"failed">> := 1,
            <<"tests">> := Tests
        },
        Run
    ),
    {value, #{<<"test_runs">> := [Listed]}} = op(<<"test-runs">>, #{}),
    ?assertEqual(maps:without([<<"tests">>, <<"classes_ended">>], Run), Listed),
    %% On the wire as well.
    ?assert(is_binary(beamtalk_repl_ops:encode({value, #{<<"test_run">> => Run}}, msg()))).

all_tests() ->
    Self = self(),
    Listener = fun(News) -> Self ! {news, News} end,
    beamtalk_test_case:with_listener(Listener, fun() ->
        beamtalk_test_runner:run_classes(['Bt7497OneTest', 'Bt7497TwoTest'], 2)
    end),
    News = [
        receive
            {news, N} -> N
        after 0 -> nothing
        end
     || _ <- lists:seq(1, 5)
    ],
    Told = lists:sort([Name || {test, #{name := Name}} <- News]),
    ?assertEqual([testBad, testGood, testSkip], Told),
    ?assertEqual(
        ['Bt7497OneTest', 'Bt7497TwoTest'], lists:sort([Class || {class, Class, _} <- News])
    ),
    ?assertEqual(undefined, beamtalk_test_case:listener()),
    #{<<"of">> := null, <<"planned">> := Planned, <<"total">> := Total} = run(#{}),
    ?assertEqual(Planned, Total),
    ?assert(Total >= 5).

scopes() ->
    Two = [<<"Bt7497TwoTest">>, <<"Bt7497OneTest">>],
    ?assertMatch(
        #{<<"of">> := Two, <<"classes_ended">> := Two, <<"planned">> := 3, <<"total">> := 3},
        run(#{<<"classes">> => Two})
    ),
    ?assertMatch(
        #{<<"state">> := <<"failed">>, <<"error">> := <<"'classes' must be a list", _/binary>>},
        run(#{<<"classes">> => Two, <<"file">> => <<"test/two_test.bt">>})
    ),
    ?assertMatch(
        #{<<"state">> := <<"failed">>, <<"error">> := <<"'classes' must be a list", _/binary>>},
        run(#{<<"classes">> => [1]})
    ),
    ?assertMatch(
        #{<<"of">> := [<<"Bt7497TwoTest">>], <<"skipped">> := 1, <<"profile">> := _},
        run(#{<<"file">> => <<"test/two_test.bt">>, <<"profile">> => true})
    ),
    ?assertMatch(
        #{<<"of">> := [<<"Bt7497TwoTest>>testSkip">>], <<"planned">> := 1},
        run(#{<<"propertyReplay">> => <<"Bt7497TwoTest>>testSkip#1=p1.AA">>})
    ),
    ?assertMatch(
        #{<<"state">> := <<"failed">>, <<"error">> := <<"'propertySeed' must be", _/binary>>},
        run(#{<<"class">> => <<"Bt7497TwoTest">>, <<"propertySeed">> => <<"x">>})
    ).

set_up_once() ->
    Run = run(#{<<"class">> => <<"Bt7497ThreeTest">>}),
    ?assertMatch(#{<<"planned">> := 2, <<"total">> := 2, <<"failed">> := 2}, Run).

not_there() ->
    ?assertMatch(
        {error, #beamtalk_error{kind = class_not_found}},
        op(<<"start-tests">>, #{
            <<"run">> => <<"r1">>,
            <<"classes">> => [<<"Bt7497OneTest">>, <<"Bt7497NoSuchTest">>]
        })
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = class_not_found}},
        op(<<"start-tests">>, #{<<"run">> => <<"r1">>, <<"class">> => <<"Bt7497NoSuchTest">>})
    ),
    ?assertMatch(
        #{<<"state">> := <<"failed">>, <<"error">> := <<"Test file not found", _/binary>>},
        run(#{<<"file">> => <<"test/no_test.bt">>})
    ).

%%====================================================================
%% In a program of their own
%%====================================================================

own_setup() ->
    ok = beamtalk_workspace_loaded_code:ensure_table(),
    #{project := Dir} = Workspace = case_setup(),
    Temp = filename:join(Dir, "temp"),
    ok = file:make_dir(Temp),
    Old = os:getenv("TMPDIR"),
    true = os:putenv("TMPDIR", Temp),
    Workspace#{temp => Temp, old_temp => Old}.

own_teardown(#{old_temp := Old} = Workspace) ->
    case Old of
        false -> os:unsetenv("TMPDIR");
        _ -> os:putenv("TMPDIR", Old)
    end,
    case_teardown(Workspace).

own_program(#{temp := Temp} = Workspace) ->
    %% A compiled class that is not in the workspace, as one that was removed.
    Gone = 'bt@bt7497@gone',
    {ok, Gone, Binary} = compile:forms([
        {attribute, 1, module, Gone},
        {attribute, 2, export, [{there, 0}]},
        {function, 3, there, 0, [{clause, 3, [], [], [{atom, 3, true}]}]}
    ]),
    Ebin = filename:join(Temp, "ebin"),
    ok = file:make_dir(Ebin),
    ok = file:write_file(filename:join(Ebin, atom_to_list(Gone) ++ ".beam"), Binary),
    true = code:add_pathz(Ebin),
    true = register(bt7497_taken, self()),
    try
        ok = add_test(Workspace, "own", [
            "  testAlone =>\n",
            "    Transcript show: \"no newline\"\n",
            "    self assert: ((Erlang erlang) whereis: #bt7497_taken) equals: #undefined\n",
            "  testGone => self deny: ((Erlang erlang) function_exported: #'bt@bt7497@gone' ",
            "name: #there arity: 0)\n"
        ]),
        ?assertMatch(
            #{
                <<"program">> := <<"own">>,
                <<"state">> := <<"finished">>,
                <<"passed">> := 2,
                <<"failed">> := 0
            },
            run(#{<<"class">> => <<"Bt7497OwnTest">>, <<"program">> => <<"own">>})
        ),
        ?assertEqual({ok, ["ebin"]}, file:list_dir(Temp))
    after
        unregister(bt7497_taken),
        code:del_path(Ebin)
    end.

beside_application(_) ->
    One = #{<<"class">> => <<"Bt7497OneTest">>},
    ?assertMatch(#{<<"program">> := <<"running">>}, run(One)),
    %% Any application will do.
    Ran = lists:keymember(sasl, 1, application:which_applications()),
    try
        {_, #{state := running}} = beamtalk_workspace_application:start(sasl),
        ?assertMatch(#{<<"program">> := <<"own">>, <<"total">> := 2}, run(One)),
        ?assertMatch(
            #{<<"program">> := <<"running">>}, run(One#{<<"program">> => <<"running">>})
        )
    after
        Ran orelse application:stop(sasl),
        application:unset_env(beamtalk_workspace, project_application)
    end.
same_details(_) ->
    One = #{<<"class">> => <<"Bt7497OneTest">>},
    #{<<"program">> := <<"running">>, <<"tests">> := Here} = run(One),
    #{<<"tests">> := There} = run(One#{<<"program">> => <<"own">>}),
    ?assertEqual(untimed(Here), untimed(There)).

not_loaded(_) ->
    Module = 'bt@bt7497@no_file',
    {ok, Module, Binary} = compile:forms([{attribute, erl_anno:new(1), module, Module}]),
    {module, Module} = code:load_binary(Module, "no_file", Binary),
    try
        ?assertMatch(
            #{
                <<"state">> := <<"failed">>,
                <<"error">> :=
                    <<"The program of the tests could not load bt@bt7497@no_file", _/binary>>
            },
            run(#{<<"class">> => <<"Bt7497OneTest">>, <<"program">> => <<"own">>})
        )
    after
        code:delete(Module),
        code:purge(Module)
    end.

untimed(Tests) -> [maps:remove(<<"duration">>, Test) || Test <- Tests].

ended_early(Workspace) ->
    ok = add_test(Workspace, "end", [
        "  testA => self fail: \"",
        lists:duplicate(6000, $z),
        "\"\n",
        "  testB =>\n",
        "    (Erlang io) put_chars: #standard_error chars: \"on fire\"\n",
        "    (Erlang erlang) halt: 3\n"
    ]),
    #{<<"state">> := <<"failed">>, <<"error">> := Error, <<"total">> := 1} = run(
        #{<<"class">> => <<"Bt7497EndTest">>, <<"program">> => <<"own">>}
    ),
    ?assertMatch(
        <<"The program of the tests ended before they did, with status 3:\n", _/binary>>, Error
    ),
    %% Nothing of what the node told, which is in Base64.
    ?assertEqual(nomatch, re:run(Error, "[A-Za-z0-9+/=]{60}")),
    ?assertNotEqual(nomatch, binary:match(Error, <<"on fire">>)).

own_stopped(#{temp := Temp} = Workspace) ->
    ok = add_test(Workspace, "slow", [
        "  testA =>\n",
        "    (Erlang file) write_file: \"temp/started\" bytes: \"\"\n",
        "    (Erlang timer) sleep: #infinity\n"
    ]),
    Params = #{
        <<"run">> => <<"slow">>, <<"class">> => <<"Bt7497SlowTest">>, <<"program">> => <<"own">>
    },
    {value, #{<<"test_run">> := #{<<"number">> := Number}}} = op(<<"start-tests">>, Params),
    ?assertMatch(
        {error, #beamtalk_error{kind = tests_running}},
        op(<<"start-tests">>, Params#{<<"run">> => <<"here">>, <<"program">> => <<"running">>})
    ),
    beamtalk_test_wait:until(fun() -> filelib:is_file(filename:join(Temp, "started")) end, 4000),
    {value, #{<<"stopped">> := 1}} = beamtalk_repl_test_runs:cancel(<<"slow">>),
    ?assertMatch(#{state := stopped}, beamtalk_workspace_test_runs:wait(Number, 4000)),
    beamtalk_test_wait:until(fun() -> file:list_dir(Temp) =:= {ok, ["started"]} end, 4000).

no_helper(#{temp := Temp}) ->
    %% There, but nobody may run it.
    Helper = filename:join([Temp, "helper", "exec"]),
    ok = filelib:ensure_dir(Helper),
    ok = file:write_file(Helper, <<>>),
    Run = beamtalk_subprocess_test_helpers:with_exec_binary(Helper, fun() ->
        run(#{<<"class">> => <<"Bt7497OneTest">>, <<"program">> => <<"own">>})
    end),
    ?assertMatch(
        #{
            <<"state">> := <<"failed">>,
            <<"error">> := <<"The tests can't have a program of their own: ", _/binary>>
        },
        Run
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_argument}},
        op(<<"start-tests">>, #{<<"run">> => <<"r">>, <<"program">> => <<"other">>})
    ).

%% The class `Bt7497<Name>Test`, loaded here.
add_test(#{project := Dir}, Name, Body) ->
    Class = "Bt7497" ++ string:titlecase(Name) ++ "Test",
    File = filename:join([Dir, "test", Name ++ "_test.bt"]),
    ok = file:write_file(File, ["TestCase subclass: ", Class, "\n", Body]),
    {ok, #{errors := []}} = sync(Dir),
    ok.

%%====================================================================
%% Helpers
%%====================================================================

%% Start a run whose work does what the test says.
start(Run, Plan) -> start(Run, Plan, #{}).

start(Run, Plan, More) ->
    Test = self(),
    Work = fun(Listener) ->
        Test ! {working, Run, self()},
        work(Listener)
    end,
    Asked = #{run => Run, 'of' => all, plan => Plan, work => Work},
    Answer = beamtalk_workspace_test_runs:start(maps:merge(Asked, More)),
    receive
        {working, Run, Worker} -> {Answer, Worker}
    end.

work(Listener) ->
    receive
        {tell, From, News} ->
            Listener(News),
            From ! {told, self()},
            work(Listener);
        {finish, Result} ->
            Result
    end.

tell(Worker, News) ->
    Worker ! {tell, self(), News},
    receive
        {told, Worker} -> ok
    end.

finish(Worker, Result) -> Worker ! {finish, Result}.

plan(Class) -> #{Class => [<<"testA">>]}.

ask(Number) ->
    spawn_monitor(fun() -> exit({told, beamtalk_workspace_test_runs:wait(Number, 4000)}) end).

answer({Pid, Ref}) ->
    receive
        {'DOWN', Ref, process, Pid, {told, Run}} -> Run
    end.

%% The run of these params, once it is over.
run(Params) ->
    {value, #{<<"already">> := false, <<"test_run">> := #{<<"number">> := Number}}} = op(
        <<"start-tests">>, Params#{<<"run">> => list_to_binary(beamtalk_test_unique:id())}
    ),
    {value, #{<<"test_run">> := Run}} = op(<<"test-runs">>, #{
        <<"number">> => Number, <<"wait">> => 4000
    }),
    Run.

op(Op, Params) -> beamtalk_repl_ops_test_runs:handle_term(Op, Params, msg(), self()).

msg() -> beamtalk_test_repl:make_msg(<<"start-tests">>, <<"st-1">>, undefined).
