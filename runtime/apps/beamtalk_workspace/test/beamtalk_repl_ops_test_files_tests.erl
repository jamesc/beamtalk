%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_test_files_tests).

-moduledoc """
What the workspace knows of a project's tests before they are loaded (BT-7374): `project-tests`, the
index behind it, and that it has the tests that a run of the loaded ones has.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("eunit/include/eunit.hrl").

project_tests_test_() ->
    {setup, fun suite_setup/0, fun suite_teardown/1,
        {foreach, fun case_setup/0, fun case_teardown/1, [
            fun(Dir) -> {Title, fun() -> Case(Dir) end} end
         || {Title, Case} <- [
                {"the tests before a load are those of a run after it", fun same_tests_as_a_run/1},
                {"the classes that are not loaded", fun classes/1},
                {"the methods in tests that send a selector", fun senders/1},
                {"the tests of a class", fun tests_of/1},
                {"the page of a class", fun page/1},
                {"files that changed, are new or gone", fun changed_files/1},
                {"a file with an error is named", fun broken_file/1},
                {"a file that is not UTF-8 keeps no other from being read", fun not_utf8/1},
                {"what is not known yet is not nothing", fun compiler_away/1},
                {"a file without an answer is read after the others", fun unanswered/1},
                {"a request that says too little", fun bad_request/1},
                {"a load without the one who asked", fun background_load/1},
                {"a release has no tests to load by class", fun release/1},
                {"a stop that comes before the load", fun stop_before_start/1},
                {"a load of one class and what it needs", fun one_class/1},
                {"a stop leaves whole files", fun stopped_load/1},
                {"one load at a time, and how it ends", fun one_load/1}
            ]
        ]}}.

suite_setup() ->
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('TestCase'),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = application:set_env(beamtalk_runtime, root_package, <<"bt7374">>),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl).

suite_teardown(_) ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = application:unset_env(beamtalk_runtime, root_package),
    ok = beamtalk_capability:clear().

case_setup() ->
    Workspace =
        #{project := Dir} = beamtalk_test_fs:start_project_workspace(
            "project_tests", "bt7374"
        ),
    [write(Dir, Name, Text) || {Name, Text} <- project()],
    Servers = [
        {started, _} = beamtalk_test_boot:ensure_server(Server)
     || Server <- [
            beamtalk_repl_test_stops, beamtalk_workspace_test_index, beamtalk_workspace_test_load
        ]
    ],
    Workspace#{servers => Servers}.

case_teardown(#{servers := Servers, project := Dir} = Workspace) ->
    lists:foreach(fun beamtalk_test_boot:stop_server/1, Servers),
    %% Without its files, a load takes the classes of the project away, subclasses first.
    lists:foreach(
        fun(Files) ->
            [ok = file:delete(File) || File <- filelib:wildcard(filename:join(Dir, Files))],
            {ok, _} = sync(Dir, true)
        end,
        ["test/**/*_test.bt", "**/*.bt"]
    ),
    beamtalk_test_fs:stop_project_workspace(Workspace).

project() ->
    [
        {"src/target.bt", "Value subclass: Bt7374Target\n  go => 1\n"},
        {"src/shared.bt",
            "abstract TestCase subclass: Bt7374Shared\n  testInSource => self assert: true\n"},
        {"test/one_test.bt", one("go")},
        {"test/deep/base.bt",
            "abstract TestCase subclass: Bt7374Base\n"
            "  testShared => self assert: (Bt7374Target new go) equals: 1\n"},
        {"test/deep/two_test.bt", "Bt7374Base subclass: Bt7374TwoTest\n  helper => 2\n"},
        {"test/three_test.bt", "Bt7374Shared subclass: Bt7374ThreeTest\n  helper => 2\n"},
        %% A superclass with its package, and a test outside of the class.
        {"test/four_test.bt",
            "stdlib@TestCase subclass: Bt7374FourTest\n  helper => 1\n\n"
            "Bt7374FourTest >> testFour => self assert: true\n"},
        {"test/empty_test.bt", "TestCase subclass: Bt7374EmptyTest\n  helper => 3\n"},
        {"test/helper.bt", "Object subclass: Bt7374Helper\n  testLike => Bt7374Target new\n"},
        {"test/fixtures/sample.bt",
            "TestCase subclass: Bt7374Sample\n  testSample => Bt7374Target new go\n"},
        {"test/other/beamtalk.toml", "[package]\nname = \"other\"\n"},
        {"test/other/test/theirs_test.bt",
            "TestCase subclass: Bt7374TheirsTest\n  testTheirs => Bt7374Target new go\n"}
    ].

one(Sent) ->
    [
        "/// Checks the target.\n/// More of it.\nTestCase subclass: Bt7374OneTest\n\n",
        "  /// It goes.\n  testGo =>\n    t := Bt7374Target new\n",
        "    self assert: (t ",
        Sent,
        ") equals: 1\n\n",
        "  class make => Bt7374Target new\n"
    ].

%%====================================================================
%% Cases
%%====================================================================

same_tests_as_a_run(#{project := Dir}) ->
    {ok, #{errors := []}} = sync(Dir, false),
    #{<<"classes">> := Classes} = ready(#{<<"kind">> => <<"classes">>}),
    Known = [{Name, Tests} || #{<<"name">> := Name, <<"tests">> := [_ | _] = Tests} <- Classes],
    ?assertEqual(
        [
            {<<"Bt7374FourTest">>, [<<"testFour">>]},
            {<<"Bt7374OneTest">>, [<<"testGo">>]},
            {<<"Bt7374ThreeTest">>, [<<"testInSource">>]},
            {<<"Bt7374TwoTest">>, [<<"testShared">>]}
        ],
        Known
    ),
    {ok, #{errors := Bad}} = sync(Dir, true),
    ?assertEqual([], Bad),
    ?assertEqual(
        Known,
        [
            {Name, Tests}
         || #{class := <<"Bt7374", _/binary>> = Name, selectors := Tests} <-
                beamtalk_test_runner:discover_tests()
        ]
    ),
    {value, Rows} = beamtalk_repl_ops_browse:handle_term(<<"browse-classes">>, #{}, msg(), self()),
    ?assertEqual(
        [Name || {Name, _} <- Known],
        [Name || #{<<"name">> := <<"Bt7374", _/binary>> = Name, <<"is_test">> := true} <- Rows]
    ),
    %% A sample can still be run by its name.
    ?assert(lists:member('Bt7374Sample', beamtalk_test_case:find_test_classes())),
    ?assertNot(beamtalk_runtime_api:class_exists('Bt7374TheirsTest')).

classes(#{project := Dir}) ->
    {ok, _} = sync(Dir, false),
    #{<<"classes">> := Classes, <<"broken">> := []} = ready(#{<<"kind">> => <<"classes">>}),
    ?assertEqual(
        [
            <<"Bt7374Base">>,
            <<"Bt7374EmptyTest">>,
            <<"Bt7374FourTest">>,
            <<"Bt7374Helper">>,
            <<"Bt7374OneTest">>,
            <<"Bt7374Sample">>,
            <<"Bt7374ThreeTest">>,
            <<"Bt7374TwoTest">>
        ],
        [Name || #{<<"name">> := Name} <- Classes]
    ),
    [One] = [Class || #{<<"name">> := <<"Bt7374OneTest">>} = Class <- Classes],
    ?assertMatch(
        #{
            <<"superclass">> := <<"TestCase">>,
            <<"comment">> := <<"Checks the target.">>,
            <<"abstract">> := false,
            <<"line">> := 3,
            <<"methods">> := [
                #{<<"selector">> := <<"testGo">>, <<"class_side">> := false, <<"line">> := 6},
                #{<<"selector">> := <<"make">>, <<"class_side">> := true, <<"line">> := 10}
            ]
        },
        One
    ),
    ?assertEqual(<<"one_test.bt">>, filename:basename(maps:get(<<"source_file">>, One))),
    %% Nothing was loaded to know it.
    ?assertNot(beamtalk_runtime_api:class_exists('Bt7374OneTest')),
    {ok, _} = sync(Dir, true),
    ?assertMatch(#{<<"classes">> := []}, ready(#{<<"kind">> => <<"classes">>})).

senders(#{project := Dir}) ->
    Request = #{<<"kind">> => <<"senders">>, <<"selector">> => <<"go">>},
    ?assertEqual(
        [
            {<<"Bt7374Base">>, <<"testShared">>, 2},
            {<<"Bt7374OneTest">>, <<"testGo">>, 8},
            {<<"Bt7374Sample">>, <<"testSample">>, 2}
        ],
        sites(ready(Request))
    ),
    %% From then on `nav-query` has them.
    {ok, _} = sync(Dir, true),
    ?assertEqual([], sites(ready(Request))).

sites(#{<<"sites">> := Sites}) ->
    lists:sort([
        {Class, Method, Line}
     || #{<<"class">> := Class, <<"method">> := Method, <<"line">> := Line} <- Sites
    ]).

tests_of(#{project := Dir}) ->
    Request = #{<<"kind">> => <<"tests-of">>, <<"class">> => <<"Bt7374Target">>},
    One = #{<<"class">> => <<"Bt7374OneTest">>, <<"tests">> => [<<"testGo">>]},
    ?assertMatch(#{<<"tests">> := [#{<<"loaded">> := false}]}, ready(Request)),
    ?assertEqual([One#{<<"loaded">> => false}], maps:get(<<"tests">>, ready(Request))),
    {ok, _} = sync(Dir, true),
    ?assertEqual([One#{<<"loaded">> => true}], maps:get(<<"tests">>, ready(Request))),
    %% And what a test names, which is how a page leads back.
    Names = fun(Class) ->
        maps:get(<<"names">>, ready(#{<<"kind">> => <<"tests-of">>, <<"class">> => Class}))
    end,
    ?assert(lists:member(<<"Bt7374Target">>, Names(<<"Bt7374OneTest">>))),
    ?assertEqual([], Names(<<"Bt7374Target">>)).

page(_Workspace) ->
    ?assertMatch(
        #{
            <<"class">> := #{
                <<"name">> := <<"Bt7374OneTest">>,
                <<"definition">> := <<"TestCase subclass: Bt7374OneTest">>,
                <<"methods">> := [
                    #{
                        <<"selector">> := <<"testGo">>,
                        <<"source">> := <<"  /// It goes.\n  testGo =>\n", _/binary>>
                    },
                    #{<<"selector">> := <<"make">>}
                ]
            }
        },
        ready(#{<<"kind">> => <<"class">>, <<"class">> => <<"Bt7374OneTest">>})
    ),
    ?assertMatch(
        #{<<"class">> := null},
        ready(#{<<"kind">> => <<"class">>, <<"class">> => <<"Bt7374Nowhere">>})
    ).

changed_files(#{project := Dir}) ->
    Of = fun(Selector) ->
        [
            Class
         || {Class, _, _} <- sites(
                ready(#{<<"kind">> => <<"senders">>, <<"selector">> => Selector})
            )
        ]
    end,
    ?assertEqual([], Of(<<"stop">>)),
    write(Dir, "test/one_test.bt", one("stop")),
    write(Dir, "test/new_test.bt", "TestCase subclass: Bt7374NewTest\n  testNew => 1 stop\n"),
    ok = file:delete(filename:join(Dir, "test/fixtures/sample.bt")),
    ?assertEqual([<<"Bt7374NewTest">>, <<"Bt7374OneTest">>], Of(<<"stop">>)),
    ?assertEqual([<<"Bt7374Base">>], Of(<<"go">>)).

broken_file(#{project := Dir}) ->
    write(Dir, "test/broken_test.bt", "TestCase subclass: Bt7374BrokenTest\n  testOne => (1 +\n"),
    #{<<"broken">> := [File]} = ready(#{<<"kind">> => <<"classes">>}),
    ?assertEqual(<<"broken_test.bt">>, filename:basename(File)).

not_utf8(#{project := Dir}) ->
    write(Dir, "test/a_latin_test.bt", [<<"// caf", 16#E9, "\n">>, one("go")]),
    #{<<"broken">> := [File], <<"classes">> := Classes} =
        ready(#{<<"kind">> => <<"classes">>}),
    ?assertEqual(<<"a_latin_test.bt">>, filename:basename(File)),
    ?assert(lists:any(fun(#{<<"name">> := N}) -> N =:= <<"Bt7374TwoTest">> end, Classes)).

unanswered(_Workspace) ->
    ok = application:stop(beamtalk_compiler),
    try
        ok = beamtalk_test_wait:until(fun() ->
            #{<<"state">> := State} = ask(#{<<"kind">> => <<"classes">>}),
            State =:= <<"failed">>
        end),
        %% White-box: which file comes first after a failure is seen in no answer.
        State0 = sys:get_state(beamtalk_workspace_test_index),
        #{} = Unanswered = lists:last(tuple_to_list(State0)),
        [{File, 1}] = maps:to_list(Unanswered),
        {[_ | _] = ToRead, _} = beamtalk_workspace_test_index:compare(State0),
        ?assertMatch({File, _}, lists:last(ToRead))
    after
        beamtalk_test_boot:compiler()
    end.

compiler_away(_Workspace) ->
    ok = application:stop(beamtalk_compiler),
    try
        ok = beamtalk_test_wait:until(fun() ->
            #{<<"state">> := State, <<"classes">> := []} = ask(#{<<"kind">> => <<"classes">>}),
            ?assertNotEqual(<<"ready">>, State),
            State =:= <<"failed">>
        end),
        ?assertMatch(
            {error, #beamtalk_error{kind = compiler_unavailable}},
            dev(<<"load-tests">>, #{<<"class">> => <<"Bt7374OneTest">>})
        )
    after
        beamtalk_test_boot:compiler()
    end.

bad_request(_Workspace) ->
    [
        ?assertMatch(
            {error, #beamtalk_error{kind = argument_error}},
            beamtalk_repl_ops_test_files:handle_term(<<"project-tests">>, Params, msg(), self())
        )
     || Params <- [
            #{<<"kind">> => <<"everything">>},
            #{<<"kind">> => <<"senders">>},
            #{<<"kind">> => <<"class">>, <<"class">> => 1}
        ]
    ].

release(_) ->
    Before = beamtalk_capability:current(),
    ok = beamtalk_capability:set(#{mode => release, include_compiler => true}),
    try
        [
            ?assertMatch(
                {error, #beamtalk_error{kind = release_mode_no_workspace}},
                dev(<<"load-tests">>, Params)
            )
         || Params <- [
                #{<<"class">> => <<"Bt7374OneTest">>},
                #{<<"background">> => true, <<"run">> => <<"r1">>}
            ]
        ]
    after
        ok = beamtalk_capability:set(Before)
    end.

background_load(_) ->
    ?assertEqual(null, load()),
    Asked = self(),
    {Client, Ref} = spawn_monitor(fun() ->
        Asked ! dev(<<"load-tests">>, #{<<"background">> => true, <<"run">> => <<"r1">>})
    end),
    receive
        {'DOWN', Ref, process, Client, normal} -> ok
    end,
    receive
        {value, #{<<"load">> := Started}} ->
            ?assertMatch(#{<<"run">> := <<"r1">>, <<"state">> := <<"starting">>}, Started)
    end,
    ?assertMatch(
        #{
            <<"state">> := <<"finished">>,
            <<"total">> := 10,
            <<"result">> := #{<<"errors">> := [], <<"summary">> := <<"Reloaded 10 of 10 files">>}
        },
        ended()
    ),
    ?assertMatch(#{<<"classes">> := []}, ready(#{<<"kind">> => <<"classes">>})),
    ?assertMatch(
        {error, #beamtalk_error{kind = argument_error}},
        dev(<<"load-tests">>, #{<<"background">> => true})
    ).

stop_before_start(_) ->
    Start = fun(Run) ->
        dev(<<"load-tests">>, #{<<"background">> => true, <<"run">> => Run})
    end,
    {value, #{<<"stopped">> := 0}} = dev(<<"cancel-tests">>, #{<<"run">> => <<"r1">>}),
    ?assertMatch({error, #beamtalk_error{kind = interrupted}}, Start(<<"r1">>)),
    ?assertEqual(null, load()),
    %% It was for that load only.
    {value, #{<<"load">> := #{<<"run">> := <<"r2">>}}} = Start(<<"r2">>),
    ?assertMatch(#{<<"state">> := <<"finished">>}, ended()),
    %% The request for a load is not killed in its place.
    Alias = fun(Params) ->
        beamtalk_repl_test_runs:job_alias(<<"load-tests">>, Params#{<<"run">> => <<"r3">>})
    end,
    ?assertEqual(undefined, Alias(#{<<"background">> => true})),
    ?assertEqual(<<"r3">>, Alias(#{})).

one_class(#{project := Dir}) ->
    {ok, #{errors := []}} = sync(Dir, false),
    ok = write(Dir, "test/helper.bt", "Object subclass: Bt7374Helper\n  class two => 2\n"),
    ok = write(
        Dir,
        "test/deep/two_test.bt",
        "Bt7374Base subclass: Bt7374TwoTest\n  testTwo => self assert: Bt7374Helper two equals: 2\n"
    ),
    %% Nothing names the class of this file, but what it provides needs another one.
    ok = write(Dir, "test/more.bt", "Protocol define: Bt7374Makes\n  make => Bt7374Part new\n"),
    ok = write(Dir, "test/part.bt", "Value subclass: Bt7374Part\n  size => 1\n"),
    Load = fun(Class) -> dev(<<"load-tests">>, #{<<"class">> => Class}) end,
    {value, #{<<"errors">> := [], <<"classes">> := Classes}} = Load(<<"Bt7374TwoTest">>),
    Loaded = [
        <<"Bt7374Base">>,
        <<"Bt7374Helper">>,
        <<"Bt7374Makes">>,
        <<"Bt7374Part">>,
        <<"Bt7374TwoTest">>
    ],
    ?assertEqual(Loaded, lists:usort(Classes) -- [<<"Bt7374Target">>]),
    %% The ones before stay, and nothing else comes.
    {value, #{<<"errors">> := [], <<"classes">> := [<<"Bt7374OneTest">>]}} =
        Load(<<"Bt7374OneTest">>),
    ?assertEqual(
        [<<"Bt7374OneTest">>, <<"Bt7374TwoTest">>],
        [C || #{class := <<"Bt7374", _/binary>> = C} <- beamtalk_test_runner:discover_tests()]
    ),
    {error, #beamtalk_error{kind = class_not_found}} = Load(<<"Bt7374Nowhere">>),
    {error, #beamtalk_error{kind = argument_error}} = Load(7),
    {ok, #{errors := []}} = sync(Dir, true).

%% The two files that were loaded stay. The others are loaded by the next sync, and nothing of them
%% counts as an error.
stopped_load(#{project := Dir}) ->
    Stop = fun
        (loading, 2, 10) -> stop;
        (_, Done, 10) when Done < 10 -> continue
    end,
    {ok, Stopped} = beamtalk_workspace_project_sync:sync_project(Dir, #{
        include_tests => true, progress => Stop
    }),
    ?assertMatch(
        #{
            stopped := 8,
            errors := [],
            changed_count := 2,
            summary := <<"Reloaded 2 of 10 files (8 left when stopped)">>
        },
        Stopped
    ),
    ?assertEqual(2, length(maps:get(classes, Stopped))),
    ?assertMatch(
        {ok, #{stopped := 0, errors := [], changed_count := 8, unchanged_count := 2}},
        sync(Dir, true)
    ),
    %% While they are compiled nothing is loaded yet.
    ok = file:delete(filename:join(Dir, "test/one_test.bt")),
    ok = write(Dir, "test/helper.bt", "Object subclass: Bt7374Helper\n  other => 5\n"),
    ok = write(Dir, "test/empty_test.bt", "TestCase subclass: Bt7374EmptyTest\n  helper => 4\n"),
    ?assertMatch(
        {ok, #{stopped := 2, changed_count := 0, classes := []}},
        beamtalk_workspace_project_sync:sync_project(Dir, #{
            include_tests => true, progress => fun(_, _, _) -> stop end
        })
    ),
    ?assertMatch({ok, #{stopped := 0, changed_count := 2}}, sync(Dir, true)).

one_load(_) ->
    Test = self(),
    Work = fun(Progress) ->
        Told = fun() ->
            receive
                {go, From} -> From ! {told, Progress(loading, 3, 5)}
            end
        end,
        Test ! {work, self()},
        Told(),
        Told(),
        {{value, #{<<"errors">> => []}}, 2}
    end,
    Start = fun(Run) -> beamtalk_workspace_test_load:start(Run, all, Work) end,
    #{run := <<"r1">>} = Start(<<"r1">>),
    Pid =
        receive
            {work, P} -> P
        end,
    Go = fun() ->
        Pid ! {go, self()},
        receive
            {told, Answer} -> Answer
        end
    end,
    ?assertEqual(continue, Go()),
    ?assertMatch(#{run := <<"r1">>, state := loading, done := 3, total := 5}, Start(<<"r2">>)),
    ?assertNot(beamtalk_workspace_test_load:stop(<<"r2">>)),
    ?assertEqual(
        {value, #{<<"stopped">> => 1}}, dev(<<"cancel-tests">>, #{<<"run">> => <<"r1">>})
    ),
    ?assertMatch(#{<<"stopping">> := true}, load()),
    ?assertEqual(stop, Go()),
    ?assertMatch(#{<<"state">> := <<"stopped">>, <<"stopping">> := false}, ended()),
    ?assertNot(beamtalk_workspace_test_load:stop(<<"r1">>)),
    _ = beamtalk_workspace_test_load:start(<<"r3">>, all, fun(_) -> exit(broken) end),
    ?assertMatch(#{<<"state">> := <<"failed">>, <<"error">> := <<"broken">>}, ended()).

%%====================================================================
%% Helpers
%%====================================================================

%% The answer once all files are read.
ready(Params) ->
    beamtalk_test_wait:value(
        fun() ->
            case ask(Params) of
                #{<<"state">> := <<"ready">>} = Answer -> {ok, Answer};
                #{<<"state">> := State} -> State
            end
        end,
        4000
    ).

ask(Params) ->
    {value, Answer} = beamtalk_repl_ops_test_files:handle_term(
        <<"project-tests">>, Params, msg(), self()
    ),
    Answer.

msg() ->
    beamtalk_test_repl:make_msg(<<"project-tests">>, <<"pt-1">>, undefined).

sync(Dir, IncludeTests) ->
    beamtalk_workspace_project_sync:sync_project(Dir, #{include_tests => IncludeTests}).

write(Dir, Name, Text) ->
    Path = filename:join(Dir, Name),
    ok = filelib:ensure_dir(Path),
    ok = file:write_file(Path, Text).

dev(Op, Params) ->
    beamtalk_repl_ops_dev:handle_term(Op, Params, undefined, self()).

load() ->
    #{<<"load">> := Load} = ask(#{<<"kind">> => <<"load">>}),
    Load.

%% The load, once it is over.
ended() ->
    beamtalk_test_wait:value(
        fun() ->
            #{<<"state">> := State} = Load = load(),
            case lists:member(State, [<<"finished">>, <<"stopped">>, <<"failed">>]) of
                true -> {ok, Load};
                false -> State
            end
        end,
        4000
    ).
