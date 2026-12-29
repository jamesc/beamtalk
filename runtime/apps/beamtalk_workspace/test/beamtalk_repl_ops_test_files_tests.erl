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
                {"a request that says too little", fun bad_request/1}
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
    {started, _} = Index = beamtalk_test_boot:ensure_server(beamtalk_workspace_test_index),
    Workspace#{index => Index}.

case_teardown(#{index := Index, project := Dir} = Workspace) ->
    ok = beamtalk_test_boot:stop_server(Index),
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
    ?assertEqual([One#{<<"loaded">> => true}], maps:get(<<"tests">>, ready(Request))).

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
        end)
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
