%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_refactor_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
The structural refactor ops (BT-5728): `remove-method`, `remove-class`,
`rename-class` and `rename-method`, and the `process-tree`,
`process-tree-system` and `nodes` reads.

Driven through `beamtalk_repl_ops:request/3`, the entry point LiveView and MCP
use. The fixture is a real in-project file graph loaded through the file
loader, as `beamtalk_behaviour_intrinsics_rename_to_tests` sets it up, so the
rename paths classify the classes as project classes and reach their
ChangeLog recording.

The names are params, never Beamtalk source: a selector or class name that
would have changed the meaning of the old `eval` expression (a `.`, a space, a
second statement) is only ever a name that does not exist.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%====================================================================
%% Fixture
%%====================================================================

sources() ->
    [
        {"bt5728_gadget.bt", <<
            "Value subclass: Bt5728Gadget\n"
            "  greet -> String => \"hi\"\n"
            "  wave -> String => \"wave\"\n"
            "  hum -> String => \"hum\"\n"
            "  shout -> String => \"shout\"\n"
            "  class make -> Integer => 1"
        >>},
        {"bt5728_gizmo.bt", <<"Value subclass: Bt5728Gizmo\n  v => 1">>},
        {"bt5728_doodad.bt", <<"Value subclass: Bt5728Doodad\n  v => 1">>}
    ].

fixture_classes() ->
    ['Bt5728Gadget', 'Bt5728Gizmo', 'Bt5728Doodad', 'Bt5728Thing', 'Bt5803Dyn'].

setup() ->
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    beamtalk_test_boot:compiler(),
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_wait:class('Object'),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    ProjDir = beamtalk_test_fs:tmp_dir("bt5728_refactor_ops"),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => <<"bt5728_refactor_ops_ws">>,
        project_path => list_to_binary(ProjDir),
        created_at => erlang:system_time(second),
        mode => run
    }),
    ChangelogWs = beamtalk_test_fs:start_changelog_workspace(),
    beamtalk_compiler_server:clear_classes(),
    lists:foreach(
        fun({File, Source}) ->
            Path = filename:join(ProjDir, File),
            ok = file:write_file(Path, Source),
            {ok, _, _} = beamtalk_repl_loader:handle_load(
                Path,
                beamtalk_repl_state:new(),
                beamtalk_repl_compiler:build_class_indexes()
            )
        end,
        sources()
    ),
    #{proj_dir => ProjDir, changelog_ws => ChangelogWs}.

teardown(#{proj_dir := ProjDir, changelog_ws := ChangelogWs}) ->
    lists:foreach(
        fun(ClassName) ->
            case beamtalk_class_registry:whereis_class(ClassName) of
                undefined -> ok;
                Pid -> beamtalk_test_proc:stop(Pid)
            end
        end,
        fixture_classes()
    ),
    beamtalk_test_fs:stop_changelog_workspace(ChangelogWs),
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear(),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    _ = file:del_dir_r(ProjDir),
    ok.

refactor_ops_test_() ->
    {setup, fun setup/0, fun teardown/1, [
        {"remove-method removes an instance-side method", fun remove_method_instance/0},
        {"remove-method with side class removes the class-side method",
            fun remove_method_class_side/0},
        {"remove-method records the caller's author", fun remove_method_records_author/0},
        {"remove-method records the request's author, not a stamp on the calling process (BT-5931)",
            fun remove_method_explicit_author_beats_stamp/0},
        {"classRemoveSelector/3 records the author it is given, whatever the process dictionary holds (BT-5931)",
            fun primitive_takes_author_argument/0},
        {"remove-method of a selector the class lacks is selector_not_found",
            fun remove_method_missing_selector/0},
        {"a name is never source: a statement in the selector removes nothing else",
            fun selector_is_never_source/0},
        {"an unknown class is class_not_found and creates no atom", fun unknown_class/0},
        {"a remove or rename of a selector no method has creates no atom",
            fun absent_selector_creates_no_atom/0},
        {"rename-method refuses a new selector that is not a selector",
            fun rename_method_refuses_injected_selector/0},
        {"rename-class refuses a new name that is not a class name",
            fun rename_class_refuses_bad_name/0},
        {"a refused new selector or class name creates no atom",
            fun refused_new_name_creates_no_atom/0},
        {"a class with no source refuses a bad new name or selector",
            fun sourceless_class_refuses_bad_names/0},
        {"rename-method renames the selector", fun rename_method_renames/0},
        {"rename-method of a missing selector is selector_not_found",
            fun rename_method_missing_selector/0},
        {"rename-class renames the class", fun rename_class_renames/0},
        {"rename-class onto a loaded class is refused", fun rename_class_collision/0},
        {"remove-class removes the class and reports flushable", fun remove_class_removes/0},
        {"each op names the missing param", fun missing_params/0},
        {"remove-method and rename-method refuse an unrecognised side", fun bad_side/0},
        {"a name no atom can hold is refused", fun overlong_name/0}
    ]}.

%%====================================================================
%% Helpers
%%====================================================================

request(Op, Params) ->
    beamtalk_repl_ops:request(Op, Params, self()).

class_object(Name) ->
    beamtalk_class_registry:class_object_from_pid(beamtalk_class_registry:whereis_class(Name)).

includes(Name, Selector) ->
    beamtalk_behaviour_intrinsics:classIncludesSelector(class_object(Name), Selector).

class_side_includes(Name, Selector) ->
    beamtalk_behaviour_intrinsics:classIncludesSelector(
        beamtalk_behaviour_intrinsics:classClass(class_object(Name)), Selector
    ).

entries_of_kind(Kind) ->
    [
        E
     || E <- beamtalk_workspace_changelog:entries(),
        beamtalk_workspace_changelog:entry_kind(E) =:= Kind
    ].

%%====================================================================
%% Tests
%%====================================================================

remove_method_instance() ->
    ?assert(includes('Bt5728Gadget', wave)),
    ?assertEqual(
        {value, #{
            <<"class">> => <<"Bt5728Gadget">>,
            <<"selector">> => <<"wave">>,
            <<"side">> => <<"instance">>
        }},
        request(<<"remove-method">>, #{
            <<"class">> => <<"Bt5728Gadget">>, <<"selector">> => <<"wave">>
        })
    ),
    ?assertNot(includes('Bt5728Gadget', wave)),
    ?assert(includes('Bt5728Gadget', greet)).

remove_method_class_side() ->
    ?assert(class_side_includes('Bt5728Gadget', make)),
    ?assertMatch(
        {value, #{<<"side">> := <<"class">>}},
        request(<<"remove-method">>, #{
            <<"class">> => <<"Bt5728Gadget">>,
            <<"selector">> => <<"make">>,
            <<"side">> => <<"class">>
        })
    ),
    ?assertNot(class_side_includes('Bt5728Gadget', make)).

remove_method_records_author() ->
    {value, _} = request(<<"remove-method">>, #{
        <<"class">> => <<"Bt5728Gadget">>,
        <<"selector">> => <<"hum">>,
        <<"author">> => <<"liveview">>,
        <<"author_kind">> => <<"agent">>
    }),
    [Entry] = [
        E
     || E <- entries_of_kind('remove-method'),
        beamtalk_workspace_changelog:entry_selector(E) =:= <<"hum">>
    ],
    ?assertEqual(<<"Bt5728Gadget">>, beamtalk_workspace_changelog:entry_class(Entry)),
    ?assertEqual(agent, beamtalk_workspace_changelog:entry_author_kind(Entry)),
    %% The stamp does not leak onto the calling process.
    %% White-box on purpose: pins that the author stamp is not left in the caller's process dictionary.
    ?assertEqual(undefined, erlang:get('$beamtalk_author_kind')).

%% ADR 0157: the request's author is passed to the primitive. A stamp already on
%% the calling process (a stale one, here) neither wins nor is disturbed.
remove_method_explicit_author_beats_stamp() ->
    %% White-box on purpose: plants a stale `'$beamtalk_author'` / `'$beamtalk_author_kind'` process-dictionary stamp to pin that the request's explicit author wins (ADR 0157).
    erlang:put('$beamtalk_author', <<"stale">>),
    erlang:put('$beamtalk_author_kind', human),
    try
        {value, _} = request(<<"save-method">>, #{
            <<"class">> => <<"Bt5728Gadget">>,
            <<"selector">> => <<"zap">>,
            <<"source">> => <<"zap -> Integer => 1">>
        }),
        {value, _} = request(<<"remove-method">>, #{
            <<"class">> => <<"Bt5728Gadget">>,
            <<"selector">> => <<"zap">>,
            <<"author">> => <<"explicit">>,
            <<"author_kind">> => <<"agent">>
        }),
        [Entry | _] = lists:reverse([
            E
         || E <- entries_of_kind('remove-method'),
            beamtalk_workspace_changelog:entry_selector(E) =:= <<"zap">>
        ]),
        ?assertEqual(<<"explicit">>, beamtalk_workspace_changelog:entry_author(Entry)),
        ?assertEqual(agent, beamtalk_workspace_changelog:entry_author_kind(Entry)),
        %% White-box on purpose: pins that the stale stamp is left undisturbed in the caller's process dictionary.
        ?assertEqual(<<"stale">>, erlang:get('$beamtalk_author')),
        ?assertEqual(human, erlang:get('$beamtalk_author_kind'))
    after
        erlang:erase('$beamtalk_author'),
        erlang:erase('$beamtalk_author_kind')
    end.

%% Pins ADR 0157: the author is an argument of the primitive. Called directly
%% (no `with_author/2` stamping around it), a different stamp on the calling
%% process must not be what gets recorded.
primitive_takes_author_argument() ->
    %% White-box on purpose: plants a stale `'$beamtalk_author'` / `'$beamtalk_author_kind'` process-dictionary stamp to pin that the request's explicit author wins (ADR 0157).
    erlang:put('$beamtalk_author', <<"stale">>),
    erlang:put('$beamtalk_author_kind', human),
    try
        {value, _} = request(<<"save-method">>, #{
            <<"class">> => <<"Bt5728Gadget">>,
            <<"selector">> => <<"zip">>,
            <<"source">> => <<"zip -> Integer => 1">>
        }),
        {ok, ClassObject} = beamtalk_repl_ops_edit_test_class_object(<<"Bt5728Gadget">>),
        _ = beamtalk_class_refactor:classRemoveSelector(ClassObject, zip, {<<"explicit">>, agent}),
        [Entry | _] = lists:reverse([
            E
         || E <- entries_of_kind('remove-method'),
            beamtalk_workspace_changelog:entry_selector(E) =:= <<"zip">>
        ]),
        ?assertEqual(<<"explicit">>, beamtalk_workspace_changelog:entry_author(Entry)),
        ?assertEqual(agent, beamtalk_workspace_changelog:entry_author_kind(Entry))
    after
        erlang:erase('$beamtalk_author'),
        erlang:erase('$beamtalk_author_kind')
    end.

beamtalk_repl_ops_edit_test_class_object(Class) ->
    {ok, Name} = beamtalk_text:to_existing_atom(Class),
    {ok, beamtalk_class_registry:resolve_class_object(Name)}.

remove_method_missing_selector() ->
    ?assertMatch(
        {error, #beamtalk_error{kind = selector_not_found}},
        request(<<"remove-method">>, #{
            <<"class">> => <<"Bt5728Gadget">>, <<"selector">> => <<"noSuchSelector">>
        })
    ).

%% The old surfaces built `Bt5728Gadget removeSelector: #<selector>` and ran it
%% through `eval`, so a selector carrying a second statement ran it. Here it is
%% one name the class does not define: nothing else happens.
selector_is_never_source() ->
    ?assertMatch(
        {error, #beamtalk_error{kind = selector_not_found}},
        request(<<"remove-method">>, #{
            <<"class">> => <<"Bt5728Gadget">>,
            <<"selector">> => <<"greet. Bt5728Gizmo removeFromSystem">>
        })
    ),
    ?assertNotEqual(undefined, beamtalk_class_registry:whereis_class('Bt5728Gizmo')),
    ?assert(includes('Bt5728Gadget', greet)).

unknown_class() ->
    Name = <<"Bt5728NoSuchClass_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    ?assertMatch(
        {error, #beamtalk_error{kind = class_not_found}},
        request(<<"remove-class">>, #{<<"class">> => Name})
    ),
    %% The selector is only made a Symbol once the class resolves.
    Selector = <<"bt5728NoSuchSelector_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    ?assertMatch(
        {error, #beamtalk_error{kind = class_not_found}},
        request(<<"remove-method">>, #{<<"class">> => Name, <<"selector">> => Selector})
    ),
    ?assertError(badarg, binary_to_existing_atom(Name, utf8)),
    ?assertError(badarg, binary_to_existing_atom(Selector, utf8)).

%% BT-5728: only a NEW name may create an atom. A selector the class must
%% already define is looked up; one with no atom is `selector_not_found`.
absent_selector_creates_no_atom() ->
    Old = <<"bt5728Absent_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    New = <<"bt5728New_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    ?assertMatch(
        {error, #beamtalk_error{kind = selector_not_found}},
        request(<<"remove-method">>, #{<<"class">> => <<"Bt5728Gadget">>, <<"selector">> => Old})
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = selector_not_found}},
        request(<<"rename-method">>, #{
            <<"class">> => <<"Bt5728Gadget">>, <<"selector">> => Old, <<"new_selector">> => New
        })
    ),
    ?assertError(badarg, binary_to_existing_atom(Old, utf8)),
    ?assertError(badarg, binary_to_existing_atom(New, utf8)).

%% BT-5728: the new selector is spliced into the class's source as the
%% replacement text, so text that would close the method and add another is
%% refused by the compiler's selector rule, before anything changes.
rename_method_refuses_injected_selector() ->
    Before = beamtalk_workspace_meta:get_class_source(<<"Bt5728Gadget">>),
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_argument}},
        request(<<"rename-method">>, #{
            <<"class">> => <<"Bt5728Gadget">>,
            <<"selector">> => <<"shout">>,
            <<"new_selector">> => <<"hi => 1.\n  evil => 2\n  shout2">>
        })
    ),
    ?assert(includes('Bt5728Gadget', shout)),
    ?assertNot(includes('Bt5728Gadget', evil)),
    ?assertEqual(Before, beamtalk_workspace_meta:get_class_source(<<"Bt5728Gadget">>)).

%% BT-5728: the new class name is spliced into source too; one that is not a
%% class name is refused before the class changes.
rename_class_refuses_bad_name() ->
    Before = beamtalk_workspace_meta:get_class_source(<<"Bt5728Gadget">>),
    [
        ?assertMatch(
            {error, #beamtalk_error{kind = invalid_argument}},
            request(<<"rename-class">>, #{<<"class">> => <<"Bt5728Gadget">>, <<"new_name">> => Bad}),
            Bad
        )
     || Bad <- [<<"Bt5728 Bad">>, <<"Bt5728Bad. Object">>, <<"bt5728lower">>]
    ],
    ?assertNotEqual(undefined, beamtalk_class_registry:whereis_class('Bt5728Gadget')),
    ?assertEqual(Before, beamtalk_workspace_meta:get_class_source(<<"Bt5728Gadget">>)).

%% BT-5728: a new name is checked by its rule before it becomes an
%% atom, so a refused rename leaves no atom behind. Each name is fresh: one is
%% not a selector at all, one is not one selector, one is not a class name.
refused_new_name_creates_no_atom() ->
    Id = list_to_binary(beamtalk_test_unique:id()),
    BadSelectors = [
        <<"bt5728 refused", Id/binary>>,
        <<"bt5728a:refused", Id/binary>>
    ],
    BadName = <<"Bt5728 Refused", Id/binary>>,
    [
        ?assertMatch(
            {error, #beamtalk_error{kind = invalid_argument}},
            request(<<"rename-method">>, #{
                <<"class">> => <<"Bt5728Gadget">>,
                <<"selector">> => <<"shout">>,
                <<"new_selector">> => Bad
            }),
            Bad
        )
     || Bad <- BadSelectors
    ],
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_argument}},
        request(<<"rename-class">>, #{<<"class">> => <<"Bt5728Gadget">>, <<"new_name">> => BadName})
    ),
    [
        ?assertError(badarg, binary_to_existing_atom(Bad, utf8))
     || Bad <- [BadName | BadSelectors]
    ],
    ?assert(includes('Bt5728Gadget', shout)).

%% BT-5803: a ClassBuilder class has no source to recompile, so the new name
%% is refused only by its check: `invalid_argument`, before anything changes,
%% from the op and from the primitive the op calls.
sourceless_class_refuses_bad_names() ->
    {ok, Pid} = beamtalk_class_builder:register(#{
        className => 'Bt5803Dyn',
        superclassRef => 'Object',
        fieldSpecs => #{},
        methodSpecs => #{bump => fun(Self, _Args, State) -> {reply, 1, State, Self} end}
    }),
    [
        ?assertMatch(
            {error, #beamtalk_error{kind = invalid_argument}},
            request(<<"rename-class">>, #{<<"class">> => <<"Bt5803Dyn">>, <<"new_name">> => Bad}),
            Bad
        )
     || Bad <- [<<"Bt5803 Bad">>, <<"bt5803lower">>]
    ],
    [
        ?assertMatch(
            {error, #beamtalk_error{kind = invalid_argument}},
            request(<<"rename-method">>, #{
                <<"class">> => <<"Bt5803Dyn">>,
                <<"selector">> => <<"bump">>,
                <<"new_selector">> => Bad
            }),
            Bad
        )
     || Bad <- [<<"bump bar">>, <<"a:b">>]
    ],
    ?assertEqual(Pid, beamtalk_class_registry:whereis_class('Bt5803Dyn')),
    ?assert(includes('Bt5803Dyn', bump)).

rename_method_renames() ->
    ?assertEqual(
        {value, #{
            <<"class">> => <<"Bt5728Gadget">>,
            <<"selector">> => <<"salute">>,
            <<"old_selector">> => <<"greet">>,
            <<"side">> => <<"instance">>
        }},
        request(<<"rename-method">>, #{
            <<"class">> => <<"Bt5728Gadget">>,
            <<"selector">> => <<"greet">>,
            <<"new_selector">> => <<"salute">>
        })
    ),
    ?assert(includes('Bt5728Gadget', salute)),
    ?assertNot(includes('Bt5728Gadget', greet)),
    ?assertMatch([_ | _], entries_of_kind('rename-method')).

rename_method_missing_selector() ->
    ?assertMatch(
        {error, #beamtalk_error{kind = selector_not_found}},
        request(<<"rename-method">>, #{
            <<"class">> => <<"Bt5728Gadget">>,
            <<"selector">> => <<"noSuchSelector">>,
            <<"new_selector">> => <<"stillNone">>
        })
    ).

rename_class_renames() ->
    ?assertEqual(
        {value, #{<<"class">> => <<"Bt5728Thing">>, <<"old_class">> => <<"Bt5728Doodad">>}},
        request(<<"rename-class">>, #{
            <<"class">> => <<"Bt5728Doodad">>, <<"new_name">> => <<"Bt5728Thing">>
        })
    ),
    ?assertEqual(undefined, beamtalk_class_registry:whereis_class('Bt5728Doodad')),
    ?assertNotEqual(undefined, beamtalk_class_registry:whereis_class('Bt5728Thing')),
    ?assertMatch([_ | _], entries_of_kind('rename-class')).

rename_class_collision() ->
    ?assertMatch(
        {error, #beamtalk_error{}},
        request(<<"rename-class">>, #{
            <<"class">> => <<"Bt5728Gadget">>, <<"new_name">> => <<"Bt5728Gizmo">>
        })
    ),
    ?assertNotEqual(undefined, beamtalk_class_registry:whereis_class('Bt5728Gadget')).

remove_class_removes() ->
    ?assertEqual(
        {value, #{<<"class">> => <<"Bt5728Gizmo">>, <<"flushable">> => true}},
        request(<<"remove-class">>, #{<<"class">> => <<"Bt5728Gizmo">>})
    ),
    ?assertEqual(undefined, beamtalk_class_registry:whereis_class('Bt5728Gizmo')).

missing_params() ->
    %% BT-6243: an absent param is `dispatch/4`'s `missing_parameter`, naming the
    %% op and the param; a blank one is present, so the handler's own
    %% `invalid_argument` stays.
    [
        ?assertMatch(
            {error, #beamtalk_error{
                kind = missing_parameter, details = #{op := Op, parameter := Key}
            }},
            request(Op, Params)
        )
     || {Op, Key, Params} <- [
            {<<"remove-method">>, <<"selector">>, #{<<"class">> => <<"Bt5728Gadget">>}},
            {<<"remove-class">>, <<"class">>, #{}},
            {<<"rename-class">>, <<"new_name">>, #{<<"class">> => <<"Bt5728Gadget">>}},
            {<<"rename-method">>, <<"new_selector">>, #{
                <<"class">> => <<"Bt5728Gadget">>, <<"selector">> => <<"v">>
            }}
        ]
    ],
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_argument}},
        request(<<"remove-method">>, #{<<"class">> => <<>>, <<"selector">> => <<"v">>})
    ).

bad_side() ->
    [
        ?assertMatch(
            {error, #beamtalk_error{kind = invalid_argument}},
            request(Op, Params#{<<"side">> => <<"meta">>})
        )
     || {Op, Params} <- [
            {<<"remove-method">>, #{<<"class">> => <<"Bt5728Gadget">>, <<"selector">> => <<"v">>}},
            {<<"rename-method">>, #{
                <<"class">> => <<"Bt5728Gadget">>,
                <<"selector">> => <<"v">>,
                <<"new_selector">> => <<"w">>
            }}
        ]
    ].

overlong_name() ->
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_argument}},
        request(<<"rename-class">>, #{
            <<"class">> => <<"Bt5728Gadget">>, <<"new_name">> => binary:copy(<<"A">>, 300)
        })
    ).

%%====================================================================
%% Process tree and node list
%%====================================================================

process_tree_test_() ->
    {setup,
        fun() ->
            beamtalk_test_boot:compiler(),
            %% BT-6618: `ProcessNavigation` is a stdlib class, which only a module that
            %% loaded the stdlib before this one has registered; boot it here so the
            %% fixture holds in any order (and alone), not only after such a module.
            ok = beamtalk_test_boot:boot_real_stdlib('ProcessNavigation')
        end,
        fun(_) -> ok end, [
            {"process-tree answers asDictionaries rows as JSON values", fun process_tree_rows/0},
            {"process-tree-system answers at least the default scope's rows",
                fun process_tree_system_rows/0},
            {"process-tree builds at most the cap's rows and says it cut",
                fun process_tree_caps_rows/0},
            {"process-tree answers a non-structured raise as a structured error",
                fun process_tree_structures_any_raise/0},
            {"nodes answers a row per connected node", fun nodes_rows/0}
        ]}.

process_tree_rows() ->
    {value, #{<<"nodes">> := Rows, <<"truncated">> := false}} = request(<<"process-tree">>, #{}),
    ?assert(is_list(Rows)),
    lists:foreach(fun assert_tree_row/1, Rows).

%% The system scope is never empty (the runtime's own supervisors are in it),
%% so its rows prove the shape: JSON objects, not display strings.
process_tree_system_rows() ->
    {value, #{<<"nodes">> := Default}} = request(<<"process-tree">>, #{}),
    {value, #{<<"nodes">> := System}} = request(<<"process-tree-system">>, #{}),
    ?assert(length(System) >= length(Default)),
    ?assertMatch([_ | _], System),
    lists:foreach(fun assert_tree_row/1, System).

%% One `asDictionaries` row in the wire shape: binary keys, the pid as its
%% text (or null), the kind a name, the counts and flags as JSON values.
assert_tree_row(Row) ->
    ?assertMatch(
        #{
            <<"pid">> := _,
            <<"registeredName">> := _,
            <<"kind">> := <<_/binary>>,
            <<"class">> := _,
            <<"childCount">> := Count,
            <<"isSupervisor">> := IsSup,
            <<"parentPid">> := _
        } when is_integer(Count) andalso is_boolean(IsSup),
        Row
    ),
    #{<<"pid">> := Pid} = Row,
    ?assert(Pid =:= null orelse is_binary(Pid)).

%% BT-5821: past the cap only the first rows are built, and `truncated` says
%% so; under it the reply is whole.
process_tree_caps_rows() ->
    {value, #{<<"nodes">> := All, <<"truncated">> := false}} =
        beamtalk_repl_ops_process:process_tree(system, 1000000),
    ?assert(length(All) > 1),
    {value, #{<<"nodes">> := [First], <<"truncated">> := true}} =
        beamtalk_repl_ops_process:process_tree(system, 1),
    assert_tree_row(First).

%% BT-5821: a raise that is not a `#beamtalk_error{}` (here, from projecting
%% the rows) is answered as a structured error, not let out of the handler.
process_tree_structures_any_raise() ->
    meck:new(beamtalk_repl_wire, [passthrough]),
    try
        meck:expect(beamtalk_repl_wire, project, fun(_) -> exit(projection_crashed) end),
        ?assertMatch(
            {error, #beamtalk_error{}},
            beamtalk_test_log:quietly(fun() -> request(<<"process-tree">>, #{}) end)
        )
    after
        meck:unload(beamtalk_repl_wire)
    end.

nodes_rows() ->
    {value, Rows} = request(<<"nodes">>, #{}),
    ?assertEqual(length(nodes()), length(Rows)),
    lists:foreach(
        fun(Row) -> ?assertMatch(#{<<"name">> := <<_/binary>>, <<"skewCount">> := _}, Row) end,
        Rows
    ).

%% The access classes the facade relies on: the mutations and the whole-node
%% view are not reads; the default tree and the node list are.
access_classes_test() ->
    [
        ?assertEqual({ok, execute}, beamtalk_repl_op_table:access(Op))
     || Op <- [
            <<"remove-method">>,
            <<"remove-class">>,
            <<"rename-class">>,
            <<"rename-method">>,
            <<"process-tree-system">>
        ]
    ],
    ?assertEqual({ok, read}, beamtalk_repl_op_table:access(<<"process-tree">>)),
    ?assertEqual({ok, read}, beamtalk_repl_op_table:access(<<"nodes">>)).
