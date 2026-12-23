%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_builtin_guard_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
No operation removes, renames, moves or edits what the standard library brings, and one
that removes a protocol of the project leaves the others alone (BT-6993).
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

guard_test_() ->
    {setup, fun setup/0, fun teardown/1, fun({Builtin, Tmp}) ->
        [
            {"the list holds classes and protocols", fun() -> builtin_list(Builtin) end},
            {"none is removed", fun() -> refused_by(Builtin, fun remove_refused/1) end},
            {"none is renamed", fun() -> refused_by(Builtin, fun rename_refused/1) end},
            {"none is moved", fun() -> refused_by(Builtin, answers_refusal(fun move/1)) end},
            {"no method is compiled", fun() ->
                refused_by(Builtin, answers_refusal(fun compile/1))
            end},
            {"no method is checked", fun() ->
                refused_by(Builtin, answers_refusal(fun precheck/1))
            end},
            {"no method is removed", fun() ->
                refused_by(Builtin, answers_refusal(fun remove_method/1))
            end},
            {"a protocol of the project is removed alone", fun remove_own_protocol/0},
            {"a protocol that is no longer registered is removed alone",
                fun remove_unregistered_protocol/0},
            {"a protocol goes with its deleted file", fun() -> remove_with_file(Tmp) end},
            {"a protocol of the project is not renamed or moved", fun() ->
                rename_own_protocol(Tmp)
            end},
            {"a protocol of a file tells where its methods are from", fun() ->
                origin_of_methods(Tmp)
            end}
        ]
    end}.

setup() ->
    beamtalk_test_boot:compiler(),
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    %% The suites of the protocols empty the protocol registry of the node.
    ok = beamtalk_test_boot:reload_stdlib_modules(),
    ok = beamtalk_test_boot:boot_real_stdlib('Printable'),
    ok = beamtalk_test_wait:class('Integer'),
    Tmp = beamtalk_test_fs:tmp_dir("bt6993"),
    ok = beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => <<"bt6993">>,
        project_path => unicode:characters_to_binary(Tmp),
        created_at => erlang:system_time(second),
        mode => run
    }),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    {value, Rows} = beamtalk_repl_ops_browse:handle_term(
        <<"browse-classes">>, #{}, undefined, self()
    ),
    {
        [
            binary_to_existing_atom(Name)
         || #{<<"name">> := Name, <<"source_origin">> := <<"stdlib">>} <- Rows
        ],
        Tmp
    }.

teardown({_, Tmp}) ->
    ok = file:del_dir_r(Tmp),
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear(),
    ok = beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    _ = application:stop(beamtalk_compiler),
    ok.

builtin_list(Builtin) ->
    ?assertEqual([], ['Integer', 'Class', 'Printable', 'Comparable'] -- Builtin),
    ?assertEqual([], beamtalk_protocol_registry:all_protocol_names() -- Builtin).

%% `Refused` asserts for one name that the operation is refused.
refused_by(Builtin, Refused) ->
    Kept = [{Name, beamtalk_class_registry:whereis_class(Name)} || Name <- Builtin],
    [Refused(Name) || Name <- Builtin],
    ?assertEqual(
        Kept, [{Name, beamtalk_class_registry:whereis_class(Name)} || Name <- Builtin]
    ).

answers_refusal(Operation) ->
    fun(Name) -> assert_refusal(Operation(Name), "stdlib") end.

assert_refusal(Answer, Needle) ->
    ?assertMatch({error, #beamtalk_error{kind = runtime_error}}, Answer),
    {error, #beamtalk_error{message = Message}} = Answer,
    ?assertNotEqual(nomatch, string:find(text(Message), Needle)).

remove_refused(Name) ->
    ?assertBtErrorMessageContains(
        runtime_error,
        Name,
        _,
        <<"stdlib">>,
        beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Name)
    ).

rename_refused(Name) ->
    rename_refused(Name, <<"stdlib">>).

rename_refused(Name, Needle) ->
    ?assertBtErrorMessageContains(
        runtime_error,
        Name,
        _,
        Needle,
        beamtalk_class_refactor:classRenameTo(
            beamtalk_class_registry:resolve_class_object(Name), 'Bt6993Renamed'
        )
    ).

move(Name) ->
    beamtalk_repl_loader_rewrite:move_class(Name, <<"src/moved.bt">>).

compile(Name) ->
    beamtalk_repl_eval:compile_method(
        atom_to_binary(Name), <<"zork">>, <<"zork => 1">>, durable, <<"test">>, human, instance
    ).

precheck(Name) ->
    beamtalk_repl_eval:precheck_method(
        atom_to_binary(Name), <<"zork">>, <<"zork => 1">>, instance
    ).

remove_method(Name) ->
    beamtalk_repl_eval:remove_method(atom_to_binary(Name), <<"zork">>, instance).

remove_own_protocol() ->
    Before = beamtalk_protocol_registry:all_protocol_names(),
    {ok, _} = eval("Protocol define: Bt6993Own\n  name -> String"),
    ?assertMatch({ok, [name]}, eval("Bt6993Own requiredMethods")),
    ?assertEqual({ok, nil}, eval("Bt6993Own removeFromSystem")),
    ?assertMatch({error, _}, eval("Bt6993Own requiredMethods")),
    ?assertEqual(lists:sort(Before), lists:sort(beamtalk_protocol_registry:all_protocol_names())),
    %% The module that runs every protocol is still there.
    ?assert(erlang:module_loaded(beamtalk_protocol_object)),
    ?assertMatch({ok, [_ | _]}, eval("Printable requiredMethods")),
    {ok, _} = eval("Protocol define: Bt6993Own\n  other -> String"),
    ?assertMatch({ok, [other]}, eval("Bt6993Own requiredMethods")),
    ?assertEqual({ok, nil}, eval("Bt6993Own removeFromSystem")).

%% Such as one whose file declares another protocol now.
remove_unregistered_protocol() ->
    {ok, _} = eval("Protocol define: Bt6993Left\n  name -> String"),
    #{module := Module} = beamtalk_protocol_registry:protocol_info('Bt6993Left'),
    ok = beamtalk_protocol_registry:unregister_protocol(Module),
    ?assertEqual({ok, nil}, eval("Bt6993Left removeFromSystem")),
    ?assertEqual(undefined, beamtalk_class_registry:whereis_class('Bt6993Left')),
    ?assert(erlang:module_loaded(beamtalk_protocol_object)),
    ?assertMatch({ok, [_ | _]}, eval("Printable requiredMethods")).

%% As a sync does when the file is gone.
remove_with_file(Tmp) ->
    ok = load(Tmp, "Bt6993Gone"),
    #{module := Module} = beamtalk_protocol_registry:protocol_info('Bt6993Gone'),
    ok = beamtalk_workspace_module_removal:remove_class(
        Module, beamtalk_workspace_module_removal:module_to_class_name_map()
    ),
    ?assertEqual(undefined, beamtalk_class_registry:whereis_class('Bt6993Gone')),
    ?assertNot(beamtalk_protocol_registry:is_protocol('Bt6993Gone')),
    ?assertNot(erlang:module_loaded(Module)),
    ?assertMatch({ok, [_ | _]}, eval("Printable requiredMethods")).

%% Neither one typed in nor one with a file in the project, which has a new name or
%% file only after an edit of that file.
rename_own_protocol(Tmp) ->
    {ok, _} = eval("Protocol define: Bt6993Stays\n  name -> String"),
    ok = load(Tmp, "Bt6993Filed"),
    [
        begin
            rename_refused(Name, <<"is a protocol">>),
            assert_refusal(move(Name), "is a protocol"),
            ?assertMatch({ok, [name]}, eval(atom_to_list(Name) ++ " requiredMethods"))
        end
     || Name <- ['Bt6993Stays', 'Bt6993Filed']
    ],
    ?assertEqual({ok, nil}, eval("Bt6993Stays removeFromSystem")),
    ?assertEqual({ok, nil}, eval("Bt6993Filed removeFromSystem")).

origin_of_methods(Tmp) ->
    ok = load(Tmp, "Bt6993Origin"),
    {value, Row} = beamtalk_repl_ops_browse:handle_term(
        <<"browse-method-source">>,
        #{
            <<"class">> => <<"Bt6993Origin">>,
            <<"selector">> => <<"shout">>,
            <<"side">> => <<"instance">>
        },
        undefined,
        self()
    ),
    ?assertMatch(#{<<"origin">> := <<"both">>, <<"source">> := <<"shout => self name">>}, Row),
    ?assertEqual({ok, nil}, eval("Bt6993Origin removeFromSystem")).

%% A protocol in a file of the project.
load(Tmp, Name) ->
    Path = filename:join(Tmp, Name ++ ".bt"),
    ok = file:write_file(Path, [
        "Protocol define: ", Name, "\n  name -> String\n\n  shout => self name\n"
    ]),
    {ok, _, _} = beamtalk_repl_loader:handle_load(
        Path, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
    ),
    ok.

eval(Text) ->
    case beamtalk_repl_eval:do_eval(Text, beamtalk_repl_state:new()) of
        {ok, Value, _Output, _Warnings, _State} -> {ok, Value};
        {error, Reason, _Output, _Warnings, _State} -> {error, Reason}
    end.

text({beamtalk_string, Text}) -> Text;
text(Text) when is_binary(Text) -> Text.
