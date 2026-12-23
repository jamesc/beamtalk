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

guard_test_() ->
    {setup, fun setup/0, fun teardown/1, fun({Builtin, Tmp}) ->
        [
            {"the list holds classes and protocols", fun() -> builtin_list(Builtin) end},
            {"none is removed", {timeout, 60, fun() -> refused_by(Builtin, fun remove/1) end}},
            {"none is renamed", {timeout, 60, fun() -> refused_by(Builtin, fun rename/1) end}},
            {"none is moved", {timeout, 60, fun() -> refused_by(Builtin, fun move/1) end}},
            {"no method is compiled", fun() -> refused_by(Builtin, fun compile/1) end},
            {"no method is checked", fun() -> refused_by(Builtin, fun precheck/1) end},
            {"no method is removed", fun() -> refused_by(Builtin, fun remove_method/1) end},
            {"a protocol of the project is removed alone", fun remove_own_protocol/0},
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

%% Refused, and refused as a part of the standard library.
refused_by(Builtin, Operation) ->
    Kept = [{Name, beamtalk_class_registry:whereis_class(Name)} || Name <- Builtin],
    ?assertEqual([], [
        {Name, Answer}
     || Name <- Builtin, Answer <- [Operation(Name)], not refusal(Answer)
    ]),
    ?assertEqual(
        Kept, [{Name, beamtalk_class_registry:whereis_class(Name)} || Name <- Builtin]
    ).

refusal({error, #beamtalk_error{kind = runtime_error, message = Message}}) ->
    string:find(text(Message), "stdlib") =/= nomatch;
refusal(_) ->
    false.

remove(Name) ->
    raised(fun() -> beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Name) end).

rename(Name) ->
    raised(fun() -> beamtalk_class_refactor:classRenameTo(object(Name), 'Bt6993Renamed') end).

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

%% Neither one typed in nor one with a file in the project, which has a new name or
%% file only after an edit of that file.
rename_own_protocol(Tmp) ->
    {ok, _} = eval("Protocol define: Bt6993Stays\n  name -> String"),
    ok = load(Tmp, "Bt6993Filed"),
    [
        begin
            {error, #beamtalk_error{kind = runtime_error, message = Message}} = Operation(Name),
            ?assertNotEqual(nomatch, string:find(text(Message), "is a protocol")),
            ?assertMatch({ok, [name]}, eval(atom_to_list(Name) ++ " requiredMethods"))
        end
     || Name <- ['Bt6993Stays', 'Bt6993Filed'], Operation <- [fun rename/1, fun move/1]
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

object(Name) ->
    beamtalk_class_registry:resolve_class_object(Name).

raised(Fun) ->
    try
        {ok, Fun()}
    catch
        error:#{error := Error} -> {error, Error}
    end.

eval(Text) ->
    case beamtalk_repl_eval:do_eval(Text, beamtalk_repl_state:new()) of
        {ok, Value, _Output, _Warnings, _State} -> {ok, Value};
        {error, Reason, _Output, _Warnings, _State} -> {error, Reason}
    end.

text({beamtalk_string, Text}) -> Text;
text(Text) when is_binary(Text) -> Text.
