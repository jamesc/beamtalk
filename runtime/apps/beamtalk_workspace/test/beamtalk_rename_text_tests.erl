%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_rename_text_tests).

-moduledoc """
`renameTo:` rewrites the references the compiler finds, not every textual
match (BT-6233). A class name inside a string literal, a `//` comment, a
`///` doc comment or a `#Name` symbol is text or data, not a reference, so
it stays as written. The LSP rename (`beamtalk-language-service`'s
`plan_class_rename`) is the reference behaviour: a `#Name` symbol is never
rewritten by a class rename.

Real `.bt` files on disk, loaded through `beamtalk_repl_loader:handle_load/3`,
the same fixture shape as `beamtalk_behaviour_intrinsics_rename_to_tests`.
The shared cases both rename implementations must agree on live in
`rename_references_conformance.json` (see
`beamtalk_rename_references_conformance_tests`).
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

user_source() ->
    <<
        "Value subclass: Bt6233User\n"
        "  /// Builds a Bt6233Widget.\n"
        "  make -> Bt6233Widget =>\n"
        "    // a Bt6233Widget, fresh\n"
        "    \"Bt6233Widget started\" size.\n"
        "    #Bt6233Widget.\n"
        "    Bt6233Widget new"
    >>.

setup() ->
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    beamtalk_test_boot:compiler(),
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    ProjDir = filename:join(
        beamtalk_test_fs:base_dir(), "bt-rename-text-" ++ beamtalk_test_unique:id()
    ),
    ok = filelib:ensure_path(ProjDir),
    WidgetPath = filename:join(ProjDir, "bt6233_widget.bt"),
    UserPath = filename:join(ProjDir, "bt6233_user.bt"),
    ok = file:write_file(
        WidgetPath, <<"Value subclass: Bt6233Widget\n  greet -> String => \"hi\"">>
    ),
    ok = file:write_file(UserPath, user_source()),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => <<"rename_text_test_ws">>,
        project_path => list_to_binary(ProjDir),
        created_at => erlang:system_time(second),
        mode => run
    }),
    beamtalk_compiler_server:clear_classes(),
    State0 = beamtalk_repl_state:new(),
    {ok, _, _} = beamtalk_repl_loader:handle_load(
        WidgetPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    {ok, _, _} = beamtalk_repl_loader:handle_load(
        UserPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    #{proj_dir => ProjDir}.

teardown(_) ->
    lists:foreach(fun stop_class/1, ['Bt6233Widget', 'Bt6233Gadget', 'Bt6233User']),
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear(),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    ok.

stop_class(ClassName) ->
    case beamtalk_class_registry:whereis_class(ClassName) of
        undefined -> ok;
        Pid -> beamtalk_test_proc:stop(Pid)
    end.

class_rename_leaves_strings_comments_and_symbols_test_() ->
    {setup, fun setup/0, fun teardown/1, fun class_rename_leaves_text_alone/1}.

class_rename_leaves_text_alone(_Fixture) ->
    ClassObject = beamtalk_class_registry:class_object_from_pid(
        beamtalk_class_registry:whereis_class('Bt6233Widget')
    ),
    _ = beamtalk_class_refactor:classRenameTo(ClassObject, 'Bt6233Gadget'),
    Source = unicode:characters_to_binary(
        beamtalk_workspace_meta:get_class_source(<<"Bt6233User">>)
    ),
    [
        %% Code references are renamed; the doc comment, the `//` comment,
        %% the string literal and the `#Bt6233Widget` symbol are not.
        ?_assertEqual(
            <<
                "Value subclass: Bt6233User\n"
                "  /// Builds a Bt6233Widget.\n"
                "  make -> Bt6233Gadget =>\n"
                "    // a Bt6233Widget, fresh\n"
                "    \"Bt6233Widget started\" size.\n"
                "    #Bt6233Widget.\n"
                "    Bt6233Gadget new"
            >>,
            Source
        )
    ].

%% BT-6248: a rename never silently leaves the old name. Both cases refuse
%% with a structured error that names the method and the reason, and change
%% nothing.

user_source_text() ->
    unicode:characters_to_binary(beamtalk_workspace_meta:get_class_source(<<"Bt6233User">>)).

rename_widget() ->
    ClassObject = beamtalk_class_registry:class_object_from_pid(
        beamtalk_class_registry:whereis_class('Bt6233Widget')
    ),
    beamtalk_class_refactor:classRenameTo(ClassObject, 'Bt6233Gadget').

%% The refusal's message, or `renamed` when the rename went through.
rename_refusal() ->
    case beamtalk_test_assert:raised_error(fun rename_widget/0) of
        no_error ->
            renamed;
        #beamtalk_error{
            kind = runtime_error, selector = 'renameTo:', message = {beamtalk_string, Text}
        } ->
            Text
    end.

refused_and_unchanged(Before, Reason) ->
    Message = rename_refusal(),
    [
        ?_assertNotEqual(renamed, Message),
        ?_assertNotEqual(nomatch, binary:match(Message, <<"Bt6233User>>make">>)),
        ?_assertNotEqual(nomatch, binary:match(Message, Reason)),
        ?_assertEqual(Before, user_source_text()),
        ?_assertNotEqual(undefined, beamtalk_class_registry:whereis_class('Bt6233Widget')),
        ?_assertEqual(undefined, beamtalk_class_registry:whereis_class('Bt6233Gadget'))
    ].

class_rename_refuses_when_the_compiler_is_down_test_() ->
    {setup, fun setup/0,
        fun(Fixture) ->
            ok = beamtalk_test_boot:compiler(),
            teardown(Fixture)
        end,
        fun(_) ->
            Before = user_source_text(),
            %% The compiler app is supervised: stopping only its server would
            %% see it restarted, so stop the application.
            ok = application:stop(beamtalk_compiler),
            refused_and_unchanged(Before, <<"noproc">>)
        end}.

class_rename_refuses_a_method_that_does_not_parse_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        %% The tracked source of `make` no longer parses; the index still
        %% says it mentions the class.
        Broken = binary:replace(
            user_source_text(), <<"Bt6233Widget new">>, <<"Bt6233Widget new: (1 +">>
        ),
        ok = beamtalk_workspace_meta:set_class_source(
            <<"Bt6233User">>, unicode:characters_to_list(Broken)
        ),
        refused_and_unchanged(Broken, <<"method_parse_error">>)
    end}.
