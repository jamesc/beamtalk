%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_sync_warnings_tests).

-moduledoc """
The compiler's warnings of the files a sync compiles, and of a class or method that is
loaded or saved in the workspace, reach whoever asked for it (BT-6983).
""".

-include_lib("eunit/include/eunit.hrl").

warnings_test_() ->
    {setup, fun suite_setup/0, fun suite_teardown/1,
        {foreach, fun case_setup/0, fun case_teardown/1, [
            fun sync_names_file_and_line/1,
            fun sync_from_code_warns_its_caller/1,
            fun sync_in_a_session_warns/1,
            fun session_sync_keeps_what_was_queued/1,
            fun protocol_method_is_named_once/1,
            fun users_of_a_changed_protocol_warn/1,
            fun other_loads_warn/1,
            fun saved_methods_warn/1
        ]}}.

suite_setup() ->
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Value'),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl).

suite_teardown(_) ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear().

case_setup() ->
    {WorkspaceId, _Home, _OldHome} = Handle = beamtalk_test_fs:start_changelog_workspace(),
    Project = beamtalk_test_fs:tmp_dir("sync_warnings"),
    ok = beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WorkspaceId,
        project_path => list_to_binary(Project),
        created_at => erlang:system_time(second)
    }),
    ok = filelib:ensure_path(filename:join(Project, "src")),
    ok = file:write_file(
        filename:join(Project, "beamtalk.toml"), <<"[package]\nname = \"bt6983\"\n">>
    ),
    #{handle => Handle, project => Project, class => "Warned" ++ beamtalk_test_unique:id()}.

case_teardown(#{handle := Handle, project := Project}) ->
    ok = beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    ok = beamtalk_test_fs:stop_changelog_workspace(Handle),
    beamtalk_test_fs:rm_rf(Project).

sync_names_file_and_line(Ctx = #{class := Class}) ->
    {"file and line", fun() ->
        Path = write(Ctx, Class, [header(Class), "  one => 3 zzqxwv\n\n  two => Nowhere\n"]),
        Clean = "Clean" ++ Class,
        _ = write(Ctx, Clean, [header(Clean), "  one => 1\n"]),
        [Dnu, Unresolved] = sync(Ctx),
        ?assertEqual(
            iolist_to_binary([
                "Integer does not understand 'zzqxwv' in ", Path, " at line 2"
            ]),
            Dnu
        ),
        %% The hint follows on a line of its own, as in every warning of the REPL.
        [First, <<"Hint: ", _/binary>>] = binary:split(Unresolved, <<"\n">>),
        ?assertEqual(
            iolist_to_binary(["Unresolved class `Nowhere` in ", Path, " at line 4"]), First
        ),
        %% Nothing is compiled, so nothing is said.
        ?assertEqual([], sync(Ctx)),
        ok = file:write_file(Path, [header(Class), "  oneAndOnly => 3 zzqxwv\n"]),
        ?assertMatch([_], sync(Ctx))
    end}.

%% `Workspace sync` in an eval, on its own or somewhere in the code it runs.
sync_from_code_warns_its_caller(Ctx = #{class := Class, project := Project}) ->
    {"from code", fun() ->
        _ = write(Ctx, Class, [header(Class), "  one => 3 zzqxwv\n"]),
        {ok, Cwd} = file:get_cwd(),
        ok = file:set_cwd(Project),
        try
            [Warning] = eval("Workspace sync"),
            ?assertMatch({_, _}, binary:match(Warning, <<" at line 2">>)),
            ?assertEqual([], eval("Workspace sync"))
        after
            ok = file:set_cwd(Cwd)
        end
    end}.

sync_in_a_session_warns(Ctx = #{class := Class}) ->
    {"in a session", fun() ->
        _ = write(Ctx, Class, [header(Class), "  one => 3 zzqxwv\n"]),
        with_session(fun(Session) ->
            [Warning] = sync(Ctx, #{session_pid => Session}),
            ?assertMatch({_, _}, binary:match(Warning, <<" at line 2">>)),
            ?assertEqual([], sync(Ctx, #{session_pid => Session}))
        end)
    end}.

%% A file with unsaved edits is compiled in the caller's process, which may have
%% warnings of its own to pass on.
session_sync_keeps_what_was_queued(Ctx = #{class := Class}) ->
    {"with an unsaved edit", fun() ->
        {Protocol, ProtocolPath} = add_protocol(Ctx, "  odd => 3\n"),
        Path = write(Ctx, Class, [header(Class), "  uses: ", Protocol, "\n\n  one => 1\n"]),
        with_session(fun(Session) ->
            ?assertEqual([], sync(Ctx, #{session_pid => Session})),
            _ = eval([Class, " >> one => 3 zzqxwv"]),
            ok = file:write_file(ProtocolPath, protocol(Protocol, "  oddNumber => 5\n")),
            {Warnings, Queued} = beamtalk_refactor_support:collect_changelog_warnings(fun() ->
                ok = beamtalk_refactor_support:note_warnings([<<"before">>]),
                Found = sync(Ctx, #{session_pid => Session}),
                ok = beamtalk_refactor_support:note_warnings([<<"after">>]),
                Found
            end),
            ?assertEqual([<<"before">>, <<"after">>], Queued),
            ?assertMatch([_], Warnings),
            ?assertMatch({_, _}, binary:match(hd(Warnings), list_to_binary(Path)))
        end)
    end}.

protocol_method_is_named_once(Ctx = #{class := Class}) ->
    {"a protocol's method", fun() ->
        {Protocol, Path} = add_protocol(Ctx, "  odd => 3 zzqxwv\n"),
        [
            write(Ctx, C, [header(C), "  uses: ", Protocol, "\n\n  one => 1\n"])
         || C <- [Class, "Other" ++ Class]
        ],
        Named = [W || W <- sync(Ctx), binary:match(W, <<"zzqxwv">>) =/= nomatch],
        ?assertMatch([_], Named),
        ?assertMatch({_, _}, binary:match(hd(Named), list_to_binary([Path, " at line 4"])))
    end}.

%% The class's own file did not change, but it is compiled again.
users_of_a_changed_protocol_warn(Ctx = #{class := Class}) ->
    {"users of a protocol", fun() ->
        {Protocol, Path} = add_protocol(Ctx, "  odd => 3\n"),
        _ = write(Ctx, Class, [
            header(Class), "  uses: ", Protocol, "\n\n  one => 3 zzqxwv\n"
        ]),
        [Warning] = sync(Ctx),
        ok = file:write_file(Path, protocol(Protocol, "  oddNumber => 5\n")),
        ?assertEqual([Warning], sync(Ctx))
    end}.

other_loads_warn(Ctx = #{class := Class, project := Project}) ->
    [
        {"reload", fun() ->
            _ = write(Ctx, Class, [header(Class), "  one => 3 zzqxwv\n"]),
            [Warning] = sync(Ctx),
            ?assertEqual([Warning], eval([Class, " reload"]))
        end},
        {"a new class", fun() ->
            New = "New" ++ Class,
            Path = filename:join([Project, "src", New ++ ".bt"]),
            Text = [header(New), "  one => 3 zzqxwv\n"],
            [Warning] = eval(["Workspace newClass: \"", Text, "\" at: \"", Path, "\""]),
            ?assertMatch({_, _}, binary:match(Warning, <<" at line 2">>))
        end}
    ].

%% Every way to save a method gives the warnings that `>>` gives.
saved_methods_warn(Ctx = #{class := Class}) ->
    {"methods", fun() ->
        _ = write(Ctx, Class, [header(Class), "  one => 1\n"]),
        [] = sync(Ctx),
        Expected = [<<"Integer does not understand 'zzqxwv'">>],
        ?assertEqual(Expected, eval([Class, " >> one => 3 zzqxwv"])),
        ?assertEqual(
            Expected ++ Expected, eval([Class, " >> one => (3 zzqxwv) + (4 zzqxwv)"])
        ),
        _ = eval([Class, " >> one => 1"]),
        ?assertEqual(Expected, eval([Class, " compile: #one source: \"3 zzqxwv\""])),
        _ = eval([Class, " >> one => 1"]),
        ?assertEqual(Expected, eval([Class, " tryCompile: #one source: \"3 zzqxwv\""])),
        _ = eval([Class, " >> one => 1"]),
        Params = #{
            <<"class">> => list_to_binary(Class),
            <<"selector">> => <<"one">>,
            <<"source">> => <<"one => 3 zzqxwv">>
        },
        {value, Saved} = beamtalk_repl_ops_edit:handle_term(
            <<"save-method">>, Params, undefined, self()
        ),
        ?assertMatch(#{<<"warnings">> := Expected}, Saved)
    end}.

%%% Helpers

header(Class) -> ["Object subclass: ", Class, "\n"].

protocol(Name, Methods) -> ["Protocol define: ", Name, "\n  one -> Integer\n\n", Methods].

add_protocol(Ctx = #{class := Class}, Methods) ->
    Name = "Proto" ++ Class,
    {Name, write(Ctx, Name, protocol(Name, Methods))}.

write(#{project := Project}, Name, Text) ->
    Path = filename:join([Project, "src", Name ++ ".bt"]),
    ok = file:write_file(Path, Text),
    Path.

sync(Ctx) -> sync(Ctx, #{}).

%% The warnings of a sync without errors.
sync(#{project := Project}, Options) ->
    {ok, #{errors := [], warnings := Warnings}} =
        beamtalk_workspace_project_sync:sync_project(Project, Options),
    Warnings.

%% The warnings of an evaluation that succeeds, each as the message it shows.
eval(Code) ->
    {ok, _Value, _Output, Warnings, _State} = beamtalk_repl_eval:do_eval(
        binary_to_list(iolist_to_binary(Code)), beamtalk_repl_state:new()
    ),
    [
        case W of
            #{message := Message} -> Message;
            _ -> W
        end
     || W <- Warnings
    ].

with_session(Fun) ->
    {ok, Session} = beamtalk_repl_shell:start_link(<<"sync-warnings">>),
    try
        Fun(Session)
    after
        beamtalk_repl_shell:stop(Session)
    end.
