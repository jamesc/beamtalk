%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_sync_removal_tests).

-moduledoc """
What the ChangeLog and the files look like after a sync takes away a class whose file
is gone (BT-6970): the user removed nothing in the workspace, so nothing is recorded,
no flush deletes anything, and an edit that is not written yet stays pending.
The same for the classes of a dependency below the project's `_build`.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

sync_removal_test_() ->
    {setup, fun suite_setup/0, fun suite_teardown/1,
        {foreach, fun case_setup/0, fun case_teardown/1, [
            fun deleted_file_is_not_recorded/1,
            fun file_loaded_by_another_name/1,
            fun pending_edit_outlives_its_file/1,
            fun missing_file_holds_up_no_other/1,
            fun missing_file_of_a_rename_stops_it/1,
            fun missing_file_stops_a_removal/1,
            fun external_edit_still_stops_all/1,
            fun removal_by_the_user_is_recorded/1,
            fun removed_protocol/1,
            fun removed_protocol_with_a_stalled_changelog/1,
            fun removed_protocol_loaded_by_hand/1,
            fun removed_protocol_without_a_file/1,
            fun dependency_files_are_never_flushed/1
        ]}}.

suite_setup() ->
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Value'),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl).

suite_teardown(_) ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear().

%% A project with one class, synced.
case_setup() ->
    {WorkspaceId, _Home, _OldHome} = Handle = beamtalk_test_fs:start_changelog_workspace(),
    Project = beamtalk_test_fs:tmp_dir("sync_removal"),
    ok = beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WorkspaceId,
        project_path => list_to_binary(Project),
        created_at => erlang:system_time(second)
    }),
    Class = "Synced" ++ beamtalk_test_unique:id(),
    Path = filename:join([Project, "src", Class ++ ".bt"]),
    ok = filelib:ensure_dir(Path),
    ok = file:write_file(
        filename:join(Project, "beamtalk.toml"), <<"[package]\nname = \"bt6970\"\n">>
    ),
    ok = file:write_file(Path, text(Class, "1")),
    sync(Project),
    ?assertEqual(1, answer(Class)),
    #{handle => Handle, project => Project, class => Class, path => Path}.

case_teardown(#{handle := Handle, project := Project}) ->
    ok = beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    ok = beamtalk_test_fs:stop_changelog_workspace(Handle),
    beamtalk_test_fs:rm_rf(Project).

%% The file was loaded by another name than the sync's since: a relative one, one through a
%% link, or one in another case (BT-7025).
file_loaded_by_another_name(#{project := Project, class := Class, path := Path}) ->
    [
        {"loaded by a name that is " ++ Label, fun() ->
            Link = Project ++ "-link",
            Linked = file:make_symlink(Project, Link) =:= ok,
            {ok, Cwd} = file:get_cwd(),
            ok = file:set_cwd(Project),
            try
                ok = file:write_file(Path, text(Class, "1")),
                sync(Project),
                {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Name(Link, Linked)),
                ?assertEqual(1, answer(Class)),
                ok = file:delete(Path),
                sync(Project),
                ?assertEqual(undefined, beamtalk_class_registry:whereis_class(list_to_atom(Class)))
            after
                ok = file:set_cwd(Cwd),
                beamtalk_test_fs:rm_rf(Link)
            end
        end}
     || File <- [filename:join("src", Class ++ ".bt")],
        {Label, Name} <- [
            {"relative", fun(_, _) -> File end},
            {"through a link", fun
                (Link, true) -> filename:join(Link, File);
                %% Windows without the privilege to make links.
                (_, false) -> Path
            end},
            {"in another case", fun(_, _) ->
                Upper = filename:join([Project, "SRC", string:uppercase(Class) ++ ".bt"]),
                case filelib:is_regular(Upper) of
                    true -> Upper;
                    %% A disk that tells case apart.
                    false -> Path
                end
            end}
        ]
    ].

%% The file comes back (`git checkout`) and is synced: an entry of the removal would have
%% the next flush delete it.
deleted_file_is_not_recorded(#{project := Project, class := Class, path := Path}) ->
    {"deleted file", fun() ->
        ok = file:delete(Path),
        sync(Project),
        ?assertEqual(undefined, beamtalk_class_registry:whereis_class(list_to_atom(Class))),
        ?assertEqual([], beamtalk_workspace_changelog:entries()),
        ok = file:write_file(Path, text(Class, "1")),
        sync(Project),
        ?assertEqual(1, answer(Class)),
        {ok, #{flushed := 0, conflicts := []}} =
            beamtalk_workspace_flush:flush_including_destructive(),
        ?assertEqual({ok, text(Class, "1")}, file:read_file(Path)),
        ?assertEqual(1, answer(Class))
    end}.

pending_edit_outlives_its_file(#{project := Project, class := Class, path := Path}) ->
    {"edit of a deleted file", fun() ->
        eval([Class, " >> one => 2"]),
        ok = file:delete(Path),
        sync(Project),
        [Edit] = beamtalk_workspace_changelog:active_entries(),
        {ok, #{flushed := 0, conflicts := [#{file := Named}]}} =
            beamtalk_workspace_flush:flush_including_destructive(),
        ?assertEqual(list_to_binary(Path), Named),
        ?assertNot(filelib:is_file(Path)),
        ok = file:write_file(Path, text(Class, "1")),
        sync(Project),
        ?assertEqual([Edit], beamtalk_workspace_changelog:active_entries()),
        {ok, #{flushed := 1, conflicts := []}} = beamtalk_workspace_flush:flush(),
        ?assertEqual({ok, text(Class, "2")}, file:read_file(Path))
    end}.

%% The file may never come back (BT-6996).
missing_file_holds_up_no_other(#{project := Project, class := Class, path := Path}) ->
    {"another file", fun() ->
        Other = "Other" ++ Class,
        OtherPath = filename:join(filename:dirname(Path), Other ++ ".bt"),
        ok = file:write_file(OtherPath, text(Other, "1")),
        sync(Project),
        eval([Class, " >> one => 2"]),
        eval([Other, " >> one => 3"]),
        ok = file:delete(Path),
        sync(Project),
        Gone = list_to_binary(Path),
        {ok, #{flushed := 1, conflicts := [#{file := Gone, seqs := [Seq]}]}} =
            beamtalk_workspace_flush:flush(),
        ?assertEqual({ok, text(Other, "3")}, file:read_file(OtherPath)),
        ?assertNot(filelib:is_file(Path)),
        [Edit] = beamtalk_workspace_changelog:active_entries(),
        ?assertEqual(Seq, beamtalk_workspace_changelog:entry_seq(Edit)),
        {ok, #{flushed := 0, files := [], conflicts := [#{file := Gone}]}} =
            beamtalk_workspace_flush:flush()
    end}.

%% A rename and the files it rewrites are written together or not at all, and nothing
%% else of that flush is written either.
missing_file_of_a_rename_stops_it(Ctx = #{class := Class, path := Path}) ->
    {"a file of a rename", fun() ->
        {Other, OtherPath, OtherText} = add_class(Ctx, "Other", "1"),
        {_User, UserPath, _} = add_class(Ctx, "User", Class ++ " new one"),
        Text = file:read_file(Path),
        eval([Class, " renameTo: #New", Class]),
        eval([Other, " >> one => 3"]),
        ok = file:delete(UserPath),
        Pending = beamtalk_workspace_changelog:active_entries(),
        nothing_written(list_to_binary(UserPath), Pending),
        ?assertEqual(Text, file:read_file(Path)),
        ?assertEqual({ok, OtherText}, file:read_file(OtherPath)),
        ?assertNot(filelib:is_file(UserPath))
    end}.

%% The edits in the missing file may be what makes the removal safe.
missing_file_stops_a_removal(Ctx = #{class := Class, path := Path}) ->
    {"a removal", fun() ->
        {Other, OtherPath, OtherText} = add_class(Ctx, "Other", "1"),
        {Removed, RemovedPath, RemovedText} = add_class(Ctx, "Removed", "1"),
        eval([Class, " >> one => 2"]),
        eval([Other, " >> one => 3"]),
        eval([Removed, " removeFromSystem"]),
        ok = file:delete(Path),
        Pending = beamtalk_workspace_changelog:active_entries(),
        nothing_written(list_to_binary(Path), Pending),
        ?assertEqual({ok, OtherText}, file:read_file(OtherPath)),
        ?assertEqual({ok, RemovedText}, file:read_file(RemovedPath)),
        %% Without the removal the other file is written, and the removal says why not.
        {ok, #{
            flushed := 1,
            conflicts := [#{reason := <<"source_file_unreadable">>}],
            skipped := [#{reason := <<"destructive">>}]
        }} = beamtalk_workspace_flush:flush(),
        ?assertEqual({ok, RemovedText}, file:read_file(RemovedPath)),
        ?assertNotEqual({ok, OtherText}, file:read_file(OtherPath))
    end}.

%% Any other conflict stops the whole flush, as before.
external_edit_still_stops_all(Ctx = #{class := Class, path := Path}) ->
    {"an external edit", fun() ->
        {Other, OtherPath, OtherText} = add_class(Ctx, "Other", "1"),
        {Third, ThirdPath, _} = add_class(Ctx, "Third", "1"),
        [eval([C, " >> one => 2"]) || C <- [Class, Other, Third]],
        ok = file:delete(Path),
        ok = file:write_file(ThirdPath, text(Third, "77")),
        {ok, #{flushed := 0, files := [], conflicts := Conflicts}} =
            beamtalk_workspace_flush:flush(),
        ?assertEqual(
            [<<"external_edit">>, <<"source_file_unreadable">>],
            lists:sort([R || #{reason := R} <- Conflicts])
        ),
        ?assertEqual({ok, OtherText}, file:read_file(OtherPath)),
        ?assertEqual(3, length(beamtalk_workspace_changelog:active_entries()))
    end}.

nothing_written(Missing, Pending) ->
    {ok, #{flushed := 0, files := [], conflicts := Conflicts}} =
        beamtalk_workspace_flush:flush_including_destructive(),
    ?assertMatch(
        [#{file := Missing, reason := <<"source_file_unreadable">>} | _], Conflicts
    ),
    ?assertEqual(Pending, beamtalk_workspace_changelog:active_entries()).

%% One more class in the project, whose `one` answers `Body`.
add_class(#{project := Project, class := Class, path := Path}, Prefix, Body) ->
    Name = Prefix ++ Class,
    NamePath = filename:join(filename:dirname(Path), Name ++ ".bt"),
    Text = text(Name, Body),
    ok = file:write_file(NamePath, Text),
    sync(Project),
    {Name, NamePath, Text}.

removal_by_the_user_is_recorded(#{class := Class, path := Path}) ->
    {"removal by the user", fun() ->
        eval([Class, " removeFromSystem"]),
        ?assertMatch([_], beamtalk_workspace_changelog:active_entries()),
        {ok, #{flushed := 1}} = beamtalk_workspace_flush:flush_including_destructive(),
        ?assertNot(filelib:is_file(Path))
    end}.

%% A protocol is edited in its file (BT-7011): removing it here leaves nothing to flush, and
%% the next sync has it back for as long as the file declares it.
removed_protocol(#{project := Project, class := Class}) ->
    [
        {"removed protocol, " ++ Label, fun() ->
            Name = "Proto" ++ beamtalk_test_unique:id() ++ Class,
            Path = filename:join([Project, "src", Name ++ ".bt"]),
            Text = iolist_to_binary(protocol_text(Name)),
            ok = file:write_file(Path, Text),
            [] = sync_warnings(Project),
            [eval([Name, Edit]) || Edit <- Edits],
            [Said] = Remove(Name),
            ?assertMatch({_, _}, binary:match(Said, <<"still declares it">>)),
            ?assertMatch({_, _}, binary:match(Said, filename:basename(list_to_binary(Path)))),
            ?assertEqual(
                Edits =/= [], binary:match(Said, <<"unsaved edits are dropped">>) =/= nomatch
            ),
            ?assertNot(is_protocol(Name)),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
            {ok, #{flushed := 0, conflicts := [], skipped := []}} =
                beamtalk_workspace_flush:flush_including_destructive(),
            ?assertEqual({ok, Text}, file:read_file(Path)),
            Then(Project, Path, Name),
            ?assertEqual([], sync_warnings(Project))
        end}
     || {Label, Edits, Remove, Then} <- [
            {"typed", [], fun remove_typed/1, fun back_after_sync/3},
            {"with an edit", [" >> shout => 2"], fun remove_typed/1, fun back_after_sync/3},
            {"by the op", [], fun remove_by_op/1, fun back_after_sync/3},
            {"by the op, with an edit", [" >> more => 2"], fun remove_by_op/1,
                fun back_after_sync/3},
            {"then its file deleted", [], fun remove_typed/1, fun(P, Path, Name) ->
                ok = file:delete(Path),
                gone_after_sync(P, Name)
            end},
            {"then renamed in its file", [], fun remove_typed/1, fun(P, Path, Name) ->
                ok = file:write_file(Path, protocol_text("Other" ++ Name)),
                gone_after_sync(P, Name)
            end}
        ]
    ].

%% The protocol is gone already, so a ChangeLog that doesn't answer is no error.
removed_protocol_with_a_stalled_changelog(#{project := Project, class := Class}) ->
    {"removed protocol, stalled ChangeLog", fun() ->
        Name = "Stalled" ++ Class,
        Path = filename:join([Project, "src", Name ++ ".bt"]),
        ok = file:write_file(Path, protocol_text(Name)),
        [] = sync_warnings(Project),
        eval([Name, " >> shout => 2"]),
        Server = whereis(beamtalk_workspace_changelog),
        [Said] = beamtalk_test_boot:with_app_env(
            beamtalk_workspace, changelog_append_timeout_ms, 100, fun() ->
                ok = sys:suspend(Server),
                try
                    remove_typed(Name)
                after
                    ok = sys:resume(Server)
                end
            end
        ),
        ?assertMatch({_, _}, binary:match(Said, <<"still declares it">>)),
        ?assertMatch({_, _}, binary:match(Said, <<"could not be dropped">>)),
        ?assertNot(is_protocol(Name)),
        back_after_sync(Project, Path, Name)
    end}.

%% Loading the file by hand settles the removal, and a later sync doesn't mention it.
removed_protocol_loaded_by_hand(#{project := Project, class := Class}) ->
    {"removed protocol, loaded by hand", fun() ->
        Name = "ByHand" ++ Class,
        Path = filename:join([Project, "src", Name ++ ".bt"]),
        ok = file:write_file(Path, protocol_text(Name)),
        [] = sync_warnings(Project),
        [_] = remove_typed(Name),
        {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
        ?assertEqual([], sync_warnings(Project)),
        ok = file:delete(Path),
        gone_after_sync(Project, Name),
        ok = file:write_file(Path, protocol_text(Name)),
        ?assertEqual([], sync_warnings(Project)),
        ?assert(is_protocol(Name))
    end}.

removed_protocol_without_a_file(#{project := Project}) ->
    {"removed protocol without a file", fun() ->
        Name = "Typed" ++ beamtalk_test_unique:id(),
        eval(protocol_text(Name)),
        ?assertEqual([], remove_typed(Name)),
        ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
        ?assertEqual([], sync_warnings(Project)),
        ?assertNot(is_protocol(Name))
    end}.

back_after_sync(Project, Path, Name) ->
    [Back] = sync_warnings(Project),
    ?assertMatch({_, _}, binary:match(Back, <<"is loaded again">>)),
    ?assertMatch({_, _}, binary:match(Back, filename:basename(list_to_binary(Path)))),
    ?assert(is_protocol(Name)).

gone_after_sync(Project, Name) ->
    ?assertEqual([], sync_warnings(Project)),
    ?assertNot(is_protocol(Name)).

protocol_text(Name) ->
    ["Protocol define: ", Name, "\n  name -> String\n\n  shout => 1\n"].

is_protocol(Name) ->
    beamtalk_repl_loader_protocol:is_protocol_name(list_to_binary(Name)).

remove_typed(Name) ->
    {ok, nil, _, Warnings, _} = beamtalk_repl_eval:do_eval(
        Name ++ " removeFromSystem", beamtalk_repl_state:new()
    ),
    [beamtalk_repl_protocol:warning_text(W) || W <- Warnings].

remove_by_op(Name) ->
    {value, Reply} = beamtalk_repl_ops_edit:handle_term(
        <<"remove-class">>, #{<<"class">> => list_to_binary(Name)}, undefined, self()
    ),
    ?assertNot(is_map_key(<<"flushable">>, Reply)),
    [beamtalk_repl_protocol:warning_text(W) || W <- maps:get(<<"warnings">>, Reply)].

%% The checkout of a git dependency lies in the project's directory and is not the
%% project's.
dependency_files_are_never_flushed(#{project := Project, class := Class}) ->
    [
        {"dependency," ++ Edit, fun() ->
            Dep = "Dep" ++ beamtalk_test_unique:id() ++ Class,
            Path = filename:join([Project, "_build", "deps", "dep", "src", Dep ++ ".bt"]),
            ok = filelib:ensure_dir(Path),
            ok = file:write_file(Path, text(Dep, "1")),
            {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
            eval([Dep, Edit]),
            {ok, #{flushed := 0}} = beamtalk_workspace_flush:flush_including_destructive(),
            ?assertEqual({ok, text(Dep, "1")}, file:read_file(Path))
        end}
     || Edit <- [" >> one => 2", " removeFromSystem"]
    ].

sync(Project) ->
    {ok, #{errors := []}} = beamtalk_workspace_project_sync:sync_project(Project, #{}),
    ok.

sync_warnings(Project) ->
    {ok, #{errors := [], warnings := Warnings}} =
        beamtalk_workspace_project_sync:sync_project(Project, #{}),
    Warnings.

text(Class, Answer) ->
    iolist_to_binary(["Value subclass: ", Class, "\n\n  one => ", Answer, "\n"]).

answer(Class) ->
    eval([Class, " new one"]).

eval(Expression) ->
    {ok, Value, _, _, _} = beamtalk_repl_eval:do_eval(
        lists:flatten(Expression), beamtalk_repl_state:new()
    ),
    Value.
